module Test.SmartCsv.Export (tests) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LByteString
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import RIO
import RIO.List (find, lastMaybe)
import RIO.Time (UTCTime (..), fromGregorian)
import SmartCsv.CsvFormat (defaultCsvFormat)
import SmartCsv.Export
import SmartCsv.ExportFormat (ExportFormat (..))
import SmartCsv.Query (GenericQuery (..))
import Test.SmartCsv.Xlsx (ZipFile (..), readZip)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Export"
    [ testCase "writes every page into one CSV file, header first" testCsvExport,
      testCase "asks for each page after the last row of the one before" testCursorRequests,
      testCase "uploads parts of at least partBytes, in order, recording each" testParts,
      testCase "an export without rows uploads nothing" testNothingToExport,
      testCase "more rows than maxRows is fatal, and the upload is aborted" testRowLimit,
      testCase "a server error is retryable, a client error fatal" testHttpErrors,
      testCase "a failing upload is retryable, its details only logged, and the upload is aborted" testUploadFailure,
      testCase "an Excel export is one valid archive across parts" testXlsxExport,
      testCase "an export that runs past its timeout is fatal" testTimeout,
      testCase "an aliased root is read from its alias, and the file keeps the field's name" testAliasedRoot,
      testCase "a mutation is fatal before any request" testMutation,
      testCase "a fragment as the root is fatal before any request" testRootFragment,
      testCase "a root without order_by is fatal before any request" testOrderByRequired,
      testCase "a page size of zero is fatal before any request" testZeroPageSize,
      testCase "progress is reset even when the attempt fails during setup" testResetBeforeSetup,
      testCase "a page ending on the same cursor is fatal" testCursorMustAdvance,
      testCase "a file needing more parts than the store takes is fatal before the extra part" testPartLimit,
      testCase "a link that can't be signed leaves no completed file" testPresignFailure,
      testCase "an abort that hangs doesn't hold up the result" testStalledAbort,
      testCase "cancelling an export cancels its uploads and aborts the upload" testCancellation
    ]

-- | What the fake host saw.  Parts are uploaded from several threads, so
-- everything 'uploadPart' touches is updated atomically.
data Fake = Fake
  { requests :: IORef [LByteString],
    uploadsStarted :: IORef Int,
    uploadsAborted :: IORef Int,
    partsStarted :: IORef Int,
    partsCancelled :: IORef Int,
    parts :: IORef (Map Int LByteString),
    objects :: IORef (Map Text LByteString),
    progress :: IORef [Progress],
    resets :: IORef Int,
    warnings :: IORef [Text]
  }

data Responses = Responses
  { -- | One per GraphQL request, in order; after the last, pages are empty.
    pages :: [Either Int LByteString],
    -- | How long each GraphQL request takes, in microseconds.
    delay :: Int,
    -- | How long each part takes to upload, in microseconds.
    uploadDelay :: Int,
    failUploads :: Bool,
    failPresign :: Bool,
    -- | 'abortUpload' never returns.
    abortHangs :: Bool
  }

responses :: [Either Int LByteString] -> Responses
responses pages = Responses {pages, delay = 0, uploadDelay = 0, failUploads = False, failPresign = False, abortHangs = False}

bump :: IORef Int -> IO ()
bump counter = atomicModifyIORef' counter \n -> (n + 1, ())

newFakeHost :: Responses -> Limits -> IO (Fake, ExportHost IO)
newFakeHost Responses {pages, delay, uploadDelay, failUploads, failPresign, abortHangs} limits = do
  fake <-
    Fake
      <$> newIORef []
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef mempty
      <*> newIORef mempty
      <*> newIORef []
      <*> newIORef 0
      <*> newIORef []
  remaining <- newIORef pages
  let graphql =
        GraphqlClient
          { postGraphql = \body readBody -> do
              modifyIORef' fake.requests (<> [body])
              when (delay > 0) (threadDelay delay)
              next <- atomicModifyIORef' remaining \case
                [] -> ([], Right (page []))
                response : rest -> (rest, response)
              for next \bytes -> do
                chunks <- newIORef [LByteString.toStrict bytes]
                readBody (atomicModifyIORef' chunks \case [] -> ([], ByteString.empty); chunk : rest -> (rest, chunk))
          }
      objectStore =
        ObjectStore
          { startUpload = \_ _ -> do
              bump fake.uploadsStarted
              pure (UploadId "upload-1"),
            uploadPart = \_ _ partNumber bytes -> do
              bump fake.partsStarted
              when (uploadDelay > 0) (threadDelay uploadDelay `onException` bump fake.partsCancelled)
              when failUploads (throwString "connection reset by 10.0.0.1, x-hasura-admin-secret: hunter2")
              atomicModifyIORef' fake.parts \stored -> (Map.insert partNumber bytes stored, ())
              pure (ETag ("etag-" <> encodeUtf8 (tshow partNumber))),
            completeUpload = \_ key partList -> do
              stored <- readIORef fake.parts
              let file = mconcat [Map.findWithDefault mempty number stored | (number, _) <- toList partList]
              modifyIORef' fake.objects (Map.insert key file),
            abortUpload = \_ _ -> do
              when abortHangs (forever (threadDelay 1_000_000))
              bump fake.uploadsAborted,
            presignDownload = \key -> do
              when failPresign (throwString "presigning failed")
              pure ("https://files.example/" <> key, linkExpiry)
          }
      progressStore =
        ProgressStore
          { resetProgress = bump fake.resets,
            recordProgress = \p -> modifyIORef' fake.progress (<> [p])
          }
      logWarning message = atomicModifyIORef' fake.warnings \logged -> (logged <> [message], ())
  pure (fake, ExportHost {graphql, objectStore, progressStore, limits, logWarning})

linkExpiry :: UTCTime
linkExpiry = UTCTime (fromGregorian 2026 12 1) 0

limitsFor :: Limits
limitsFor = defaultLimits 2 100 Nothing

-- | A response page of payments.
page :: [(Int, Text)] -> LByteString
page = pageUnder "payments"

-- | A response page with the rows under this key of @data@.
pageUnder :: Text -> [(Int, Text)] -> LByteString
pageUnder key rows =
  Aeson.encode
    $ Aeson.object
      ["data" .= Aeson.object [Aeson.Key.fromText key .= [Aeson.object ["id" .= paymentId, "note" .= note] | (paymentId, note) <- rows]]]

paymentsQuery :: Text
paymentsQuery =
  "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp, $orderBy: [payments_order_by!]) { payments(limit: $rowLimit, where: $paginationCondition, order_by: $orderBy) { id note } }"

request :: ExportFormat -> ExportRequest
request = requestFor paymentsQuery

requestFor :: Text -> ExportFormat -> ExportRequest
requestFor queryText exportFormat =
  ExportRequest
    { query =
        GenericQuery
          { paginationKey = Just "id",
            orderBy = Just (Aeson.toJSON [Aeson.object ["id" .= ("asc" :: Text)]]),
            query = queryText,
            variables = Aeson.object []
          },
      columnConfig = mempty,
      detectNumericColumns = False,
      exportFormat,
      csvFormat = defaultCsvFormat,
      objectKeyPrefix = "exports/"
    }

threePages :: [Either Int LByteString]
threePages = [Right (page [(1, "a"), (2, "b, with a comma")]), Right (page [(3, "c")])]

expectedCsv :: LByteString
expectedCsv = "id,note\r\n1,a\r\n2,\"b, with a comma\"\r\n3,c\r\n"

-- | A message shown to users of an export that failed in the host's callbacks.
temporaryFailure :: ExportError
temporaryFailure = Retryable "The export failed because of a temporary error, such as a lost connection. It may succeed if it runs again."

testCsvExport :: IO ()
testCsvExport = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  outcome <- runExport host (request Csv)
  outcome
    @?= Right
      ( Exported
          ExportedFile
            { objectKey = "exports/payments.csv",
              downloadLink = "https://files.example/exports/payments.csv",
              linkExpiresAt = linkExpiry,
              rowCount = 3
            }
      )
  objects <- readIORef fake.objects
  Map.lookup "exports/payments.csv" objects @?= Just expectedCsv
  readIORef fake.resets >>= (@?= 1)
  readIORef fake.uploadsAborted >>= (@?= 0)

testCursorRequests :: IO ()
testCursorRequests = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  _ <- runExport host (request Csv)
  bodies <- readIORef fake.requests
  length bodies @?= 3
  let variable name body = do
        Aeson.Object fields <- Aeson.decode body
        Aeson.Object variables <- Aeson.KeyMap.lookup "variables" fields
        Aeson.KeyMap.lookup name variables
  case bodies of
    [firstBody, secondBody, thirdBody] -> do
      variable "paginationCondition" firstBody @?= Just (Aeson.object [])
      variable "paginationCondition" secondBody @?= Just (Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]])
      variable "paginationCondition" thirdBody @?= Just (Aeson.object ["id" .= Aeson.object ["_gt" .= ("3" :: Text)]])
      variable "orderBy" secondBody @?= Just (Aeson.toJSON [Aeson.object ["id" .= ("asc" :: Text)]])
    _ -> assertFailure "expected three requests"

testParts :: IO ()
testParts = do
  let limits = limitsFor {partBytes = 10}
  (fake, host) <- newFakeHost (responses threePages) limits
  outcome <- runExport host (request Csv)
  either (assertFailure . show) (const (pure ())) outcome
  parts <- readIORef fake.parts
  objects <- readIORef fake.objects
  Map.lookup "exports/payments.csv" objects @?= Just expectedCsv
  assertBool "more than one part" (Map.size parts > 1)
  for_ (drop 1 (reverse (Map.elems parts))) \partBytes ->
    assertBool "every part but the last is at least partBytes" (LByteString.length partBytes >= 10)
  recorded <- readIORef fake.progress
  (.partsUploaded) <$> recorded @?= [1 .. Map.size parts]
  (.rowsUploaded) <$> lastMaybe recorded @?= Just 3

testNothingToExport :: IO ()
testNothingToExport = do
  (fake, host) <- newFakeHost (responses []) limitsFor
  outcome <- runExport host (request Csv)
  outcome @?= Right NothingToExport
  readIORef fake.uploadsStarted >>= (@?= 0)

testRowLimit :: IO ()
testRowLimit = do
  let limits = limitsFor {maxRows = 2, partBytes = 1}
  (fake, host) <- newFakeHost (responses [Right (page [(1, "a"), (2, "b")]), Right (page [(3, "c"), (4, "d")])]) limits
  outcome <- runExport host (request Csv)
  outcome @?= Left (Fatal "CSV generation exceeded row limit: processed 4 rows, maximum is 2")
  readIORef fake.uploadsAborted >>= (@?= 1)

testHttpErrors :: IO ()
testHttpErrors = do
  (_, serverError) <- newFakeHost (responses [Left 503]) limitsFor
  runExport serverError (request Csv) >>= (@?= Left (Retryable "GraphQL request failed with HTTP status: 503"))
  (_, clientError) <- newFakeHost (responses [Left 400]) limitsFor
  runExport clientError (request Csv) >>= (@?= Left (Fatal "GraphQL request failed with HTTP status: 400"))

testUploadFailure :: IO ()
testUploadFailure = do
  (fake, host) <- newFakeHost (responses threePages) {failUploads = True} limitsFor
  outcome <- runExport host (request Csv)
  outcome @?= Left temporaryFailure
  warnings <- readIORef fake.warnings
  assertBool ("the details are logged: " <> show warnings) (any ("connection reset" `Text.isInfixOf`) warnings)
  readIORef fake.uploadsAborted >>= (@?= 1)

testXlsxExport :: IO ()
testXlsxExport = do
  let limits = limitsFor {partBytes = 1}
  (fake, host) <- newFakeHost (responses threePages) limits
  outcome <- runExport host (request Xlsx)
  fmap (fmap (.rowCount)) (exportedFile <$> outcome) @?= Right (Just 3)
  parts <- readIORef fake.parts
  assertBool "more than one part" (Map.size parts > 1)
  objects <- readIORef fake.objects
  case Map.lookup "exports/payments.xlsx" objects of
    Nothing -> assertFailure "no file uploaded"
    Just file -> case readZip (LByteString.toStrict file) of
      Left err -> assertFailure err
      Right entries -> case find (\entry -> entry.name == "xl/worksheets/sheet1.xml") entries of
        Nothing -> assertFailure "no sheet in the archive"
        Just sheet -> do
          let sheetText = decodeUtf8Lenient (LByteString.toStrict sheet.contents)
          assertBool "the sheet holds the last row" ("b, with a comma" `Text.isInfixOf` sheetText && ">c<" `Text.isInfixOf` sheetText)
  where
    exportedFile = \case
      Exported file -> Just file
      NothingToExport -> Nothing

testTimeout :: IO ()
testTimeout = do
  let limits = limitsFor {timeoutSeconds = Just 1}
  (_, host) <- newFakeHost (responses threePages) {delay = 600_000} limits
  runExport host (request Csv) >>= (@?= Left (Fatal "CSV generation exceeded timeout: maximum is 1 seconds"))

testAliasedRoot :: IO ()
testAliasedRoot = do
  let aliased = Text.replace "{ payments(" "{ p: payments(" paymentsQuery
      pagesUnderAlias = Right . pageUnder "p" <$> [[(1, "a"), (2, "b, with a comma")], [(3, "c")], []]
  (fake, host) <- newFakeHost (responses pagesUnderAlias) limitsFor
  outcome <- runExport host (requestFor aliased Csv)
  fmap (fmap (.rowCount)) (exportedFile <$> outcome) @?= Right (Just 3)
  objects <- readIORef fake.objects
  Map.lookup "exports/payments.csv" objects @?= Just expectedCsv
  where
    exportedFile = \case
      Exported file -> Just file
      NothingToExport -> Nothing

-- | The export fails with this error without asking the GraphQL server anything.
fatalBeforeAnyRequest :: Text -> Text -> IO ()
fatalBeforeAnyRequest queryText message = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  runExport host (requestFor queryText Csv) >>= (@?= Left (Fatal message))
  readIORef fake.requests >>= (@?= [])

testMutation :: IO ()
testMutation =
  fatalBeforeAnyRequest
    "mutation Delete($rowLimit: Int, $paginationCondition: payments_bool_exp) { delete_payments(where: $paginationCondition) { returning { id } } }"
    "Only a query can be exported: a mutation or a subscription would run again for every page"

testRootFragment :: IO ()
testRootFragment =
  fatalBeforeAnyRequest
    "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp) { ...Rows } fragment Rows on query_root { payments(limit: $rowLimit, where: $paginationCondition, order_by: {id: asc}) { id note } }"
    "The query's root must be a field, not a fragment"

testOrderByRequired :: IO ()
testOrderByRequired =
  fatalBeforeAnyRequest
    "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp) { payments(limit: $rowLimit, where: $paginationCondition) { id note } }"
    "The query's root field must have an order_by argument, so its rows come in the order of the pagination key"

testZeroPageSize :: IO ()
testZeroPageSize = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor {pageSize = 0}
  runExport host (request Csv) >>= (@?= Left (Fatal "The export's page size must be positive; it is 0"))
  readIORef fake.requests >>= (@?= [])

testResetBeforeSetup :: IO ()
testResetBeforeSetup = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  outcome <- runExport host (requestFor "not a query" Csv)
  case outcome of
    Left (Fatal _) -> pure ()
    other -> assertFailure ("expected a fatal error, got " <> show other)
  readIORef fake.resets >>= (@?= 1)

testCursorMustAdvance :: IO ()
testCursorMustAdvance = do
  let samePage = Right (page [(1, "a"), (2, "b")])
  (fake, host) <- newFakeHost (responses [samePage, samePage, samePage]) limitsFor
  runExport host (request Csv)
    >>= (@?= Left (Fatal "The query returned a page ending on the same row as the page before: it must filter on $paginationCondition and order its rows by the pagination key"))
  readIORef fake.requests >>= \bodies -> length bodies @?= 2

testPartLimit :: IO ()
testPartLimit = do
  -- With one-byte parts, each of the two pages is a part.
  let limits = limitsFor {partBytes = 1, maxParts = 1}
  (fake, host) <- newFakeHost (responses threePages) limits
  runExport host (request Csv)
    >>= (@?= Left (Fatal "The file needs more than 1 parts, the most the object store takes: the part size (1 bytes) must be larger"))
  readIORef fake.parts >>= (@?= [1]) . Map.keys
  readIORef fake.uploadsAborted >>= (@?= 1)

testPresignFailure :: IO ()
testPresignFailure = do
  (fake, host) <- newFakeHost (responses threePages) {failPresign = True} limitsFor
  runExport host (request Csv) >>= (@?= Left temporaryFailure)
  readIORef fake.objects >>= (@?= mempty)
  readIORef fake.uploadsAborted >>= (@?= 1)

testStalledAbort :: IO ()
testStalledAbort = do
  let limits = limitsFor {cleanupSeconds = 1}
  (fake, host) <- newFakeHost (responses threePages) {failUploads = True, abortHangs = True} limits
  outcome <- timeout 10_000_000 (runExport host (request Csv))
  outcome @?= Just (Left temporaryFailure)
  warnings <- readIORef fake.warnings
  assertBool ("the hung abort is logged: " <> show warnings) ("Gave up aborting the upload after 1 seconds" `elem` warnings)

testCancellation :: IO ()
testCancellation = do
  let limits = limitsFor {partBytes = 1}
  (fake, host) <- newFakeHost (responses threePages) {uploadDelay = 60_000_000} limits
  running <- async (runExport host (request Csv))
  started <- timeout 10_000_000 (untilM ((> 0) <$> readIORef fake.partsStarted))
  started @?= Just ()
  cancel running
  -- 'cancel' returns once the export has finished, its cleanup included.
  readIORef fake.partsCancelled >>= \n -> assertBool "the uploading parts are cancelled" (n > 0)
  readIORef fake.uploadsAborted >>= (@?= 1)
  readIORef fake.parts >>= (@?= mempty)
  where
    untilM check = check >>= \done -> unless done (threadDelay 10_000 >> untilM check)
