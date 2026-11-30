module Test.SmartCsv.Export (tests) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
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
      testCase "a failing upload is retryable, and the upload is aborted" testUploadFailure,
      testCase "an Excel export is one valid archive across parts" testXlsxExport,
      testCase "an export that runs past its timeout is fatal" testTimeout
    ]

-- | What the fake host saw.
data Fake = Fake
  { requests :: IORef [LByteString],
    uploadsStarted :: IORef Int,
    uploadsAborted :: IORef Int,
    parts :: IORef (Map Int LByteString),
    objects :: IORef (Map Text LByteString),
    progress :: IORef [Progress],
    resets :: IORef Int
  }

data Responses = Responses
  { -- | One per GraphQL request, in order; after the last, pages are empty.
    pages :: [Either Int LByteString],
    -- | How long each GraphQL request takes, in microseconds.
    delay :: Int,
    failUploads :: Bool
  }

responses :: [Either Int LByteString] -> Responses
responses pages = Responses {pages, delay = 0, failUploads = False}

newFakeHost :: Responses -> Limits -> IO (Fake, ExportHost IO)
newFakeHost Responses {pages, delay, failUploads} limits = do
  fake <- Fake <$> newIORef [] <*> newIORef 0 <*> newIORef 0 <*> newIORef mempty <*> newIORef mempty <*> newIORef [] <*> newIORef 0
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
              modifyIORef' fake.uploadsStarted (+ 1)
              pure (UploadId "upload-1"),
            uploadPart = \_ _ partNumber bytes -> do
              when failUploads (throwString "connection reset")
              modifyIORef' fake.parts (Map.insert partNumber bytes)
              pure (ETag ("etag-" <> encodeUtf8 (tshow partNumber))),
            completeUpload = \_ key partList -> do
              stored <- readIORef fake.parts
              let file = mconcat [Map.findWithDefault mempty number stored | (number, _) <- toList partList]
              modifyIORef' fake.objects (Map.insert key file),
            abortUpload = \_ _ -> modifyIORef' fake.uploadsAborted (+ 1),
            presignDownload = \key -> pure ("https://files.example/" <> key, linkExpiry)
          }
      progressStore =
        ProgressStore
          { resetProgress = modifyIORef' fake.resets (+ 1),
            recordProgress = \p -> modifyIORef' fake.progress (<> [p])
          }
  pure (fake, ExportHost {graphql, objectStore, progressStore, limits, logWarning = \_ -> pure ()})

linkExpiry :: UTCTime
linkExpiry = UTCTime (fromGregorian 2026 12 1) 0

limitsFor :: Limits
limitsFor = defaultLimits 2 100 Nothing

-- | A response page of payments.
page :: [(Int, Text)] -> LByteString
page rows =
  Aeson.encode
    $ Aeson.object
      ["data" .= Aeson.object ["payments" .= [Aeson.object ["id" .= paymentId, "note" .= note] | (paymentId, note) <- rows]]]

request :: ExportFormat -> ExportRequest
request exportFormat =
  ExportRequest
    { query =
        GenericQuery
          { paginationKey = Just "id",
            orderBy = Nothing,
            query = "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp) { payments(limit: $rowLimit, where: $paginationCondition) { id note } }",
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
  let paginationCondition body = do
        Aeson.Object fields <- Aeson.decode body
        Aeson.Object variables <- Aeson.KeyMap.lookup "variables" fields
        Aeson.KeyMap.lookup "paginationCondition" variables
  case bodies of
    [firstBody, secondBody, thirdBody] -> do
      paginationCondition firstBody @?= Just (Aeson.object [])
      assertBool "the second page starts after id 2" (containsText "\"2\"" (paginationCondition secondBody))
      assertBool "the third page starts after id 3" (containsText "\"3\"" (paginationCondition thirdBody))
    _ -> assertFailure "expected three requests"
  where
    containsText needle = maybe False (Text.isInfixOf needle . decodeUtf8Lenient . LByteString.toStrict . Aeson.encode)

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
  case outcome of
    Left (Retryable message) -> assertBool "the message says why" ("connection reset" `Text.isInfixOf` message)
    other -> assertFailure ("expected a retryable error, got " <> show other)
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
