module Test.SmartCsv.Export (tests) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LByteString
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Network.HTTP.Client qualified as Http
import RIO
import RIO.List (find, lastMaybe)
import RIO.Time (UTCTime (..), fromGregorian)
import SmartCsv.ColumnConfig (ColumnSettings (..), defaultColumnSettings)
import SmartCsv.CsvFormat (CsvFormat (..), DecimalSeparator (..), NumberDetection (..), defaultCsvFormat)
import SmartCsv.Export
import SmartCsv.ExportFormat (ExportFormat (..))
import SmartCsv.Query (GenericQuery (..))
import SmartCsv.Schema (introspectionRequestBody)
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
      testCase "cancelling an export cancels its uploads and aborts the upload" testCancellation,
      testCase "a part slow to stop holds up neither the other parts nor the abort" testStuckPart,
      testCase "a logger that hangs doesn't hold up the result" testHangingLogger,
      testCase "a logger that throws doesn't fail the export" testThrowingLogger,
      testCase "an offset on the root is fatal before any request" testOffset,
      testCase "distinct_on on the root is fatal before any request" testDistinctOn,
      testCase "Hasura's camelCase names count too: orderBy is an order, distinctOn is refused" testCamelCaseArguments,
      testCase "the cursor follows an order written in the query, in either direction" testInlineOrder,
      testCase "the cursor follows an $orderBy given as a single object" testSingleOrderObject,
      testCase "an order of empty objects is fatal before any request" testOrderOfEmptyObjects,
      testCase "an order that doesn't start with the pagination key is fatal before any request" testOrderNotByPaginationKey,
      testCase "an omitted variable in the order takes the query's default" testOrderVariableDefault,
      testCase "an order placing nulls explicitly is fatal before any request" testNullsPlacement,
      testCase "an order object naming several fields is fatal before any request" testSeveralFieldsInOneObject,
      testCase "an order entry whose variable is left out, with no default, is dropped" testOmittedVariableInOrderObject,
      testCase "the cursor reads a field selected in an inline fragment, under the alias the row has" testCursorThroughFragmentAndAlias,
      testCase "an order on a field the query doesn't select is fatal before any request" testOrderOnUnselectedField,
      testCase "the cursor follows an order on a field selected in a named fragment" testOrderOnNamedFragmentField,
      testCase "the cursor skips an alias another fragment uses for another field" testCursorSkipsAmbiguousAlias,
      testCase "a root limit other than $rowLimit is fatal before any request" testOwnLimit,
      testCase "a timeout of zero is fatal before any request" testZeroTimeout,
      testCase "an empty order_by is fatal before any request" testEmptyOrder,
      testCase "an $orderBy that is empty, null or missing is fatal before any request" testEmptyOrderVariable,
      testCase "a root that doesn't use $paginationCondition is fatal before any request" testNoPaginationCondition,
      testCase "$paginationCondition may sit inside the root's where" testNestedPaginationCondition,
      testCase "an HTTP exception's headers stay out of the log and the error" testHttpExceptionLogged,
      testCase "the link is signed again after the upload completes" testLinkSignedAfterCompletion,
      testCase "if signing again fails, the first link is returned" testFirstLinkFallback,
      testCase "escaping by heuristics sends no schema query and leaves plain numbers alone" testHeuristicEscaping,
      testCase "escaping by introspection reads the schema first and leaves numeric columns' numbers alone" testIntrospectedEscaping,
      testCase "when the schema can't be read, escaping falls back to heuristics" testSchemaFallback,
      testCase "introspection sends no schema query for a CSV file with a decimal point and no escaping" testNoSchemaNeeded,
      testCase "an omitted tie-breaker pages a CSV file past tied rows without printing it" (testOmittedTieBreaker Csv),
      testCase "an omitted tie-breaker pages an Excel file past tied rows without printing it" (testOmittedTieBreaker Xlsx),
      testCase "a config omitting every selected field is fatal before any request" testEverythingOmitted,
      testCase "a field of an inline fragment prints a column, and omitting the rest leaves it the file's one" (testFragmentColumn "{ id ... on payments { label: note } }" ""),
      testCase "a field of a named fragment prints a column, and omitting the rest leaves it the file's one" (testFragmentColumn "{ id ...Label }" " fragment Label on payments { label: note }")
    ]

-- | What the fake host saw.  Parts are uploaded from several threads, so
-- everything 'uploadPart' touches is updated atomically.
data Fake = Fake
  { requests :: IORef [LByteString],
    uploadsStarted :: IORef Int,
    uploadsAborted :: IORef Int,
    partsStarted :: IORef Int,
    -- | The numbers of the parts that began uploading, in any order.
    partNumbersStarted :: IORef [Int],
    -- | The numbers of the parts cancelled while uploading.
    partsCancelled :: IORef [Int],
    -- | The stuck part has entered the stretch where it ignores cancellation.
    stuckEntered :: IORef Bool,
    -- | Presigning and completing, in order.
    storeCalls :: IORef [Text],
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
    abortHangs :: Bool,
    -- | This part takes two seconds to upload and ignores cancellation meanwhile.
    stuckPart :: Maybe Int,
    loggerHangs :: Bool,
    loggerFails :: Bool,
    -- | Signing fails once the upload is complete.
    presignFailsAfterCompletion :: Bool,
    -- | Parts fail with this exception.
    uploadException :: Maybe SomeException,
    -- | Runs before the answer to the GraphQL request with this number (from 1).
    beforeRequest :: Int -> IO ()
  }

responses :: [Either Int LByteString] -> Responses
responses pages =
  Responses
    { pages,
      delay = 0,
      uploadDelay = 0,
      failUploads = False,
      failPresign = False,
      abortHangs = False,
      stuckPart = Nothing,
      loggerHangs = False,
      loggerFails = False,
      presignFailsAfterCompletion = False,
      uploadException = Nothing,
      beforeRequest = const (pure ())
    }

bump :: IORef Int -> IO ()
bump counter = atomicModifyIORef' counter \n -> (n + 1, ())

newFakeHost :: Responses -> Limits -> IO (Fake, ExportHost IO)
newFakeHost Responses {pages, delay, uploadDelay, failUploads, failPresign, abortHangs, stuckPart, loggerHangs, loggerFails, presignFailsAfterCompletion, uploadException, beforeRequest} limits = do
  fake <-
    Fake
      <$> newIORef []
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef 0
      <*> newIORef []
      <*> newIORef []
      <*> newIORef False
      <*> newIORef []
      <*> newIORef mempty
      <*> newIORef mempty
      <*> newIORef []
      <*> newIORef 0
      <*> newIORef []
  remaining <- newIORef pages
  let graphql =
        GraphqlClient
          { postGraphql = \body readBody -> do
              number <- atomicModifyIORef' fake.requests \sent -> (sent <> [body], length sent + 1)
              beforeRequest number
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
              let record = atomicModifyIORef' fake.partsCancelled \cancelled -> (partNumber : cancelled, ())
              flip onException record do
                bump fake.partsStarted
                atomicModifyIORef' fake.partNumbersStarted \started -> (partNumber : started, ())
                if stuckPart == Just partNumber
                  then uninterruptibleMask_ (writeIORef fake.stuckEntered True >> threadDelay 2_000_000)
                  else when (uploadDelay > 0) (threadDelay uploadDelay)
              when failUploads (throwString "connection reset")
              for_ uploadException throwIO
              atomicModifyIORef' fake.parts \stored -> (Map.insert partNumber bytes stored, ())
              pure (ETag ("etag-" <> encodeUtf8 (tshow partNumber))),
            completeUpload = \_ key partList -> do
              modifyIORef' fake.storeCalls (<> ["complete"])
              stored <- readIORef fake.parts
              let file = mconcat [Map.findWithDefault mempty number stored | (number, _) <- toList partList]
              modifyIORef' fake.objects (Map.insert key file),
            abortUpload = \_ _ -> do
              when abortHangs (forever (threadDelay 1_000_000))
              bump fake.uploadsAborted,
            presignDownload = \key -> do
              modifyIORef' fake.storeCalls (<> ["presign"])
              when failPresign (throwString "presigning failed")
              completed <- Map.member key <$> readIORef fake.objects
              when (presignFailsAfterCompletion && completed) (throwString "presigning failed")
              pure ("https://files.example/" <> key, linkExpiry)
          }
      progressStore =
        ProgressStore
          { resetProgress = bump fake.resets,
            recordProgress = \p -> modifyIORef' fake.progress (<> [p])
          }
      logWarning message = do
        when loggerHangs (forever (threadDelay 1_000_000))
        when loggerFails (throwString "the log is unavailable")
        atomicModifyIORef' fake.warnings \logged -> (logged <> [message], ())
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

-- | 'paymentsQuery' with this order written in it, and no @$orderBy@.
inlineOrder :: Text -> Text
inlineOrder order = Text.replace "order_by: $orderBy" order (Text.replace ", $orderBy: [payments_order_by!]" "" paymentsQuery)

-- | 'paymentsQuery' under Hasura's @graphql-default@ naming convention.
camelCaseQuery :: Text
camelCaseQuery =
  "query Payments($rowLimit: Int, $paginationCondition: PaymentsBoolExp, $orderBy: [PaymentsOrderBy!]) { payments(limit: $rowLimit, where: $paginationCondition, orderBy: $orderBy) { id note } }"

-- | 'camelCaseQuery' with this order written in it, and no @$orderBy@.
inlineCamelCaseOrder :: Text -> Text
inlineCamelCaseOrder order = Text.replace "orderBy: $orderBy" order (Text.replace ", $orderBy: [PaymentsOrderBy!]" "" camelCaseQuery)

request :: ExportFormat -> ExportRequest
request = requestFor paymentsQuery

requestFor :: Text -> ExportFormat -> ExportRequest
requestFor = requestOrderedBy (Just (Aeson.toJSON [Aeson.object ["id" .= ("asc" :: Text)]]))

requestOrderedBy :: Maybe Aeson.Value -> Text -> ExportFormat -> ExportRequest
requestOrderedBy orderBy = requestWith orderBy (Aeson.object [])

requestWith :: Maybe Aeson.Value -> Aeson.Value -> Text -> ExportFormat -> ExportRequest
requestWith orderBy variables queryText exportFormat =
  ExportRequest
    { query =
        GenericQuery
          { paginationKey = Just "id",
            orderBy,
            query = queryText,
            variables
          },
      columnConfig = mempty,
      exportFormat,
      -- Introspection would send a schema query before the pages.
      csvFormat = defaultCsvFormat {numberDetection = Heuristics},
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

-- | A variable of a GraphQL request the engine sent.
variable :: Aeson.Key -> LByteString -> Maybe Aeson.Value
variable name body = do
  Aeson.Object fields <- Aeson.decode body
  Aeson.Object variables <- Aeson.KeyMap.lookup "variables" fields
  Aeson.KeyMap.lookup name variables

-- | The @$paginationCondition@ of the second request, after the first page
-- (ids 1 and 2) of 'threePages'.
secondPageCondition :: ExportRequest -> IO (Maybe Aeson.Value)
secondPageCondition exportRequest = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  _ <- runExport host exportRequest
  bodies <- readIORef fake.requests
  case bodies of
    _ : secondBody : _ -> pure (variable "paginationCondition" secondBody)
    _ -> assertFailure ("expected a second request, got " <> show (length bodies))

testCursorRequests :: IO ()
testCursorRequests = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  _ <- runExport host (request Csv)
  bodies <- readIORef fake.requests
  length bodies @?= 3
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
  eventuallyWarned fake ("connection reset" `Text.isInfixOf`)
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

-- | An order written in the query, which no variable passes: the cursor still
-- follows its direction.  A single object stands for a list of one.
testInlineOrder :: IO ()
testInlineOrder = do
  let ordered queryText = requestOrderedBy Nothing queryText Csv
      after operator = Just (Aeson.object ["id" .= Aeson.object [operator .= ("2" :: Text)]])
  secondPageCondition (ordered (inlineCamelCaseOrder "orderBy: {id: ASC}")) >>= (@?= after "_gt")
  secondPageCondition (ordered (inlineOrder "order_by: [{id: desc}]")) >>= (@?= after "_lt")
  -- With a second field, the cursor follows its direction too.
  secondPageCondition (ordered (inlineOrder "order_by: [{id: asc}, {note: desc}]"))
    >>= ( @?=
            Just
              ( Aeson.object
                  [ "_or"
                      .= [ Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]],
                           Aeson.object
                             [ "_and"
                                 .= [ Aeson.object ["id" .= Aeson.object ["_eq" .= ("2" :: Text)]],
                                      Aeson.object ["note" .= Aeson.object ["_lt" .= ("b, with a comma" :: Text)]]
                                    ]
                             ]
                         ]
                  ]
              )
        )

testSingleOrderObject :: IO ()
testSingleOrderObject =
  secondPageCondition (requestOrderedBy (Just (Aeson.object ["id" .= ("asc" :: Text)])) paymentsQuery Csv)
    >>= (@?= Just (Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]]))

testOrderOfEmptyObjects :: IO ()
testOrderOfEmptyObjects = do
  let message = "The query's root field orders by nothing: its order_by must name at least one field"
  fatalBeforeAnyRequest (inlineCamelCaseOrder "orderBy: [{}]") message
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  runExport host (requestOrderedBy (Just (Aeson.toJSON [Aeson.object []])) paymentsQuery Csv) >>= (@?= Left (Fatal message))
  readIORef fake.requests >>= (@?= [])

testOrderNotByPaginationKey :: IO ()
testOrderNotByPaginationKey = do
  let message = "The query's root field must be ordered by its pagination key, id, first; it is ordered by note first"
  fatalBeforeAnyRequest (inlineOrder "order_by: [{note: asc}, {id: asc}]") message
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  runExport host (requestOrderedBy (Just (Aeson.toJSON [Aeson.object ["note" .= ("asc" :: Text)]])) paymentsQuery Csv) >>= (@?= Left (Fatal message))
  readIORef fake.requests >>= (@?= [])

-- | @$dir@ is declared with a default: left out of the request, Hasura applies
-- it; sent as null, the order names no field.
testOrderVariableDefault :: IO ()
testOrderVariableDefault = do
  let queryText =
        "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp, $dir: order_by = desc) { payments(limit: $rowLimit, where: $paginationCondition, order_by: {id: $dir}) { id note } }"
      withVariables variables = requestWith Nothing variables queryText Csv
  secondPageCondition (withVariables (Aeson.object []))
    >>= (@?= Just (Aeson.object ["id" .= Aeson.object ["_lt" .= ("2" :: Text)]]))
  secondPageCondition (withVariables (Aeson.object ["dir" .= ("asc" :: Text)]))
    >>= (@?= Just (Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]]))
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  runExport host (withVariables (Aeson.object ["dir" .= Aeson.Null]))
    >>= (@?= Left (Fatal "The query's root field orders by nothing: its order_by must name at least one field"))
  readIORef fake.requests >>= (@?= [])

testNullsPlacement :: IO ()
testNullsPlacement =
  fatalBeforeAnyRequest
    (inlineOrder "order_by: [{id: asc_nulls_last}]")
    "The query's root field orders by id asc_nulls_last, which the engine can't page by: only asc and desc are supported"

testSeveralFieldsInOneObject :: IO ()
testSeveralFieldsInOneObject = do
  let message = "The query's root field orders by several fields in one object (id, note), whose precedence GraphQL doesn't define: give each field its own object, in a list"
  fatalBeforeAnyRequest (inlineCamelCaseOrder "orderBy: {id: ASC, note: DESC}") message
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  runExport host (requestOrderedBy (Just (Aeson.object ["id" .= ("asc" :: Text), "note" .= ("desc" :: Text)])) paymentsQuery Csv)
    >>= (@?= Left (Fatal message))
  readIORef fake.requests >>= (@?= [])

-- | Left out, @$dir@ drops @note@ from the order object, as GraphQL does; given,
-- the object names two fields.
testOmittedVariableInOrderObject :: IO ()
testOmittedVariableInOrderObject = do
  let queryText =
        "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp, $dir: order_by) { payments(limit: $rowLimit, where: $paginationCondition, order_by: {id: desc, note: $dir}) { id note } }"
  secondPageCondition (requestWith Nothing (Aeson.object []) queryText Csv)
    >>= (@?= Just (Aeson.object ["id" .= Aeson.object ["_lt" .= ("2" :: Text)]]))
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  runExport host (requestWith Nothing (Aeson.object ["dir" .= ("asc" :: Text)]) queryText Csv)
    >>= (@?= Left (Fatal "The query's root field orders by several fields in one object (id, note), whose precedence GraphQL doesn't define: give each field its own object, in a list"))
  readIORef fake.requests >>= (@?= [])

-- | @note@ is selected twice: skipped as @optional@, and as @n@ inside an inline
-- fragment. The row has only @n@.
testCursorThroughFragmentAndAlias :: IO ()
testCursorThroughFragmentAndAlias = do
  let queryText =
        inlineOrder "order_by: [{id: desc}, {note: asc}]"
          & Text.replace "{ id note }" "{ id optional: note @skip(if: true) ... on payments { n: note } }"
      row :: (Int, Text) -> Aeson.Value
      row (paymentId, note) = Aeson.object ["id" .= paymentId, "n" .= note]
      pageOf rows = Right (Aeson.encode (Aeson.object ["data" .= Aeson.object ["payments" .= (row <$> rows)]]))
  (fake, host) <- newFakeHost (responses [pageOf [(2, "b"), (1, "a")], pageOf [(0, "z")]]) limitsFor
  outcome <- runExport host (requestOrderedBy Nothing queryText Csv)
  either (assertFailure . show) (const (pure ())) outcome
  bodies <- readIORef fake.requests
  case bodies of
    _ : secondBody : _ ->
      variable "paginationCondition" secondBody
        @?= Just
          ( Aeson.object
              [ "_or"
                  .= [ Aeson.object ["id" .= Aeson.object ["_lt" .= ("1" :: Text)]],
                       Aeson.object
                         [ "_and"
                             .= [ Aeson.object ["id" .= Aeson.object ["_eq" .= ("1" :: Text)]],
                                  Aeson.object ["note" .= Aeson.object ["_gt" .= ("a" :: Text)]]
                                ]
                         ]
                     ]
              ]
          )
    _ -> assertFailure ("expected a second request, got " <> show (length bodies))

testOrderOnUnselectedField :: IO ()
testOrderOnUnselectedField =
  fatalBeforeAnyRequest
    (inlineOrder "order_by: [{id: asc}, {note: asc}]" & Text.replace "{ id note }" "{ id }")
    "The query's root field is ordered by note, which it doesn't select: each page starts after the last row's value of it"

testOrderOnNamedFragmentField :: IO ()
testOrderOnNamedFragmentField =
  secondPageCondition (requestOrderedBy Nothing (inlineOrder "order_by: [{id: asc}, {note: asc}]" & Text.replace "{ id note }" "{ id ...Note }" & (<> " fragment Note on payments { note }")) Csv)
    >>= ( @?=
            Just
              ( Aeson.object
                  [ "_or"
                      .= [ Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]],
                           Aeson.object
                             [ "_and"
                                 .= [ Aeson.object ["id" .= Aeson.object ["_eq" .= ("2" :: Text)]],
                                      Aeson.object ["note" .= Aeson.object ["_gt" .= ("b, with a comma" :: Text)]]
                                    ]
                             ]
                         ]
                  ]
              )
        )

testOrderByRequired :: IO ()
testOrderByRequired =
  fatalBeforeAnyRequest
    "query Payments($rowLimit: Int, $paginationCondition: payments_bool_exp) { payments(limit: $rowLimit, where: $paginationCondition) { id note } }"
    "The query's root field must have an order_by (or orderBy) argument, so its rows come in the order of the pagination key"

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
  -- Part 1 may be cancelled before it lands; part 2 must never start.
  readIORef fake.partNumbersStarted >>= \started -> assertBool ("part 2 never starts: " <> show started) (2 `notElem` started)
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
  -- The abort's own deadline releases the cleanup's thread.
  eventuallyWarned fake (== "Gave up aborting the upload: it took more than 1 seconds")

testCancellation :: IO ()
testCancellation = do
  let limits = limitsFor {partBytes = 1}
  (fake, host) <- newFakeHost (responses threePages) {uploadDelay = 60_000_000} limits
  running <- async (runExport host (request Csv))
  started <- timeout 10_000_000 (untilM ((> 0) <$> readIORef fake.partsStarted))
  started @?= Just ()
  cancel running
  -- 'cancel' returns once the export has finished, its cleanup included.
  readIORef fake.partsCancelled >>= \cancelled -> assertBool "the uploading parts are cancelled" (not (null cancelled))
  readIORef fake.uploadsAborted >>= (@?= 1)
  readIORef fake.parts >>= (@?= mempty)
  where
    untilM check = check >>= \done -> unless done (threadDelay 10_000 >> untilM check)

stoppedWaiting :: Text
stoppedWaiting = "Stopped waiting for the upload to be aborted after 1 seconds; it goes on in the background"

-- | Wait, up to ten seconds, until a check holds.
eventually :: String -> IO Bool -> IO ()
eventually what check = do
  held <- timeout 10_000_000 (untilTrue check)
  assertBool what (isJust held)

-- | Poll until a check holds.
untilTrue :: IO Bool -> IO ()
untilTrue check = check >>= \done -> unless done (threadDelay 10_000 >> untilTrue check)

-- | Warnings are logged from their own thread: wait for one.
eventuallyWarned :: Fake -> (Text -> Bool) -> IO ()
eventuallyWarned fake matches =
  eventually "the warning is logged" (any matches <$> readIORef fake.warnings)

-- | One row per page, two pages a part each, and a third page past the row
-- limit, so the export fails with both parts uploading.
oneRowPages :: [Either Int LByteString]
oneRowPages = [Right (page [(1, "a")]), Right (page [(2, "b")]), Right (page [(3, "c")])]

rowLimitOfTwo :: ExportError
rowLimitOfTwo = Fatal "CSV generation exceeded row limit: processed 3 rows, maximum is 2"

testStuckPart :: IO ()
testStuckPart = do
  let limits = limitsFor {partBytes = 1, maxRows = 2, cleanupSeconds = 1}
  fakeRef <- newIORef Nothing
  let -- The third page, past the row limit, waits until part 1 ignores
      -- cancellation and part 2 is uploading.
      bothUploading 3 =
        readIORef fakeRef >>= traverse_ \fake ->
          void $ timeout 5_000_000 $ untilTrue do
            entered <- readIORef fake.stuckEntered
            started <- readIORef fake.partNumbersStarted
            pure (entered && 2 `elem` started)
      bothUploading _ = pure ()
  (fake, host) <- newFakeHost (responses oneRowPages) {uploadDelay = 60_000_000, stuckPart = Just 1, beforeRequest = bothUploading} limits
  writeIORef fakeRef (Just fake)
  outcome <- timeout 10_000_000 (runExport host (request Csv))
  outcome @?= Just (Left rowLimitOfTwo)
  eventually "part 2 is cancelled without waiting for part 1" ((2 `elem`) <$> readIORef fake.partsCancelled)
  eventuallyWarned fake (== stoppedWaiting)
  eventually "the upload is aborted once part 1 stops" ((== 1) <$> readIORef fake.uploadsAborted)

testHangingLogger :: IO ()
testHangingLogger = do
  let limits = limitsFor {partBytes = 1, maxRows = 2, cleanupSeconds = 1}
  (_, host) <- newFakeHost (responses oneRowPages) {abortHangs = True, loggerHangs = True} limits
  outcome <- timeout 10_000_000 (runExport host (request Csv))
  outcome @?= Just (Left rowLimitOfTwo)

testThrowingLogger :: IO ()
testThrowingLogger = do
  -- The schema request fails, so the export logs a warning and goes on.
  (_, host) <- newFakeHost (responses (Left 500 : threePages)) {loggerFails = True} limitsFor
  outcome <- runExport host (request Csv) {csvFormat = defaultCsvFormat}
  fmap (fmap (.rowCount)) (exportedFile <$> outcome) @?= Right (Just 3)
  where
    exportedFile = \case
      Exported file -> Just file
      NothingToExport -> Nothing

testOffset :: IO ()
testOffset =
  fatalBeforeAnyRequest
    (Text.replace "order_by: $orderBy)" "order_by: $orderBy, offset: 1)" paymentsQuery)
    "The query's root field can't have an offset argument: it would skip rows on every page"

testDistinctOn :: IO ()
testDistinctOn =
  fatalBeforeAnyRequest
    (Text.replace "order_by: $orderBy)" "order_by: $orderBy, distinct_on: [note])" paymentsQuery)
    "The query's root field can't have a distinct_on (or distinctOn) argument: paging after the last row can export a group twice"

testOwnLimit :: IO ()
testOwnLimit =
  fatalBeforeAnyRequest
    (Text.replace "limit: $rowLimit" "limit: 1" paymentsQuery)
    "The query's root field must have limit: $rowLimit, so the engine sets each page's size"

testZeroTimeout :: IO ()
testZeroTimeout = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor {timeoutSeconds = Just 0}
  runExport host (request Csv) >>= (@?= Left (Fatal "The export's timeout must be positive; it is 0 seconds"))
  readIORef fake.requests >>= (@?= [])

testEmptyOrder :: IO ()
testEmptyOrder =
  fatalBeforeAnyRequest
    (inlineOrder "order_by: []")
    "The query's root field orders by nothing: its order_by must name at least one field"

testEmptyOrderVariable :: IO ()
testEmptyOrderVariable =
  for_ [Just (Aeson.toJSON ([] :: [Aeson.Value])), Just Aeson.Null, Nothing] \orderBy -> do
    (fake, host) <- newFakeHost (responses threePages) limitsFor
    runExport host (requestOrderedBy orderBy paymentsQuery Csv)
      >>= (@?= Left (Fatal "The query's root field orders by nothing: its order_by must name at least one field"))
    readIORef fake.requests >>= (@?= [])

testNoPaginationCondition :: IO ()
testNoPaginationCondition =
  fatalBeforeAnyRequest
    (Text.replace "where: $paginationCondition, " "" paymentsQuery)
    "The query's root field must use $paginationCondition in its arguments, so each page starts after the one before"

testNestedPaginationCondition :: IO ()
testNestedPaginationCondition = do
  let nested = Text.replace "where: $paginationCondition" "where: {_and: [$paginationCondition, {note: {_neq: \"x\"}}]}" paymentsQuery
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  outcome <- runExport host (requestFor nested Csv)
  either (assertFailure . show) (const (pure ())) outcome
  objects <- readIORef fake.objects
  Map.lookup "exports/payments.csv" objects @?= Just expectedCsv

testHttpExceptionLogged :: IO ()
testHttpExceptionLogged = do
  let storeRequest = (Http.parseRequest_ "https://store.example/upload?token=abc") {Http.requestHeaders = [("x-hasura-admin-secret", "hunter2")]}
      failure = toException (Http.HttpExceptionRequest storeRequest (Http.ConnectionFailure (toException (stringException "connection reset"))))
  (fake, host) <- newFakeHost (responses threePages) {uploadException = Just failure} limitsFor
  outcome <- runExport host (request Csv)
  outcome @?= Left temporaryFailure
  eventuallyWarned fake ("Export failed: HTTP request to store.example/upload failed: connection failure" `Text.isPrefixOf`)
  warnings <- readIORef fake.warnings
  assertBool ("no secret in the log: " <> show warnings) (not (any (\w -> "hunter2" `Text.isInfixOf` w || "token=abc" `Text.isInfixOf` w) warnings))

testLinkSignedAfterCompletion :: IO ()
testLinkSignedAfterCompletion = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  _ <- runExport host (request Csv)
  readIORef fake.storeCalls >>= (@?= ["presign", "complete", "presign"])

testFirstLinkFallback :: IO ()
testFirstLinkFallback = do
  (fake, host) <- newFakeHost (responses threePages) {presignFailsAfterCompletion = True} limitsFor
  outcome <- runExport host (request Csv)
  fmap (fmap (.downloadLink)) (exportedFile <$> outcome) @?= Right (Just "https://files.example/exports/payments.csv")
  eventuallyWarned fake ("Could not sign the link again" `Text.isPrefixOf`)
  where
    exportedFile = \case
      Exported file -> Just file
      NothingToExport -> Nothing

-- | Under Hasura's @graphql-default@ naming convention (Kronor's), the root's
-- arguments are @orderBy@ and @distinctOn@.
testCamelCaseArguments :: IO ()
testCamelCaseArguments = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  outcome <- runExport host (requestOrderedBy (Just (Aeson.toJSON [Aeson.object ["id" .= ("ASC" :: Text)]])) camelCaseQuery Csv)
  either (assertFailure . show) (const (pure ())) outcome
  objects <- readIORef fake.objects
  Map.lookup "exports/payments.csv" objects @?= Just expectedCsv
  fatalBeforeAnyRequest
    (Text.replace "orderBy: $orderBy)" "orderBy: $orderBy, distinctOn: [NOTE])" camelCaseQuery)
    "The query's root field can't have a distinct_on (or distinctOn) argument: paging after the last row can export a group twice"

-- | Notes a spreadsheet would read as numbers or as a formula, two pages.
formulaPages :: [Either Int LByteString]
formulaPages = [Right (page [(1, "-500"), (2, "=1+1")]), Right (page [(3, "-1.5")])]

escapingWith :: NumberDetection -> ExportRequest
escapingWith numberDetection = (request Csv) {csvFormat = defaultCsvFormat {escapeFormulas = True, numberDetection}}

-- | The CSV file an export wrote, and the GraphQL requests it sent.
exportedCsv :: Responses -> ExportRequest -> IO (Fake, Maybe LByteString, [LByteString])
exportedCsv pages exportRequest = do
  (fake, host) <- newFakeHost pages limitsFor
  _ <- runExport host exportRequest
  objects <- readIORef fake.objects
  bodies <- readIORef fake.requests
  pure (fake, Map.lookup "exports/payments.csv" objects, bodies)

testHeuristicEscaping :: IO ()
testHeuristicEscaping = do
  (_, file, bodies) <- exportedCsv (responses formulaPages) (escapingWith Heuristics)
  -- A plain number keeps its decimal point: it may be text.
  file @?= Just "id,note\r\n1,-500\r\n2,'=1+1\r\n3,-1.5\r\n"
  length bodies @?= 3
  assertBool "no schema query" (introspectionRequestBody `notElem` bodies)

testIntrospectedEscaping :: IO ()
testIntrospectedEscaping = do
  (_, file, bodies) <- exportedCsv (responses (Right noteIsNumeric : formulaPages)) (escapingWith Introspection)
  file @?= Just "id,note\r\n1,-500\r\n2,'=1+1\r\n3,\"-1,5\"\r\n"
  take 1 bodies @?= [introspectionRequestBody]
  where
    noteIsNumeric =
      Aeson.encode
        $ Aeson.object
          [ "data"
              .= Aeson.object
                [ "__schema"
                    .= Aeson.object
                      [ "queryType" .= Aeson.object ["name" .= ("query_root" :: Text)],
                        "types"
                          .= [ objectType "query_root" [("payments", Aeson.object ["name" .= Aeson.Null, "ofType" .= Aeson.object ["name" .= ("payments" :: Text)]])],
                               objectType "payments" [("id", named "Int"), ("note", named "numeric")]
                             ]
                      ]
                ]
          ]
    objectType :: Text -> [(Text, Aeson.Value)] -> Aeson.Value
    objectType name fields = Aeson.object ["name" .= name, "fields" .= [Aeson.object ["name" .= field, "type" .= fieldType] | (field, fieldType) <- fields]]
    named :: Text -> Aeson.Value
    named name = Aeson.object ["name" .= name]

testSchemaFallback :: IO ()
testSchemaFallback = do
  (fake, file, bodies) <- exportedCsv (responses (Left 400 : formulaPages)) (escapingWith Introspection)
  file @?= Just "id,note\r\n1,-500\r\n2,'=1+1\r\n3,-1.5\r\n"
  take 1 bodies @?= [introspectionRequestBody]
  eventuallyWarned fake ("Could not read the GraphQL schema" `Text.isPrefixOf`)

testNoSchemaNeeded :: IO ()
testNoSchemaNeeded = do
  let decimalPoint = (request Csv) {csvFormat = defaultCsvFormat {decimalSeparator = DecimalPoint}}
  (_, file, bodies) <- exportedCsv (responses threePages) decimalPoint
  file @?= Just expectedCsv
  length bodies @?= 3

-- | Rows ordered by note, then by an id the file leaves out.  Notes repeat, so
-- only the id tells the second page where to start.
omittedTieBreaker :: ExportFormat -> ExportRequest
omittedTieBreaker exportFormat =
  let base = requestOrderedBy (Just (Aeson.toJSON [Aeson.object ["note" .= ("asc" :: Text)], Aeson.object ["id" .= ("asc" :: Text)]])) paymentsQuery exportFormat
   in base
        { query = base.query {paginationKey = Just "note"},
          columnConfig = Map.fromList [("id", defaultColumnSettings {omit = True})]
        }

testOmittedTieBreaker :: ExportFormat -> IO ()
testOmittedTieBreaker exportFormat = do
  (fake, host) <- newFakeHost (responses [Right (page [(1, "a"), (2, "b")]), Right (page [(3, "b")])]) limitsFor
  outcome <- runExport host (omittedTieBreaker exportFormat)
  either (assertFailure . show) (const (pure ())) outcome
  bodies <- readIORef fake.requests
  case bodies of
    _ : secondBody : _ ->
      variable "paginationCondition" secondBody
        @?= Just
          ( Aeson.object
              [ "_or"
                  .= [ Aeson.object ["note" .= Aeson.object ["_gt" .= ("b" :: Text)]],
                       Aeson.object
                         [ "_and"
                             .= [ Aeson.object ["note" .= Aeson.object ["_eq" .= ("b" :: Text)]],
                                  Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]]
                                ]
                         ]
                     ]
              ]
          )
    _ -> assertFailure ("expected a second request, got " <> show (length bodies))
  objects <- readIORef fake.objects
  case exportFormat of
    Csv -> Map.lookup "exports/payments.csv" objects @?= Just "note\r\na\r\nb\r\nb\r\n"
    Xlsx -> case Map.lookup "exports/payments.xlsx" objects >>= either (const Nothing) Just . readZip . LByteString.toStrict of
      Nothing -> assertFailure "no readable file uploaded"
      Just entries -> case find (\entry -> entry.name == "xl/worksheets/sheet1.xml") entries of
        Nothing -> assertFailure "no sheet in the archive"
        Just sheet -> do
          let sheetText = decodeUtf8Lenient (LByteString.toStrict sheet.contents)
          assertBool "the sheet is headed by note" (">note<" `Text.isInfixOf` sheetText)
          assertBool "the sheet has no id column" (not (">id<" `Text.isInfixOf` sheetText))
          Text.count "<row" sheetText @?= 4

testEverythingOmitted :: IO ()
testEverythingOmitted = do
  (fake, host) <- newFakeHost (responses threePages) limitsFor
  let omitted = defaultColumnSettings {omit = True}
  outcome <- runExport host (request Csv) {columnConfig = Map.fromList [("id", omitted), ("note", omitted)]}
  outcome @?= Left (Fatal "The column config omits every field the query selects, so the file would have no columns")
  readIORef fake.requests >>= (@?= 0) . length

-- | @id@ outside the fragment, omitted; @label@ only inside it.  The selection
-- takes the place of @{ id note }@, and the fragments follow the query.
testFragmentColumn :: Text -> Text -> IO ()
testFragmentColumn selection fragments = do
  let queryText = Text.replace "{ id note }" selection paymentsQuery <> fragments
      row :: (Int, Text) -> Aeson.Value
      row (paymentId, label) = Aeson.object ["id" .= paymentId, "label" .= label]
      pageOf rows = Right (Aeson.encode (Aeson.object ["data" .= Aeson.object ["payments" .= (row <$> rows)]]))
      omitted = defaultColumnSettings {omit = True}
      omitting fields = (requestFor queryText Csv) {columnConfig = Map.fromList ((,omitted) <$> fields)}
  (fake, host) <- newFakeHost (responses [pageOf [(1, "a"), (2, "b")], pageOf [(3, "c")]]) limitsFor
  outcome <- runExport host (omitting ["id"])
  either (assertFailure . show) (const (pure ())) outcome
  bodies <- readIORef fake.requests
  case bodies of
    _ : secondBody : _ -> variable "paginationCondition" secondBody @?= Just (Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]])
    _ -> assertFailure ("expected a second request, got " <> show (length bodies))
  objects <- readIORef fake.objects
  Map.lookup "exports/payments.csv" objects @?= Just "label\r\na\r\nb\r\nc\r\n"
  (everythingOmitted, host') <- newFakeHost (responses [pageOf [(1, "a")]]) limitsFor
  runExport host' (omitting ["id", "label"])
    >>= (@?= Left (Fatal "The column config omits every field the query selects, so the file would have no columns"))
  readIORef everythingOmitted.requests >>= (@?= 0) . length

-- | On a Refund, @k@ is its sequence (90), not its id (2).
testCursorSkipsAmbiguousAlias :: IO ()
testCursorSkipsAmbiguousAlias = do
  let queryText = Text.replace "{ id note }" "{ ...PaymentKey ... on Refund { k: sequence } id }" paymentsQuery <> " fragment PaymentKey on Payment { k: id }"
      pageOf rows = Right (Aeson.encode (Aeson.object ["data" .= Aeson.object ["payments" .= [Aeson.object ["k" .= k, "id" .= paymentId] | (k, paymentId) <- rows]]]))
  (fake, host) <- newFakeHost (responses [pageOf [(1 :: Int, 1 :: Int), (90, 2)]]) limitsFor
  outcome <- runExport host (requestFor queryText Csv)
  either (assertFailure . show) (const (pure ())) outcome
  bodies <- readIORef fake.requests
  case bodies of
    _ : secondBody : _ -> variable "paginationCondition" secondBody @?= Just (Aeson.object ["id" .= Aeson.object ["_gt" .= ("2" :: Text)]])
    _ -> assertFailure ("expected a second request, got " <> show (length bodies))
