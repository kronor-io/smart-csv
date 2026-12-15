{-# LANGUAGE RankNTypes #-}

-- | The export engine: runs a GraphQL query page by page, writes the rows as a CSV
-- or Excel file, and uploads the file in parts while the next pages are fetched.
--
-- The engine knows nothing about the service it runs in.  The host hands it, in
-- an 'ExportHost':
--
-- * a 'GraphqlClient' that posts a query with the host's credentials,
-- * an 'ObjectStore' for the file (multipart upload and a download link),
-- * a 'ProgressStore' where it records how far the export got, and
-- * its 'Limits'.
--
-- The host owns everything else: where the request is stored, how the export's
-- status is shown, retries and notifications.  'runExport' tells it what to do
-- next with a 'Retryable' or 'Fatal' error.  A retried export starts again from
-- the first page: 'resetProgress' is called at the start of every attempt.
module SmartCsv.Export
  ( -- * What to export
    ExportRequest (..),

    -- * What the host supplies
    ExportHost (..),
    GraphqlClient (..),
    ObjectStore (..),
    UploadId (..),
    ETag (..),
    ProgressStore (..),
    Progress (..),
    Limits (..),
    defaultLimits,

    -- * Running an export
    runExport,
    ExportOutcome (..),
    ExportedFile (..),
    ExportError (..),

    -- * An HTTP GraphQL client
    httpGraphqlClient,
  )
where

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LByteString
import Data.Csv.Builder qualified as Csv.Builder
import Data.List.NonEmpty (nonEmpty)
import Data.Morpheus.Core (parseRequest)
import Data.Morpheus.Internal.Ext (Result (..))
import Data.Morpheus.Types.IO (GQLRequest (..))
import Data.Morpheus.Internal.Utils qualified as Morpheus
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Morpheus.Types.Internal.AST (Argument (..), ExecutableDocument (..), FieldName, ObjectEntry (..), Operation (..), OperationType (..), RAW, Ref (..), Selection (..), Value (..), Variable (..), VariableContent (..), VariableDefinitions, unpackName)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Text qualified as Text
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types qualified as Http.Types
import RIO
import RIO.Time (UTCTime)
import RIO.Vector qualified as Vector
import SmartCsv.ColumnConfig (ColumnConfig, ColumnKey, OutputColumn (..))
import SmartCsv.CsvFormat (CsvFormat (..), DecimalSeparator (..), NumberDetection (..))
import SmartCsv.ErrorHandling (ErrorAction (..))
import SmartCsv.ErrorHandling qualified as ErrorHandling
import SmartCsv.ExportFormat (ExportFormat (..))
import SmartCsv.Flatten qualified as Flatten
import SmartCsv.ExportFormat qualified as ExportFormat
import SmartCsv.Pagination (PaginationCursor, PaginationField)
import SmartCsv.Pagination qualified as Pagination
import SmartCsv.Query (EncodedResponsePage (..), GenericQuery (..))
import SmartCsv.Query qualified as Query
import SmartCsv.Schema qualified as Schema
import SmartCsv.Xlsx qualified as Xlsx

-- | One export: the query, how its rows become columns, and the file to write.
data ExportRequest = ExportRequest
  { query :: GenericQuery,
    columnConfig :: ColumnConfig,
    exportFormat :: ExportFormat,
    -- | How cells are written.  An Excel file uses only its 'numberDetection'.
    csvFormat :: CsvFormat,
    -- | Where the file goes: the object key is this prefix, then the query's root
    -- field and the format's extension (@payments.csv@).  It must be unique to
    -- the export (the runner uses @smartPaymentCsv/<shard>/<csv id>/@): two
    -- exports with the same prefix and root write the same object, and the
    -- second replaces the file behind the first one's link.
    objectKeyPrefix :: Text
  }

-- | Everything the engine needs from the service it runs in.
data ExportHost m = ExportHost
  { graphql :: GraphqlClient m,
    objectStore :: ObjectStore m,
    progressStore :: ProgressStore m,
    limits :: Limits,
    -- | For the host's log, never the export's user: something that does not
    -- stop the export, the details of an exception from the host's callbacks,
    -- or an upload that could not be aborted.  Called from a thread of its own;
    -- it must return promptly (queue the message if the log can be slow), since
    -- a call that never returns keeps its thread.
    logWarning :: Text -> m ()
  }

-- | Posts a request body to the GraphQL endpoint, with whatever credentials and
-- headers the host uses.  On a 2xx response it reads the body with the given
-- reader (called until it returns an empty chunk); any other status comes back as
-- 'Left'.  An exception (a network error) counts as retryable.
newtype GraphqlClient m = GraphqlClient
  { postGraphql :: forall a. LByteString -> (IO ByteString -> IO a) -> m (Either Int a)
  }

newtype UploadId = UploadId Text
  deriving stock (Eq, Show)

newtype ETag = ETag ByteString
  deriving stock (Eq, Show)

-- | Where the file goes.  Each part but the last is at least 'partBytes' long, so
-- an S3 bucket fits.  Exceptions count as retryable.
--
-- If the export is cancelled while 'startUpload' waits for the store, the store
-- may create an upload the engine never learns about, so it can't abort it.  Give
-- the bucket a rule that expires incomplete multipart uploads (an S3 lifecycle
-- rule with @AbortIncompleteMultipartUpload@).
data ObjectStore m = ObjectStore
  { -- | Start a multipart upload to this key, with this content type if given.
    startUpload :: Text -> Maybe Text -> m UploadId,
    -- | Upload one part, numbered from 1, and return its ETag.
    uploadPart :: UploadId -> Text -> Int -> LByteString -> m ETag,
    completeUpload :: UploadId -> Text -> NonEmpty (Int, ETag) -> m (),
    -- | Called, best effort, when an export fails after its upload started.
    abortUpload :: UploadId -> Text -> m (),
    -- | A link to download the file, and when the link expires.  Called just
    -- before 'completeUpload', so it must not need the object to exist yet (an
    -- S3 presigned URL doesn't).
    presignDownload :: Text -> m (Text, UTCTime)
  }

-- | Where the host keeps an export's progress, so its users can watch it.
data ProgressStore m = ProgressStore
  { -- | Called at the start of every attempt: progress from an earlier attempt
    -- no longer counts, since the export starts again from the first page.
    resetProgress :: m (),
    -- | Called once a part is uploaded, in part order.
    recordProgress :: Progress -> m ()
  }

-- | How far an export got: everything up to and including part 'partsUploaded'.
data Progress = Progress
  { objectKey :: Text,
    partsUploaded :: Int,
    rowsUploaded :: Int,
    -- | The pagination cursor of the last row uploaded, for display or debugging.
    lastCursor :: Text
  }
  deriving stock (Eq, Show)

data Limits = Limits
  { -- | Rows asked for per GraphQL request; must be positive.
    pageSize :: Int,
    -- | More rows than this fails the export.  An Excel file also stops at the
    -- most rows a sheet holds.
    maxRows :: Int,
    -- | The whole export, in seconds; 'Nothing' for no limit.
    timeoutSeconds :: Maybe Int,
    -- | Bytes a GraphQL response may add to a page before it ends early (the
    -- next page goes on from the last row read).
    responseChunkBytes :: Int64,
    -- | The size an upload part grows to before it is sent.  S3 needs 5 MiB.
    partBytes :: Int64,
    -- | The most parts the object store takes for one file (S3: 10,000).  A file
    -- that needs more fails before the extra part is sent.
    maxParts :: Int,
    -- | Parts uploaded at the same time, while the next pages are fetched.
    uploadConcurrency :: Int,
    -- | How long a failed export waits, in seconds, for its upload to be
    -- aborted before it returns its error anyway.
    cleanupSeconds :: Int,
    -- | zlib level for Excel files.
    xlsxCompressionLevel :: Int
  }
  deriving stock (Eq, Show)

-- | The runner's settings, apart from the ones every host sets itself.
defaultLimits :: Int -> Int -> Maybe Int -> Limits
defaultLimits pageSize maxRows timeoutSeconds =
  Limits
    { pageSize,
      maxRows,
      timeoutSeconds,
      responseChunkBytes = 5_242_880,
      partBytes = 5_242_880,
      maxParts = 10_000,
      uploadConcurrency = 3,
      cleanupSeconds = 30,
      -- zlib's default: about 10 ms per 1000 rows, on the fetch path.
      xlsxCompressionLevel = 6
    }

data ExportOutcome
  = Exported ExportedFile
  | -- | The query returned no rows, so there is no file.
    NothingToExport
  deriving stock (Eq, Show)

data ExportedFile = ExportedFile
  { objectKey :: Text,
    downloadLink :: Text,
    linkExpiresAt :: UTCTime,
    rowCount :: Int
  }
  deriving stock (Eq, Show)

-- | Why an export stopped.  A retryable error may go away if the export runs
-- again (a network error, an error from the GraphQL server); a fatal one won't
-- (an invalid query, too many rows).  The message is meant for the export's user:
-- an exception from the host's own callbacks becomes a general retryable message,
-- and its details go to 'logWarning'.
data ExportError
  = Retryable Text
  | Fatal Text
  deriving stock (Eq, Show)

newtype ExportFailed = ExportFailed ExportError
  deriving stock (Show)
  deriving anyclass (Exception)

failWith :: (MonadIO m) => ExportError -> m a
failWith = throwIO . ExportFailed

failWithAction :: (MonadIO m) => ErrorAction -> m a
failWithAction = \case
  Retry message -> failWith (Retryable message)
  Giveup message -> failWith (Fatal message)

-- | A page as it goes into the file.
data FilePage = FilePage
  { bytes :: LByteString,
    rowCount :: Int,
    cursor :: PaginationCursor
  }

-- | How rows become a file of one format.
data FileWriter = FileWriter
  { -- | Bytes that open the file, ahead of the first row.
    opening :: LByteString,
    encodeRow :: Aeson.Value -> LByteString,
    -- | Turn a page's encoded rows into the file's bytes.
    writePage :: LByteString -> IO LByteString,
    -- | Bytes that close the file, after the last row.
    closing :: IO LByteString,
    rowLimit :: Int
  }

-- | A part on its way to the object store.
data PendingPart = PendingPart
  { partNumber :: Int,
    rowsThroughPart :: Int,
    cursor :: PaginationCursor,
    upload :: Async ETag
  }

-- | The part being filled: its pieces, newest first, and their total size, so
-- adding a page costs the same however full the part already is.
data PartSoFar = PartSoFar
  { pieces :: [LByteString],
    size :: Int64
  }

partWith :: PartSoFar -> LByteString -> PartSoFar
partWith part bytes = PartSoFar {pieces = bytes : part.pieces, size = part.size + LByteString.length bytes}

partBytesOf :: PartSoFar -> LByteString
partBytesOf part = mconcat (reverse part.pieces)

-- | Run one export to the end.
--
-- Whatever stops it, an error or the caller cancelling it, the parts still
-- uploading are cancelled and the upload is aborted, waiting at most
-- 'cleanupSeconds'.  A cancellation is then rethrown.
runExport :: forall m. (MonadUnliftIO m) => ExportHost m -> ExportRequest -> m (Either ExportError ExportOutcome)
runExport host request = do
  uploadRef <- newIORef Nothing
  pendingRef <- newIORef Seq.empty
  uploadedRef <- newIORef []
  let limits = host.limits
      withTimeout action = case limits.timeoutSeconds of
        Just seconds | seconds > 0 ->
          timeout (seconds * 1_000_000) action
            >>= maybe (failWith (Fatal ("CSV generation exceeded timeout: maximum is " <> tshow seconds <> " seconds"))) pure
        _ -> action
  -- Masked from here, so that between the attempt and its cleanup nothing can
  -- interrupt: the export only runs unmasked inside 'restore'.
  mask \restore ->
    trySyncOrAsync @_ @SomeException (restore (withTimeout (export host request uploadRef pendingRef uploadedRef))) >>= \case
      Right outcome -> pure (Right outcome)
      Left exception -> do
        cleanUp host uploadRef pendingRef
        when (isAsyncException exception) (throwIO exception)
        Left <$> case fromException exception of
          Just (ExportFailed exportError) -> pure exportError
          Nothing -> do
            -- The host's exception can carry request headers or internal
            -- details: they go to the host's log, not to the export's user.
            warn host ("Export failed: " <> safeDiagnostic exception)
            pure (Retryable temporaryFailureMessage)

temporaryFailureMessage :: Text
temporaryFailureMessage = "The export failed because of a temporary error, such as a lost connection. It may succeed if it runs again."

-- | An exception, described for the host's log.  An HTTP exception's text holds
-- its request with every header but @Authorization@ (an admin secret, say), and
-- a response's headers and body: only the URL without its query and what went
-- wrong are kept.  Other exceptions are the host's own, and are logged as they
-- are: keep secrets out of their messages.
safeDiagnostic :: SomeException -> Text
safeDiagnostic exception = case fromException exception of
  Just (Http.HttpExceptionRequest request content) ->
    "HTTP request to "
      <> decodeUtf8Lenient (Http.host request <> Http.path request)
      <> " failed: "
      <> case content of
        Http.StatusCodeException response _ -> "status " <> tshow (Http.Types.statusCode (Http.responseStatus response))
        Http.ConnectionFailure cause -> "connection failure: " <> Text.pack (displayException cause)
        other -> Text.takeWhile (/= ' ') (tshow other)
  Just (Http.InvalidUrlException _ reason) -> "invalid URL: " <> Text.pack reason
  Nothing -> Text.pack (displayException exception)

-- | Cancel the parts still uploading and abort the upload, and wait for that at
-- most 'cleanupSeconds'.
--
-- Every part is cancelled at once, each from its own thread, so one slow to stop
-- can't hold up the others.  The abort follows once they have all stopped, so
-- that no part lands after it.  If the wait runs out, the cleanup goes on in the
-- background, abort included: only the export's result stops waiting for it.
-- The abort itself gets 'cleanupSeconds' too, so a store that never answers
-- doesn't keep the cleanup's thread forever.
cleanUp :: (MonadUnliftIO m) => ExportHost m -> IORef (Maybe (UploadId, Text)) -> IORef (Seq PendingPart) -> m ()
cleanUp host uploadRef pendingRef = do
  pending <- readIORef pendingRef
  cancellations <- for (toList pending) \part -> async (cancel part.upload)
  worker <- asyncWithUnmask \unmask -> unmask do
    traverse_ waitCatch cancellations
    readIORef uploadRef >>= traverse_ \(uploadId, objectKey) ->
      timeout (seconds * 1_000_000) (tryAny (host.objectStore.abortUpload uploadId objectKey)) >>= \case
        Just (Right ()) -> pure ()
        Just (Left exception) -> warn host ("Could not abort the upload: " <> safeDiagnostic exception)
        Nothing -> warn host ("Gave up aborting the upload: it took more than " <> tshow seconds <> " seconds")
  timer <- async (threadDelay (seconds * 1_000_000))
  finished <- uninterruptibleMask_ (atomically ((True <$ waitCatchSTM worker) <|> (False <$ waitSTM timer)))
  cancel timer
  unless finished
    $ warn host ("Stopped waiting for the upload to be aborted after " <> tshow seconds <> " seconds; it goes on in the background")
  where
    seconds = max 0 host.limits.cleanupSeconds

-- | Log a warning from a thread of its own, so a logger that fails or hangs
-- never fails or holds up the export.  A logger that never returns keeps its
-- thread: 'logWarning' must return promptly.
warn :: (MonadUnliftIO m) => ExportHost m -> Text -> m ()
warn host message = void (async (void (tryAny (host.logWarning message))))

export ::
  forall m.
  (MonadUnliftIO m) =>
  ExportHost m ->
  ExportRequest ->
  IORef (Maybe (UploadId, Text)) ->
  IORef (Seq PendingPart) ->
  -- | Parts uploaded so far, newest first.
  IORef [(Int, ETag)] ->
  m ExportOutcome
export host request uploadRef pendingRef uploadedRef = do
  -- First, so that an attempt failing at any step reports its own progress.
  host.progressStore.resetProgress
  let limits = host.limits
  when (limits.pageSize <= 0)
    $ failWith (Fatal ("The export's page size must be positive; it is " <> tshow limits.pageSize))
  for_ limits.timeoutSeconds \seconds ->
    when (seconds <= 0)
      $ failWith (Fatal ("The export's timeout must be positive; it is " <> tshow seconds <> " seconds"))
  RootField {selection = rootSelection, name = root, responseKey, paginationFields} <- either (failWith . Fatal) pure (rootFieldOf request.query)
  let objectKey = request.objectKeyPrefix <> root <> "." <> ExportFormat.exportFormatExtension request.exportFormat
      contentType = ExportFormat.exportFormatContentType request.exportFormat
      -- Cells are keyed by column, not header: two columns can share a header.
      fileColumns = Pagination.inferColumns request.columnConfig rootSelection
      headers = Vector.fromList ((.header) <$> fileColumns)
      columnKeys = Vector.fromList ((.key) <$> fileColumns)
  either (failWith . Fatal) pure (Pagination.checkHasColumns fileColumns)
  (csvFormat, columnConfig) <-
    if needsSchema request
      then markNumericColumns host request.csvFormat request.columnConfig rootSelection
      else pure (request.csvFormat, request.columnConfig)
  writer <- liftIO (fileWriter limits request.exportFormat csvFormat columnConfig root headers columnKeys (length fileColumns))

  let fetchPage :: Maybe PaginationCursor -> m (Maybe FilePage)
      fetchPage mCursor = do
        page <- fetchResponsePage host.graphql limits responseKey writer.encodeRow paginationFields request.query mCursor
        for page.lastRawRow \lastRow -> do
          cursor <- either (failWithAction . ErrorHandling.classifyCursorError) pure (Pagination.extractCursorValue rootSelection paginationFields lastRow)
          -- A query that ignores the cursor returns the same page forever.
          when (Just cursor == mCursor)
            $ failWith (Fatal "The query returned a page ending on the same row as the page before: it must filter on $paginationCondition and order its rows by the pagination key")
          bytes <- liftIO (writer.writePage page.encodedRows)
          pure FilePage {bytes, rowCount = page.rowCount, cursor}

      -- Upload a part in the background; with too many in flight, wait for the
      -- oldest first and record it.  Each resource is recorded, masked, as soon
      -- as it exists, so the cleanup always knows about it.
      sendPart :: Int -> Int -> PaginationCursor -> LByteString -> m ()
      sendPart partNumber rowsThroughPart cursor bytes = do
        when (partNumber > limits.maxParts)
          $ failWith (Fatal ("The file needs more than " <> tshow limits.maxParts <> " parts, the most the object store takes: the part size (" <> tshow limits.partBytes <> " bytes) must be larger"))
        uploadId <-
          readIORef uploadRef >>= \case
            Just (uploadId, _) -> pure uploadId
            Nothing -> mask_ do
              uploadId <- host.objectStore.startUpload objectKey contentType
              writeIORef uploadRef (Just (uploadId, objectKey))
              pure uploadId
        inFlight <- readIORef pendingRef
        when (Seq.length inFlight >= max 1 limits.uploadConcurrency) (void finishOldest)
        mask_ do
          upload <- asyncWithUnmask \unmask -> unmask (host.objectStore.uploadPart uploadId objectKey partNumber bytes)
          modifyIORef' pendingRef (Seq.|> PendingPart {partNumber, rowsThroughPart, cursor, upload})

      -- Wait for the oldest part in flight; False when none is left.
      finishOldest :: m Bool
      finishOldest =
        readIORef pendingRef >>= \case
          Empty -> pure False
          oldest :<| rest -> do
            eTag <- wait oldest.upload
            writeIORef pendingRef rest
            modifyIORef' uploadedRef ((oldest.partNumber, eTag) :)
            host.progressStore.recordProgress
              Progress
                { objectKey,
                  partsUploaded = oldest.partNumber,
                  rowsUploaded = oldest.rowsThroughPart,
                  lastCursor = Pagination.encodePaginationCursor oldest.cursor
                }
            pure True

      finishAll :: m ()
      finishAll = finishOldest >>= \more -> when more finishAll

      -- Pages go into the current part until it is big enough to send.  The
      -- first part opens with the file's opening bytes (the CSV header).
      go :: Int -> Int -> PartSoFar -> Maybe PaginationCursor -> m ExportOutcome
      go partNumber rowsSoFar partSoFar mCursor =
        fetchPage mCursor >>= \case
          Nothing -> case mCursor of
            Nothing -> pure NothingToExport
            Just cursor -> do
              closing <- liftIO writer.closing
              let lastPart = partWith partSoFar closing
              unless (lastPart.size == 0) (sendPart partNumber rowsSoFar cursor (partBytesOf lastPart))
              finishAll
              complete rowsSoFar
          Just page -> do
            let rows = rowsSoFar + page.rowCount
                part = partWith partSoFar page.bytes
            when (rows > writer.rowLimit)
              $ failWith (Fatal ("CSV generation exceeded row limit: processed " <> tshow rows <> " rows, maximum is " <> tshow writer.rowLimit))
            if part.size >= limits.partBytes
              then do
                sendPart partNumber rows page.cursor (partBytesOf part)
                go (partNumber + 1) rows (PartSoFar [] 0) (Just page.cursor)
              else go partNumber rows part (Just page.cursor)

      complete :: Int -> m ExportOutcome
      complete rowCount =
        readIORef uploadRef >>= \case
          Nothing -> pure NothingToExport
          Just (uploadId, _) -> do
            uploaded <- readIORef uploadedRef
            parts <- maybe (failWith (Fatal "No parts were uploaded")) pure (nonEmpty (reverse uploaded))
            -- The link is first signed before the upload completes: if signing
            -- fails, the upload is aborted and a retry starts over, rather than
            -- uploading again a file that is already there.
            firstLink <- host.objectStore.presignDownload objectKey
            mask_ do
              host.objectStore.completeUpload uploadId objectKey parts
              writeIORef uploadRef Nothing
            -- Signed again, so a slow completion doesn't eat into the link's
            -- lifetime; the first link stands in if this fails.
            (downloadLink, linkExpiresAt) <-
              tryAny (host.objectStore.presignDownload objectKey) >>= \case
                Right signed -> pure signed
                Left exception -> do
                  warn host ("Could not sign the link again after the upload completed, so the first one is returned: " <> safeDiagnostic exception)
                  pure firstLink
            pure (Exported ExportedFile {objectKey, downloadLink, linkExpiresAt, rowCount})

  go 1 0 (partWith (PartSoFar [] 0) writer.opening) Nothing

-- | The query's root field.
data RootField = RootField
  { selection :: Selection RAW,
    -- | The field's own name: the file's name, and its columns' prefix.
    name :: Text,
    -- | Where its rows are in the response: its alias, if it has one.
    responseKey :: Text,
    -- | The fields its rows are ordered by, the pagination key first: each
    -- page's cursor is built from them.
    paginationFields :: NonEmpty PaginationField
  }

-- | The query's first root field: its name is the file's name, and its
-- selection gives the file's columns.  Only what can be paged safely passes: a
-- query, not a mutation, whose root is a field ordered with @order_by@ by the
-- pagination key first, its page size set by @limit: $rowLimit@, and without
-- @offset@ or @distinct_on@, which would apply to every page.  The order is read
-- from the root's own argument, written in the query or passed in a variable,
-- so each page starts where the order Hasura applies left off.  Arguments are recognised under both of Hasura's
-- naming conventions: @order_by@ and @distinct_on@ by default, @orderBy@ and
-- @distinctOn@ under @graphql-default@.
rootFieldOf :: GenericQuery -> Either Text RootField
rootFieldOf genericQuery =
  case parseRequest GQLRequest {query = genericQuery.query, operationName = Nothing, variables = Nothing} of
    Failure errors -> Left ("The query is not valid GraphQL: " <> decodeUtf8Lenient (toStrictBytes (Aeson.encode errors)))
    Success executableDocument _ -> do
      let operation = executableDocument.operation
      unless (operation.operationType == OPERATION_QUERY)
        $ Left "Only a query can be exported: a mutation or a subscription would run again for every page"
      case toList operation.operationSelection of
        [] -> Left "SelectionSet is empty, could not infer root query"
        parsed@Selection {} : _ -> do
          -- Named fragments inlined, so the order and the file's columns see
          -- every field a row has.
          let selection = Flatten.inlineNamedFragments executableDocument.fragments parsed
              arguments = selection.selectionArguments
              limitIsRowLimit = case Morpheus.lookup "limit" arguments of
                Just Argument {argumentValue = VariableValue Ref {refName = "rowLimit"}} -> True
                _ -> False
          paginationFields <- case Morpheus.lookup "order_by" arguments <|> Morpheus.lookup "orderBy" arguments of
            Nothing -> Left "The query's root field must have an order_by (or orderBy) argument, so its rows come in the order of the pagination key"
            Just Argument {argumentValue} -> orderFields genericQuery operation.operationArguments selection argumentValue
          unless (any (usesVariable "paginationCondition" . (.argumentValue)) (toList arguments))
            $ Left "The query's root field must use $paginationCondition in its arguments, so each page starts after the one before"
          unless limitIsRowLimit
            $ Left "The query's root field must have limit: $rowLimit, so the engine sets each page's size"
          when (Morpheus.member "offset" arguments)
            $ Left "The query's root field can't have an offset argument: it would skip rows on every page"
          when (Morpheus.member "distinct_on" arguments || Morpheus.member "distinctOn" arguments)
            $ Left "The query's root field can't have a distinct_on (or distinctOn) argument: paging after the last row can export a group twice"
          let name = unpackName selection.selectionName
          Right RootField {selection, name, responseKey = maybe name unpackName selection.selectionAlias, paginationFields}
        _ : _ -> Left "The query's root must be a field, not a fragment"

-- | The fields the root's order argument sorts by, which must start with the
-- pagination key (a cursor on any other field would skip or repeat rows) and be
-- selected, so each page's last row has their values.  An
-- order that names no field (empty, null, @[{}]@, or a variable that is
-- missing) sorts by nothing.
orderFields :: GenericQuery -> VariableDefinitions RAW -> Selection RAW -> Value RAW -> Either Text (NonEmpty PaginationField)
orderFields genericQuery definitions selection order =
  orderByFields (orderJson order) >>= \case
    [] -> Left "The query's root field orders by nothing: its order_by must name at least one field"
    firstField : otherFields
      | firstField.paginationFieldName == paginationKey -> do
          for_ (firstField : otherFields) \field ->
            when (null (Pagination.findResponsePaths (Pagination.paginationFieldPath field.paginationFieldName) selection))
              $ Left ("The query's root field is ordered by " <> field.paginationFieldName <> ", which it doesn't select: each page starts after the last row's value of it")
          Right (firstField :| otherFields)
      | otherwise ->
          Left ("The query's root field must be ordered by its pagination key, " <> paginationKey <> ", first; it is ordered by " <> firstField.paginationFieldName <> " first")
  where
    paginationKey = Aeson.Key.toText (Query.resolvePaginationKey genericQuery)
    -- The order as Hasura receives it, with its variables' values: as the
    -- request sends them, or the query's defaults for those it leaves out.
    orderJson :: Value RAW -> Aeson.Value
    orderJson = fromMaybe Aeson.Null . resolved
    -- Nothing for a variable the request leaves out and the query gives no
    -- default: GraphQL treats it as not given, so an object drops its entry.
    resolved :: Value RAW -> Maybe Aeson.Value
    resolved = \case
      VariableValue Ref {refName} ->
        requestVariable genericQuery refName <|> (declaredDefault =<< Morpheus.lookup refName definitions)
      Object entries ->
        Just (Aeson.object [(Aeson.Key.fromText (unpackName entry.entryName), value) | entry <- toList entries, Just value <- [resolved entry.entryValue]])
      List values -> Just (Aeson.toJSON (orderJson <$> values))
      Enum direction -> Just (Aeson.String (unpackName direction))
      Scalar scalar -> Just (Aeson.toJSON scalar)
      Null -> Just Aeson.Null
    declaredDefault :: Variable RAW -> Maybe Aeson.Value
    declaredDefault Variable {variableValue = DefaultValue value} = Aeson.toJSON <$> value

-- | The fields an order sorts by, in order, or why the engine can't page by it.
-- A single order object stands for a list of one, as in GraphQL.  Each object
-- names one field: GraphQL doesn't define the precedence of an object's fields,
-- so ties are broken with a list of objects.  Only @asc@ and @desc@ are paged:
-- the next page's @_gt@ or @_lt@ leaves out nulls, so an order placing them
-- explicitly isn't followed.  The runner's 'Pagination.parseOrderByFields' is
-- more lenient: it skips what it can't read.
orderByFields :: Aeson.Value -> Either Text [PaginationField]
orderByFields = \case
  Aeson.Array entries -> concat <$> traverse (fieldsUnder []) (toList entries)
  order -> fieldsUnder [] order
  where
    fieldsUnder path = \case
      Aeson.Null -> Right []
      -- A null entry orders by nothing, as Hasura reads it.
      Aeson.Object fields -> case filter ((/= Aeson.Null) . snd) (Aeson.KeyMap.toList fields) of
        [] -> Right []
        [(name, value)] -> fieldsUnder (path <> [Aeson.Key.toText name]) value
        several ->
          Left
            ( "The query's root field orders by several fields in one object ("
                <> Text.intercalate ", " (Aeson.Key.toText . fst <$> several)
                <> "), whose precedence GraphQL doesn't define: give each field its own object, in a list"
            )
      Aeson.String direction
        | not (null path) ->
            let field = Text.intercalate "." path
             in case Text.toUpper direction of
                  "ASC" -> Right [Pagination.PaginationField field Pagination.PaginationAsc]
                  "DESC" -> Right [Pagination.PaginationField field Pagination.PaginationDesc]
                  _ -> Left ("The query's root field orders by " <> field <> " " <> direction <> ", which the engine can't page by: only asc and desc are supported")
      _ -> Left "The query's root field's order_by isn't a list of order objects"

-- | A variable's value as the request sends it: 'GenericQuery.orderBy' becomes
-- @$orderBy@.
requestVariable :: GenericQuery -> FieldName -> Maybe Aeson.Value
requestVariable genericQuery name = case (unpackName name, genericQuery.orderBy) of
  ("orderBy", Just orderBy) -> Just orderBy
  (key, _) -> case genericQuery.variables of
    Aeson.Object variables -> Aeson.KeyMap.lookup (Aeson.Key.fromText key) variables
    _ -> Nothing

-- | Whether a value uses this variable, anywhere inside it.
usesVariable :: FieldName -> Value RAW -> Bool
usesVariable name = \case
  VariableValue Ref {refName} -> refName == name
  Object entries -> any (usesVariable name . (.entryValue)) (toList entries)
  List values -> any (usesVariable name) values
  _ -> False

fileWriter :: Limits -> ExportFormat -> CsvFormat -> ColumnConfig -> Text -> Vector Text -> Vector ColumnKey -> Int -> IO FileWriter
fileWriter limits exportFormat csvFormat columnConfig root headers columnKeys columnCount =
  case exportFormat of
    Csv ->
      pure
        FileWriter
          { opening = Builder.toLazyByteString (Csv.Builder.encodeHeader (encodeUtf8 <$> headers)),
            encodeRow = Query.csvRowBytes csvFormat columnConfig root columnKeys,
            writePage = pure,
            closing = pure mempty,
            rowLimit = limits.maxRows
          }
    Xlsx -> do
      either (throwIO . ExportFailed . Fatal) pure (Xlsx.checkColumnCount columnCount)
      let styles = Xlsx.mkXlsxStyles columnConfig
      (opening, archive, firstEntry) <- Xlsx.startArchive limits.xlsxCompressionLevel root styles headers
      -- Each page is compressed into the sheet as it arrives.
      sheetEntryRef <- newIORef firstEntry
      pure
        FileWriter
          { opening,
            encodeRow = Xlsx.xlsxRowBytes columnConfig styles columnKeys,
            writePage = \rows -> do
              (segment, sheetEntry) <- readIORef sheetEntryRef >>= \entry -> Xlsx.appendRows archive entry rows
              unless (Xlsx.archiveFits archive sheetEntry)
                $ throwIO (ExportFailed (Fatal "Excel file exceeded 4 GB, the most an XLSX file without ZIP64 can hold"))
              writeIORef sheetEntryRef sheetEntry
              pure segment,
            closing = Xlsx.finishArchive archive =<< readIORef sheetEntryRef,
            rowLimit = min limits.maxRows Xlsx.excelMaxDataRows
          }

-- | One GraphQL request for the page after @mCursor@.
fetchResponsePage ::
  (MonadIO m) =>
  GraphqlClient m ->
  Limits ->
  Text ->
  (Aeson.Value -> LByteString) ->
  NonEmpty PaginationField ->
  GenericQuery ->
  Maybe PaginationCursor ->
  m EncodedResponsePage
fetchResponsePage client limits root encodeRow paginationFields genericQuery mCursor = do
  let body = Query.buildRequestBody paginationFields limits.pageSize mCursor genericQuery
  postGraphql client body (Query.encodeResponseChunkWith limits.responseChunkBytes root encodeRow) >>= \case
    Left status -> failWithAction (ErrorHandling.classifyHttpStatusError status)
    Right (Left decodeError) -> failWithAction (ErrorHandling.classifyJsonDecodeError decodeError)
    Right (Right (Left responseError)) -> failWithAction (ErrorHandling.classifyResponseError responseError)
    Right (Right (Right page)) -> pure page

-- | Whether the file needs to know which columns print numbers, and the
-- format says to ask the schema.  A CSV file with a decimal point and no
-- escaping writes a number sent as a string the same as text.
needsSchema :: ExportRequest -> Bool
needsSchema request =
  request.csvFormat.numberDetection == Introspection
    && ( request.exportFormat == Xlsx
           || request.csvFormat.decimalSeparator == DecimalComma
           || request.csvFormat.escapeFormulas
       )

-- | Flag the columns that print a numeric scalar, read from the schema of the
-- role that runs the query.  When the schema can't be read, the export goes on
-- without it: numbers sent as strings keep their decimal point, and escaping
-- tells them from text by 'Heuristics'.
markNumericColumns :: (MonadUnliftIO m) => ExportHost m -> CsvFormat -> ColumnConfig -> Selection RAW -> m (CsvFormat, ColumnConfig)
markNumericColumns host csvFormat columnConfig rootSelection = do
  response <- tryAny (postGraphql host.graphql Schema.introspectionRequestBody readWholeBody)
  let schema = case response of
        Left exception -> Left (Text.unpack (safeDiagnostic exception))
        Right (Left status) -> Left ("HTTP status " <> show status)
        Right (Right body) -> Aeson.eitherDecodeStrict body >>= Schema.parseIntrospectionResponse
  case schema of
    Left err -> do
      warn host ("Could not read the GraphQL schema, numbers sent as strings keep their decimal point and are told from text by their shape: " <> Text.pack err)
      pure (csvFormat {numberDetection = Heuristics}, columnConfig)
    Right schemaTypes ->
      pure (csvFormat, Schema.markNumericColumns (Schema.numericColumns schemaTypes columnConfig rootSelection) columnConfig)

readWholeBody :: IO ByteString -> IO ByteString
readWholeBody readChunk = go []
  where
    go chunks =
      readChunk >>= \chunk ->
        if ByteString.null chunk
          then pure (mconcat (reverse chunks))
          else go (chunk : chunks)

-- | A 'GraphqlClient' over HTTP: POSTs to @url@ with these headers (for example
-- @Authorization@) and @Content-Type: application/json@.
httpGraphqlClient :: (MonadIO m) => Http.Manager -> Text -> [Http.Types.Header] -> Either Text (GraphqlClient m)
httpGraphqlClient manager url headers = do
  request0 <- either (const (Left ("Not a valid GraphQL URL: " <> url))) Right (Http.parseRequest @(Either SomeException) (Text.unpack url))
  pure
    GraphqlClient
      { postGraphql = \body readBody -> do
          let request =
                request0
                  { Http.method = "POST",
                    Http.requestBody = Http.RequestBodyLBS body,
                    Http.requestHeaders = ("Content-Type", "application/json") : headers,
                    -- A redirect comes back as its status, never as the body of
                    -- another request.
                    Http.redirectCount = 0
                  }
          liftIO $ Http.withResponse request manager \response -> do
            let status = Http.Types.statusCode (Http.responseStatus response)
            if status < 200 || status >= 300
              then pure (Left status)
              else Right <$> readBody (Http.responseBody response)
      }
