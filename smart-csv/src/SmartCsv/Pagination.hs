module SmartCsv.Pagination
  ( CursorError (..),
    PaginationCursor (..),
    PaginationDirection (..),
    PaginationField (..),
    encodePaginationCursor,
    extractCursorValue,
    findResponsePaths,
    paginationFieldPath,
    checkColumnConfig,
    inferColumns,
    inferHeaders,
    parseOrderByFields,
    resolvePaginationFields,
    setPaginationValues,
  )
where

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Morpheus.Types.Internal.AST (Fragment (..), RAW, Selection (..), SelectionContent (..), unpackName)
import Data.Scientific (FPFormat (Fixed), floatingOrInteger, formatScientific)
import RIO
import RIO.Text qualified as Text
import SmartCsv.ColumnConfig (ColumnConfig, ColumnSettings (..), OutputColumn (..), outputColumns)
import SmartCsv.Flatten (gatherSelectionNames, selectionOutputName)

data CursorError
  = CursorColumnMissing Text
  | CursorValueMissing Text
  deriving stock (Eq, Show)

data PaginationDirection = PaginationAsc | PaginationDesc
  deriving stock (Eq, Show)

data PaginationField = PaginationField
  { paginationFieldName :: Text,
    paginationFieldDirection :: PaginationDirection
  }
  deriving stock (Eq, Show)

newtype PaginationCursor = PaginationCursor
  { cursorValues :: Map Text Text
  }
  deriving stock (Eq, Show)

-- | The file's columns, in query order: each selected field's, one or one per
-- entry of its config's @columns@, or none if its config omits it.
inferColumns :: ColumnConfig -> Selection RAW -> [OutputColumn]
inferColumns colConfig rootSelection =
  [ column
  | columnId <- gatherSelectionNames rootSelection,
    column <- outputColumns colConfig columnId
  ]

-- | Refuse a config that omits a field the query may select when the root
-- selects fragments: their fields print no column, so leaving out the others
-- could leave a file without the columns it was meant to have, or none.  A field
-- counts if it is selected at the root or in an inline fragment there; with a
-- named fragment spread at the root, whose fields the selection doesn't hold,
-- any omitted field does.  Fragments below the root are fine.
--
-- Then refuse a config that omits every field the root selects, since the file
-- would have no columns.  A query without columns for another reason, such as
-- a root selecting only fragments, is left as it was.
checkColumnConfig :: ColumnConfig -> Selection RAW -> Either Text ()
checkColumnConfig colConfig rootSelection = do
  unless (null fragments || null omittedHere)
    $ Left ("The column config omits " <> Text.intercalate ", " omittedHere <> ", but the query's root selects fragments, whose fields print no column: omit works only on a query without fragments at its root")
  when (any omits (gatherSelectionNames rootSelection) && null (inferColumns colConfig rootSelection))
    $ Left "The column config omits every field the query selects, so the file would have no columns"
  where
    rootChildren = case rootSelection of
      Selection {selectionContent = SelectionSet selections} -> toList selections
      _ -> []
    topLevel = [selectionOutputName field | field@Selection {} <- rootChildren]
    fragments = filter (not . isField) rootChildren
    omits columnId = case Map.lookup columnId colConfig of
      Just ColumnSettings {omit = True} -> True
      _ -> False
    omittedHere
      | any hasSpread fragments = [columnId | (columnId, ColumnSettings {omit = True}) <- Map.toList colConfig]
      | otherwise = filter omits (nubOrd (topLevel <> concatMap inlineNames fragments))

    isField = \case
      Selection {} -> True
      _ -> False
    inlineNames = \case
      InlineFragment Fragment {fragmentSelection} -> concatMap fieldNames (toList fragmentSelection)
      _ -> []
    fieldNames = \case
      field@Selection {} -> [selectionOutputName field]
      other -> inlineNames other
    hasSpread = \case
      Spread {} -> True
      InlineFragment Fragment {fragmentSelection} -> any hasSpread (toList fragmentSelection)
      Selection {} -> False

-- | The headers of 'inferColumns'.  Two columns can share a header.
inferHeaders :: ColumnConfig -> Selection RAW -> [Text]
inferHeaders colConfig rootSelection = (.header) <$> inferColumns colConfig rootSelection

-- | The next page's cursor, read from the raw response row along each pagination
-- field's path, so it does not depend on which columns the file prints.
extractCursorValue :: Selection RAW -> NonEmpty PaginationField -> Aeson.Value -> Either CursorError PaginationCursor
extractCursorValue rootSelection paginationFields rowValue = do
  cursorEntries <-
    for (toList paginationFields) $ \PaginationField {paginationFieldName} -> do
      responsePaths <- maybe (Left (CursorColumnMissing paginationFieldName)) Right (NonEmpty.nonEmpty (findResponsePaths (paginationFieldPath paginationFieldName) rootSelection))
      -- The first selection of the field the row has a value for: another can
      -- be skipped (@skip, @include) or null.
      cursor <-
        maybe (Left (CursorValueMissing (Text.intercalate "." (toList (NonEmpty.head responsePaths))))) Right
          $ asum [cursorValueText =<< lookupResponsePath responsePath rowValue | responsePath <- toList responsePaths]
      Right (paginationFieldName, cursor)
  pure (PaginationCursor (Map.fromList cursorEntries))

encodePaginationCursor :: PaginationCursor -> Text
encodePaginationCursor = decodeUtf8Lenient . toStrictBytes . Aeson.encode . cursorValues

resolvePaginationFields :: Aeson.Key -> Aeson.Value -> NonEmpty PaginationField
resolvePaginationFields paginationKey queryVariables =
  case parsedOrderByFields of
    firstField : remainingFields
      | firstField.paginationFieldName == Aeson.Key.toText paginationKey -> firstField :| remainingFields
    _ -> fallbackPaginationFields
  where
    fallbackPaginationFields = PaginationField (Aeson.Key.toText paginationKey) PaginationDesc :| []

    parsedOrderByFields = case queryVariables of
      Aeson.Object obj ->
        case Aeson.KeyMap.lookup "orderBy" obj of
          Just orderBy -> parseOrderByFields orderBy
          _ -> []
      _ -> []

parseOrderByFields :: Aeson.Value -> [PaginationField]
parseOrderByFields (Aeson.Array orderByValues) = concatMap parseOrderByEntry (toList orderByValues)
  where
    parseOrderByEntry :: Aeson.Value -> [PaginationField]
    parseOrderByEntry (Aeson.Object orderObj) = concatMap (parseOrderByComponent []) (Aeson.KeyMap.toList orderObj)
    parseOrderByEntry _ = []

    parseOrderByComponent :: [Text] -> (Aeson.Key, Aeson.Value) -> [PaginationField]
    parseOrderByComponent path (fieldName, Aeson.String directionText) =
      maybeToList $ PaginationField (Text.intercalate "." (path <> [Aeson.Key.toText fieldName])) <$> parseDirection directionText
    parseOrderByComponent path (fieldName, Aeson.Object nestedOrderObj) =
      concatMap (parseOrderByComponent (path <> [Aeson.Key.toText fieldName])) (Aeson.KeyMap.toList nestedOrderObj)
    parseOrderByComponent _ _ = []

    parseDirection = \case
      directionText | Text.toUpper directionText == "ASC" -> Just PaginationAsc
      directionText | Text.toUpper directionText == "DESC" -> Just PaginationDesc
      _ -> Nothing
parseOrderByFields _ = []

paginationFieldPath :: Text -> NonEmpty Text
paginationFieldPath fieldName =
  case filter (not . Text.null) (Text.split (== '.') fieldName) of
    [] -> fieldName :| []
    pathPart : rest -> pathPart :| rest

-- | Every path in the response where a field's value can be, in selection
-- order: a field can be selected more than once, under different aliases, and
-- inside inline fragments, whose fields come back alongside the others.  A
-- named fragment's fields aren't reached: it is defined elsewhere in the
-- document.
findResponsePaths :: NonEmpty Text -> Selection RAW -> [NonEmpty Text]
findResponsePaths targetPath = \case
  sel@Selection {} -> case sel.selectionContent of
    SelectionSet children -> concatMap matches (toList children)
    _ -> []
  _ -> []
  where
    matches = \case
      child@Selection {}
        | unpackName child.selectionName == NonEmpty.head targetPath ->
            case NonEmpty.nonEmpty (NonEmpty.tail targetPath) of
              Nothing -> [selectionOutputName child :| []]
              Just remainingPath -> (selectionOutputName child NonEmpty.<|) <$> findResponsePaths remainingPath child
        | otherwise -> []
      InlineFragment Fragment {fragmentSelection} -> concatMap matches (toList fragmentSelection)
      Spread {} -> []

lookupResponsePath :: NonEmpty Text -> Aeson.Value -> Maybe Aeson.Value
lookupResponsePath (fieldName :| []) (Aeson.Object obj) = Aeson.KeyMap.lookup (Aeson.Key.fromText fieldName) obj
lookupResponsePath (fieldName :| nextField : rest) (Aeson.Object obj) = do
  nestedValue <- Aeson.KeyMap.lookup (Aeson.Key.fromText fieldName) obj
  lookupResponsePath (nextField :| rest) nestedValue
lookupResponsePath _ _ = Nothing

cursorValueText :: Aeson.Value -> Maybe Text
cursorValueText (Aeson.String text) = Just text
-- The cursor goes back to Postgres as the text of a comparison, so an integral value
-- has to render without a decimal point: 'tshow' on a Scientific yields "2160.0",
-- which an integer column rejects with "invalid input syntax for type integer".
-- Hasura sends integer keys as JSON numbers and bigint keys as strings, so only
-- narrow-id tables ever hit this.
cursorValueText (Aeson.Number number) =
  Just $ case floatingOrInteger number :: Either Double Integer of
    Right integral -> tshow integral
    Left _ -> Text.pack (formatScientific Fixed Nothing number)
cursorValueText (Aeson.Bool boolValue) = Just (if boolValue then "true" else "false")
cursorValueText Aeson.Null = Nothing
cursorValueText (Aeson.Array _) = Nothing
cursorValueText (Aeson.Object _) = Nothing

setPaginationValues :: NonEmpty PaginationField -> Int -> Maybe PaginationCursor -> Aeson.Value -> Aeson.Value
setPaginationValues paginationFields limit mPaginationValue (Aeson.Object obj) =
  Aeson.Object
    $ Aeson.KeyMap.insert "paginationCondition" modifier
    $ Aeson.KeyMap.insert "rowLimit" (Aeson.toJSON limit) obj
  where
    modifier =
      maybe
        (Aeson.object [])
        (paginationCondition paginationFields)
        mPaginationValue
setPaginationValues _ _ _ val = val

paginationCondition :: NonEmpty PaginationField -> PaginationCursor -> Aeson.Value
paginationCondition (paginationField :| []) cursor =
  maybe (Aeson.object []) (comparisonExpression paginationField) (lookupCursorValue paginationField cursor)
paginationCondition (paginationField :| remainingFields) cursor =
  case lookupCursorValue paginationField cursor of
    Nothing -> Aeson.object []
    Just cursorValue ->
      Aeson.object
        [ "_or" Aeson..=
            [ comparisonExpression paginationField cursorValue,
              Aeson.object
                [ "_and" Aeson..=
                    [ equalityExpression paginationField cursorValue,
                      paginationCondition (NonEmpty.fromList remainingFields) cursor
                    ]
                ]
            ]
        ]

comparisonExpression :: PaginationField -> Text -> Aeson.Value
comparisonExpression paginationField cursorValue =
  nestedComparison (paginationFieldPath paginationField.paginationFieldName) (Aeson.object [comparisonOperator paginationField.paginationFieldDirection Aeson..= cursorValue])

equalityExpression :: PaginationField -> Text -> Aeson.Value
equalityExpression paginationField cursorValue =
  nestedComparison (paginationFieldPath paginationField.paginationFieldName) (Aeson.object ["_eq" Aeson..= cursorValue])

nestedComparison :: NonEmpty Text -> Aeson.Value -> Aeson.Value
nestedComparison (fieldName :| []) leaf = Aeson.object [Aeson.Key.fromText fieldName Aeson..= leaf]
nestedComparison (fieldName :| nextField : rest) leaf = Aeson.object [Aeson.Key.fromText fieldName Aeson..= nestedComparison (nextField :| rest) leaf]

comparisonOperator :: PaginationDirection -> Aeson.Key
comparisonOperator = \case
  PaginationAsc -> "_gt"
  PaginationDesc -> "_lt"

lookupCursorValue :: PaginationField -> PaginationCursor -> Maybe Text
lookupCursorValue paginationField cursor = cursor.cursorValues Map.!? paginationField.paginationFieldName
