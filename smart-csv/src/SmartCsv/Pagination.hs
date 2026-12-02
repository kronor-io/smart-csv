module SmartCsv.Pagination
  ( CursorError (..),
    PaginationCursor (..),
    PaginationDirection (..),
    PaginationField (..),
    encodePaginationCursor,
    extractCursorValue,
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
import Data.Morpheus.Types.Internal.AST (RAW, Selection (..), SelectionContent (..), unpackName)
import Data.Scientific (FPFormat (Fixed), floatingOrInteger, formatScientific)
import RIO
import RIO.Text qualified as Text
import SmartCsv.ColumnConfig (ColumnConfig, OutputColumn (..), outputColumns)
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
-- entry of its config's @columns@.
inferColumns :: ColumnConfig -> Selection RAW -> [OutputColumn]
inferColumns colConfig rootSelection =
  [ column
  | columnId <- gatherSelectionNames rootSelection,
    column <- toList (outputColumns colConfig columnId)
  ]

-- | The headers of 'inferColumns'.  Two columns can share a header.
inferHeaders :: ColumnConfig -> Selection RAW -> [Text]
inferHeaders colConfig rootSelection = (.header) <$> inferColumns colConfig rootSelection

-- | The next page's cursor, read from the raw response row along each pagination
-- field's path, so it does not depend on which columns the file prints.
extractCursorValue :: Selection RAW -> NonEmpty PaginationField -> Aeson.Value -> Either CursorError PaginationCursor
extractCursorValue rootSelection paginationFields rowValue = do
  cursorEntries <-
    for (toList paginationFields) $ \PaginationField {paginationFieldName} -> do
      responsePath <- maybe (Left (CursorColumnMissing paginationFieldName)) Right (findResponsePath (paginationFieldPath paginationFieldName) rootSelection)
      value <- maybe (Left (CursorValueMissing (Text.intercalate "." (toList responsePath)))) Right (lookupResponsePath responsePath rowValue)
      cursor <- maybe (Left (CursorValueMissing (Text.intercalate "." (toList responsePath)))) Right (cursorValueText value)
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

-- | The fields an order sorts by, in order.  GraphQL takes a single order object
-- where a list is expected, as a list of one, and so does this.  A direction is
-- Hasura's, in either naming convention: @asc@ or @ASC@, and the variants that
-- place nulls (@asc_nulls_last@, @DESC_NULLS_FIRST@, …).
parseOrderByFields :: Aeson.Value -> [PaginationField]
parseOrderByFields orderObject@(Aeson.Object _) = parseOrderByFields (Aeson.Array (pure orderObject))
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

    parseDirection directionText = case Text.toUpper directionText of
      direction
        | direction `elem` ["ASC", "ASC_NULLS_FIRST", "ASC_NULLS_LAST"] -> Just PaginationAsc
        | direction `elem` ["DESC", "DESC_NULLS_FIRST", "DESC_NULLS_LAST"] -> Just PaginationDesc
        | otherwise -> Nothing
parseOrderByFields _ = []

paginationFieldPath :: Text -> NonEmpty Text
paginationFieldPath fieldName =
  case filter (not . Text.null) (Text.split (== '.') fieldName) of
    [] -> fieldName :| []
    pathPart : rest -> pathPart :| rest

findResponsePath :: NonEmpty Text -> Selection RAW -> Maybe (NonEmpty Text)
findResponsePath _ InlineFragment {} = Nothing
findResponsePath _ Spread {} = Nothing
findResponsePath targetPath sel@(Selection {}) =
  case sel.selectionContent of
    SelectionSet sss ->
      asum
        [ case child of
            Selection {}
              | unpackName child.selectionName == NonEmpty.head targetPath ->
                  case NonEmpty.nonEmpty (NonEmpty.tail targetPath) of
                    Nothing -> Just (selectionOutputName child :| [])
                    Just remainingPath -> (selectionOutputName child NonEmpty.<|) <$> findResponsePath remainingPath child
            _ -> Nothing
          | child <- toList sss
        ]
    _ -> Nothing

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
