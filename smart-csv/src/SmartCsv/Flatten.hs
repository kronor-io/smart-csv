{-# LANGUAGE ViewPatterns #-}

module SmartCsv.Flatten
  ( csvify,
    gatherSelectionNames,
    inlineNamedFragments,
    resolveValue,
    selectionOutputName,
  )
where

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Char (isSpace)
import Data.Csv qualified as Csv
import Data.Map.Strict qualified as Map
import Data.Morpheus.Internal.Utils qualified as Morpheus
import Data.Morpheus.Types.Internal.AST (Fragment (..), FragmentName, Fragments, RAW, Ref (..), Selection (..), SelectionContent (..), unpackName)
import Data.Set qualified as Set
import Data.Traversable (mapAccumL)
import Data.Scientific (FPFormat (Fixed), Scientific, formatScientific, scientific)
import Data.Text qualified as Text
import Data.Vector qualified
import RIO
import SmartCsv.ColumnConfig (ColumnConfig, ColumnKey, OutputColumn (..), outputColumns)
import SmartCsv.CsvFormat (CsvFormat (..), NumberDetection (..), escapeFormula, withDecimalSeparator)

-- | A cell's text, and whether it starts with text rather than a number or a
-- boolean (only text is escaped as a formula).
data Rendered = Rendered
  { field :: Csv.Field,
    startsWithText :: Bool
  }

-- | Convert one GraphQL response row into flat CSV fields, keyed by column (see
-- 'ColumnKey'; headers need not be unique).  Each top-level key in the JSON
-- object prints the columns 'outputColumns' gives it: usually one, or one per
-- entry of its config's @columns@.  Scalar values are used directly; nested
-- objects and arrays are resolved using each column's data path.  Arrays are
-- serialised by rendering every element and joining them with commas.  Numbers
-- use the format's decimal separator, and with 'escapeFormulas' a cell that
-- starts with text is escaped (see 'escapeFormula').
csvify :: CsvFormat -> ColumnConfig -> Text -> Aeson.Value -> Map ColumnKey Csv.Field
csvify csvFormat colConfig _ (Aeson.Object (Aeson.KeyMap.toMapText -> obj)) =
  Map.unions $ concatMap extractColumns (Map.toList obj)
  where
    withSeparator :: String -> String
    withSeparator = withDecimalSeparator csvFormat.decimalSeparator

    truncateScientific :: Int -> Scientific -> Scientific
    truncateScientific decimals sc =
      let factor = scientific 1 decimals
          truncated = truncate (sc * factor) :: Integer
       in scientific truncated (negate decimals)

    formatNumeric :: OutputColumn -> Scientific -> Csv.Field
    formatNumeric column scientificValue =
      case column.decimalPlaces of
        Just decimals ->
          Csv.toField $ withSeparator $ formatScientific Fixed (Just decimals) (truncateScientific decimals scientificValue)
        Nothing
          | truncateScientific 0 scientificValue == scientificValue -> Csv.toField (truncate scientificValue :: Integer)
          | otherwise -> Csv.toField $ withSeparator $ formatScientific Fixed Nothing scientificValue

    -- Text, or a number, boolean or nothing.
    textCell, otherCell :: Csv.Field -> Rendered
    textCell rendered = Rendered {field = rendered, startsWithText = True}
    otherCell rendered = Rendered {field = rendered, startsWithText = False}

    renderLeaf :: OutputColumn -> Aeson.Value -> Maybe Rendered
    renderLeaf column (Aeson.String t) =
      case column.decimalPlaces of
        Just _ ->
          case readMaybe (Text.unpack t) :: Maybe Scientific of
            Just sc -> Just (otherCell (formatNumeric column sc))
            Nothing -> Just (textCell (Csv.toField t))
        -- A number Hasura sent as a string keeps its own digits (the scale of the
        -- database column), only the decimal point changes.  When formulas are
        -- escaped, only a string that reads as a number and has no spaces or line
        -- breaks counts as one; anything else is text.  Without escaping it isn't
        -- parsed at all, so the default output stays as it always was.
        Nothing
          | column.numeric,
            not csvFormat.escapeFormulas || isPlainNumber t ->
              Just (otherCell (Csv.toField (withSeparator (Text.unpack t))))
          -- Without the schema, a plain number anywhere is left unescaped, as it
          -- is: it may be text, so its decimal point stays.
          | csvFormat.escapeFormulas,
            csvFormat.numberDetection == Heuristics,
            isPlainNumber t ->
              Just (otherCell (Csv.toField t))
          | otherwise -> Just (textCell (Csv.toField t))
    renderLeaf column (Aeson.Number sc) = Just (otherCell (formatNumeric column sc))
    renderLeaf _ (Aeson.Bool b) = Just (otherCell (if b then "True" else "False"))
    renderLeaf _ Aeson.Null = Just (otherCell mempty)
    renderLeaf _ (Aeson.Array _) = Nothing
    renderLeaf _ (Aeson.Object _) = Nothing

    -- An array of one item is that item.  Several items joined with commas are
    -- a list, not a number, even when the first one is a number: @-1, memo@.
    renderValue :: OutputColumn -> Aeson.Value -> Maybe Rendered
    renderValue column (Aeson.Array array) =
      let renderedItems = mapMaybe renderArrayItem (toList array)
       in Just
            Rendered
              { field = ByteString.Char8.intercalate ", " ((.field) <$> renderedItems),
                startsWithText = case renderedItems of
                  [] -> False
                  [item] -> item.startsWithText
                  _ -> True
              }
      where
        renderArrayItem Aeson.Null = Nothing
        renderArrayItem value = do
          rendered <- renderValue column value
          if ByteString.Char8.null rendered.field then Nothing else Just rendered
    renderValue column value = resolveValue column.dataPath value >>= renderLeaf column

    -- Spaces and line breaks are left out because the number parser skips them:
    -- a leading tab would otherwise reach the file unescaped.
    isPlainNumber :: Text -> Bool
    isPlainNumber t =
      not (Text.any isSpace t) && isJust (readMaybe (Text.unpack t) :: Maybe Scientific)

    cellField :: Rendered -> Csv.Field
    cellField rendered
      | csvFormat.escapeFormulas && rendered.startsWithText = escapeFormula rendered.field
      | otherwise = rendered.field

    extractColumns :: (Text, Aeson.Value) -> [Map ColumnKey Csv.Field]
    extractColumns (columnId, value) =
      [ Map.singleton column.key (cellField rendered)
      | column <- outputColumns colConfig columnId,
        Just rendered <- [renderValue column value]
      ]
csvify _ _ _ v = error ("csvify: expected a JSON object, but received: " <> show v)

-- | Follow a column's data path down to the scalar it prints.  An array resolves
-- through its first element; an object with a single key resolves to that key's
-- value once the path is used up.
resolveValue :: [Text] -> Aeson.Value -> Maybe Aeson.Value
resolveValue [] value@(Aeson.String _) = Just value
resolveValue [] value@(Aeson.Number _) = Just value
resolveValue [] value@(Aeson.Bool _) = Just value
resolveValue [] Aeson.Null = Just Aeson.Null
resolveValue [] (Aeson.Object obj') =
  case Aeson.KeyMap.toList obj' of
    [(_, value)] -> resolveValue [] value
    _ -> Nothing
resolveValue path (Aeson.Array array) = do
  value <- array Data.Vector.!? 0
  resolveValue path value
resolveValue (pathPart : rest) (Aeson.Object obj') = do
  value <- Aeson.KeyMap.lookup (Aeson.Key.fromText pathPart) obj'
  resolveValue rest value
resolveValue _ _ = Nothing

-- | The names (or aliases) a row of this selection has, in query order,
-- including those selected in inline fragments.  A name selected more than once
-- is one field of the response, so it is listed once, where it first appears.
-- A named fragment's fields are listed only once 'inlineNamedFragments' has put
-- them in the selection.
gatherSelectionNames :: Selection RAW -> [Text]
gatherSelectionNames = \case
  InlineFragment {} -> mempty
  Spread {} -> mempty
  Selection {selectionContent = SelectionSet selections} -> firstOfEach mempty (concatMap names (toList selections))
  sel@(Selection {}) -> pure (selectionOutputName sel)
  where
    names :: Selection RAW -> [Text]
    names = \case
      InlineFragment Fragment {fragmentSelection} -> concatMap names (toList fragmentSelection)
      Spread {} -> []
      sel@(Selection {}) -> [selectionOutputName sel]

    firstOfEach :: Set Text -> [Text] -> [Text]
    firstOfEach seen = \case
      [] -> []
      name : rest
        | name `Set.member` seen -> firstOfEach seen rest
        | otherwise -> name : firstOfEach (Set.insert name seen) rest

-- | Put each named fragment's selection where it is spread, as an inline
-- fragment on the same type, so that everything reading a selection sees the
-- fields a row has.  A fragment is put in once per object: its fields merge into
-- the same object however often it is spread there, so a later spread of it is
-- left as it is, as is a spread of a fragment the document doesn't define, or of
-- one inside itself (a cycle, which GraphQL forbids).  A spread left as it is
-- contributes no fields.  Fragments shared by other fragments are so expanded
-- once per object, not once per path to them.
inlineNamedFragments :: Fragments RAW -> Selection RAW -> Selection RAW
inlineNamedFragments fragments = snd . go mempty mempty
  where
    -- The fragments being expanded around this selection, and those already put
    -- in this object.
    go :: Set FragmentName -> Set FragmentName -> Selection RAW -> (Set FragmentName, Selection RAW)
    go enclosing inObject = \case
      sel@(Selection {selectionContent = SelectionSet selections}) ->
        (inObject, sel {selectionContent = SelectionSet (snd (mapAccumL (go enclosing) mempty selections))})
      sel@(Selection {}) -> (inObject, sel)
      InlineFragment fragment -> InlineFragment <$> expand enclosing inObject fragment
      spread@(Spread _ Ref {refName})
        | refName `Set.member` enclosing || refName `Set.member` inObject -> (inObject, spread)
        | otherwise -> case Morpheus.lookup refName fragments of
            Nothing -> (inObject, spread)
            Just fragment -> InlineFragment <$> expand (Set.insert refName enclosing) (Set.insert refName inObject) fragment

    expand :: Set FragmentName -> Set FragmentName -> Fragment RAW -> (Set FragmentName, Fragment RAW)
    expand enclosing inObject fragment =
      let (inObject', selections) = mapAccumL (go enclosing) inObject fragment.fragmentSelection
       in (inObject', fragment {fragmentSelection = selections})

selectionOutputName :: Selection RAW -> Text
selectionOutputName sel = maybe (unpackName sel.selectionName) unpackName sel.selectionAlias
