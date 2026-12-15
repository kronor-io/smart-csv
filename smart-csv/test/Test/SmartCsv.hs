module Test.SmartCsv (main) where

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Morpheus.Core (parseRequest)
import Data.Morpheus.Internal.Ext (Result (..))
import Data.Morpheus.Types.IO (GQLRequest (..))
import Data.Morpheus.Types.Internal.AST (ExecutableDocument (..), Fragment (..), Operation (..), RAW, Selection (..), SelectionContent (..))
import RIO.Text qualified as Text
import Data.Vector qualified as Vector
import SmartCsv.ColumnConfig (ColumnConfig, ColumnKey (..), ColumnSettings (..), defaultColumnSettings, parseColumnConfig)
-- OutputColumn's fields, for .header and .key: unqualified they would make record
-- updates of ColumnSettings ambiguous.
import RIO
import RIO.ByteString.Lazy qualified as LByteString
import RIO.List (headMaybe)
import RIO.Set qualified as Set
import SmartCsv.ColumnConfig qualified as ColumnConfig
import SmartCsv.CsvFormat (CsvFormat (..), DecimalSeparator (..), NumberDetection (..), defaultCsvFormat, escapeFormula)
import SmartCsv.ErrorHandling (ErrorAction (..), classifyCursorError, classifyHttpStatusError, classifyJsonDecodeError, classifyResponseError, classifyTokenClaimsError)
import SmartCsv.Flatten (csvify, gatherSelectionNames, inlineNamedFragments)
import SmartCsv.Notification (CompletionEmail (..), EnqueueMeta (..), defaultEnqueueMeta, mkCompletionEmail)
import SmartCsv.Pagination (CursorError (..), PaginationCursor (..), PaginationDirection (..), PaginationField (..), checkHasColumns, extractCursorValue, inferColumns, inferHeaders)
import SmartCsv.Query (DecodedResponsePage (..), GenericQuery (..), ResponseError (..), buildRequestBody, csvRowBytes, decodeResponseChunk, decodeResponsePage, decodeResponseRows, decodedResponsePageBytes, resolvePaginationFields, resolvePaginationKey)
import SmartCsv.Schema (SchemaTypes (..), introspectionRequestBody, markNumericColumns, numericColumns, parseIntrospectionResponse)
import SmartCsv.TokenClaims (HasuraRoleError (..), ParsedTokenClaims (..), TokenClaimsError (..), parseTokenClaims, selectHasuraRole)
import SmartCsv.Validation qualified as SmartCsvValidation
import Test.SmartCsv.Export qualified
import Test.SmartCsv.Xlsx (byHeader)
import Test.SmartCsv.Xlsx qualified
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "SmartCsv"
    [ testCase "csvify extracts nested values via configured data paths" testCsvify,
      testCase "gatherSelectionNames returns direct selected fields" testGatherSelectionNames,
      testCase "gatherSelectionNames includes inline fragments' fields, each name once" testGatherSelectionNamesInlineFragments,
      testCase "inlineNamedFragments puts named fragments' fields in the selection, and stops at a cycle" testInlineNamedFragments,
      testCase "inlineNamedFragments expands a shared fragment once per object, not once per path" testInlineSharedFragments,
      testCase "extractCursorValue skips a name selected for two different fields" testExtractCursorAmbiguousAlias,
      testCase "extractCursorValue reads an aliased pagination field" testExtractCursorWithAlias,
      testCase "extractCursorValue captures composite order cursor values" testExtractCursorCompositeOrder,
      testCase "extractCursorValue captures nested cursor values from raw rows" testExtractCursorValueNested,
      testCase "extractCursorValue renders an integral number without a decimal point" testExtractCursorValueIntegral,
      testCase "extractCursorValue keeps the fraction of a non-integral number" testExtractCursorValueFractional,
      testCase "extractCursorValue falls back to field name when no alias exists" testExtractCursorFallback,
      testCase "resolvePaginationKey uses default createdAt" testResolvePaginationKeyDefault,
      testCase "resolvePaginationFields uses orderBy when it matches pagination key" testResolvePaginationFieldsUsesOrderBy,
      testCase "resolvePaginationFields uses explicit nested orderBy" testResolvePaginationFieldsNestedOrderBy,
      testCase "buildRequestBody injects pagination variables" testBuildRequestBody,
      testCase "buildRequestBody injects lexicographic pagination conditions" testBuildRequestBodyComposite,
      testCase "buildRequestBody injects explicit orderBy" testBuildRequestBodyExplicitOrderBy,
      testCase "buildRequestBody injects nested pagination conditions" testBuildRequestBodyNested,
      testCase "decodeResponseRows extracts csv rows from graphql data" testDecodeResponseRows,
      testCase "decodeResponseChunk stops after reaching chunk target" testDecodeResponseChunk,
      testCase "decodeResponsePage streams rows into csv bytes" testDecodeResponsePage,
      testCase "decodeResponsePage returns top-level error" testDecodeResponsePageError,
      testCase "decodeResponseRows returns missing root error when root is absent" testDecodeResponseRowsMissingRoot,
      testCase "parseTokenClaims extracts expected optional fields" testParseTokenClaims,
      testCase "parseTokenClaims rejects non-object claims payload" testParseTokenClaimsInvalid,
      testCase "selectHasuraRole narrows the claims to an allowed role" testSelectHasuraRole,
      testCase "selectHasuraRole matches role claim names ignoring case" testSelectHasuraRoleClaimCase,
      testCase "selectHasuraRole rejects a role the token is not allowed" testSelectHasuraRoleNotAllowed,
      testCase "selectHasuraRole rejects claims without Hasura claims" testSelectHasuraRoleMissingClaims,
      testCase "selectHasuraRole rejects Hasura claims that are not an object" testSelectHasuraRoleClaimsNotObject,
      testCase "mkCompletionEmail with url uses download template" testCompletionEmailWithUrl,
      testCase "mkCompletionEmail without url uses no-data template" testCompletionEmailNoData,
      testCase "defaultEnqueueMeta preserves SendEmail constants" testDefaultEnqueueMeta,
      testCase "classifyResponseError with error message returns retryable action" testClassifyResponseErrorRetry,
      testCase "classifyResponseError with missing data returns non-retryable action" testClassifyResponseErrorMissingData,
      testCase "classifyResponseError with missing root returns non-retryable action" testClassifyResponseErrorMissingRoot,
      testCase "classifyCursorError with missing selection returns non-retryable action" testClassifyCursorErrorMissingColumn,
      testCase "classifyCursorError with missing value returns non-retryable action" testClassifyCursorErrorMissing,
      testCase "classifyTokenClaimsError returns non-retryable action" testClassifyTokenClaimsError,
      testCase "classifyJsonDecodeError returns retryable action" testClassifyJsonDecodeError,
      testCase "classifyHttpStatusError with server error returns retryable action" testClassifyHttpStatusErrorServerError,
      testCase "classifyHttpStatusError with throttling returns retryable action" testClassifyHttpStatusErrorThrottled,
      testCase "classifyHttpStatusError with client error returns non-retryable action" testClassifyHttpStatusErrorClientError,
      testCase "validateGraphqlQueryBody accepts valid query" testValidateGraphqlQueryBodyValid,
      testCase "validateGraphqlQueryBody rejects missing paginationCondition" testValidateGraphqlQueryBodyMissingPaginationCondition,
      testCase "validateGraphqlQueryBodyAndGetRootField returns root field name" testValidateGraphqlQueryBodyAndGetRootFieldValid,
      testCase "validateGraphqlQueryBodyAndGetRootField ignores root alias" testValidateGraphqlQueryBodyAndGetRootFieldAlias,
      testCase "validateGraphqlQueryBodyAndGetRootField rejects non-field root selection" testValidateGraphqlQueryBodyAndGetRootFieldRejectsNonFieldRoot,
      testCase "validateQueryVariables rejects invalid JSON" testValidateQueryVariablesInvalidJson,
      testCase "validateQueryVariables rejects non-object JSON" testValidateQueryVariablesNonObject,
      testCase "validateQueryVariables accepts valid JSON" testValidateQueryVariablesValid,
      testCase "parseColumnConfig converts JSON object to column config map" testParseColumnConfig,
      testCase "csvify with empty config auto-extracts scalar from single-key objects" testCsvifyPassThrough,
      testCase "csvify with empty config leaves multi-key objects blank" testCsvifyMultiKeyObject,
      testCase "csvify serializes arrays as comma-separated values" testCsvifyArrayValues,
      testCase "csvify ignores null values inside arrays" testCsvifyArrayIgnoresNulls,
      testCase "csvify ignores arrays of objects with only null selected fields" testCsvifyArrayObjectNullFields,
      testCase "csvify applies custom decimal places with comma decimals" testCsvifyCustomDecimalPlaces,
      testCase "csvify uses comma decimals when decimalPlaces is unset" testCsvifyNumericPreservesOriginal,
      testCase "csvify uses comma decimals for a numeric column sent as a string" testCsvifyNumericStringColumn,
      testCase "parseColumnConfig reads the entries of columns and ignores the field's own settings" testParseColumnConfigColumns,
      testCase "parseColumnConfig leaves out an entry whose columns is empty" testParseColumnConfigEmptyColumns,
      testCase "parseColumnConfig reads omit" testParseColumnConfigOmit,
      testCase "parseColumnConfig leaves out an omitted entry with another setting" testParseColumnConfigOmitWithSettings,
      testCase "csvify prints a field with columns as one column per entry" testCsvifyColumns,
      testCase "csvify prints each entry of columns like a column of its own" testCsvifyColumnsLikeOwnColumns,
      testCase "csvify applies columns to every element of an array" testCsvifyColumnsArray,
      testCase "csvRowBytes keeps each column's value when two share a header" testCsvRowBytesSharedHeader,
      testCase "csvify writes a decimal point with DecimalPoint" testCsvifyDecimalPoint,
      testCase "csvify leaves cells that look like formulas alone by default" testCsvifyNoEscapingByDefault,
      testCase "csvify escapes text cells that start like a formula" testCsvifyEscapesFormulas,
      testCase "csvify never escapes cells that start with a number" testCsvifyEscapingSkipsNumbers,
      testCase "csvify escapes a string that isn't a number in a numeric column" testCsvifyEscapesNonNumberInNumericColumn,
      testCase "csvify by heuristics leaves plain numbers unescaped in any column" testCsvifyHeuristicEscaping,
      testCase "csvify by introspection escapes a number in a text column" testCsvifyIntrospectionEscapesNumberInTextColumn,
      testCase "csvify by heuristics changes nothing without escaping" testCsvifyHeuristicsWithoutEscaping,
      testCase "csvify by heuristics still reads a decimalPlaces column as a number" testCsvifyHeuristicsDecimalPlaces,
      testCase "csvify escapes a numeric column's number that starts with a tab" testCsvifyEscapesTabbedNumber,
      testCase "csvify escapes a list that starts with a number" testCsvifyEscapesListStartingWithNumber,
      testCase "csvify by default changes the decimal point of any string in a numeric column" testCsvifyDefaultNumericColumnString,
      testCase "csvRowBytes quotes an escaped cell like any other" testCsvRowBytesEscapedQuoting,
      testCase "escapeFormula prefixes only cells that start with a formula character" testEscapeFormula,
      testCase "introspectionRequestBody is a valid GraphQL query" testIntrospectionRequestBodyParses,
      testCase "parseIntrospectionResponse keeps the named type of each field" testParseIntrospectionResponse,
      testCase "numericColumns finds the columns that print a numeric scalar, inline fragments' too" testNumericColumns,
      testCase "markNumericColumns flags configured and unconfigured columns" testMarkNumericColumns,
      testCase "numericColumns follows a data path through every selection of a name, in either order" testNumericColumnsMergedSelections,
      testCase "numericColumns looks a field up on its inline fragment's type" testNumericColumnsTypeCondition,
      testCase "numericColumns follows a data path into a nested inline fragment" testNumericColumnsNestedFragment,
      testCase "numericColumns descends into the one field every row has, beside a conditional one" testNumericColumnsConditionalChild,
      testCase "numericColumns checks each entry of columns on its own" testNumericColumnsEntries,
      testCase "markNumericColumns flags one entry of columns" testMarkNumericColumnsEntry,
      testCase "markNumericColumns flags several entries of one field" testMarkNumericColumnsEntries,
      testCase "inferHeaders with empty config returns alias ids" testInferHeadersPassThrough,
      testCase "inferHeaders with custom config renames aliased columns" testInferHeadersCustomConfig,
      testCase "inferHeaders puts the entries of columns in the field's place" testInferHeadersColumns,
      testCase "extractCursorValue returns error when pagination field is not selected" testExtractCursorMissingSelection,
      testCase "extractCursorValue reads the cursor whatever columns the file prints" testExtractCursorIgnoresColumns,
      testCase "an omitted field prints no column, and the cursor still reads it" testOmittedField,
      testCase "checkHasColumns refuses a file without columns" testCheckHasColumns,
      testCase "decodeResponseRows with empty config uses alias ids" testDecodeResponseRowsPassThrough,
      Test.SmartCsv.Xlsx.tests,
      Test.SmartCsv.Export.tests
    ]

testCsvify :: IO ()
testCsvify = do
  let row =
        Aeson.object
          [ ("payment_request_id", Aeson.String "wt_123"),
            ( "attempts",
              Aeson.Array
                ( Vector.fromList
                    [ Aeson.object
                        [("payment", Aeson.object [("cardType", Aeson.String "VISA")])]
                    ]
                )
            ),
            ( "customer",
              Aeson.object
                [ ("profile", Aeson.object [("email", Aeson.String "user@example.com"), ("name", Aeson.String "Ada")])
                ]
            )
          ]
      result = csvifyByHeader columnConfig "paymentRequests" row
  Map.lookup "Payment Request ID" result @?= Just "wt_123"
  Map.lookup "Card Type" result @?= Just "VISA"
  Map.lookup "Customer Email" result @?= Just "user@example.com"

testGatherSelectionNames :: IO ()
testGatherSelectionNames = do
  root <- parseRootSelection gqlQueryText
  gatherSelectionNames root
    @?= [ "payment_request_id",
          "placed_at",
          "customer",
          "attempts"
        ]

testGatherSelectionNamesInlineFragments :: IO ()
testGatherSelectionNamesInlineFragments = do
  root <- parseRootSelection "query { payments { id ... on payments { label: note id ... on payments { amount } } note ...Rest } } fragment Rest on payments { currency }"
  gatherSelectionNames root @?= ["id", "label", "amount", "note"]

testInlineNamedFragments :: IO ()
testInlineNamedFragments = do
  root <- parseInlinedRootSelection "query { payments { id ...Amounts } } fragment Amounts on payments { amount ...Rest } fragment Rest on payments { currency ...Amounts }"
  gatherSelectionNames root @?= ["id", "amount", "currency"]

-- | A layered graph of fragments, each spreading both of the next layer's: 2^16
-- paths to the last layer, which all land in the same object.
testInlineSharedFragments :: IO ()
testInlineSharedFragments = do
  let depth = 16 :: Int
      layer i = "fragment A" <> tshow i <> " on payments { ...A" <> tshow (i + 1) <> " ...B" <> tshow (i + 1) <> " } fragment B" <> tshow i <> " on payments { ...A" <> tshow (i + 1) <> " ...B" <> tshow (i + 1) <> " }"
      lastLayer = "fragment A" <> tshow depth <> " on payments { amount } fragment B" <> tshow depth <> " on payments { amount }"
  root <- parseInlinedRootSelection (Text.unwords (["query { payments { id ...A1 } }"] <> (layer <$> [1 .. depth - 1]) <> [lastLayer]))
  gatherSelectionNames root @?= ["id", "amount"]
  -- Each fragment the root reaches once: all but B1.
  inlineFragmentCount root @?= 2 * depth - 1
  where
    inlineFragmentCount :: Selection RAW -> Int
    inlineFragmentCount = \case
      Selection {selectionContent = SelectionSet selections} -> sum (inlineFragmentCount <$> toList selections)
      Selection {} -> 0
      InlineFragment Fragment {fragmentSelection} -> 1 + sum (inlineFragmentCount <$> toList fragmentSelection)
      Spread {} -> 0

-- | On a Refund, @k@ is its sequence, not its id: the cursor reads @id@.
testExtractCursorAmbiguousAlias :: IO ()
testExtractCursorAmbiguousAlias = do
  let byId = PaginationField "id" PaginationAsc :| []
      refund = Aeson.object [("k", Aeson.Number 90), ("id", Aeson.Number 2)]
  for_
    [ "query { payments { ...PaymentKey ... on Refund { k: sequence } id } } fragment PaymentKey on Payment { k: id }",
      "query { payments { ... on Payment { k: id } ... on Refund { k: sequence } id } }"
    ]
    \queryText -> do
      root <- parseInlinedRootSelection queryText
      extractCursorValue root byId refund @?= Right (PaginationCursor (Map.fromList [("id", "2")]))
  unambiguous <- parseInlinedRootSelection "query { payments { ...PaymentKey } } fragment PaymentKey on Payment { k: id }"
  extractCursorValue unambiguous byId (Aeson.object [("k", Aeson.Number 5)]) @?= Right (PaginationCursor (Map.fromList [("id", "5")]))

testExtractCursorWithAlias :: IO ()
testExtractCursorWithAlias = do
  root <- parseRootSelection gqlQueryText
  let row = Aeson.object [("placed_at", Aeson.String "2026-03-16T13:10:02Z")]
  extractCursorValue root singleFieldPaginationFields row
    @?= Right (PaginationCursor (Map.fromList [("createdAt", "2026-03-16T13:10:02Z")]))

testExtractCursorCompositeOrder :: IO ()
testExtractCursorCompositeOrder = do
  root <- parseRootSelection compositeCursorQueryText
  let row =
        Aeson.object
          [ ("createdAt", Aeson.String "2026-05-12T08:07:32.542661+02:00"),
            ("date", Aeson.String "2026-05-11"),
            ("transactionNo", Aeson.String "CST000000000016390")
          ]
  extractCursorValue root compositePaginationFields row
    @?= Right
      ( PaginationCursor
          ( Map.fromList
              [ ("createdAt", "2026-05-12T08:07:32.542661+02:00"),
                ("date", "2026-05-11"),
                ("transactionNo", "CST000000000016390")
              ]
          )
      )

testExtractCursorValueNested :: IO ()
testExtractCursorValueNested = do
  root <- parseRootSelection nestedCursorQueryText
  let row =
        Aeson.object
          [ ("payment_request_id", Aeson.String "wt_123"),
            ("customer", Aeson.object [("createdAt", Aeson.String "2026-03-16T13:10:02Z"), ("email", Aeson.String "ada@example.com")])
          ]
  extractCursorValue root (PaginationField "customer.createdAt" PaginationDesc :| []) row
    @?= Right (PaginationCursor (Map.fromList [("customer.createdAt", "2026-03-16T13:10:02Z")]))

-- Hasura sends an integer key as a JSON number, and the cursor value goes back to it
-- as the text of a comparison: "2160.0" fails with "invalid input syntax for type
-- integer" and the whole export dies.
testExtractCursorValueIntegral :: IO ()
testExtractCursorValueIntegral = do
  root <- parseRootSelection integralCursorQueryText
  let row = Aeson.object [("id", Aeson.Number 2160)]
  extractCursorValue root (PaginationField "id" PaginationDesc :| []) row
    @?= Right (PaginationCursor (Map.fromList [("id", "2160")]))

testExtractCursorValueFractional :: IO ()
testExtractCursorValueFractional = do
  root <- parseRootSelection integralCursorQueryText
  let row = Aeson.object [("id", Aeson.Number 1.5)]
  extractCursorValue root (PaginationField "id" PaginationDesc :| []) row
    @?= Right (PaginationCursor (Map.fromList [("id", "1.5")]))

testExtractCursorFallback :: IO ()
testExtractCursorFallback = do
  root <- parseRootSelection fallbackCursorQueryText
  let row = Aeson.object [("internalCursor", Aeson.String "cursor_001")]
  extractCursorValue root fallbackPaginationFields row
    @?= Right (PaginationCursor (Map.fromList [("internalCursor", "cursor_001")]))

testResolvePaginationKeyDefault :: IO ()
testResolvePaginationKeyDefault = do
  let gq = GenericQuery {paginationKey = Nothing, orderBy = Nothing, query = "query {}", variables = Aeson.object []}
  resolvePaginationKey gq @?= "createdAt"

testResolvePaginationFieldsUsesOrderBy :: IO ()
testResolvePaginationFieldsUsesOrderBy = do
  let gq =
        GenericQuery
          { paginationKey = Just "createdAt",
            orderBy = Nothing,
            query = "query {}",
            variables =
              Aeson.object
                [ ( "orderBy",
                    Aeson.Array
                      ( Vector.fromList
                          [ Aeson.object [("createdAt", Aeson.String "DESC")],
                            Aeson.object [("date", Aeson.String "DESC")],
                            Aeson.object [("transactionNo", Aeson.String "DESC")]
                          ]
                      )
                  )
                ]
          }
  resolvePaginationFields gq @?= compositePaginationFields

testResolvePaginationFieldsNestedOrderBy :: IO ()
testResolvePaginationFieldsNestedOrderBy = do
  let orderBy =
        Aeson.Array
          ( Vector.fromList
              [ Aeson.object [("customer", Aeson.object [("createdAt", Aeson.String "DESC")])],
                Aeson.object [("transactionNo", Aeson.String "DESC")]
              ]
          )
      gq =
        GenericQuery
          { paginationKey = Just "customer.createdAt",
            orderBy = Just orderBy,
            query = "query {}",
            variables = Aeson.object []
          }
  resolvePaginationFields gq @?= nestedPaginationFields

testBuildRequestBody :: IO ()
testBuildRequestBody = do
  let gq =
        GenericQuery
          { paginationKey = Just "createdAt",
            orderBy = Nothing,
            query = "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!) { paymentRequests { payment_request_id: waitToken } }",
            variables = Aeson.object [("existingVar", Aeson.String "kept")]
          }
      payload = buildRequestBody singleFieldPaginationFields 100 (Just (PaginationCursor (Map.fromList [("createdAt", "cursor_123")]))) gq
  case Aeson.eitherDecode payload of
    Left err -> assertFailure err
    Right (val :: Aeson.Value) -> do
      val
        @?= Aeson.object
          [ ("paginationKey", Aeson.String "createdAt"),
            ("query", Aeson.String gq.query),
            ( "variables",
              Aeson.object
                [ ("existingVar", Aeson.String "kept"),
                  ("rowLimit", Aeson.Number 100),
                  ("paginationCondition", Aeson.object [("createdAt", Aeson.object [("_lt", Aeson.String "cursor_123")])])
                ]
            )
          ]

testBuildRequestBodyComposite :: IO ()
testBuildRequestBodyComposite = do
  let gq =
        GenericQuery
          { paginationKey = Just "createdAt",
            orderBy = Nothing,
            query = "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!) { CashSettlement { createdAt date transactionNo } }",
            variables =
              Aeson.object
                [ ( "orderBy",
                    Aeson.Array
                      ( Vector.fromList
                          [ Aeson.object [("createdAt", Aeson.String "DESC")],
                            Aeson.object [("date", Aeson.String "DESC")],
                            Aeson.object [("transactionNo", Aeson.String "DESC")]
                          ]
                      )
                  )
                ]
          }
      payload =
        buildRequestBody
          compositePaginationFields
          250
          ( Just
              ( PaginationCursor
                  ( Map.fromList
                      [ ("createdAt", "2026-05-12T08:07:32.542661+02:00"),
                        ("date", "2026-05-11"),
                        ("transactionNo", "CST000000000016390")
                      ]
                  )
              )
          )
          gq
  case Aeson.eitherDecode payload of
    Left err -> assertFailure err
    Right (val :: Aeson.Value) ->
      val
        @?= Aeson.object
          [ ("paginationKey", Aeson.String "createdAt"),
            ("query", Aeson.String gq.query),
            ( "variables",
              Aeson.object
                [ ( "orderBy",
                    Aeson.Array
                      ( Vector.fromList
                          [ Aeson.object [("createdAt", Aeson.String "DESC")],
                            Aeson.object [("date", Aeson.String "DESC")],
                            Aeson.object [("transactionNo", Aeson.String "DESC")]
                          ]
                      )
                  ),
                  ("rowLimit", Aeson.Number 250),
                  ( "paginationCondition",
                    Aeson.object
                      [ ( "_or",
                          Aeson.toJSON
                            [ Aeson.object [("createdAt", Aeson.object [("_lt", Aeson.String "2026-05-12T08:07:32.542661+02:00")])],
                              Aeson.object
                                [ ( "_and",
                                    Aeson.toJSON
                                      [ Aeson.object [("createdAt", Aeson.object [("_eq", Aeson.String "2026-05-12T08:07:32.542661+02:00")])],
                                        Aeson.object
                                          [ ( "_or",
                                              Aeson.toJSON
                                                [ Aeson.object [("date", Aeson.object [("_lt", Aeson.String "2026-05-11")])],
                                                  Aeson.object
                                                    [ ( "_and",
                                                        Aeson.toJSON
                                                          [ Aeson.object [("date", Aeson.object [("_eq", Aeson.String "2026-05-11")])],
                                                            Aeson.object [("transactionNo", Aeson.object [("_lt", Aeson.String "CST000000000016390")])]
                                                          ]
                                                      )
                                                    ]
                                                ]
                                            )
                                          ]
                                      ]
                                  )
                                ]
                            ]
                        )
                      ]
                  )
                ]
            )
          ]

testBuildRequestBodyExplicitOrderBy :: IO ()
testBuildRequestBodyExplicitOrderBy = do
  let orderBy = Aeson.Array (Vector.fromList [Aeson.object [("createdAt", Aeson.String "DESC")]])
      gq =
        GenericQuery
          { paginationKey = Just "createdAt",
            orderBy = Just orderBy,
            query = "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!, $orderBy: [paymentRequests_order_by!]) { paymentRequests { payment_request_id: waitToken } }",
            variables = Aeson.object [("orderBy", Aeson.Array Vector.empty)]
          }
      payload = buildRequestBody singleFieldPaginationFields 100 Nothing gq
  case Aeson.eitherDecode payload of
    Left err -> assertFailure err
    Right (val :: Aeson.Value) ->
      val
        @?= Aeson.object
          [ ("paginationKey", Aeson.String "createdAt"),
            ("query", Aeson.String gq.query),
            ( "variables",
              Aeson.object
                [ ("orderBy", orderBy),
                  ("rowLimit", Aeson.Number 100),
                  ("paginationCondition", Aeson.object [])
                ]
            )
          ]

testBuildRequestBodyNested :: IO ()
testBuildRequestBodyNested = do
  let orderBy =
        Aeson.Array
          ( Vector.fromList
              [ Aeson.object [("customer", Aeson.object [("createdAt", Aeson.String "DESC")])],
                Aeson.object [("transactionNo", Aeson.String "DESC")]
              ]
          )
      gq =
        GenericQuery
          { paginationKey = Just "customer.createdAt",
            orderBy = Just orderBy,
            query = "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!, $orderBy: [paymentRequests_order_by!]) { paymentRequests { customer { createdAt } transactionNo } }",
            variables = Aeson.object []
          }
      payload =
        buildRequestBody
          nestedPaginationFields
          100
          ( Just
              ( PaginationCursor
                  ( Map.fromList
                      [ ("customer.createdAt", "2026-03-16T13:10:02Z"),
                        ("transactionNo", "tx_123")
                      ]
                  )
              )
          )
          gq
  case Aeson.eitherDecode payload of
    Left err -> assertFailure err
    Right (val :: Aeson.Value) ->
      val
        @?= Aeson.object
          [ ("paginationKey", Aeson.String "customer.createdAt"),
            ("query", Aeson.String gq.query),
            ( "variables",
              Aeson.object
                [ ("orderBy", orderBy),
                  ("rowLimit", Aeson.Number 100),
                  ( "paginationCondition",
                    Aeson.object
                      [ ( "_or",
                          Aeson.toJSON
                            [ Aeson.object [("customer", Aeson.object [("createdAt", Aeson.object [("_lt", Aeson.String "2026-03-16T13:10:02Z")])])],
                              Aeson.object
                                [ ( "_and",
                                    Aeson.toJSON
                                      [ Aeson.object [("customer", Aeson.object [("createdAt", Aeson.object [("_eq", Aeson.String "2026-03-16T13:10:02Z")])])],
                                        Aeson.object [("transactionNo", Aeson.object [("_lt", Aeson.String "tx_123")])]
                                      ]
                                  )
                                ]
                            ]
                        )
                      ]
                  )
                ]
            )
          ]

testDecodeResponseRows :: IO ()
testDecodeResponseRows = do
  let response =
        Aeson.object
          [ ( "data",
              Aeson.object
                [ ( "paymentRequests",
                    Aeson.Array
                      ( Vector.fromList
                          [ Aeson.object
                              [ ("payment_request_id", Aeson.String "wt_777"),
                                ("placed_at", Aeson.String "2026-03-16T14:22:00Z")
                              ]
                          ]
                      )
                  )
                ]
            )
          ]
  fmap (byHeader columnConfig) <$> decodeResponseRows defaultCsvFormat columnConfig "paymentRequests" paymentRequestKeys response
    @?= Right (Vector.fromList [Map.fromList [("Payment Request ID", "wt_777"), ("Placed At", "2026-03-16T14:22:00Z")]])

testDecodeResponsePage :: IO ()
testDecodeResponsePage = do
  let response =
        ByteString.Char8.pack
          "{\"data\":{\"paymentRequests\":[{\"payment_request_id\":\"wt_777\",\"placed_at\":\"2026-03-16T14:22:00Z\"},{\"payment_request_id\":\"wt_778\",\"placed_at\":\"2026-03-16T14:23:00Z\"}]}}"
  case decodeResponsePage defaultCsvFormat columnConfig "paymentRequests" paymentRequestKeys response of
    Left err -> assertFailure err
    Right (Left responseErr) -> assertFailure (show responseErr)
    Right (Right decodedPage) -> do
      decodedResponsePageBytes decodedPage @?= LByteString.fromStrict "wt_777,2026-03-16T14:22:00Z\r\nwt_778,2026-03-16T14:23:00Z\r\n"
      decodedPage.rowCount @?= 2
      byHeader columnConfig <$> decodedPage.lastRow @?= Just (Map.fromList [("Payment Request ID", "wt_778"), ("Placed At", "2026-03-16T14:23:00Z")])
      decodedPage.lastRawRow @?= Just (Aeson.object [("payment_request_id", Aeson.String "wt_778"), ("placed_at", Aeson.String "2026-03-16T14:23:00Z")])

testDecodeResponseChunk :: IO ()
testDecodeResponseChunk = do
  let response =
        ByteString.Char8.pack
          "{\"data\":{\"paymentRequests\":[{\"payment_request_id\":\"wt_777\",\"placed_at\":\"2026-03-16T14:22:00Z\"},{\"payment_request_id\":\"wt_778\",\"placed_at\":\"2026-03-16T14:23:00Z\"}]}}"
      firstRow = LByteString.fromStrict "wt_777,2026-03-16T14:22:00Z\r\n"
  case decodeResponseChunk (LByteString.length firstRow) defaultCsvFormat columnConfig "paymentRequests" paymentRequestKeys response of
    Left err -> assertFailure err
    Right (Left responseErr) -> assertFailure (show responseErr)
    Right (Right decodedPage) -> do
      decodedResponsePageBytes decodedPage @?= firstRow
      decodedPage.rowCount @?= 1
      byHeader columnConfig <$> decodedPage.lastRow @?= Just (Map.fromList [("Payment Request ID", "wt_777"), ("Placed At", "2026-03-16T14:22:00Z")])

testDecodeResponsePageError :: IO ()
testDecodeResponsePageError = do
  let response = ByteString.Char8.pack "{\"error\":\"transient upstream error\"}"
  case decodeResponsePage defaultCsvFormat columnConfig "paymentRequests" paymentRequestKeys response of
    Left err -> assertFailure err
    Right (Left responseErr) -> responseErr @?= ResponseContainsError "transient upstream error"
    Right (Right _) -> assertFailure "expected top-level response error"

testDecodeResponseRowsMissingRoot :: IO ()
testDecodeResponseRowsMissingRoot = do
  let response = Aeson.object [("data", Aeson.object [("otherRoot", Aeson.Array Vector.empty)])]
  decodeResponseRows defaultCsvFormat mempty "paymentRequests" mempty response @?= Left ResponseMissingRootData

testParseTokenClaims :: IO ()
testParseTokenClaims = do
  let claims =
        Aeson.object
          [ ("associated_email", Aeson.String "ops@kronor.io"),
            ("https://hasura.io/jwt/claims", Aeson.object [("x-hasura-role", Aeson.String "merchant")]),
            ("ttype", Aeson.String "portal"),
            ("tid", Aeson.String "token-123")
          ]
  parseTokenClaims claims
    @?= Right
      ParsedTokenClaims
        { associatedEmail = Just "ops@kronor.io",
          hasuraClaims = Just (Aeson.object [("x-hasura-role", Aeson.String "merchant")]),
          tokenType = Just "portal",
          tokenId = Just "token-123"
        }

testParseTokenClaimsInvalid :: IO ()
testParseTokenClaimsInvalid =
  parseTokenClaims Aeson.Null @?= Left TokenClaimsNotObject

hasuraRoleClaims :: Aeson.Value
hasuraRoleClaims =
  Aeson.object
    [ ("associated_email", Aeson.String "ops@kronor.io"),
      ( "https://hasura.io/jwt/claims",
        Aeson.object
          [ ("x-hasura-default-role", Aeson.String "accountant_query"),
            ("x-hasura-allowed-roles", Aeson.toJSON ["accountant_query", "po_manager_query" :: Text]),
            ("x-hasura-user-id", Aeson.String "7")
          ]
      )
    ]

testSelectHasuraRole :: IO ()
testSelectHasuraRole =
  selectHasuraRole "po_manager_query" hasuraRoleClaims
    @?= Right
      ( Aeson.object
          [ ("associated_email", Aeson.String "ops@kronor.io"),
            ( "https://hasura.io/jwt/claims",
              Aeson.object
                [ ("x-hasura-default-role", Aeson.String "po_manager_query"),
                  ("x-hasura-allowed-roles", Aeson.toJSON ["po_manager_query" :: Text]),
                  ("x-hasura-user-id", Aeson.String "7")
                ]
            )
          ]
      )

testSelectHasuraRoleClaimCase :: IO ()
testSelectHasuraRoleClaimCase =
  selectHasuraRole "po_manager_query" (hasuraClaimsWith [("X-Hasura-Default-Role", Aeson.String "accountant_query"), ("X-Hasura-Allowed-Roles", Aeson.toJSON ["accountant_query", "po_manager_query" :: Text])])
    @?= Right (hasuraClaimsWith [("x-hasura-default-role", Aeson.String "po_manager_query"), ("x-hasura-allowed-roles", Aeson.toJSON ["po_manager_query" :: Text])])
  where
    hasuraClaimsWith fields = Aeson.object [("https://hasura.io/jwt/claims", Aeson.object fields)]

testSelectHasuraRoleClaimsNotObject :: IO ()
testSelectHasuraRoleClaimsNotObject =
  selectHasuraRole "po_manager_query" (Aeson.object [("https://hasura.io/jwt/claims", Aeson.String "{\"x-hasura-allowed-roles\":[\"po_manager_query\"]}")])
    @?= Left HasuraClaimsNotObject

testSelectHasuraRoleNotAllowed :: IO ()
testSelectHasuraRoleNotAllowed =
  selectHasuraRole "admin" hasuraRoleClaims @?= Left HasuraRoleNotAllowed

testSelectHasuraRoleMissingClaims :: IO ()
testSelectHasuraRoleMissingClaims =
  selectHasuraRole "po_manager_query" (Aeson.object [("associated_email", Aeson.String "ops@kronor.io")])
    @?= Left HasuraClaimsMissing

testCompletionEmailWithUrl :: IO ()
testCompletionEmailWithUrl =
  mkCompletionEmail "CSV" (Just "https://signed.example.com/report.csv")
    @?= CompletionEmail
      { subject = "Your CSV file is ready for download",
        htmlBody =
          "<html>\n"
            <> "  <body>\n"
            <> "    <p>Your requested CSV file is ready for download:</p>\n"
            <> "    <a href=\"https://signed.example.com/report.csv\">Download CSV</a>\n"
            <> "  </body>\n"
            <> "</html>\n"
      }

testCompletionEmailNoData :: IO ()
testCompletionEmailNoData =
  mkCompletionEmail "CSV" Nothing
    @?= CompletionEmail
      { subject = "Your CSV file contained no data",
        htmlBody =
          "<html>\n"
            <> "  <body>\n"
            <> "    <p>Your requested CSV file was not produced because it contained no data.</p>\n"
            <> "  </body>\n"
            <> "</html>\n"
      }

testDefaultEnqueueMeta :: IO ()
testDefaultEnqueueMeta =
  defaultEnqueueMeta
    @?= EnqueueMeta
      { tag = "SendEmail",
        caller = "worker_sendCsvDoneEmail",
        requestId = "portal_sendEmailNoReply",
        priority = 5000
      }

parseRootSelection :: Text -> IO (Selection RAW)
parseRootSelection q =
  case parseRequest (GQLRequest {query = q, operationName = Nothing, variables = Nothing}) of
    Failure errs -> assertFailure ("query parse failed: " <> show errs) >> error "unreachable"
    Success executableDocument _warnings ->
      case headMaybe (toList executableDocument.operation.operationSelection) of
        Nothing -> assertFailure "empty selection set" >> error "unreachable"
        Just root -> pure root

-- | 'parseRootSelection' with the document's named fragments inlined, as the
-- engine does.
parseInlinedRootSelection :: Text -> IO (Selection RAW)
parseInlinedRootSelection q =
  case parseRequest (GQLRequest {query = q, operationName = Nothing, variables = Nothing}) of
    Failure errs -> assertFailure ("query parse failed: " <> show errs) >> error "unreachable"
    Success executableDocument _warnings ->
      case headMaybe (toList executableDocument.operation.operationSelection) of
        Nothing -> assertFailure "empty selection set" >> error "unreachable"
        Just root -> pure (inlineNamedFragments executableDocument.fragments root)

-- | Sample column config used across several tests.
columnConfig :: ColumnConfig
columnConfig =
  Map.fromList
    [ ("payment_request_id", ColumnSettings Nothing (Just "Payment Request ID") Nothing False Nothing False),
      ("transaction_id", ColumnSettings Nothing (Just "Transaction ID") Nothing False Nothing False),
      ("merchant_id", ColumnSettings Nothing (Just "Merchant ID") Nothing False Nothing False),
      ("placed_at", ColumnSettings Nothing (Just "Placed At") Nothing False Nothing False),
      ("reference", ColumnSettings Nothing (Just "Reference") Nothing False Nothing False),
      ("payment_method", ColumnSettings Nothing (Just "Payment Method") Nothing False Nothing False),
      ("attempts", ColumnSettings Nothing (Just "Card Type") (Just "payment.cardType") False Nothing False),
      ("customer", ColumnSettings Nothing (Just "Customer Email") (Just "profile.email") False Nothing False),
      ("latest_status", ColumnSettings Nothing (Just "Latest Status") Nothing False Nothing False),
      ("currency", ColumnSettings Nothing (Just "Currency") Nothing False Nothing False),
      ("amount", ColumnSettings Nothing (Just "Amount") Nothing False Nothing False)
    ]

gqlQueryText :: Text
gqlQueryText =
  "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!) { \
  \  paymentRequests(limit: $rowLimit, where: $paginationCondition) { \
  \    payment_request_id: waitToken \
  \    placed_at: createdAt \
  \    customer { profile { email name } } \
  \    attempts { payment { cardType } } \
  \  } \
  \}"

aliasedRootQueryText :: Text
aliasedRootQueryText =
  "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!) { \
  \  journalEntries: paymentRequests(limit: $rowLimit, where: $paginationCondition) { \
  \    payment_request_id: waitToken \
  \  } \
  \}"

fragmentOnlyRootQueryText :: Text
fragmentOnlyRootQueryText =
  "query ($rowLimit: Int!, $paginationCondition: paymentRequests_bool_exp!) { \
  \  ...RootFields \
  \} \
  \fragment RootFields on query_root { \
  \  paymentRequests(limit: $rowLimit, where: $paginationCondition) { \
  \    payment_request_id: waitToken \
  \  } \
  \}"

fallbackCursorQueryText :: Text
fallbackCursorQueryText =
  "query { orders { internalCursor } }"

missingCursorQueryText :: Text
missingCursorQueryText =
  "query { paymentRequests { payment_request_id: waitToken } }"

compositeCursorQueryText :: Text
compositeCursorQueryText =
  "query { CashSettlement { transactionNo date createdAt } }"

integralCursorQueryText :: Text
integralCursorQueryText =
  "query { transfers { id } }"

nestedCursorQueryText :: Text
nestedCursorQueryText =
  "query { paymentRequests { payment_request_id: waitToken customer { createdAt } } }"

singleFieldPaginationFields :: NonEmpty PaginationField
singleFieldPaginationFields = PaginationField "createdAt" PaginationDesc :| []

fallbackPaginationFields :: NonEmpty PaginationField
fallbackPaginationFields = PaginationField "internalCursor" PaginationDesc :| []

compositePaginationFields :: NonEmpty PaginationField
compositePaginationFields =
  PaginationField "createdAt" PaginationDesc
    :| [PaginationField "date" PaginationDesc, PaginationField "transactionNo" PaginationDesc]

nestedPaginationFields :: NonEmpty PaginationField
nestedPaginationFields =
  PaginationField "customer.createdAt" PaginationDesc
    :| [PaginationField "transactionNo" PaginationDesc]

testClassifyResponseErrorRetry :: IO ()
testClassifyResponseErrorRetry =
  classifyResponseError (ResponseContainsError "Field not found: customer")
    @?= Retry "Field not found: customer"

testClassifyResponseErrorMissingData :: IO ()
testClassifyResponseErrorMissingData =
  classifyResponseError ResponseMissingData
    @?= Giveup "GraphQL response does not contain data."

testClassifyResponseErrorMissingRoot :: IO ()
testClassifyResponseErrorMissingRoot =
  classifyResponseError ResponseMissingRootData
    @?= Giveup "GraphQL response does not contain expected root query data."

testClassifyCursorErrorMissingColumn :: IO ()
testClassifyCursorErrorMissingColumn =
  classifyCursorError (CursorColumnMissing "createdAt")
    @?= Giveup "GraphQL query does not select pagination field: createdAt"

testClassifyCursorErrorMissing :: IO ()
testClassifyCursorErrorMissing =
  classifyCursorError (CursorValueMissing "Placed At")
    @?= Giveup "GraphQL response is missing the pagination cursor column: Placed At"

testClassifyTokenClaimsError :: IO ()
testClassifyTokenClaimsError =
  classifyTokenClaimsError TokenClaimsNotObject
    @?= Giveup "Token claims are not in a valid json format."

testClassifyJsonDecodeError :: IO ()
testClassifyJsonDecodeError =
  classifyJsonDecodeError "trailing junk"
    @?= Retry "trailing junk"

testClassifyHttpStatusErrorServerError :: IO ()
testClassifyHttpStatusErrorServerError =
  classifyHttpStatusError 502
    @?= Retry "GraphQL request failed with HTTP status: 502"

testClassifyHttpStatusErrorThrottled :: IO ()
testClassifyHttpStatusErrorThrottled =
  classifyHttpStatusError 429
    @?= Retry "GraphQL request failed with HTTP status: 429"

testClassifyHttpStatusErrorClientError :: IO ()
testClassifyHttpStatusErrorClientError =
  classifyHttpStatusError 401
    @?= Giveup "GraphQL request failed with HTTP status: 401"

testValidateGraphqlQueryBodyValid :: IO ()
testValidateGraphqlQueryBodyValid =
  SmartCsvValidation.validateGraphqlQueryBody gqlQueryText @?= Right ()

testValidateGraphqlQueryBodyMissingPaginationCondition :: IO ()
testValidateGraphqlQueryBodyMissingPaginationCondition =
  SmartCsvValidation.validateGraphqlQueryBody "query ($rowLimit: Int!) { paymentRequests(limit: $rowLimit) { payment_request_id: waitToken } }"
    @?= Left (pure "The query must define a paginationCondition variable.")

testValidateGraphqlQueryBodyAndGetRootFieldValid :: IO ()
testValidateGraphqlQueryBodyAndGetRootFieldValid =
  SmartCsvValidation.validateGraphqlQueryBodyAndGetRootField gqlQueryText
    @?= Right "paymentRequests"

testValidateGraphqlQueryBodyAndGetRootFieldAlias :: IO ()
testValidateGraphqlQueryBodyAndGetRootFieldAlias =
  SmartCsvValidation.validateGraphqlQueryBodyAndGetRootField aliasedRootQueryText
    @?= Right "paymentRequests"

testValidateGraphqlQueryBodyAndGetRootFieldRejectsNonFieldRoot :: IO ()
testValidateGraphqlQueryBodyAndGetRootFieldRejectsNonFieldRoot =
  SmartCsvValidation.validateGraphqlQueryBodyAndGetRootField fragmentOnlyRootQueryText
    @?= Left (pure "The query root must be a field selection.")

testValidateQueryVariablesInvalidJson :: IO ()
testValidateQueryVariablesInvalidJson =
  SmartCsvValidation.validateQueryVariables "not valid json"
    @?= Left "Invalid JSON"

testValidateQueryVariablesNonObject :: IO ()
testValidateQueryVariablesNonObject =
  SmartCsvValidation.validateQueryVariables "[1,2,3]"
    @?= Left "Query variables must be a JSON object"

testValidateQueryVariablesValid :: IO ()
testValidateQueryVariablesValid =
  case SmartCsvValidation.validateQueryVariables "{\"conditions\":{\"createdAt\":{\"_gte\":\"2026-03-01T00:00:00Z\",\"_lt\":\"2026-03-15T00:00:00Z\"}}}" of
    Left err -> assertFailure (show err)
    Right _ -> pure ()

testParseColumnConfig :: IO ()
testParseColumnConfig = do
  let json =
        Aeson.object
          [ ( "field_a",
              Aeson.object
                [ ("header", Aeson.String "Column A"),
                  ("decimalPlaces", Aeson.toJSON (3 :: Int)),
                  ("dataPath", Aeson.String "customer.email")
                ]
            ),
            ("field_b", Aeson.object [])
          ]
  parseColumnConfig json
    @?= Map.fromList
      [ ("field_a", ColumnSettings (Just 3) (Just "Column A") (Just "customer.email") False Nothing False),
        ("field_b", ColumnSettings Nothing Nothing Nothing False Nothing False)
      ]
  parseColumnConfig Aeson.Null @?= Map.empty

testParseColumnConfigOmit :: IO ()
testParseColumnConfigOmit =
  parseColumnConfig
    ( Aeson.object
        [ ("id", Aeson.object [("omit", Aeson.Bool True)]),
          ("note", Aeson.object [("omit", Aeson.Bool False), ("header", Aeson.String "Note")])
        ]
    )
    @?= Map.fromList
      [ ("id", defaultColumnSettings {omit = True}),
        ("note", defaultColumnSettings {header = Just "Note"})
      ]

-- Refused rather than one of them silently winning: the field prints as if it
-- had no entry.
testParseColumnConfigOmitWithSettings :: IO ()
testParseColumnConfigOmitWithSettings =
  parseColumnConfig
    ( Aeson.object
        [ ("id", Aeson.object [("omit", Aeson.Bool True), ("header", Aeson.String "Id")]),
          ("customer", Aeson.object [("omit", Aeson.Bool True), ("columns", Aeson.toJSON [Aeson.object [("dataPath", Aeson.String "email")]])])
        ]
    )
    @?= Map.empty

testCsvifyPassThrough :: IO ()
testCsvifyPassThrough = do
  let row =
        Aeson.object
          [ ("payment_request_id", Aeson.String "wt_123"),
            ("customer", Aeson.object [("profile", Aeson.object [("email", Aeson.String "user@example.com")])]),
            ("tags", Aeson.Array (Vector.fromList [Aeson.object [("label", Aeson.String "vip")]]))
          ]
      result = csvifyByHeader mempty "orders" row
  Map.lookup "payment_request_id" result @?= Just "wt_123"
  Map.lookup "customer" result @?= Just "user@example.com"
  Map.lookup "tags" result @?= Just "vip"

testCsvifyMultiKeyObject :: IO ()
testCsvifyMultiKeyObject = do
  let row =
        Aeson.object
          [ ("customer", Aeson.object [("email", Aeson.String "user@example.com"), ("name", Aeson.String "Ada")]) ]
      result = csvifyByHeader mempty "orders" row
  Map.lookup "customer" result @?= Nothing

testCsvifyArrayValues :: IO ()
testCsvifyArrayValues = do
  let config =
        Map.fromList
          [ ("amounts", ColumnSettings (Just 1) (Just "Amounts") Nothing False Nothing False),
            ("attempts", ColumnSettings Nothing (Just "Card Types") (Just "payment.cardType") False Nothing False)
          ]
      row =
        Aeson.object
          [ ("amounts", Aeson.Array (Vector.fromList [Aeson.Number 12.34, Aeson.Number 56.78])),
            ( "attempts",
              Aeson.Array
                ( Vector.fromList
                    [ Aeson.object [("payment", Aeson.object [("cardType", Aeson.String "VISA")])],
                      Aeson.object [("payment", Aeson.object [("cardType", Aeson.String "MASTERCARD")])]
                    ]
                )
            )
          ]
      result = csvifyByHeader config "orders" row
  Map.lookup "Amounts" result @?= Just "12,3, 56,7"
  Map.lookup "Card Types" result @?= Just "VISA, MASTERCARD"

testCsvifyArrayIgnoresNulls :: IO ()
testCsvifyArrayIgnoresNulls = do
  let config =
        Map.fromList
          [ ("amounts", ColumnSettings (Just 1) (Just "Amounts") Nothing False Nothing False),
            ("attempts", ColumnSettings Nothing (Just "Card Types") (Just "payment.cardType") False Nothing False)
          ]
      row =
        Aeson.object
          [ ("amounts", Aeson.Array (Vector.fromList [Aeson.Null, Aeson.Number 12.34, Aeson.Null, Aeson.Number 56.78])),
            ( "attempts",
              Aeson.Array
                ( Vector.fromList
                    [ Aeson.Null,
                      Aeson.object [("payment", Aeson.object [("cardType", Aeson.String "VISA")])],
                      Aeson.Null,
                      Aeson.object [("payment", Aeson.object [("cardType", Aeson.String "MASTERCARD")])]
                    ]
                )
            )
          ]
      result = csvifyByHeader config "orders" row
  Map.lookup "Amounts" result @?= Just "12,3, 56,7"
  Map.lookup "Card Types" result @?= Just "VISA, MASTERCARD"

testCsvifyArrayObjectNullFields :: IO ()
testCsvifyArrayObjectNullFields = do
  let config =
        Map.fromList
          [("attempts", ColumnSettings Nothing (Just "Card Types") (Just "payment.cardType") False Nothing False)]
      row =
        Aeson.object
          [ ( "attempts",
              Aeson.Array
                ( Vector.fromList
                    [ Aeson.object [("payment", Aeson.object [("cardType", Aeson.Null)])],
                      Aeson.object [("payment", Aeson.object [("cardType", Aeson.Null)])],
                      Aeson.object [("payment", Aeson.object [("cardType", Aeson.Null)])]
                    ]
                )
            )
          ]
      result = csvifyByHeader config "orders" row
  Map.lookup "Card Types" result @?= Just ""

testCsvifyCustomDecimalPlaces :: IO ()
testCsvifyCustomDecimalPlaces = do
  let config =
        Map.fromList
          [ ("amount", ColumnSettings (Just 3) (Just "Amount") Nothing False Nothing False),
            ("exchange_rate", ColumnSettings (Just 4) (Just "Rate") Nothing False Nothing False)
          ]
      row =
        Aeson.object
          [ ("amount", Aeson.Number 12.3456),
            ("exchange_rate", Aeson.String "1.23456")
          ]
      result = csvifyByHeader config "orders" row
  Map.lookup "Amount" result @?= Just "12,345"
  Map.lookup "Rate" result @?= Just "1,2345"

-- | An entry of @columns@: header, data path, decimal places.
-- | 'csvify' by header, for assertions that read like the file (see 'byHeader').
csvifyByHeader :: ColumnConfig -> Text -> Aeson.Value -> Map Text ByteString
csvifyByHeader = csvifyByHeaderWith defaultCsvFormat

csvifyByHeaderWith :: CsvFormat -> ColumnConfig -> Text -> Aeson.Value -> Map Text ByteString
csvifyByHeaderWith csvFormat config root row = byHeader config (csvify csvFormat config root row)

escaping :: CsvFormat
escaping = defaultCsvFormat {escapeFormulas = True}

testCsvifyDecimalPoint :: IO ()
testCsvifyDecimalPoint = do
  let config =
        Map.fromList
          [ ("amount", ColumnSettings (Just 3) Nothing Nothing False Nothing False),
            ("rate", ColumnSettings (Just 4) Nothing Nothing False Nothing False),
            ("balance", ColumnSettings Nothing Nothing Nothing True Nothing False)
          ]
      row =
        Aeson.object
          [ ("amount", Aeson.Number 12.3456),
            ("rate", Aeson.String "1.23456"),
            ("balance", Aeson.String "5.25"),
            ("price", Aeson.Number 0.5),
            ("count", Aeson.Number 7),
            ("amounts", Aeson.toJSON [Aeson.Number 1.5, Aeson.Number 2.25])
          ]
  csvifyByHeaderWith defaultCsvFormat {decimalSeparator = DecimalPoint} config "orders" row
    @?= Map.fromList
      [ ("amount", "12.345"),
        ("rate", "1.2345"),
        ("balance", "5.25"),
        ("price", "0.5"),
        ("count", "7"),
        ("amounts", "1.5, 2.25")
      ]

testCsvifyNoEscapingByDefault :: IO ()
testCsvifyNoEscapingByDefault =
  csvifyByHeader mempty "orders" (Aeson.object [("memo", Aeson.String "=SUM(A1:A9)")])
    @?= Map.fromList [("memo", "=SUM(A1:A9)")]

testCsvifyEscapesFormulas :: IO ()
testCsvifyEscapesFormulas = do
  let row =
        Aeson.object
          [ ("equals", Aeson.String "=SUM(A1:A9)"),
            ("plus", Aeson.String "+46 70 123"),
            ("minus", Aeson.String "-reference"),
            ("at", Aeson.String "@user"),
            ("tab", Aeson.String "\tindented"),
            ("carriageReturn", Aeson.String "\rline"),
            ("lineFeed", Aeson.String "\n=1+1"),
            ("fullWidth", Aeson.String "＝1+1"),
            ("plain", Aeson.String "a = b"),
            ("empty", Aeson.String ""),
            ("tags", Aeson.toJSON [Aeson.String "=x", Aeson.String "=y"])
          ]
  csvifyByHeaderWith escaping mempty "orders" row
    @?= Map.fromList
      [ ("equals", "'=SUM(A1:A9)"),
        ("plus", "'+46 70 123"),
        ("minus", "'-reference"),
        ("at", "'@user"),
        ("tab", "'\tindented"),
        ("carriageReturn", "'\rline"),
        ("lineFeed", "'\n=1+1"),
        ("fullWidth", encodeUtf8 "'＝1+1"),
        ("plain", "a = b"),
        ("empty", ""),
        -- Only the start of a cell makes it a formula.
        ("tags", "'=x, =y")
      ]

testCsvifyEscapingSkipsNumbers :: IO ()
testCsvifyEscapingSkipsNumbers = do
  let config =
        Map.fromList
          [ ("balance", ColumnSettings Nothing Nothing Nothing True Nothing False),
            ("fee", ColumnSettings (Just 2) Nothing Nothing False Nothing False)
          ]
      row =
        Aeson.object
          [ ("amount", Aeson.Number (-5)),
            ("balance", Aeson.String "-5.25"),
            ("fee", Aeson.String "-1.5"),
            ("refunds", Aeson.toJSON [Aeson.Number (-1)]),
            ("approved", Aeson.Bool True)
          ]
  csvifyByHeaderWith escaping config "orders" row
    @?= Map.fromList
      [ ("amount", "-5"),
        ("balance", "-5,25"),
        ("fee", "-1,50"),
        ("refunds", "-1"),
        ("approved", "True")
      ]

-- | Without the schema, a string that reads as a plain number is left alone
-- wherever it is, and keeps its decimal point; anything else is text.
testCsvifyHeuristicEscaping :: IO ()
testCsvifyHeuristicEscaping = do
  let row =
        Aeson.object
          [ ("refund", Aeson.String "-500"),
            ("rate", Aeson.String "-1.5"),
            ("exponent", Aeson.String "-1e3"),
            ("tabbed", Aeson.String "\t-5"),
            ("spaced", Aeson.String "-5 "),
            ("sum", Aeson.String "-1+1"),
            ("formula", Aeson.String "=1+1"),
            ("refunds", Aeson.toJSON [Aeson.String "-1"]),
            ("several", Aeson.toJSON [Aeson.String "-1", Aeson.String "2"])
          ]
  csvifyByHeaderWith escaping {numberDetection = Heuristics} mempty "orders" row
    @?= Map.fromList
      [ ("refund", "-500"),
        ("rate", "-1.5"),
        ("exponent", "-1e3"),
        ("tabbed", "'\t-5"),
        ("spaced", "'-5 "),
        ("sum", "'-1+1"),
        ("formula", "'=1+1"),
        ("refunds", "-1"),
        ("several", "'-1, 2")
      ]

-- | Introspection knows which columns print numbers: elsewhere a number is text.
testCsvifyIntrospectionEscapesNumberInTextColumn :: IO ()
testCsvifyIntrospectionEscapesNumberInTextColumn =
  csvifyByHeaderWith escaping mempty "orders" (Aeson.object [("reference", Aeson.String "-500")])
    @?= Map.fromList [("reference", "'-500")]

-- | Heuristics only matter for escaping: without it a string is written as it is.
testCsvifyHeuristicsWithoutEscaping :: IO ()
testCsvifyHeuristicsWithoutEscaping =
  csvifyByHeaderWith defaultCsvFormat {numberDetection = Heuristics} mempty "orders" (Aeson.object [("rate", Aeson.String "-1.5"), ("memo", Aeson.String "=1")])
    @?= Map.fromList [("rate", "-1.5"), ("memo", "=1")]

-- | A column with decimalPlaces is a number column whatever the setting.
testCsvifyHeuristicsDecimalPlaces :: IO ()
testCsvifyHeuristicsDecimalPlaces = do
  let config = Map.fromList [("fee", ColumnSettings (Just 2) Nothing Nothing False Nothing False)]
  csvifyByHeaderWith escaping {numberDetection = Heuristics} config "orders" (Aeson.object [("fee", Aeson.String "-1.5"), ("rate", Aeson.String "-1.5")])
    @?= Map.fromList [("fee", "-1,50"), ("rate", "-1.5")]

testCsvifyEscapesNonNumberInNumericColumn :: IO ()
testCsvifyEscapesNonNumberInNumericColumn = do
  let config = Map.fromList [("balance", ColumnSettings Nothing Nothing Nothing True Nothing False)]
  csvifyByHeaderWith escaping config "orders" (Aeson.object [("balance", Aeson.String "=1.5+1")])
    @?= Map.fromList [("balance", "'=1.5+1")]

testCsvifyEscapesTabbedNumber :: IO ()
testCsvifyEscapesTabbedNumber = do
  let config = Map.fromList [("balance", ColumnSettings Nothing Nothing Nothing True Nothing False)]
  csvifyByHeaderWith escaping config "orders" (Aeson.object [("balance", Aeson.String "\t5.25")])
    @?= Map.fromList [("balance", "'\t5.25")]

testCsvifyEscapesListStartingWithNumber :: IO ()
testCsvifyEscapesListStartingWithNumber =
  csvifyByHeaderWith escaping mempty "orders" row
    @?= Map.fromList [("notes", "'-1, memo"), ("amounts", "'-1, 2")]
  where
    row =
      Aeson.object
        [ ("notes", Aeson.toJSON [Aeson.Number (-1), Aeson.String "memo"]),
          ("amounts", Aeson.toJSON [Aeson.Number (-1), Aeson.Number 2])
        ]

-- | Without escaping, a numeric column's string isn't parsed: its decimal points
-- become commas, as they always have.
testCsvifyDefaultNumericColumnString :: IO ()
testCsvifyDefaultNumericColumnString = do
  let config = Map.fromList [("balance", ColumnSettings Nothing Nothing Nothing True Nothing False)]
  csvifyByHeader config "orders" (Aeson.object [("balance", Aeson.String "N.A.")])
    @?= Map.fromList [("balance", "N,A,")]

testCsvRowBytesEscapedQuoting :: IO ()
testCsvRowBytesEscapedQuoting =
  csvRowBytes escaping mempty "orders" (Vector.fromList [ColumnKey "link" Nothing]) row
    @?= "\"'=HYPERLINK(\"\"https://example.com\"\",\"\"x\"\")\"\r\n"
  where
    row = Aeson.object [("link", Aeson.String "=HYPERLINK(\"https://example.com\",\"x\")")]

testEscapeFormula :: IO ()
testEscapeFormula = do
  escapeFormula "=1+1" @?= "'=1+1"
  escapeFormula "@SUM(A1)" @?= "'@SUM(A1)"
  escapeFormula "\n=1" @?= "'\n=1"
  escapeFormula (encodeUtf8 "＠SUM(A1)") @?= encodeUtf8 "'＠SUM(A1)"
  escapeFormula (encodeUtf8 "－1") @?= encodeUtf8 "'－1"
  escapeFormula (encodeUtf8 "Ｓ1") @?= encodeUtf8 "Ｓ1"
  escapeFormula "1+1" @?= "1+1"
  escapeFormula " =1" @?= " =1"
  escapeFormula "" @?= ""

paymentRequestKeys :: Vector ColumnKey
paymentRequestKeys = Vector.fromList [ColumnKey "payment_request_id" Nothing, ColumnKey "placed_at" Nothing]

columnEntry :: Maybe Text -> Text -> Maybe Int -> ColumnSettings
columnEntry header dataPath decimals = ColumnSettings decimals header (Just dataPath) False Nothing False

-- | A field printed as the given entries.
fieldWithColumns :: [ColumnSettings] -> ColumnSettings
fieldWithColumns entries = defaultColumnSettings {columns = nonEmpty entries}

testParseColumnConfigColumns :: IO ()
testParseColumnConfigColumns = do
  let json =
        Aeson.object
          [ ( "customer",
              Aeson.object
                [ ("header", "ignored"),
                  -- Not a number, but unused: a field with columns only prints its
                  -- entries, so this must not drop them.
                  ("decimalPlaces", "2"),
                  ( "columns",
                    Aeson.toJSON
                      [ Aeson.object [("header", "Customer Name"), ("dataPath", "name")],
                        Aeson.object [("dataPath", "balance"), ("decimalPlaces", Aeson.Number 2)]
                      ]
                  )
                ]
            )
          ]
  parseColumnConfig json
    @?= Map.fromList
      [("customer", fieldWithColumns [columnEntry (Just "Customer Name") "name" Nothing, columnEntry Nothing "balance" (Just 2)])]

testParseColumnConfigEmptyColumns :: IO ()
testParseColumnConfigEmptyColumns = do
  let json =
        Aeson.object
          [ ("customer", Aeson.object [("columns", Aeson.toJSON ([] :: [Aeson.Value]))]),
            ("amount", Aeson.object [("header", "Amount")])
          ]
  parseColumnConfig json @?= Map.fromList [("amount", defaultColumnSettings {header = Just "Amount"})]

testCsvifyColumns :: IO ()
testCsvifyColumns = do
  let config =
        Map.fromList
          [ ( "customer",
              fieldWithColumns
                [ columnEntry (Just "Customer Name") "name" Nothing,
                  columnEntry Nothing "email" Nothing,
                  columnEntry (Just "Balance") "account.balance" (Just 2)
                ]
            )
          ]
      row =
        Aeson.object
          [ ( "customer",
              Aeson.object
                [ ("name", "Ada"),
                  ("email", "ada@example.com"),
                  ("account", Aeson.object [("balance", Aeson.Number 12.345)])
                ]
            ),
            ("amount", Aeson.Number 10)
          ]
  csvifyByHeader config "orders" row
    @?= Map.fromList
      [ ("Customer Name", "Ada"),
        -- An entry without a header is headed by the field and its data path.
        ("customer.email", "ada@example.com"),
        ("Balance", "12,34"),
        ("amount", "10")
      ]

-- | An entry of @columns@ prints exactly what a field of its own with the same
-- settings would.
testCsvifyColumnsLikeOwnColumns :: IO ()
testCsvifyColumnsLikeOwnColumns = do
  let customer =
        Aeson.object
          [ ("name", "Ada"),
            ("balance", Aeson.String "1234.5678"),
            ("tags", Aeson.toJSON ["a", "b" :: Text])
          ]
      fanOut =
        Map.fromList
          [ ( "customer",
              fieldWithColumns
                [ columnEntry (Just "Name") "name" Nothing,
                  columnEntry (Just "Balance") "balance" (Just 3),
                  columnEntry (Just "Tags") "tags" Nothing
                ]
            )
          ]
      separate =
        Map.fromList
          [ ("name", ColumnSettings Nothing (Just "Name") (Just "name") False Nothing False),
            ("balance", ColumnSettings (Just 3) (Just "Balance") (Just "balance") False Nothing False),
            ("tags", ColumnSettings Nothing (Just "Tags") (Just "tags") False Nothing False)
          ]
  csvifyByHeader fanOut "orders" (Aeson.object [("customer", customer)])
    @?= csvifyByHeader separate "orders" (Aeson.object [("name", customer), ("balance", customer), ("tags", customer)])

testCsvifyColumnsArray :: IO ()
testCsvifyColumnsArray = do
  let config =
        Map.fromList
          [ ( "attempts",
              fieldWithColumns
                [ columnEntry (Just "Card Type") "cardType" Nothing,
                  columnEntry (Just "Card Country") "cardCountry" Nothing
                ]
            )
          ]
      attempt cardType country = Aeson.object [("cardType", cardType), ("cardCountry", country)]
      row = Aeson.object [("attempts", Aeson.toJSON [attempt "VISA" "SE", attempt "MC" Aeson.Null])]
  csvifyByHeader config "transactions" row
    @?= Map.fromList [("Card Type", "VISA, MC"), ("Card Country", "SE")]

testCsvifyNumericPreservesOriginal :: IO ()
testCsvifyNumericPreservesOriginal = do
  let config =
        Map.fromList
          [ ("price", ColumnSettings Nothing (Just "Price") Nothing False Nothing False),
            ("quantity", ColumnSettings Nothing (Just "Quantity") Nothing False Nothing False),
            ("discount", ColumnSettings Nothing (Just "Discount") Nothing False Nothing False)
          ]
      row =
        Aeson.object
          [ ("price", Aeson.Number 123.456),
            ("quantity", Aeson.String "50.10"),
            ("discount", Aeson.Number 10)
          ]
      result = csvifyByHeader config "orders" row
  Map.lookup "Price" result @?= Just "123,456"
  Map.lookup "Quantity" result @?= Just "50.10"
  Map.lookup "Discount" result @?= Just "10"

testInferHeadersPassThrough :: IO ()
testInferHeadersPassThrough = do
  root <- parseRootSelection gqlQueryText
  inferHeaders mempty root
    @?= [ "payment_request_id",
          "placed_at",
          "customer",
          "attempts"
        ]

testInferHeadersCustomConfig :: IO ()
testInferHeadersCustomConfig = do
  let config =
        Map.fromList
          [ ("payment_request_id", ColumnSettings Nothing (Just "Order ID") Nothing False Nothing False),
            ("placed_at", ColumnSettings Nothing (Just "Placed At") Nothing False Nothing False),
            ("customer", ColumnSettings Nothing (Just "Customer Email") (Just "profile.email") False Nothing False),
            ("attempts", ColumnSettings Nothing (Just "Card Type") (Just "payment.cardType") False Nothing False)
          ]
  root <- parseRootSelection gqlQueryText
  inferHeaders config root
    @?= [ "Order ID",
          "Placed At",
          "Customer Email",
          "Card Type"
        ]

testInferHeadersColumns :: IO ()
testInferHeadersColumns = do
  root <-
    parseRootSelection
      "query ($rowLimit: Int!, $paginationCondition: payment_requests_bool_exp!) { \
      \  paymentRequests(limit: $rowLimit, where: $paginationCondition) { \
      \    waitToken \
      \    customer { name email } \
      \    amount \
      \  } \
      \}"
  let config =
        Map.fromList
          [ ( "customer",
              fieldWithColumns [columnEntry (Just "Customer Name") "name" Nothing, columnEntry Nothing "email" Nothing]
            ),
            ("amount", defaultColumnSettings {header = Just "Amount"})
          ]
  inferHeaders config root @?= ["waitToken", "Customer Name", "customer.email", "Amount"]

testCsvRowBytesSharedHeader :: IO ()
testCsvRowBytesSharedHeader = do
  root <- parseRootSelection "query { orders { customer { billing { email } shipping { email } } } }"
  let email dataPath = columnEntry (Just "Email") dataPath Nothing
      config = Map.fromList [("customer", fieldWithColumns [email "billing.email", email "shipping.email"])]
      address value = Aeson.object [("email", Aeson.String value)]
      row = Aeson.object [("customer", Aeson.object [("billing", address "a@example.com"), ("shipping", address "b@example.com")])]
      fileColumns = inferColumns config root
  (.header) <$> fileColumns @?= ["Email", "Email"]
  csvRowBytes defaultCsvFormat config "orders" (Vector.fromList ((.key) <$> fileColumns)) row @?= "a@example.com,b@example.com\r\n"

-- A tie-breaker the file's reader never asked for: selected and paged on, not
-- printed.
testOmittedField :: IO ()
testOmittedField = do
  root <- parseRootSelection "query { orders { createdAt id note } }"
  let config = Map.fromList [("id", defaultColumnSettings {omit = True})]
      row = Aeson.object [("createdAt", Aeson.String "2026-12-01"), ("id", Aeson.String "o_1"), ("note", Aeson.String "a")]
      fileColumns = inferColumns config root
  (.header) <$> fileColumns @?= ["createdAt", "note"]
  csvRowBytes defaultCsvFormat config "orders" (Vector.fromList ((.key) <$> fileColumns)) row @?= "2026-12-01,a\r\n"
  extractCursorValue root (PaginationField "createdAt" PaginationAsc :| [PaginationField "id" PaginationAsc]) row
    @?= Right (PaginationCursor (Map.fromList [("createdAt", "2026-12-01"), ("id", "o_1")]))

testCheckHasColumns :: IO ()
testCheckHasColumns = do
  root <- parseRootSelection "query { orders { id note } }"
  let omitted = defaultColumnSettings {omit = True}
  checkHasColumns (inferColumns (Map.fromList [("id", omitted)]) root) @?= Right ()
  checkHasColumns (inferColumns (Map.fromList [("id", omitted), ("note", omitted)]) root)
    @?= Left "The column config omits every field the query selects, so the file would have no columns"

testExtractCursorMissingSelection :: IO ()
testExtractCursorMissingSelection = do
  root <- parseRootSelection missingCursorQueryText
  let row = Aeson.object [("payment_request_id", Aeson.String "wt_123")]
  extractCursorValue root singleFieldPaginationFields row
    @?= Left (CursorColumnMissing "createdAt")

-- The cursor is read from the response, not from the file's columns: a preset
-- that prints customer.name before customer.id, or leaves customer.id out, does
-- not change it.
testExtractCursorIgnoresColumns :: IO ()
testExtractCursorIgnoresColumns = do
  root <- parseRootSelection "query { orders { customer { name id } } }"
  let row = Aeson.object [("customer", Aeson.object [("name", Aeson.String "Ada"), ("id", Aeson.String "c_1")])]
      nameOnly = Map.fromList [("customer", fieldWithColumns [columnEntry (Just "Name") "name" Nothing])]
  inferHeaders nameOnly root @?= ["Name"]
  extractCursorValue root (PaginationField "customer.id" PaginationAsc :| []) row
    @?= Right (PaginationCursor (Map.fromList [("customer.id", "c_1")]))

testDecodeResponseRowsPassThrough :: IO ()
testDecodeResponseRowsPassThrough = do
  let response =
        Aeson.object
          [ ( "data",
              Aeson.object
                [ ( "orders",
                    Aeson.Array
                      ( Vector.fromList
                          [ Aeson.object
                              [ ("reference_col", Aeson.String "ref_001"),
                                ("amount_col", Aeson.Number 1500)
                              ]
                          ]
                      )
                  )
                ]
            )
          ]
  fmap (byHeader mempty) <$> decodeResponseRows defaultCsvFormat mempty "orders" (Vector.fromList [ColumnKey "reference_col" Nothing, ColumnKey "amount_col" Nothing]) response
    @?= Right (Vector.fromList [Map.fromList [("reference_col", "ref_001"), ("amount_col", "1500")]])

testCsvifyNumericStringColumn :: IO ()
testCsvifyNumericStringColumn = do
  let config =
        Map.fromList
          [ ("amount", ColumnSettings Nothing (Just "Amount") Nothing True Nothing False),
            ("rate", ColumnSettings (Just 2) (Just "Rate") Nothing True Nothing False),
            ("reference", ColumnSettings Nothing (Just "Reference") Nothing False Nothing False)
          ]
      row =
        Aeson.object
          [ ("amount", Aeson.String "-1234.50"),
            ("rate", Aeson.String "10.4567"),
            ("reference", Aeson.String "12.50")
          ]
      result = csvifyByHeader config "orders" row
  Map.lookup "Amount" result @?= Just "-1234,50"
  Map.lookup "Rate" result @?= Just "10,45"
  Map.lookup "Reference" result @?= Just "12.50"

-- | A cut-down introspection response: Hasura wraps a root list field as [T!]! and
-- a nullable scalar as the bare type.
introspectionResponse :: Aeson.Value
introspectionResponse =
  Aeson.object
    [ ( "data",
        Aeson.object
          [ ( "__schema",
              Aeson.object
                [ ("queryType", Aeson.object [("name", "query_root")]),
                  ( "types",
                    Aeson.toJSON
                      [ objectType "query_root" [("Journal", nonNull (list (nonNull (named "Journal"))))],
                        objectType
                          "Journal"
                          [ ("id", nonNull (named "bigint")),
                            ("totalAmount", named "numeric"),
                            ("exchangeRate", nonNull (named "numeric")),
                            ("memo", named "citext"),
                            ("subsidiary", nonNull (named "Subsidiary")),
                            ("journalLines", nonNull (list (nonNull (named "JournalLine"))))
                          ],
                        objectType "Subsidiary" [("name", named "String"), ("vatRate", named "float8")],
                        objectType "JournalLine" [("amount", nonNull (named "numeric")), ("memo", named "String")],
                        Aeson.object [("name", "numeric"), ("fields", Aeson.Null)]
                      ]
                  )
                ]
            )
          ]
      )
    ]
  where
    objectType :: Text -> [(Text, Aeson.Value)] -> Aeson.Value
    objectType name fields =
      Aeson.object
        [ ("name", Aeson.toJSON name),
          ("fields", Aeson.toJSON [Aeson.object [("name", Aeson.toJSON fieldName), ("type", fieldType)] | (fieldName, fieldType) <- fields])
        ]
    named :: Text -> Aeson.Value
    named name = Aeson.object [("name", Aeson.toJSON name), ("ofType", Aeson.Null)]
    nonNull inner = Aeson.object [("name", Aeson.Null), ("ofType", inner)]
    list inner = Aeson.object [("name", Aeson.Null), ("ofType", inner)]

parsedSchema :: IO SchemaTypes
parsedSchema =
  either (\err -> assertFailure err >> error "unreachable") pure (parseIntrospectionResponse introspectionResponse)

-- | Hasura answers a query it cannot parse with only an @errors@ key, and the export
-- then falls back to dot decimals, so a typo in the query shows up nowhere else.
testIntrospectionRequestBodyParses :: IO ()
testIntrospectionRequestBodyParses =
  case Aeson.decode introspectionRequestBody of
    Just (Aeson.Object body)
      | Just (Aeson.String q) <- KeyMap.lookup "query" body ->
          case parseRequest (GQLRequest {query = q, operationName = Nothing, variables = Nothing}) of
            Failure errs -> assertFailure ("introspection query parse failed: " <> show errs)
            Success _ _ -> pure ()
    _ -> assertFailure "introspectionRequestBody has no query string"

testParseIntrospectionResponse :: IO ()
testParseIntrospectionResponse = do
  schema <- parsedSchema
  schema.queryTypeName @?= "query_root"
  (Map.lookup "query_root" schema.fieldTypes >>= Map.lookup "Journal") @?= Just "Journal"
  (Map.lookup "Journal" schema.fieldTypes >>= Map.lookup "exchangeRate") @?= Just "numeric"
  (Map.lookup "Journal" schema.fieldTypes >>= Map.lookup "journalLines") @?= Just "JournalLine"
  Map.member "numeric" schema.fieldTypes @?= False

testNumericColumns :: IO ()
testNumericColumns = do
  schema <- parsedSchema
  root <-
    parseRootSelection
      "query ($rowLimit: Int!, $paginationCondition: Journal_bool_exp!) { \
      \  Journal(limit: $rowLimit, where: $paginationCondition) { \
      \    id \
      \    totalAmount \
      \    rate: exchangeRate \
      \    memo \
      \    subsidiary { name } \
      \    subsidiaryVat: subsidiary { vatRate } \
      \    subsidiaryBoth: subsidiary { name vatRate } \
      \    lineAmounts: journalLines { amount memo } \
      \    lineMemos: journalLines { amount memo } \
      \    ... on Journal { fragmentAmount: totalAmount fragmentMemo: memo } \
      \  } \
      \}"
  let config =
        Map.fromList
          [ ("lineAmounts", ColumnSettings Nothing Nothing (Just "amount") False Nothing False),
            ("lineMemos", ColumnSettings Nothing Nothing (Just "memo") False Nothing False)
          ]
  numericColumns schema config root @?= Set.fromList ((`ColumnKey` Nothing) <$> ["totalAmount", "rate", "subsidiaryVat", "lineAmounts", "fragmentAmount"])

-- | Orders with a customer, and payments listed through an interface that
-- only one of its types gives an amount.
fragmentSchema :: SchemaTypes
fragmentSchema =
  SchemaTypes
    { queryTypeName = "query_root",
      fieldTypes =
        Map.fromList
          [ ("query_root", Map.fromList [("orders", "orders"), ("payments", "PaymentLike")]),
            ("orders", Map.fromList [("id", "Int"), ("customer", "Customer")]),
            ("Customer", Map.fromList [("name", "String"), ("balance", "numeric")]),
            ("BusinessCustomer", Map.fromList [("name", "String"), ("balance", "numeric"), ("label", "String")]),
            ("PaymentLike", Map.fromList [("id", "Int")]),
            ("Payment", Map.fromList [("id", "Int"), ("amount", "numeric")])
          ]
    }

-- | The column is numeric, and a number sent as a string prints with a decimal
-- comma.
assertNumericColumn :: Text -> ColumnConfig -> Text -> Aeson.Value -> IO ()
assertNumericColumn queryText config columnId row = do
  root <- parseRootSelection queryText
  let numeric = numericColumns fragmentSchema config root
      marked = markNumericColumns numeric config
  assertBool (Text.unpack (columnId <> " is numeric in " <> queryText)) (ColumnKey columnId Nothing `Set.member` numeric)
  Map.lookup columnId (csvifyByHeader marked "orders" row) @?= Just "12,50"

-- GraphQL merges the selections of a name, so @balance@ is in the response
-- whichever selection asks for it.
testNumericColumnsMergedSelections :: IO ()
testNumericColumnsMergedSelections = do
  let config = Map.fromList [("customer", defaultColumnSettings {dataPath = Just "balance"})]
      row = Aeson.object [("customer", Aeson.object [("name", Aeson.String "Ada"), ("balance", Aeson.String "12.50")])]
  for_
    [ "query { orders { customer { name } ... on orders { customer { balance } } } }",
      "query { orders { ... on orders { customer { balance } } customer { name } } }",
      "query { orders { customer { name } customer { balance } } }"
    ]
    \queryText -> assertNumericColumn queryText config "customer" row

testNumericColumnsTypeCondition :: IO ()
testNumericColumnsTypeCondition =
  assertNumericColumn "query { payments { id ... on Payment { amount } } }" mempty "amount" (Aeson.object [("id", Aeson.Number 1), ("amount", Aeson.String "12.50")])

testNumericColumnsNestedFragment :: IO ()
testNumericColumnsNestedFragment = do
  let row = Aeson.object [("customer", Aeson.object [("balance", Aeson.String "12.50")])]
      balance = Map.fromList [("customer", defaultColumnSettings {dataPath = Just "balance"})]
  for_
    [ "query { orders { customer { ... on Customer { balance } } } }",
      "query { orders { ... on orders { customer { ... on Customer { balance } } } } }"
    ]
    \queryText -> do
      assertNumericColumn queryText balance "customer" row
      assertNumericColumn queryText mempty "customer" row

-- | A customer row holds only @balance@ and unwraps to it; a business
-- customer's holds @label@ too, and prints nothing.
testNumericColumnsConditionalChild :: IO ()
testNumericColumnsConditionalChild = do
  let customer fields = Aeson.object [("customer", Aeson.object fields)]
      queryText = "query { orders { customer { balance ... on BusinessCustomer { label } } } }"
  assertNumericColumn queryText mempty "customer" (customer [("balance", Aeson.String "12.50")])
  root <- parseRootSelection queryText
  let marked = markNumericColumns (numericColumns fragmentSchema mempty root) mempty
  Map.lookup "customer" (csvifyByHeader marked "orders" (customer [("balance", Aeson.String "12.50"), ("label", Aeson.String "Acme")])) @?= Nothing

testMarkNumericColumns :: IO ()
testMarkNumericColumns = do
  let config = Map.fromList [("amount", ColumnSettings (Just 2) (Just "Amount") Nothing False Nothing False)]
  markNumericColumns (Set.fromList [ColumnKey "amount" Nothing, ColumnKey "rate" Nothing]) config
    @?= Map.fromList
      [ ("amount", ColumnSettings (Just 2) (Just "Amount") Nothing True Nothing False),
        ("rate", ColumnSettings Nothing Nothing Nothing True Nothing False)
      ]

testNumericColumnsEntries :: IO ()
testNumericColumnsEntries = do
  schema <- parsedSchema
  root <-
    parseRootSelection
      "query ($rowLimit: Int!, $paginationCondition: Journal_bool_exp!) { \
      \  Journal(limit: $rowLimit, where: $paginationCondition) { \
      \    subsidiary { name vatRate } \
      \    journalLines { amount memo } \
      \  } \
      \}"
  let config =
        Map.fromList
          [ ("subsidiary", fieldWithColumns [columnEntry Nothing "name" Nothing, columnEntry Nothing "vatRate" Nothing]),
            ("journalLines", fieldWithColumns [columnEntry Nothing "amount" Nothing, columnEntry Nothing "memo" Nothing])
          ]
  numericColumns schema config root
    @?= Set.fromList [ColumnKey "subsidiary" (Just 1), ColumnKey "journalLines" (Just 0)]

testMarkNumericColumnsEntries :: IO ()
testMarkNumericColumnsEntries = do
  let config = Map.fromList [("totals", fieldWithColumns [columnEntry Nothing "net" Nothing, columnEntry Nothing "label" Nothing, columnEntry Nothing "vat" Nothing])]
      numeric entry = entry {numeric = True}
  markNumericColumns (Set.fromList [ColumnKey "totals" (Just 0), ColumnKey "totals" (Just 2)]) config
    @?= Map.fromList [("totals", fieldWithColumns [numeric (columnEntry Nothing "net" Nothing), columnEntry Nothing "label" Nothing, numeric (columnEntry Nothing "vat" Nothing)])]

testMarkNumericColumnsEntry :: IO ()
testMarkNumericColumnsEntry = do
  let name = columnEntry Nothing "name" Nothing
      vatRate = columnEntry Nothing "vatRate" Nothing
      config = Map.fromList [("subsidiary", fieldWithColumns [name, vatRate])]
  markNumericColumns (Set.fromList [ColumnKey "subsidiary" (Just 1)]) config
    @?= Map.fromList [("subsidiary", fieldWithColumns [name, vatRate {numeric = True}])]
