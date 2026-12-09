module SmartCsv.CsvFormat
  ( CsvFormat (..),
    DecimalSeparator (..),
    NumberDetection (..),
    defaultCsvFormat,
    escapeFormula,
    withDecimalSeparator,
  )
where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Csv qualified as Csv
import RIO

-- | How a CSV file writes its cells.  'defaultCsvFormat' writes the files
-- smart-csv has always written.
--
-- Excel files need neither the separator nor escaping: numbers are stored as
-- numbers, which Excel shows in the reader's locale, and text is stored as text,
-- which Excel never evaluates as a formula.  They do use 'numberDetection'.
data CsvFormat = CsvFormat
  { decimalSeparator :: DecimalSeparator,
    -- | Write a text cell that a spreadsheet would evaluate as a formula with a
    -- leading @'@, so it opens as the text it is (see 'escapeFormula').  Cells
    -- that start with a number are never changed: @-5@ stays @-5@.
    escapeFormulas :: Bool,
    -- | How a number Hasura sends as a string is told from text.
    numberDetection :: NumberDetection
  }
  deriving stock (Eq, Show)

-- | Hasura sends some numbers as JSON strings (@numeric@, and @bigint@ too with
-- @HASURA_GRAPHQL_STRINGIFY_NUMERIC_TYPES@), so a string's value alone doesn't
-- say whether it is a number or text that looks like one.
data NumberDetection
  = -- | Read the GraphQL schema to find the columns that print numbers (see
    -- 'SmartCsv.Schema.numericColumns').  The export engine sends this schema
    -- query (introspection) when the file needs it: an Excel file, a decimal
    -- comma, or escaped formulas.  In those columns a string that reads as a
    -- number gets the decimal separator, is stored as a number in an Excel
    -- file, and is never escaped; anywhere else a string is text.  Hasura only
    -- answers it for roles allowed to introspect; when it can't be read, the
    -- engine logs a warning and goes on with 'Heuristics'.
    --
    -- Only decimal scalars count as numbers: a negative integer Hasura sends
    -- as a string (@bigint@) is escaped as text.
    Introspection
  | -- | No schema query: a string that reads as a plain number (no spaces or
    -- line breaks) counts as a number wherever it is, but only for escaping, so
    -- @-500@ stays @-500@.  It keeps its own decimal point, and an Excel file
    -- stores it as text, because text can look like a number too (a reference
    -- like @00123@ or @1.5@ must not change).
    --
    -- A column with @decimalPlaces@ in its config is a number column in both
    -- modes: a string there that reads as a number is cut to those decimal
    -- places, gets the decimal separator, is a number cell in an Excel file, and
    -- is never escaped.
    Heuristics
  deriving stock (Bounded, Enum, Eq, Show)

-- | The character between a number's whole and fractional part.
data DecimalSeparator
  = -- | @1234,5@
    DecimalComma
  | -- | @1234.5@
    DecimalPoint
  deriving stock (Bounded, Enum, Eq, Show)

-- | Decimal comma, no formula escaping, numbers found by 'Introspection'.
defaultCsvFormat :: CsvFormat
defaultCsvFormat = CsvFormat {decimalSeparator = DecimalComma, escapeFormulas = False, numberDetection = Introspection}

-- | A number written with a decimal point, with the separator the format uses.
withDecimalSeparator :: DecimalSeparator -> String -> String
withDecimalSeparator DecimalPoint = id
withDecimalSeparator DecimalComma = map (\char -> if char == '.' then ',' else char)

-- | Prefix a cell with @'@ when it starts with a character that makes a
-- spreadsheet read it as a formula: @=@, @+@, @-@, @\@@, a tab or a carriage
-- return (OWASP's list for CSV injection), a line feed, or the full-width
-- @＝@, @＋@, @－@ and @＠@ that some spreadsheets read as their ASCII
-- counterparts.  Spreadsheets hide the @'@ and show the rest as text.
escapeFormula :: Csv.Field -> Csv.Field
escapeFormula field
  | startsWithFormulaChar = "'" <> field
  | otherwise = field
  where
    startsWithFormulaChar =
      maybe False ((`elem` ['=', '+', '-', '@', '\t', '\r', '\n']) . fst) (ByteString.Char8.uncons field)
        || any (`ByteString.isPrefixOf` field) fullWidthPrefixes

-- | ＝, ＋, － and ＠ (U+FF1D, U+FF0B, U+FF0D, U+FF20) in UTF-8.
fullWidthPrefixes :: [ByteString]
fullWidthPrefixes = ["\xEF\xBC\x9D", "\xEF\xBC\x8B", "\xEF\xBC\x8D", "\xEF\xBC\xA0"]
