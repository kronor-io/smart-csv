# Changelog: the `smart-csv` library

The library follows the [Haskell PVP](https://pvp.haskell.org/): a breaking change
bumps the first or second component. Runner releases (`v*` tags) are versioned
separately; see [docs/releases.md](../docs/releases.md).

## 0.2.0.0 (unreleased)

### Breaking changes and how to migrate

- **The CSV functions take a `CsvFormat`** (#24): `csvify`, `csvRowBytes`,
  `decodeResponsePage`, `decodeResponsePageWith` and `decodeResponseRows` take
  it first; `decodeResponseChunk` and `decodeResponseChunkWith` take it after
  the byte limit. Pass `defaultCsvFormat` for the files they wrote before.
- **Modules are renamed from `Kronor.SmartCsv.*` to `SmartCsv.*`** (#20), for
  example `Kronor.SmartCsv.Flatten` to `SmartCsv.Flatten`. Only the names change:
  replace the prefix in your imports.
- **`Kronor.SmartCsv.Statements` is gone** (#16). The SQL statements moved into the
  runner; the library no longer depends on `hasql`. Hosts use their own statements.
- **Cells are keyed by column, not by header** (#17). Headers need not be unique, so
  a row's cells are keyed by `ColumnKey`: the selected field, and the entry's
  position for a field with `columns`.
  - `csvify` returns `Map ColumnKey Csv.Field` and `xlsxify` returns
    `Map ColumnKey XlsxCell`.
  - `csvRowBytes`, `xlsxRowBytes`, `decodeResponsePage`, `decodeResponseChunk`,
    their `With` variants and `decodeResponseRows` take the file's column keys in
    file order instead of a header vector (and an empty row):
    `Vector.fromList ((.key) <$> inferColumns config rootSelection)`. Write the
    header row from `(.header) <$> inferColumns config rootSelection`, or
    `inferHeaders`.
  - `DecodedResponsePage.lastRow` is keyed by `ColumnKey`.
- **`extractCursor` is removed** (#17). It read the cursor from a flattened row by
  header, which is wrong once a field prints several columns. Use
  `extractCursorValue` on the raw response row (`DecodedResponsePage.lastRawRow`);
  it takes the root selection and the pagination fields, not the column config.
- **`columnHeader`, `columnDataPath`, `columnDecimalPlaces` and `columnIsNumeric`
  are removed** (#17). They described one column per field. Use `outputColumns`,
  which gives every column a field prints.
- **`numericColumns` returns and `markNumericColumns` takes `Set ColumnKey`**
  instead of `Set Text` (#17). A field without `columns` is
  `ColumnKey field Nothing`.
- **`ColumnSettings` has a fifth field, `columns`** (#17). Code that builds it
  positionally adds `Nothing`, or starts from `defaultColumnSettings`.
- **`ColumnSettings` has a sixth field, `omit`** (#30). Code that builds it
  positionally adds `False`, or starts from `defaultColumnSettings`.
- **`outputColumns` returns a list** (#30), empty for an omitted field, instead of
  a `NonEmpty`. Drop the `toList` on its result.

### Added

- `columns` in a column config: one selected field prints several columns, each
  with its own `header`, `dataPath` and `decimalPlaces` (#17).
- `omit` in a column config: the field stays selected, so the export can page on
  it, but prints no column (#30). An entry with `omit` and another setting does
  not parse. `checkHasColumns` refuses a file without columns, which `runExport`
  and the runner do before the first page.
- `ColumnKey`, `OutputColumn`, `outputColumns`, `defaultColumnSettings` and
  `inferColumns` (#17).
- `excelMaxColumns` and `checkColumnCount`, to refuse an Excel export with more
  columns than a sheet holds (#17).
- Version bounds on every dependency. They allow both the runner's versions and
  Kronor's (morpheus-graphql-core 0.27 and 0.28, aeson 2.2 and 2.3, containers
  0.6 and 0.7), and CI builds and tests the library with each (#21).
- `SmartCsv.CsvFormat` (#24): `CsvFormat` with `decimalSeparator`
  (`DecimalComma`, the default, or `DecimalPoint`) and `escapeFormulas` (off by
  default), which writes a text cell starting with `=`, `+`, `-`, `@`, a tab, a
  carriage return, a line feed or a full-width `＝`, `＋`, `－` or `＠` with a
  leading `'` so spreadsheets open it as text. A cell holding a single number is
  never escaped; a list joined from several items is text. Excel files need
  neither setting.
- `numberDetection` in `CsvFormat`: how a number Hasura sends as a string is told
  from text. `Introspection` (the default) reads the GraphQL schema for the
  columns that print numbers; `Heuristics` takes any string that reads as a plain
  number for one, for escaping only, and needs no schema query. `csvify` and the
  functions built on it are unchanged unless `escapeFormulas` is on.
- `SmartCsv.Export`, the export engine: `runExport` runs a query page by page,
  writes a CSV or Excel file and uploads it in parts while the next pages are
  fetched. The host supplies an `ExportHost`: a `GraphqlClient`
  (`httpGraphqlClient` for HTTP), an `ObjectStore`, a `ProgressStore` and
  `Limits`. It returns `Exported`, `NothingToExport`, or a `Retryable` or `Fatal`
  error. With `Introspection`, it reads the schema before the first page when
  the file needs it (an Excel file, a decimal comma or escaped formulas), and
  falls back to `Heuristics` when the schema can't be read. It refuses a
  query it can't page safely (a mutation, a fragment as the root, a root
  without an `order_by` that starts with the pagination key,
  `limit: $rowLimit` or `$paginationCondition`, or with `offset` or
  `distinct_on`; Hasura's camelCase `orderBy` and `distinctOn` count too), and
  cancels and aborts its upload when it fails or is cancelled. Each page's
  cursor follows the root's own order, written in the query or passed in a
  variable (with the query's default when the request leaves it out); an order
  it can't follow (several fields in one object, or explicit placement of
  nulls) is refused. See [docs/engine.md](../docs/engine.md). New
  dependencies: `http-client` and `http-types`.

### Changed

- `extractCursorValue` finds a pagination field inside inline fragments, and,
  when the field is selected more than once, reads the first selection the row
  has a value for (another can be skipped by `@skip` or `@include`). It
  returned `CursorColumnMissing` for the first, and read only the first
  selection for the second. `findResponsePaths` and `paginationFieldPath` are
  exported.
- A field selected in a fragment of the root, inline or named, prints a column
  (#31). `gatherSelectionNames`, and so `inferColumns`, skipped such fields, so
  their values were fetched but never written. A name selected more than once,
  in a fragment or not, is still one column, where it first appears. Files of a
  query that selects fields in fragments gain their columns.
- `inlineNamedFragments` puts each named fragment's selection where it is
  spread, as an inline fragment (#31). `runExport` and the runner apply it to
  the root, so an order on a field selected only in a named fragment is
  followed instead of refused. Each fragment is expanded once per object,
  however many paths lead to it.
- `findResponsePaths`, and so `extractCursorValue`, skips a response name
  selected for two different fields at one level (#31), such as `k: id` on one
  type and `k: sequence` on another: on some rows it holds the other field. It
  read the first such path a row had a value for, so the cursor could take the
  wrong field's value.
- `numericColumns` follows a column's data path through every selection of a
  name, as the response merges them, through inline fragments at any depth,
  and looks each field up on its fragment's type condition (#31). It looked at
  one selection per name and skipped fragments, so such a column's numbers sent
  as strings were printed as text. With no data path, it descends into the one
  field every row has when a fragment on another type adds others.

## 0.1.0.0

The library as split out of Kronor's CSV export.
