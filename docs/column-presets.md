# Column Presets

By default, CSV columns use the selected GraphQL field names as headers.
Column presets let you rename columns to human-readable headers, control numeric
formatting, and extract a nested value from object or array results using a
dot-separated `dataPath`.

## Config Format

A column config is a JSON object where:

- **Keys** are selected GraphQL field names or aliases
- **Values** are objects with optional settings:
  - `header` — CSV header to display for that field
  - `decimalPlaces` — number of decimal places for numeric formatting; if omitted,
    numeric values are kept as-is. Note: this **truncates** toward zero rather than
    rounding, so `12.35` with `decimalPlaces: 1` becomes `12.3` not `12.4`.
  - `dataPath` — dot-separated path used to extract a nested value from an object.
    When the *top-level field* is an array every element is processed and the results
    are joined with `, `. When an intermediate step in the path encounters an array,
    only the **first element** is followed.
  - `columns` — print the field as several columns instead of one. A non-empty list
    of objects, each with its own `header`, `dataPath` and `decimalPlaces`, written in
    list order where the field is selected. See [Several columns from one
    field](#several-columns-from-one-field).
  - `omit` — `true` leaves the field out of the file. It is still selected, so
    the export can page on it. See [Leaving a field out](#leaving-a-field-out).

Fields not mentioned in the config are included with their raw field name as the
header.

If `dataPath` is omitted, Smart CSV still tries to resolve a scalar value by
following the only available route through nested data:

- When the field value is an **array**, every element is rendered and joined with
  `, ` (same as when `dataPath` is set)
- When the field value is an **object with exactly one key**, traversal follows
  that key automatically
- Traversal stops once a scalar is found
- If an object has multiple keys and no `dataPath` is provided, the column is
  left blank

### Example

Given a GraphQL query that returns `payment_request_id`, `placed_at`,
`customer { profile { email } }`, and `attempts { payment { cardType } }`:

```json
{
  "payment_request_id": {
    "header": "Order ID"
  },
  "placed_at": {
    "header": "Date"
  },
  "customer": {
    "header": "Customer Email",
    "dataPath": "profile.email"
  },
  "attempts": {
    "header": "Card Type",
    "dataPath": "payment.cardType"
  }
}
```

This produces a CSV with four columns — `Order ID`, `Date`, `Customer Email`,
and `Card Type`.

For example, if `customer` returns `{ "profile": { "email": "user@example.com" } }`,
the value can still be resolved without a `dataPath` because each nested object
has only one key. But if `customer` returns `{ "email": "user@example.com", "name": "Ada" }`,
you need `dataPath` to disambiguate which value should be written.

Likewise, if `attempts` returns an array like
`[{ "payment": { "cardType": "VISA" } }, { "payment": { "cardType": "MASTERCARD" } }]`,
the CSV value becomes `VISA,MASTERCARD` when using `dataPath: "payment.cardType"`.

### Several columns from one field

A field normally gives one column, so an object with several values you need, such
as a customer's name and email, would need the object selected twice under two
aliases. Instead, list the columns it should print:

```json
{
  "customer": {
    "columns": [
      { "header": "Customer Name", "dataPath": "name" },
      { "header": "Customer Email", "dataPath": "email" },
      { "header": "Balance", "dataPath": "account.balance", "decimalPlaces": 2 }
    ]
  }
}
```

With `customer { name email account { balance } }` selected, this writes three
columns in that order, where `customer` is in the query.

- Each entry prints exactly what a field of its own with the same `header`,
  `dataPath` and `decimalPlaces` would, in CSV and in Excel. When the field is an
  array, each entry joins its values from every element with `, `.
- An entry without `header` is headed by the field and its data path, for example
  `customer.email`.
- With `columns`, the field's own `header`, `dataPath` and `decimalPlaces` are not
  used, or even read: an invalid one does not affect the entries.
- Entries may share a header (two `Email` columns, say); each column still prints
  its own value. The same holds for separate fields that share a header.
- An empty `columns` list makes the whole entry invalid, so the field prints as if
  it had no config.
- `detectNumericColumns` checks each entry on its own.

### Leaving a field out

Every selected field prints a column, but a query sometimes selects a field only
to page on it. Ordered by `createdAt` alone, rows that share the last
`createdAt` of a page would be skipped, so the query orders by a unique field
after it, such as `id`, and must select it too. To page on `id` without printing
it:

```json
{
  "id": { "omit": true }
}
```

- The field is still selected and still read for the cursor, so rows that share
  a `createdAt` across a page boundary each appear once. Only its column is left
  out, in CSV and in Excel.
- An omitted field takes no other setting. An entry with `"omit": true` and a
  `header`, `dataPath`, `decimalPlaces` or `columns` is invalid, so the field
  prints as if it had no config, rather than one setting silently winning.
- A config that omits every selected field is refused before the export starts:
  the file would have no columns.
- When the query's root selects fragments, inline (`... on payments { … }`) or
  named (`...Fields`), a config that omits a field the query selects, at the root
  or inside such a fragment, is refused: fields selected in fragments print no
  column yet, so leaving out the others could leave a file without the columns
  it was meant to have, or none. With a named fragment spread at the root, whose
  fields smart-csv doesn't read, any omitted field is refused. Fragments below
  the root (inside a field's own selection) are fine.

## Inline Config

Pass the config directly in the request body using the `columnConfig` field:

```json
{
  "shardId": 42,
  "recipient": "ops@example.com",
  "graphqlPaginationKey": "createdAt",
  "orderBy": [{ "createdAt": "DESC" }],
  "graphqlQueryBody": "...",
  "graphqlQueryVariables": "...",
  "columnConfig": {
    "payment_request_id": { "header": "Order ID" },
    "amount": { "header": "Amount", "decimalPlaces": 2 },
    "customer": { "header": "Customer Email", "dataPath": "profile.email" }
  }
}
```

This is useful for one-off exports where the column mapping is specific to a
single request.

## Named Presets

For column mappings that are reused across many requests, store them as named
presets in the database and reference them by name.

### Creating a Preset

Insert into the `smart_csv.column_config` table:

```sql
INSERT INTO smart_csv.column_config (name, config)
VALUES (
  'payment_requests_report',
  '{
    "payment_request_id": {"header": "Order ID"},
    "placed_at": {"header": "Date"},
    "amount": {"header": "Amount", "decimalPlaces": 2},
    "currency": {"header": "Currency"},
    "reference": {"header": "Reference"},
    "payment_method": {"header": "Payment Method"},
    "customer": {"header": "Email", "dataPath": "profile.email"},
    "latest_status": {"header": "Status"}
  }'::jsonb
);
```

### Using a Preset

Reference it by name in the request:

```json
{
  "shardId": 42,
  "recipient": "ops@example.com",
  "graphqlPaginationKey": "createdAt",
  "graphqlQueryBody": "...",
  "graphqlQueryVariables": "...",
  "columnConfigName": "payment_requests_report"
}
```

### Updating a Preset

```sql
UPDATE smart_csv.column_config
SET config = '{
  "payment_request_id": {"header": "Order ID"},
  "placed_at": {"header": "Created At"},
  "amount": {"header": "Total", "decimalPlaces": 2}
}'::jsonb
WHERE name = 'payment_requests_report';
```

### Listing Presets

```sql
SELECT name, config, created_at
FROM smart_csv.column_config
ORDER BY name;
```

## Precedence

- If **neither** `columnConfig` nor `columnConfigName` is provided, all fields
  are included with their raw selected field names as headers.
- If **`columnConfig`** is provided, it is used directly.
- If **`columnConfigName`** is provided, the config is loaded from the database.
- Specifying **both** is a validation error.

## Tips

- To figure out what config keys to use, first run a request without any column
  config. The resulting CSV headers show the raw selected field names.
- Use `dataPath` when the selected field returns an object or array and there
  is more than one possible nested value you might want in the CSV.
- The cursor is read from each page's last row as the response has it, not from
  the file's columns, so a column config never breaks pagination: the pagination
  key and any tie-breaker can be renamed, split into `columns` or omitted. They
  must stay selected in the query.
