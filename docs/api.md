# API Reference

## Health Check

```
GET /health
```

Returns `200 OK` with body `OK` when the service is running.

## Generate CSV

```
POST /api/v1/csv/generate
Content-Type: application/json
```

Submits a GraphQL query for CSV generation. The service processes the query asynchronously — it paginates through all results, flattens the JSON into CSV rows, uploads the file to S3, and emails a download link to the recipient.

### Request Body

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `shardId` | integer | yes | Tenant identifier (must be positive) |
| `recipient` | string | yes | Email address to receive the download link |
| `graphqlPaginationKey` | string | yes | Field used for cursor-based pagination (e.g. `"createdAt"`) |
| `orderBy` | array | no | Hasura `orderBy` value used for sorting and cursor fields. Supports nested fields (e.g. `{ "customer": { "createdAt": "DESC" } }`). |
| `graphqlQueryBody` | string | yes | GraphQL query string |
| `graphqlQueryVariables` | string | yes | JSON-encoded query variables |
| `columnConfig` | object | no | Inline column mapping (see [Column Presets](column-presets.md)) |
| `columnConfigName` | string | no | Name of a stored column preset (see [Column Presets](column-presets.md)) |
| `detectNumericColumns` | boolean | no | Read the GraphQL schema to find the columns that print `numeric`/`float` values and write them with a decimal comma even when Hasura sends them as strings (`HASURA_GRAPHQL_STRINGIFY_NUMERIC_TYPES`). Needs schema introspection for the caller's role; when it is unavailable the export runs without it. Default `false`. |
| `format` | string | no | `"csv"` (default) or `"xlsx"` for an Excel file. See [Excel output](#excel-output). |
| `hasuraRole` | string | no | Hasura role to run the export queries as. Must be one of the token's `x-hasura-allowed-roles`; the request is rejected otherwise, and an empty role is rejected too. The token the export runs with has only this role, as its default and only allowed role. Default: the token's `x-hasura-default-role`. |

`columnConfig` and `columnConfigName` are mutually exclusive — specifying both is a validation error.

The service reads only the `Authorization` header, so a Hasura action has to pass the role it resolved for the mutation in the body. With a request transform:

```
"hasuraRole": {{$body.session_variables["x-hasura-role"]}}
```

A rejected `hasuraRole` comes back as `400 Bad Request` with an `Authorization failed: …` message, like every other error from this endpoint (not `403`).

### Example Request

```json
{
  "shardId": 42,
  "recipient": "ops@example.com",
  "graphqlPaginationKey": "createdAt",
  "orderBy": [
    { "createdAt": "DESC" },
    { "transactionNo": "DESC" }
  ],
  "graphqlQueryBody": "query ($rowLimit: Int!, $paginationCondition: payment_requests_bool_exp!, $conditions: payment_requests_bool_exp!, $orderBy: [payment_requests_order_by!]) { paymentRequests(limit: $rowLimit, where: {_and: [$paginationCondition, $conditions]}, orderBy: $orderBy) { waitToken createdAt transactionNo amount currency } }",
  "graphqlQueryVariables": "{\"conditions\":{\"createdAt\":{\"_gte\":\"2026-03-01T00:00:00Z\",\"_lt\":\"2026-03-15T00:00:00Z\"}}}"
}
```

### Success Response

```
HTTP/1.1 200 OK
Content-Type: application/json
```

```json
{
  "reportId": 12345
}
```

The `reportId` can be used to track progress in the `smart_csv.generated_csv` table.

### Error Response

```
HTTP/1.1 400 Bad Request
Content-Type: application/json
```

```json
{
  "message": "The query must define rowLimit to limit the number of rows.",
  "error": "The query must define rowLimit to limit the number of rows."
}
```

### Validation Rules

**GraphQL query body** must:
- Be valid GraphQL syntax
- Contain exactly one root field
- Define a `$rowLimit` variable (used internally for pagination batch size)
- Define a `$paginationCondition` variable (injected by the service to paginate)

**Query variables** must:
- Be valid JSON
- Contain a `conditions` object

When `orderBy` is supplied, the worker injects it into GraphQL variables for every page and uses the ordered fields as the cursor. The first ordered field must match `graphqlPaginationKey`; for nested fields use dot notation in `graphqlPaginationKey`, such as `customer.createdAt`.

CSV generation is bounded at runtime by row and time limits rather than by a query date-range check. `CSV_GENERATION_TIMEOUT_SECONDS` defaults to 1800 seconds, and `CSV_GENERATION_MAX_ROWS` defaults to 1000000 rows. If either limit is exceeded, the report is marked `ERROR` with a descriptive message.

**Other fields:**
- `shardId` must be a positive integer
- `recipient` must not be empty

## How It Works

Once a request is accepted:

1. The service inserts a record into the database, which triggers a state machine and enqueues a background job.
2. The worker picks up the job, signs a JWT with the organization's claims, and begins paginating through the GraphQL endpoint.
3. Each page of results is converted into CSV rows using one column per selected field, several when its `columnConfig` entry lists `columns`, or none when the entry omits it. Scalar fields are written directly, and nested object/array fields can be reduced to a single nested value via `columnConfig.dataPath`.
4. Rows are streamed to S3 as a multipart upload in ~5 MB chunks.
5. When complete, a presigned download URL is stored in the database and emailed to the recipient.

### JSON To CSV

Each selected GraphQL field produces one CSV column, one per entry when its config lists `columns` (see [Several columns from one field](column-presets.md#several-columns-from-one-field)), or none when its config omits it (see [Leaving a field out](column-presets.md#leaving-a-field-out)). A field selected in a fragment, inline or named, counts like any other; a name selected more than once is one column.

Given a GraphQL response row:

```json
{
  "payment_request_id": "wt_123",
  "customer": {
    "profile": {
      "email": "user@example.com",
      "name": "Ada"
    }
  },
  "attempts": [
    {
      "payment": {
        "cardType": "VISA"
      }
    },
    {
      "payment": {
        "cardType": "MASTERCARD"
      }
    }
  ]
}
```

With this column config:

```json
{
  "payment_request_id": { "header": "Payment Request ID" },
  "customer": { "header": "Customer Email", "dataPath": "profile.email" },
  "attempts": { "header": "Card Type", "dataPath": "payment.cardType" }
}
```

The CSV columns become:

| Payment Request ID | Customer Email | Card Type |
|--------------------|----------------|-----------|
| wt_123 | user@example.com | VISA, MASTERCARD |

Type conversions:
- Numbers are written with a decimal comma (`12,5`); whole numbers have no decimals
- Strings are used as-is, except in a column with `decimalPlaces` or one `detectNumericColumns` found to be numeric: there a number sent as a string also gets a decimal comma
- Booleans become `"True"` or `"False"`
- Nulls become empty fields
- Arrays serialize every item and join the rendered values with `, `
- Without `dataPath`, arrays and objects are unwrapped recursively while there is only one possible path forward (all array elements, or an object with exactly one key)
- If the traversal reaches an object with multiple keys and there is no `dataPath`, no value is emitted for that column
- `decimalPlaces` truncates toward zero — `12.35` with `decimalPlaces: 1` becomes `12.3`

### Excel output

With `"format": "xlsx"` the export is an Excel file with one sheet, named after the query's root field. Columns, headers, `dataPath` and array joining are the same as for CSV; the cells keep their types:

- Numbers are number cells, shown with the reader's own decimal separator. A column with `decimalPlaces` truncates the same way and shows that many decimals with a thousands separator (`#,##0.00`)
- A number sent as a string becomes a number cell in a column with `decimalPlaces` or one `detectNumericColumns` found to be numeric; elsewhere strings stay text, so leading zeros survive
- A number with more than 15 significant digits, which Excel would round, is written as text with its exact digits
- A column with `decimalPlaces` above 30, more than an Excel number format shows, keeps the requested precision and is written as text
- Arrays are joined into text as in CSV; numbers in them keep their decimal places, with a decimal point (`12.30, 4.50`)
- Booleans are Excel booleans (`TRUE`/`FALSE`, in the reader's language)
- Text longer than Excel's 32,767 characters is cut there; control characters are written as Excel's `_xHHHH_` escapes

The file is written page by page: each page is compressed on its own and uploaded with the rest, so an Excel export holds no more in memory than a CSV one. An Excel export stops at 1,048,575 rows (a sheet's limit below its header) even when `CSV_GENERATION_MAX_ROWS` is higher, and at 4 GB of sheet data, the most a ZIP file without the ZIP64 extension holds.
