# The export engine

`SmartCsv.Export.runExport` runs one export: it asks the GraphQL server for the
query's rows page by page, writes them as a CSV or Excel file, and uploads the
file in parts while it fetches the next pages. It knows nothing about the
service it runs in. That service, the host, gives it an `ExportHost`:

| Field | What the host supplies |
|-------|------------------------|
| `graphql` | A `GraphqlClient` that posts a request body with the host's credentials. `httpGraphqlClient manager url headers` builds one over HTTP; put the `Authorization` header (and a request id) in `headers`. It doesn't follow redirects: a 3xx comes back as its status. |
| `objectStore` | An `ObjectStore`: start, upload, complete and abort a multipart upload, and presign a download link. The host decides the bucket, the credentials (for example a separate user for presigning) and how long a link lasts. The link is signed just before the upload completes, so signing must not need the object to exist (an S3 presigned URL doesn't), and again just after, so a slow completion doesn't shorten its life; if that second signing fails, the first link is returned. The bucket needs a rule that expires incomplete multipart uploads (see Cleanup). |
| `progressStore` | A `ProgressStore`: `resetProgress` at the start of every attempt, then `recordProgress` after each uploaded part, in order. |
| `limits` | `Limits`: page size (positive), row limit, timeout (positive, or `Nothing` for none), part size, the most parts a file may have (10,000 for S3), upload concurrency, and how long to wait for an abort. `defaultLimits pageSize maxRows timeoutSeconds` fills in the rest. |
| `logWarning` | The host's log, never shown to the export's user: something that does not stop the export (the schema could not be read), the details of an exception from the host's own callbacks, an upload that could not be aborted. It is called from a thread of its own, so it can't fail or hold up an export, but it must return promptly: a call that never returns keeps its thread. An HTTP exception is logged with its URL (without the query string) and what went wrong, never its headers; keep secrets out of the messages of the host's own exceptions. |

The `ExportRequest` says what to export: the query (`GenericQuery`), the column
config, the format (`Csv` or `Xlsx`), the `CsvFormat` (decimal separator,
formula escaping, and how numbers sent as strings are found), and the object
key's prefix.

Hasura can send numbers as strings (`numeric`, and `bigint` with
`HASURA_GRAPHQL_STRINGIFY_NUMERIC_TYPES`), so the format's `numberDetection`
says how to tell them from text:

- `Introspection` reads the GraphQL schema, as the export's role sees it, before
  the first page, when the file needs it: an Excel file, a decimal comma, or
  escaped formulas. A `numeric` or `float` column then gets the decimal
  separator, Excel number cells, and no escaping of its numbers; elsewhere a
  string is text, and a negative integer sent as a string is escaped. If the
  schema can't be read (Hasura can refuse introspection for a role), the export
  logs a warning and goes on as with `Heuristics`.
- `Heuristics` sends no schema query. A string that reads as a plain number (no
  spaces or line breaks) is left unescaped wherever it is, so `-500` stays
  `-500`; it keeps its decimal point, and an Excel file stores it as text, since
  text can look like a number too.

A column with `decimalPlaces` in its config is a number column in both modes: a
string there that reads as a number is cut to those decimal places, gets the
decimal separator, and is a number cell in an Excel file. The file is named after the query's root field:
`<prefix>payments.csv`. The prefix must be unique to the export (the runner uses
`smartPaymentCsv/<shard>/<csv id>/`): two exports with the same prefix and root
write the same object, and the second replaces the file behind the first one's
link.

## What the query must be

The engine pages through the query, so it checks before the first request that
paging it is safe, and fails with `Fatal` otherwise:

- It is a query: a mutation would run again for every page and every retry.
- Its first root selection is a field, not a fragment. The field may have an
  alias (`p: payments(...)`): the rows are read from the alias, and the file
  and its columns keep the field's name.
- That field sets its page size with `limit: $rowLimit`, and has no `offset`
  or `distinct_on` (`distinctOn`): each would apply to every page, skipping rows or exporting
  a group twice. A total limit of the query's own isn't supported; the host's
  `maxRows` is the limit.
- That field uses `$paginationCondition` in its arguments, directly
  (`where: $paginationCondition`) or inside its own filter
  (`where: {_and: [$paginationCondition, ...]}`).
- That field has an `order_by` argument (`orderBy` under Hasura's
  `graphql-default` naming convention) that names at least one field: not
  `[]`, `[{}]`, `{}` or `null`, nor a variable (such as `$orderBy`, from
  `GenericQuery.orderBy`) whose value is one of those or missing.
- That order starts with the pagination key. The engine reads it from the
  argument itself, written in the query (`orderBy: {id: ASC}`) or passed in
  variables; a variable the request leaves out takes the query's default, or,
  with none, drops its entry, as in GraphQL. A single order object counts as a
  list of one.
- The root selects every field it is ordered by, directly or in an inline
  fragment, under any alias: each page starts after the last row's values of
  them, read from the first selection the row has a value for. A field
  selected only in a named fragment isn't found, and the query is refused. The next page asks for the rows
  after the last row's values of the ordered fields, in each field's direction.
- Each order object names one field (`[{createdAt: desc}, {id: desc}]`, not
  `{createdAt: desc, id: desc}`): GraphQL doesn't define which of an object's
  fields comes first. Each direction is `asc` or `desc` (`ASC` or `DESC`):
  the next page's `_gt` or `_lt` leaves out nulls, so an order placing them
  (`asc_nulls_last`, …) is refused, and the ordered fields must not be null.
  The engine can't check that, nor that the order ends in a unique
  tie-breaker, without which rows that share a key across a page boundary are
  skipped. Both are the host's to ensure, in the query or in
  `GenericQuery.orderBy`.

While paging, a page that ends on the same cursor as the one before is `Fatal`:
the query doesn't apply `$paginationCondition` to its rows, and would return the
same rows forever.

## What comes back

- `Right (Exported file)`: the object key, the download link and its expiry, and
  the number of rows.
- `Right NothingToExport`: the query returned no rows. No upload was started.
- `Left (Retryable message)`: the export may succeed if it runs again: a GraphQL
  error, HTTP 5xx, 408 or 429, or an exception from the host's own callbacks (a
  network error, the object store).
- `Left (Fatal message)`: it won't: an invalid query or one that can't be paged
  (see above), more rows than the limit, a file needing more parts than
  `maxParts`, the timeout, an Excel file over 4 GB, HTTP 4xx, a page size or timeout of zero.

The message is meant for the export's user. An exception from the host's
callbacks can carry request headers or internal details, so its message is a
general one, and the details go to `logWarning`. The host records the outcome
where its users see it, and decides whether and when to retry.

## Cleanup

When an export stops early, on an error or because the host cancelled the thread
running it, the engine cancels every part still uploading, all at once, and
aborts the upload once they have stopped, so no part lands after the abort. The
export's result waits for that at most `cleanupSeconds` (30 by default): after
that the cleanup goes on in the background, abort included, and the engine logs
that it stopped waiting and returns its error. A cancellation is rethrown once
the wait is over. The abort itself is given `cleanupSeconds` too, so a store that
never answers doesn't keep the cleanup's thread.

If the store completes the upload but its answer is lost, the engine sees an
error: it aborts (which can't remove a completed S3 object) and returns
`Retryable`. A retry writes the same key again. If the rows are gone by then,
the retry returns `NothingToExport` and the earlier file stays, with no link
handed out.

One case no cleanup can cover: if the export is cancelled while `startUpload`
waits for the store, the store may create an upload the engine never hears
about. Give the bucket a rule that expires incomplete multipart uploads (an S3
lifecycle rule with `AbortIncompleteMultipartUpload`).

## Retries start from the first page

A retried export starts again from the first page, with a new upload:
`resetProgress` is the host's cue to forget the earlier attempt's progress.
Resuming from the last uploaded part would need the cursor, the uploaded parts
and the upload id stored together and kept in step. The runner's own loop shows
the risk: it starts every attempt from the first page with a new upload, but
appends each part's ETag to `part_entities` without clearing the earlier
attempt's. A retry after a part was uploaded then completes the upload with the
first attempt's ETags under the new part numbers, which S3 rejects, so the export
fails. Its `number_of_rows` also keeps counting across attempts.

## Parts

Pages are written into the current part until it reaches `partBytes` (5 MiB by
default, S3's minimum), then the part is uploaded in the background while the
next pages are fetched, up to `uploadConcurrency` parts at a time. The first part
opens with the CSV header or the start of the Excel archive; the last part
holds the rest, however small, and for Excel the end of the archive.

## Differences from the runner's own loop

The runner still uses its own loop; it moves to the engine later. The engine
differs in what a user can notice only on failure:

- An export without rows returns `NothingToExport` before any upload; the runner
  started an upload and then failed with "Upload error: no rows to report".
- On failure the engine aborts the upload; the runner left it incomplete.
- A retry starts over with its own parts (see above), so it can succeed.
- A query the engine can't page safely fails before the first request (see
  "What the query must be"). The runner ran it: a mutation again for every page,
  a fragment root as a retryable crash. An aliased root printed no rows.
- A query whose root has no `order_by`, or no `limit: $rowLimit`, fails; the
  runner exported it in whatever order the server returned, or with the
  query's own limit ignored after the first page. So does an order that doesn't
  start with the pagination key; the runner paged it by the key, descending.
  The runner read the order only from `$orderBy`: an order written in the query
  was paged by the key, descending, whatever its direction. An `offset` or `distinct_on`
  on the root fails; the runner applied it to every page. Check a host's
  queries before it moves to the engine.
- A failure in the host's callbacks shows the user a general message; the
  runner showed the exception.
- A file that would need more than `maxParts` parts fails at once; the runner
  sent the part and S3 rejected it.
