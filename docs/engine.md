# The export engine

`SmartCsv.Export.runExport` runs one export: it asks the GraphQL server for the
query's rows page by page, writes them as a CSV or Excel file, and uploads the
file in parts while it fetches the next pages. It knows nothing about the
service it runs in. That service, the host, gives it an `ExportHost`:

| Field | What the host supplies |
|-------|------------------------|
| `graphql` | A `GraphqlClient` that posts a request body with the host's credentials. `httpGraphqlClient manager url headers` builds one over HTTP; put the `Authorization` header (and a request id) in `headers`. |
| `objectStore` | An `ObjectStore`: start, upload, complete and abort a multipart upload, and presign a download link. The host decides the bucket, the credentials (for example a separate user for presigning) and how long a link lasts. |
| `progressStore` | A `ProgressStore`: `resetProgress` at the start of every attempt, then `recordProgress` after each uploaded part, in order. |
| `limits` | `Limits`: page size, row limit, timeout, part size, upload concurrency. `defaultLimits pageSize maxRows timeoutSeconds` fills in the rest. |
| `logWarning` | Where to log something that does not stop the export (the schema could not be read). |

The `ExportRequest` says what to export: the query (`GenericQuery`), the column
config, whether to read the schema for numeric columns, the format (`Csv` or
`Xlsx`), the `CsvFormat` (decimal separator and formula escaping), and the
object key's prefix. The file is named after the query's root field:
`<prefix>payments.csv`.

## What comes back

- `Right (Exported file)`: the object key, the download link and its expiry, and
  the number of rows.
- `Right NothingToExport`: the query returned no rows. No upload was started.
- `Left (Retryable message)`: the export may succeed if it runs again: a network
  error, an exception from the object store, a GraphQL error, HTTP 5xx, 408 or 429.
- `Left (Fatal message)`: it won't: an invalid query, more rows than the limit,
  the timeout, an Excel file over 4 GB, HTTP 4xx.

The message is meant for the export's user. The host records the outcome where
its users see it, and decides whether and when to retry. On an error the engine
aborts the upload it started (best effort).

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
