# What Finance depends on

Boozt Finance (`boozt/core/finance`) runs `smart-csv-runner` as a service for the exports of its
tables. This page lists what Finance sends, reads and configures, so a change can be checked
against it before it reaches a `v*` tag (see [Releases](releases.md)). It was written from
Finance's `master` at `40cb9f6fae` (2026-12-08); update it when either side changes.

## How Finance deploys the runner

- Staging and production pull `:latest` whenever they are re-deployed. The runner is deployed
  together with Finance's Hasura, separately from the rest of Finance's backend, so any Hasura
  redeploy can bring a new version, and the image can arrive before or after the migrations it
  needs.
- Finance copies smart-csv's migrations into its own sqitch plan (project `finance`, changes
  `smart_csv/<name>`), with verify scripts of its own. They match `database/sqitch.plan` as of
  finance!13671 (2026-12-08). Finance also has a view of its own, `smart_csv/view/generated_csv_job`
  (below).
- Nothing else in Finance writes to the `smart_csv` or `job_queue` schemas: no PHP, no cron job,
  no stored column presets.

## How Finance calls the runner

Two Hasura actions, both with `forward_client_headers: true`, so the runner gets the user's Hasura
JWT in `Authorization`:

| Action | Handler | Roles |
|--------|---------|-------|
| `smartGraphqlCsvGenerator` (synchronous) | `POST /api/v1/csv/generate` | `admin`, `accountant`, `user_admin` |
| `smartCsvHealth` | `GET /health`; the response transform turns any 2xx into `{"status": "OK"}` | `admin`, `accountant` |

The request transform of `smartGraphqlCsvGenerator` builds the [request body](api.md#request-body)
like this:

| Field | Finance sends |
|-------|---------------|
| `shardId` | always `1` |
| `recipient` | the session's `x-hasura-user-email` |
| `hasuraRole` | the session's `x-hasura-role` |
| `graphqlPaginationKey`, `orderBy`, `graphqlQueryBody`, `graphqlQueryVariables`, `columnConfig`, `format` | the action's input of the same name |
| `columnConfigName` | always `null`: Finance sends `columnConfig` inline |
| `detectNumericColumns` | always `true` |

The action's output is `reportId`, the new `smart_csv.generated_csv.id`.

Every export comes from one place, the export action of Finance's data grid
(`createCsvExportAction.tsx`), which builds the query with DTV (`@kronor/dtv`). Finance's Hasura uses
the `graphql-default` naming convention, so arguments are camelCase. Each query:

- has one root field, whose arguments are `where: {_and: [$conditions, $paginationCondition]}`,
  `limit: $rowLimit` and `orderBy: $orderBy`, plus `args:` for a function's static arguments;
- never has `offset` or `distinctOn`;
- orders by a list of one-field objects, `ASC` or `DESC`, the pagination key first, and only by
  fields the query selects (otherwise by the pagination key alone);
- selects only the columns the user ticked in the export dialog, each aliased with its column id.

`format` is `"csv"` or `"xlsx"`. `orderBy` is sent both as the input and inside
`graphqlQueryVariables`.

On 2026-12-08 all 974 requests in a snapshot of Finance's production database (since 2026-04-23,
57 root fields) passed the query check of the `kronor` branch's export engine (`SmartCsv.Export`).

## What Finance reads

### `smart_csv.generated_csv` (Hasura `GeneratedCsv`)

| Role | Columns | Rows |
|------|---------|------|
| `accountant` | `id`, `number_of_rows`, `created_at`, `last_updated_at`, `last_pagination_time`, `expires_at`, `start_date`, `end_date`, `status`, `link`, `err_message` | all, at most 1,000 |
| `user_admin` | `id`, `status`, `link`, `err_message` | their own, through the `generatedCsvJob` relationship |

The relationship `generatedCsvJob` joins `generated_csv_job` on `(id, shard_id)`.

After starting an export, the export button polls `GeneratedCsv(where: {id: {_eq: $id}}) { status
link errMessage }` every 1.5 seconds until the status is terminal or `link` is set, for 30 seconds by
default; then it points the user to the export jobs page. It shows `link` as the download and
`errMessage` as the failure.

### `smart_csv.generated_csv_job` (Finance's view, Hasura `GeneratedCsvJob`)

Finance defines this view itself. It joins `generated_csv` to `smart_graphql_csv_generator` on
`(shard_id, id)` and adds `user_id`, read from `token_claims`: the
`https://hasura.io/jwt/claims` → `x-hasura-user-id` claim, or a top-level `x-hasura-user-id`.
Requests without a user id are left out. Its columns: `id`, `shard_id`, `user_id`, `query`,
`recipient`, `pagination_key`, and `generated_csv`'s `number_of_rows`, `created_at`,
`last_updated_at`, `last_pagination_time`, `expires_at`, `start_date`, `end_date`, `status`,
`link`, `err_message`.

`accountant` reads its own rows (`user_id = X-Hasura-User-Id`), with aggregates. Finance's export
jobs page lists them: the root field (the first name followed by `(` or `{` in `query`), status,
row count, created and last updated, start and end date, expiry, recipient, link and error.

### Statuses

`INITIALIZED`, `DONE` and `ERROR` (`smart_csv.report_status`). Finance labels these three; any other
value is shown as it is. A `DONE` row has a `link` and an `expires_at` and no `err_message`
(`generated_csv`'s check constraints). The export button also stops on `FAILED`, `COMPLETED` and
`SUCCESS`, which smart-csv never writes.

### `token_claims`

The runner stores the token's claims, with the Hasura claims narrowed to `hasuraRole` as their
default and only allowed role. Finance relies on the Hasura claims staying under
`https://hasura.io/jwt/claims` and keeping `x-hasura-user-id`: its view, the `user_admin`
permission and the export jobs page all filter on it.

## How Finance configures the runner

Finance's local `docker-compose.yaml` sets `DB_LISTENER_URL`, `DB_DEQUEUER_URL`, `DB_WORKER_URL`,
`DB_REPLICA_CSV_URL`, `GRAPHQL_URL`, `PORTAL_URL`, `KRONOR_S3_BUCKET`, `KRONOR_AWS_FROM`, the AWS
credentials, `KRONOR_TEST_S3_ENDPOINT_*`, `API_PORT`, `MAIL_DEV`, `LOG_LEVEL`, `GHCRTS`,
`HASURA_GRAPHQL_ADMIN_SECRET` and `JWT_SECRET` (the base64 of the key in Hasura's
`HASURA_GRAPHQL_JWT_SECRET`). Staging and production configuration lives with Finance's Hasura
deployment, outside Finance's repository. Renaming any of these variables breaks Finance.

## Things to know

- `start_date` and `end_date` are both the insert time since 0.10.0 dropped the per-root range; the
  export jobs page still shows them.
- `expires_at` is set five days out, but the link itself expires after
  `KRONOR_SIGNED_URL_EXPIRY_TIME_IN_SECONDS` (3600 by default), so the export jobs page can show a
  link that no longer works. Finance's production value isn't in its repository.
- Finance reads none of the `csv_report_flow` events; they reach it only through its copy of the
  migrations.
