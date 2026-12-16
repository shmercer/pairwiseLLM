# P4 ordinary OpenAI Responses comparative Batch

The [compatibility record](../../inst/judgmentllm-compatibility.json) identifies
the earlier `openai_comparative_ordinary` wheel for preparation, status on new ordinary
references, submission, receipt recovery, collection and scientific import.
It is the reviewed [JudgmentLLM #193](https://github.com/shmercer/judgmentllm/pull/193)
wheel built from `54808d8602ed41f2a84087224c6dc4eef18509d6`, whose changes
landed in `3903c6c737f035c3f8d5c5f80d59c6536e5e1ab6`. Verify the recorded
wheel SHA-256 before installing it in a trusted local environment.

The ordinary route resolves one executable using the [existing discovery order](p1-installed-launcher.md).
On that console, R checks the version and runs the local
`installed-identity --json` command with a five-second timeout and 4 KiB cap
per stream. The command reports a fingerprint derived from installed wheel
metadata. Use artifact verification at installation to verify the wheel
itself. A different build can report the same `0.1.0a3` version. If R refuses
the build or cannot verify its identity, install the reviewed wheel and point
`executable`, `options(pairwisellm.backend = ...)` or `PAIRWISELLM_BACKEND` at
its console.

## Run a partitioned comparative Batch

Use the `openai_comparative_partitioned_retry` pin from
[JudgmentLLM #263](https://github.com/shmercer/judgmentllm/pull/263) for new
runs. The historical `openai_comparative_wave_retry` pin uses the reviewed
wheel from [JudgmentLLM #251](https://github.com/shmercer/judgmentllm/pull/251).
Earlier wave-wait references use `openai_comparative_wave_wait` and the wheel from
[JudgmentLLM #248](https://github.com/shmercer/judgmentllm/pull/248). Verify
its wheel digest in the compatibility record. References prepared with the
earlier `openai_comparative_original_waves` pin continue to use the
[JudgmentLLM #247](https://github.com/shmercer/judgmentllm/pull/247) wheel.
The example uses one installed console throughout, discoverable on `PATH`
or through `pairwisellm_backend()`.
Use V3 native `gpt-6-luna` or `gpt-6.1-terra` Responses, full capture, a
2,048-token output cap, independent forced choices, cache off and omitted
sampling. Criteria can be a data frame or a document. Use the
`pairwise_forced_choice` preset or a template file.

```r
prepared <- prepare_pairwise_batch(
  spec, pairs, "study-001", "private-store",
  backend_pin = "openai_comparative_partitioned_retry"
)
saveRDS(list(reference = prepared$reference, pairs = pairs), "study-001.rds")

original <- readRDS("study-001.rds")
ref <- original$reference
pairwise_batch_status(ref)$data$original_jobs
```

JudgmentLLM determines and seals the partition using the exact encoded request
bytes. A workload that fits one job has the existing single-job receipt shape.
For multiple jobs, the public status lists the original jobs in seal order and
includes a create receipt for each verified acceptance. A receipt can appear
before the local accepted-job count advances. Status is local and needs no key.

With the original `OPENAI_API_KEY` configured in R, first call
`submit_pairwise_batch(ref)`. For a partitioned run with a verified first
create receipt, `advance_waves = TRUE` authorizes billable starts of eligible
original jobs during the wait.

```r
collected <- collect_pairwise_batch(ref, wait_seconds = 3600, advance_waves = TRUE)
```

Ordinary collection and bounded waits with the default `advance_waves = FALSE`
read accepted jobs. Use that form for a preparation that used the single-job
receipt shape. Call `resume_pairwise_batch(ref)` for a separate manual pass
advancing at most one eligible original job. Exit 3
means some work is pending. Keep the original store and sources in place.
If a call is interrupted, inspect `pairwise_batch_status(ref)` before
continuing with the same reference. JudgmentLLM verifies the original
credential, receipts, and results before releasing capacity, and checks the
remaining budget before dispatch. Missing evidence or an uncertain upload or
create holds capacity across calls.
[Upstream original-job contract](https://github.com/shmercer/judgmentllm/blob/d4384b488010295452b4d872d2d2c8d458d1d2c8/docs/native-batch.md#ordinary-openai-responses-original-jobs)

To publish and retain a partial or final named audit, run the coordinate form
of the importer once, then save the verified cut reference. Use it with the
original preparation reference to reopen that exact cut in another R session.

```r
published <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256
)
cut_ref <- verify_pairwise_batch_result_cut(ref, published$provenance$manifest$bundle_id)
saveRDS(cut_ref, "study-cut.rds")

cut <- import_pairwise_batch_results(
  original$pairs, reference = ref, result_cut = readRDS("study-cut.rds")
)
cut$scientific
pairwise_request_usage_summary(pairwise_request_usage(cut))
```

The named audit preserves the scientific dispositions and physical usage of
that cut as the run advances. A pending comparison has no observed token or
cost value. Partial and final named audits both open offline.

For the focused synthetic walkthrough, run
`scripts/check-openai-original-waves.py` with the Python beside the installed
#248 console, passing the exact backend's `scripts/openai_batch_fixture.py`,
the shared R `batch-cases.R`, the installed pairwiseLLM library, an existing
scratch directory and `--wave-wait`. For the #247 regression, use its console
and fixture and omit the flag. The walkthrough blocks IP sockets and uses a
two-member fixture limit to exercise three comparisons across two jobs.

## Retry verified expirations in a saved wave run

Use `retry_pairwise_batch(ref, cut_ref, inspect = TRUE)` to inspect a named
original cut offline. A verified expiration can appear before later original
jobs have settled. `eligible` reports JudgmentLLM's evidence for the request.
`dispatch_ready` also requires complete original job, source and member evidence in
the named cut. JudgmentLLM checks current settlement, capacity and the original
account when you authorize a send.

An expiration can end a bounded wait before it polls a later accepted original
job. Use `resume_pairwise_batch(ref)` for a bounded pass and collect again.
For new runs, prepare with `backend_pin = "openai_comparative_partitioned_retry"`
and the exact JudgmentLLM #263 installation. After all original jobs settle,
publish the original cut as above and save its
result-cut reference separately. With the original `OPENAI_API_KEY` configured,
select occurrences using `pair_uid` from the original schedule or omit
`pair_uids` to retry all eligible requests.

```r
original_cut <- readRDS("study-original-cut.rds")
inspection <- retry_pairwise_batch(ref, original_cut, inspect = TRUE)
chosen <- inspection$pair_uid[inspection$dispatch_ready]
# Optionally keep a subset of chosen. Save it with original_cut before dispatch.
retry <- retry_pairwise_batch(ref, original_cut, pair_uids = chosen)
retry$next_action
```

The #263 backend freezes the selection and partitions it under the saved
request, encoded input and estimated queue limits. An explicit retry call can
advance at most one job. Exit 3 can include the latest verified receipt
while later jobs remain. `retried_requests` counts requests in accepted jobs
and `successful_requests` counts complete retry results across the selection.
`remaining_failed_requests` includes requests awaiting dispatch or results.
Use `next_action` and `unresolved_operations` to decide whether to collect
accepted jobs or repeat the same call for reconciliation or advancement.
Exit 0 confirms acceptance of the whole selection. Collect through settlement
before saving the combined cut.

For historical #251 references, the selection must fit within one sealed job.
The #251 ordinary envelope allows up to 32 original jobs, with
at most 48 requests and 2 MiB of encoded input per job. Each output or error
file has a separate sealed ceiling of up to 12 MiB, and each result row is
capped at 256 KiB. The queue estimate or a smaller seal can reduce these bounds.
Each original request
can receive one linked retry. A different selection waits until the existing
retry reconciles and settles. After interruption or uncertain acceptance,
repeat the same call with the same cut and selection. JudgmentLLM uses the
original operation journal to recover acceptance and forward only proven
unsent work. Plain collection reads accepted jobs and can recover durable
receipts. Publish a separate combined cut after collection, and keep the
original named cuts for their original evidence. Use the combined cut with
`pairwise_batch_coverage()` and `pairwise_request_usage()` for reconciled
occurrence coverage and physical attempt usage.
[Upstream retry and wave limits](https://github.com/shmercer/judgmentllm/blob/afeb32294dba384ea947e18c8937e8ab6c09a478/docs/native-batch.md#ordinary-openai-responses-original-waves)

Run `scripts/check-openai-wave-retry.py --partitioned` with the Python beside
the installed #263 console. Pass that source's
`scripts/openai_batch_fixture.py`, the installed pairwiseLLM library and an
existing temporary directory. The socket-isolated fixture uses a three-member
limit and checks two follow-ups, a later lost create acknowledgment, verified
scientific and physical attempt attribution, and read-only reopen of named cuts
in fresh R processes. For the historical single-follow-up regression, omit
`--partitioned` and use the exact #251 console and fixture.
[JudgmentLLM #263](https://github.com/shmercer/judgmentllm/pull/263)

## Reopen an already published cut for analysis

Give each scheduled presentation, reversal and intentional repeat its own
occurrence ID. Write your response table and schedule for the existing local
preparation workflow.

```r
library(pairwiseLLM)
write_pairwise_responses(responses, responses_file)
write_pairwise_pairs(pairs, pairs_file)
```

After local preparation, save the original R schedule and returned reference
together outside the store.

```r
saveRDS(list(pairs = pairs, reference = prepared$reference), "study-preparation.rds")
```

For scientific import, use the separately installed result reader in the
[compatibility record](../../inst/judgmentllm-compatibility.json).
[JudgmentLLM #198](https://github.com/shmercer/judgmentllm/pull/198) landed as
`2d4d8e348681d1559f48b3bccf3debc501c41136`, with protected Standard run
[48626579638](https://github.com/shmercer/judgmentllm/actions/runs/48626579638).
The reader uses an already published audit and its existing crosswalk. Select
the audit you want to analyze and retain the verified cut reference separately
from preparation.

```r
study <- readRDS("study-preparation.rds")
audit_manifest <- jsonlite::read_json(published_audit_manifest)
cut_ref <- verify_pairwise_batch_result_cut(
  study$reference, audit_manifest$bundle_id, executable = result_reader_console
)
saveRDS(cut_ref, "study-result-cut.rds")
```

If the named crosswalk is missing, the public JudgmentLLM command can export
it independently into an existing directory outside the execution store.
Use `batch crosswalk --file --bundle-id` with an explicit `--destination`
as documented in the [upstream cut contract](https://github.com/shmercer/judgmentllm/blob/2d4d8e348681d1559f48b3bccf3debc501c41136/docs/cli-spec.md#verify-a-comparative-batch-result-cut).
Then supply that directory as `crosswalk_store` when verifying the cut.

In a fresh R session, reopen the two saved references and import the cut.

```r
library(pairwiseLLM)
study <- readRDS("study-preparation.rds")
cut <- import_pairwise_batch_results(
  study$pairs, reference = study$reference, result_cut = readRDS("study-result-cut.rds"),
  executable = result_reader_console
)
table(cut$scientific$status)
cut$provenance$scientific_complete
```

The saved cut keeps its occurrence dispositions and model rows even if the
run later advances. An incomplete cut is partial scientific evidence. The
completion flag describes admission of the scheduled comparisons at that cut.
It supplies no current run status or study qualification.

## Submit, recover and collect

Follow the [native preparation example](p4-openai-native-preparation.md)
for one OpenAI Responses shard on Linux with `gpt-6-luna` or
`gpt-6.1-terra`. Supply a criteria document and custom template,
independent forced choices, the strict winner-only schema, cache off and
the explicit 2,048-token output cap. Save the reference and original R
schedule together outside the store. Keep the store, RunSpec and sealed
source files in their original locations.

```r
prepared <- prepare_pairwise_batch(
  spec, pairs, "study-001", "private-store", executable = ordinary_console,
  backend_pin = "openai_comparative_ordinary"
)
saveRDS(list(pairs = pairs, reference = prepared$reference), "study-001.rds")
```

Earlier supported preparations and accepted receipts can be reopened with
the reviewed console using their original R reference, schedule and store.

With `OPENAI_API_KEY` configured in the environment that invokes R, make one
explicit call. This works in a noninteractive script. The key reaches only
the submit child. JudgmentLLM verifies the workload before the first send
and journals the upload and create operations. The ordinary command itself
authorizes the first send. Save the returned original receipt with the R
reference when the call succeeds.

```r
original <- readRDS("study-001.rds")
ref <- original$reference
submission <- submit_pairwise_batch(ref, executable = ordinary_console)
receipt <- submission$data$create_receipt
```

For local recovery after an interruption or an unresolved result, start a
fresh R process with `OPENAI_API_KEY` unset and reopen the saved reference.
Plain `pairwise_batch_status(ref, executable = ordinary_console)` is local.
Its accepted-job count can still be zero after a
create receipt has been saved. Call `submit_pairwise_batch()` with the
original reference and ordinary console in that uncredentialed process.
JudgmentLLM verifies and projects a retained receipt without credential
lookup or provider calls. If acceptance is unclear and the receipt is
missing, exit 3 leaves the original send unresolved. Preserve the
reference and store for reconciliation. See the
[upstream submission and receipt recovery contract](https://github.com/shmercer/judgmentllm/blob/3903c6c737f035c3f8d5c5f80d59c6536e5e1ab6/docs/native-batch.md#ordinary-comparative-submission-and-recovery).

To collect, configure the original `OPENAI_API_KEY` in the invoking
environment and select the ordinary route explicitly. JudgmentLLM checks
continuity before reading the original remote job. Set a bounded wait to
poll that job. The default one-pass call collects sources already marked
ready. Exit 3 can return a partial cut. Use the same console for the ordinary
audit export and select its pin in the scientific importer.

```r
collection <- collect_pairwise_batch(
  ref, executable = ordinary_console, wait_seconds = 60, credential = "ordinary"
)
cut <- import_pairwise_batch_results(
  original$pairs, ref$run_id, ref$store, ref$source_manifest_sha256,
  executable = ordinary_console, backend_pin = "openai_comparative_ordinary"
)
```

The [historical sealed collector](p4-openai-native-collection.md) uses
the default `credential = "keyring"`, its dedicated pin and the original
Linux Secret Service session. Choose the route from how the job was
submitted. Both routes keep scientific import tied to the original
schedule, preparation seal and occurrence crosswalk.

## Review scope

The installed R fixture in 0065 covers one Linux study slice per model at the
explicit 2,048-token cap. It verifies the uploaded Responses route and strict
winner-only schema, one upload and create per accepted job, and recovery of
the original receipt in a fresh uncredentialed process. Collection and
import preserve the original, reversed and repeated occurrences and their
frozen binary rows. The outcomes are synthetic. Live provider behavior and
cross-platform qualification require separate evidence.

For the focused installed checks, install pairwiseLLM with tests
and use the [Linux socket filter](p1-installed-check.md), a task-specific
`TMPDIR` and a clean environment. Set `PAIRWISELLM_TEST_OPENAI_ORDINARY`
to the verified #193 console and `PAIRWISELLM_TEST_OPENAI_ORDINARY_FIXTURE`
to `scripts/openai_batch_fixture.py` from its reviewed source. Run
`testthat::test_package("pairwiseLLM", filter = "^0065-")` for the ordinary
Luna and Terra runs. For the installed identity check in 0067, also set
`PAIRWISELLM_TEST_OPENAI_EARLIER` to the #191 console and
`PAIRWISELLM_TEST_OPENAI_ALTERNATE` to the earlier identity-enabled review
build with wheel SHA-256 `82583381caed86ad5ef94b183102ca1c37ec4dc8e4e123218cd503a76bee275`.
Run `testthat::test_package("pairwiseLLM", filter = "^0067-")`.
This fixture prepares with the verified console and reopens a V1 reference
prepared on the earlier console. It uses the earlier reference for one
synthetic create, fresh uncredentialed receipt recovery and collection.
Both consoles read the settled evidence for the original, reversed and
repeated comparisons.

## Historical installed artifact evidence

The original [JudgmentLLM #191](https://github.com/shmercer/judgmentllm/pull/191)
wheel is recorded as `openai_comparative_ordinary_previous` with merge
`d4e55f6b772dc0530c172d1462fdabf0085c3ea3`.

The three builds used CPython 3.11.18, uv 0.13.6 and hashed build
constraints exported from the locked development group. The `uv.lock`
SHA-256 for each source archive was
`01a11b5fb0bfbd0d738c41cb8947be2b87632645053ed3030311337b0f674469`.
Two separate archives of the #191 merge produced byte-identical wheels.
Each wheel was installed into a fresh environment with the locked runtime
dependencies. The installed payload files matched their wheel entries
byte-for-byte.

| Installed wheel | SHA-256 | Matched payload files |
| --- | --- | ---: |
| #191 ordinary submit and collect | `30745f33b41556cd69486efef6c737d76ca0bb9c9514be36f64d2b84c6d8aace` | 209 |
| Main preparation and legacy import | `10027f04bd6213d90d89839a9ed7d1a78f808fb3dee7feae9202b7f032dfb759` | 208 |
| #181 historical sealed collection | `e679fe7dbfebf57a67fe782f36ad16a54d61e69d320385152ee81d01ddaacb88` | 208 |

The focused checks used x86-64 Linux, R 4.6.2, `C.UTF-8` and the inherited
Linux socket filter. The ordinary fixture interrupted the first submit
after one synthetic file upload, one create and a durable create receipt.
Plain status still showed zero accepted jobs. Fresh uncredentialed recovery
returned that receipt and projected the accepted job, with the provider
and credential-lookup ledger unchanged. The replacement credential produced
exit 2 before any remote read. The original credential collected partial
and settled cuts of the same job. Import matched occurrence IDs, original
presentation order, the explicit winners and the frozen v1.6.0 binary rows.
In a separate lost-create-ack case, uncredentialed and configured
re-entry both kept exit 3 and the original upload/create ledger unchanged.

Installed tests 0050 and 0065 passed 329 assertions with zero failures,
warnings or skips. The ordinary fixture accounted for 84 assertions and
the original sealed collector for 83. Tests 0054 and 0056 passed 301
import and replay assertions. Source documentation test 0026 passed
673 assertions with one skip for external tasklist evidence. The four
affected pkgdown reference pages were built locally from cached assets.

For a compact, researcher-facing synthetic example of the saved-reference
wave and retry workflow, see [OpenAI Batch: one saved comparative run](../../inst/examples/openai-wave-study/README.md).
