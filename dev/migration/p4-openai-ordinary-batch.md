# P4 ordinary OpenAI Responses comparative Batch

This [#352](https://github.com/shmercer/pairwiseLLM/issues/352) slice starts at
pairwiseLLM `647b9bea05521f9efecd828b881d882b73900303`. It uses
[JudgmentLLM #191](https://github.com/shmercer/judgmentllm/pull/191), merged at
`d4e55f6b772dc0530c172d1462fdabf0085c3ea3` with tree
`e897232789f948a296b1afbcaeb8a6594ab393ed`. The
[compatibility record](../../inst/judgmentllm-compatibility.json) records the
`openai_comparative_ordinary` wheel. Use that exact installed wheel for submit,
receipt recovery, status after submission, collection and scientific import
of ordinary runs. The main `backend` wheel can prepare the run offline. The
consoles share version `0.1.0a3`. Verify the wheel digest before installing.

## Submit, recover and collect

For interactive collection with JudgmentLLM #185, see the
[POSIX progress guide](p4-openai-batch-progress.md). The example below
uses the original #191 workflow.

Follow the [native preparation example](p4-openai-native-preparation.md)
for one GPT-6 Luna Responses shard on Linux. Use the #39 original criterion
and prompt files, independent forced choices, the strict winner-only schema,
cache off and the explicit 2,048-token output cap. Save the reference and
original R schedule together outside the store. Keep the store, RunSpec and
sealed source files in their original locations.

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
[upstream submission and receipt recovery contract](https://github.com/shmercer/judgmentllm/blob/d4e55f6b772dc0530c172d1462fdabf0085c3ea3/docs/native-batch.md#ordinary-comparative-submission-and-recovery).

To collect, configure the original `OPENAI_API_KEY` in the invoking
environment and select the ordinary route explicitly. JudgmentLLM checks
continuity before reading the original remote job. Set a bounded wait to
poll that job. The default one-pass call collects sources already marked
ready. Exit 3 can return a partial cut. Use the #191 console for the
ordinary audit export and select its pin in the scientific importer.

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

The installed R fixture covers one Linux GPT-6 Luna study slice at the
explicit 2,048-token cap. The outputs are synthetic. Uncapped requests,
other ordinary model and provider routes, other platforms, real credential
and provider behavior, and full qualification are outside this evidence.

To replay, build and install the three wheels named above and in the
historical record, and install pairwiseLLM with tests. Use the
[Linux socket filter and locked build recipe](p1-installed-check.md)
with a task-specific `TMPDIR` and a clean environment. Set
`PAIRWISELLM_TEST_JUDGMENTLLM` to the main console,
`PAIRWISELLM_TEST_OPENAI_ORDINARY` to the #191 console, and
`PAIRWISELLM_TEST_OPENAI_ORDINARY_FIXTURE` to
`scripts/openai_batch_fixture.py` from the #191 archive. Set the two
historical fixture variables as described in the historical record and
run `testthat::test_package("pairwiseLLM", filter = "^0065-")`.

## Installed artifact evidence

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
