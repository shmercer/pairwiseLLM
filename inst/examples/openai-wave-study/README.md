# OpenAI Batch: one saved comparative run

This example uses invented bus-stop proposals and the public pairwiseLLM R
functions. It schedules one original presentation, its reversal, and an
intentional repeat as three distinct `pair_uid`s. Use a separate condition and
schedule for each model and settings combination. It accompanies the
[comparative study handoff](../study-handoff/README.md) and the
[researcher guide](../../../vignettes/data-and-prompts.Rmd).

The offline check uses the installed pairwiseLLM package, the reviewed
[JudgmentLLM #251](https://github.com/shmercer/judgmentllm/pull/251) wheel
SHA-256 `d9aec65f7d3e94e5549fb7de2709fc3ba4481c16ccd032823748e0f805a62454`,
and a separate synthetic transport. There are no real provider requests or
credentials in the check. The test fixture seals a two-member limit so this
small example has two original jobs; actual partitioning depends on the
backend's sealed limits and encoded inputs. Both a single-job preparation and
a larger partitioned preparation use the same saved preparation reference.
Keep its sources and store at their original paths.

## Follow the public R steps

`walkthrough.R` takes an existing private directory and a phase. The
preparation phase creates sources, a store and `preparation.rds`; later R
processes reopen the same schedule and reference. In a separately authorized
ordinary run, use the original OpenAI credential with the same installed
backend. The example is for synthetic data and is not a study allocation or a
recommendation to send data.

```sh
Rscript --vanilla walkthrough.R /path/to/new-empty-directory prepare
Rscript --vanilla walkthrough.R /path/to/new-empty-directory submit
Rscript --vanilla walkthrough.R /path/to/new-empty-directory partial
Rscript --vanilla walkthrough.R /path/to/new-empty-directory reopen
Rscript --vanilla walkthrough.R /path/to/new-empty-directory advance
Rscript --vanilla walkthrough.R /path/to/new-empty-directory original
Rscript --vanilla walkthrough.R /path/to/new-empty-directory inspect
Rscript --vanilla walkthrough.R /path/to/new-empty-directory retry
Rscript --vanilla walkthrough.R /path/to/new-empty-directory final
Rscript --vanilla walkthrough.R /path/to/new-empty-directory analyze-final
```

The `partial` phase collects accepted jobs and publishes a named cut. Default
collection does **not** dispatch later waves. `advance` explicitly authorizes
bounded advancement with `advance_waves = TRUE`; it can start additional
billable jobs in an authorized real run. The `original` phase collects and saves an original-only cut; `inspect`
examines retry eligibility once all original jobs have settled. `retry` selects `002`
only because this synthetic fixture makes that occurrence a verified
expiration. For another run, inspect its own original cut and select only
eligible, dispatch-ready occurrences; do not assume `002` is eligible. Keep
the original and final cuts separately. After a retry, `final` collects and publishes a combined cut, and
`analyze-final` reopens it to print occurrence dispositions, model-ready
Bradley–Terry rows and one usage row per physical attempt. Missing usage and cost remain unknown, not
zero. Do not add usage from successive cuts: later cuts include earlier
attempts.

For a one-job run with no retry, use `prepare`, `submit`, `original`, then
`analyze-original`. That path needs neither a partial cut nor a combined
retry cut and does not use `advance`. For any run without a retry, analyze its
original cut after it has settled; the same saved preparation reference is used.
Use `reopen` only if `partial` actually saved a partial cut.

This is a staged example: real pending jobs may need additional bounded
collection or resume passes before publishing a settled cut or retrying. If a
call is interrupted, inspect local status and continue with the same saved
reference; uncertain acceptance must remain unresolved until supported
recovery establishes it. Progress is advisory; the terminal result and saved
cut determine what was collected.

## Offline check

With the exact #251 wheel installed alongside its dependencies and the exact
#251 `scripts/openai_batch_fixture.py` available, install this package into a
fresh R library and run the companion driver from the source checkout:

```sh
mkdir -p /path/to/scratch/r-library /path/to/scratch/runs
R CMD INSTALL --install-tests --library=/path/to/scratch/r-library .
/path/to/verified-j251/bin/python -IB scripts/check-openai-study-example.py \
  /path/to/j251/scripts/openai_batch_fixture.py \
  /path/to/scratch/r-library /path/to/scratch/runs
```

The driver blocks IP sockets, uses a synthetic key and fixture, and runs each
phase in a fresh R process. It expires one original request, checks that plain
collection does not start the next job, then stops a real R process and its
collection child after the child enters the synthetic wrapper but **before**
the child reaches the transport. A fresh R process reopens the partial cut and continues with the same
reference. This demonstrates recovery at that precise boundary; it does not
claim interruption during an in-flight provider request or uncertain create
acknowledgement. The fixture then completes the later wave and eligible retry.
It also runs a separate one-job case through `analyze-original` without
creating a partial or retry cut. The driver leaves phase logs and each
synthetic store in its printed evidence directory. The accepted [#416 evidence](../../../dev/migration/p4-openai-ordinary-batch.md) covers separate retry and recovery checks; this example does not add a lost-send recovery claim.
