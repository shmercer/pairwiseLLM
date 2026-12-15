# P3 bound grouped comparative Decisions

## Import from a published cut

For an already published synthetic SCHED1 cut, use the original run reference
and `data.handoff_sha256` saved from the publication reply. Configure the
installed console from the `comparative_decisions_result_reader` pin using
`PAIRWISELLM_BACKEND`, `options(pairwisellm.backend = ...)`, or `PATH`.
Save the verified result reference to a new path outside the execution store,
in a stable directory on the same Linux mount. Use a path without symlinks
or dot components and a filesystem supporting unnamed temporary files and
hard links.

```r
library(pairwiseLLM)
import_pairwise_decisions_result_cut(
  "synthetic-run.json", saved_digest, reference_out = "synthetic-partial-cut.json"
)
```

In a fresh R session with the compatible console discoverable, open that file.

```r
library(pairwiseLLM)
cut <- import_pairwise_decisions_result_cut("synthetic-partial-cut.json")
criterion <- cut$model[cut$model$trait_id == "02", ]
bt <- build_bt_data(criterion)
```

To select another published cut, use the original run reference and that cut's
digest. Keep the saved result reference, original schedule and store. The
original run reference remains available for status and recovery.

The [JudgmentLLM #202 handoff][v5-open] requires the original store generation
and supports Linux with procfs and filesystem creation identity, including ext4.
It verifies the V5 provenance and exact canonical JSONL for the saved result,
usage and event marks. Reopening works after the run advances and reads no
registry database. All planned occurrences remain available at zero and partial
cuts. R reads the reference,
schedule and verified artifacts through pinned regular-file descriptors on
Linux, rejects symlink paths and hashes the bytes it parses.
`cut$provenance$cut_complete` means every scheduled occurrence has reconciled
terminal evidence. Outcomes excluded from the model can still count toward
completeness. See `cut$audit$physical` for original request-level usage. The
ordinary import continues to use local export commands.

## Publish a separate research cut

For an existing auto-grouped V4 OpenAI live or Gemini Developer live or
managed bulk-live run, use the original dispatch's run ID and executable
manifest digest with the schedule saved before dispatch. The exact
`comparative_decisions_external_cut` wheel is pinned in the
[compatibility record](../../inst/judgmentllm-compatibility.json).
The publication and reopen operations use the public [external handoff
contract][external-cut]. Use `gemini_comparative_decisions_live` for cuts
from the bound Gemini live route below. Its manifest includes the bound
preparation commitment, which #209 validates when reopening a cut.
Historical cuts continue to use `comparative_decisions_external_cut`.

```r
cut <- publish_pairwise_decisions_result_cut(
  run_id, store, source_manifest_sha256, saved$schedule_file,
  destination = "research-cut", reference_out = "research-cut.json",
  source_quiescent = TRUE, executable = publication_console
)
```

Confirm quiescence only after writers have stopped and the original store has
been checkpointed and cleanly closed. The original registry and its directory
must already be non-writable by the publishing process, with no SQLite
sidecars. Keep the source and destination paths and mounts stable throughout the
operation. On the same supported Linux mount, choose a new directory under an
existing caller-owned parent with no group or other write access and a new
reference file outside both the execution store and the cut. Use stable,
unambiguous paths without symlinks. An outside reference path must also be
outside the backing directories mounted in the store or cut. Ordinary reads
can advance access timestamps.

In a fresh R session, call
`import_pairwise_decisions_result_cut("research-cut.json", executable = publication_console)`.
Keep the original store, schedule and external directory. The saved reference
pins the exact V2 handoff and V5 bundle, including the result, event and usage
marks, with the same occurrence and scientific checks used for saved cuts.
Reopen verifies the files without opening SQLite.

If a publication reply or reference save is interrupted, use
`recover_pairwise_decisions_result_cut()` with the original run, seal, schedule
and exact directory reserved for that attempt. Supply the received handoff
digest if available. Otherwise the function hashes the bounded `handoff.json`
in that trusted directory and verifies the selection before saving a new
reference. Digestless recovery requires the cut and its parent to remain
caller-owned and free of group or other write access, with trusted ancestors.
Use a digest saved from the original reply if directory trust has been lost. Recovery only opens the surviving cut. Use the explicit publication
function for a new destination if no cut survived.

[external-cut]: https://github.com/shmercer/judgmentLLM/blob/e795356ca142e2a2c4c3568a31a5443e8c5cae0c/docs/cli-spec.md#grouped-decisions-result-handoff

[v5-open]: https://github.com/shmercer/judgmentLLM/blob/56f716700d660ea33c13f1b040d26910cc8bd8f2/docs/cli-spec.md#grouped-decisions-result-handoff

## Prepare and start the original OpenAI schedule

The installed [JudgmentLLM bound preparation contract][prepare] supports RunSpec V4
`openai/decisions` live pairwise runs with explicit `pair_presentations` and
auto grouping. Save the [grouped schedule](p2-decisions-import.md#import-contract),
then write the spec using the returned presentation path and the requested
auto-grouping controls.

```r
write_pairwise_spec(spec, "decisions-config.json")
prepare_pairwise_decisions_run(
  "decisions-config.json", "study-run-001", store, saved$schedule_file, "decisions-run.json"
)

# Explicit paid operation, with OPENAI_API_KEY set for this R session.
started <- start_pairwise_decisions_run("decisions-run.json")
```

Preparation obtains an opaque identity from JudgmentLLM's public
`runs prepare-identity` command. R saves the identity, run ID, resolved store,
original config path and digest, and schedule path and digest in the version-2
`decisions-run.json.prepare.json` intent. It publishes the intent exclusively
before passing the identity to one `runs prepare` call. On success, R checks the
reply's seal against local status and the sealed manifest.

If the reply is lost, keep the intent and call the recovery function in a
fresh R session.

```r
recovered <- recover_pairwise_decisions_preparation("decisions-run.json")
```

R obtains the original seal from the [#178 preparation proof][proof] for the
saved identity, run ID and store. It verifies that seal and the configuration
and schedule commitments, then reads the version-5 occurrence bundle. The
bundle must match every original presentation, criterion, repetition, reversal,
and initial attempt. Both preparation paths publish the version-3 reference
exclusively after those checks. Missing or conflicting proof, an unclean run
or an existing R start record blocks publication. Keep the original intent
and store for reconciliation. Use the saved run ID and store with the CLI's
`runs status` to inspect local state. Preparation recovery makes zero sends and can
verify the original run after the dispatch config and inputs have been removed.

The backend can report `submitted` when only the local preparation exists.
Start also requires zero submission-certainty counts, zero known and unknown
Decisions invocations, zero observed responses and a clean executor state.
Paid start also requires the version-3 reference and the exact current
backend tuple before credential lookup or recording the start request.
R verifies the seal and the original occurrence bundle again, then records
one start request in the original store before invoking `runs start`.
The final claim check and write share a per-store, per-run `filelock` with
reference publication. Keep the lock file in the store. A claim that wins
the lock blocks subsequent publication, including a recovery that has already
verified the proof and schedule. The lock is released before CLI start.
Only that invocation receives `OPENAI_API_KEY`. Keep the original config,
inputs, store and R start record in place. The backend rechecks the original
file bytes and store identity before credential lookup. Use the R start
interface as the only start entry point for that store and run.

After a partial or lost start reply, inspect `pairwise_decisions_status()`
and call `recover_pairwise_decisions_run()` on the sealed reference. The
status reports `start_requested` for bound runs along with the backend's
submission certainty and Decisions invocation evidence. A recorded start
is single-use even if a process stops before returning an envelope. Ambiguous
sends remain unresolved. Recovering the schedule and audit uses local reads
and immutable exports. Scientific admission still uses
`import_pairwise_decisions_results()` on the original run.

## Prepare, start and recover the original Gemini schedule

Use the installed [JudgmentLLM #209 console][gemini-live] with its locked
`google` extra. The `gemini_comparative_decisions_live` pin records the
merged commit, source tree, wheel digest and installed payload identity.
R verifies that identity before calling the store commands.

The offline [preparation plan][gemini-binding] verifies the effective Gemini
Developer Decisions route and binds the exact root config bytes before R saves
the intent. Prepare enforces that binding before reserving the run ID. A route
mismatch caught by the plan leaves the reference path and run ID available.
If prepare refuses an initial change after intent was saved, keep that intent
and use a new reference path for the same unused run ID. A source-integrity
failure after reservation can leave a `created` run without a seal. Keep that
record and its original intent for investigation.

Save the grouped schedule and use its returned presentation file in a
RunSpec V4 for `gemini/decisions`, model `gemini-decision-1`, with
`execution.mode = "live"` and `execution.request_grouping.mode = "auto"`.

```r
prepared <- prepare_pairwise_decisions_run(
  "gemini-config.json", "study-gemini-001", store, saved$schedule_file,
  "gemini-run.json", executable = gemini_console, provider = "gemini"
)

# Explicit operation that can incur provider charges.
started <- start_pairwise_decisions_run("gemini-run.json", executable = gemini_console)
```

Keep the original config, dispatch inputs, R schedule, preparation intent,
version-3 reference and store. If the local prepare reply is lost,
`recover_pairwise_decisions_preparation()` uses the saved identity and
original preparation proof. The first start checks the sealed schedule and
records the original start in the store before invoking the CLI. The CLI
checks the original configuration, source bytes, store and request
commitments before credential resolution. The start process receives the
Gemini Developer environment variables and JudgmentLLM resolves
`GOOGLE_API_KEY` before `GEMINI_API_KEY`.

After an interrupted start, use `pairwise_decisions_status()` and
`recover_pairwise_decisions_run()` for local status and the original
occurrence crosswalk. To recover execution, explicitly call
`start_pairwise_decisions_run("gemini-run.json", executable = gemini_console, recover = TRUE)`.
The CLI reopens the same run and reconciles original receipts. It can send
eligible untouched requests from the same schedule, so this call can incur
charges. Successful attempts retain their identities, results and usage.
Use `capture = "full"` when you need the backend to replay a retained
response after a process stops before normalization. With minimal capture,
that interruption can leave the outcome unresolved even when physical usage
is known. Ambiguous sends stay unresolved. Gemini Developer account
continuity across processes is unverified.

Use the [separate research cut workflow](#publish-a-separate-research-cut)
with `prepared$status$reference$source_manifest_sha256` and the original
schedule. The cut retains one usage record per physical request with usage
evidence. Scientific admission uses the supplied winner, orientation,
probabilities and reported confidence under the existing rules. The audit
retains Choice evidence with omitted or null confidence.

[gemini-live]: https://github.com/shmercer/judgmentLLM/blob/92ecc53a44eb14fd274b9e91f0b193fa0e53fa7b/docs/cli-spec.md#gemini-decisions-bound-comparative-start-and-recovery
[gemini-binding]: https://github.com/shmercer/judgmentLLM/blob/92ecc53a44eb14fd274b9e91f0b193fa0e53fa7b/docs/cli-spec.md#verify-the-route-before-preparing

## Historical references and intents

The [bundled pin][pin] identifies JudgmentLLM
`59c59af275d3cb640170f955e964de6ba11d3de2`, tree
`12d650d8c8df0523ceeb90cacce894ef072f9a88`, and wheel SHA-256
`10027f04bd6213d90d89839a9ed7d1a78f808fb3dee7feae9202b7f032dfb759`.
Version-1 and version-2 references from the exact [#374 pin][pin]
(`f08effdd5a63d312ba125a074ec57838f6da207b`) remain valid for local status,
audited recovery and export. Paid start requires the current version-3
format. Earlier supported V1 references retain the same read-only contract.

The version-1 intent from #374 supports status diagnostics only. With just
that intent, `recover_pairwise_decisions_preparation()` reports local status
with `original_preparation_verified = FALSE` and leaves the reference path
empty. The status describes the run currently found at that pathname and ID.
The pre-proof intent contains no preparation identity.

The proof uses filesystem object identity and the committed local seal.
Its guarantees rely on a trusted writer and filesystem and have
[documented rollback limits][proof-limits]. The backend's version string checks
CLI compatibility. Verify the installed wheel against the bundled digest
separately. The study route still requires its own provider qualification.

The installed `0060` regression discards the real prepare reply and checks
all 12 original repeated and reversed SCHED1 occurrences in a fresh R process
with zero sends. It exercises incompatible proof envelopes, a conflicting
same-path store, and start records before and during recovery. To check the
historical cases with the exact outgoing wheel, set
`PAIRWISELLM_TEST_PRE_PROOF_JUDGMENTLLM` to its installed console path alongside
`PAIRWISELLM_TEST_JUDGMENTLLM` for the current console.

[prepare]: https://github.com/shmercer/judgmentLLM/blob/59c59af275d3cb640170f955e964de6ba11d3de2/docs/cli-spec.md#grouped-openai-decisions-preparation-and-start
[proof]: https://github.com/shmercer/judgmentLLM/blob/59c59af275d3cb640170f955e964de6ba11d3de2/docs/cli-spec.md#recovering-a-lost-prepare-reply
[proof-limits]: https://github.com/shmercer/judgmentLLM/blob/59c59af275d3cb640170f955e964de6ba11d3de2/docs/data-contracts.md#grouped-decisions-preparation-proof-v1
[pin]: ../../inst/judgmentllm-compatibility.json

## Original read-only recovery slice

This [#351 slice](https://github.com/shmercer/pairwiseLLM/issues/351) uses the
[#365 grouped import contract](p2-decisions-import.md) at pairwiseLLM
`9b2ece6e64c2416a66a26fce25d0098f8df9eb31` for ordinary OpenAI Decisions
RunSpec V4 live runs. It follows the [accepted lifecycle specification](specification.md#execution-modes)
and [P3 roadmap](roadmap.md#p3). The [study-route gate](https://github.com/shmercer/judgmentLLM/issues/113)
requires its own provider qualification.

### Save and recover a run

Save the scientific schedule before dispatch and use its returned presentation
file as the backend input. Keep the exact ID and executable manifest SHA-256
recorded for the original dispatch. An existing store may contain multiple runs
with the same model and schedule.

```r
reference <- write_pairwise_decisions_run_ref(
  run_id, store, source_manifest_sha256, saved$schedule_file, "decisions-run.json"
)

# In a fresh R session
status <- pairwise_decisions_status("decisions-run.json")
recovered <- recover_pairwise_decisions_run("decisions-run.json")
```

The version-1 JSON reference is published exclusively. Keep it, the original
local store and the original serialized schedule. They remain linked by their
absolute paths, run ID, exact backend pin, executable manifest seal, configuration
digest and schedule digest. The original dispatch receipt and the saved
reference are the authority for the run's identity.

Status uses the installed CLI's read-only `runs status`. The settings come
from the verified executable manifest. The status data retains the CLI's
executor state, recovery flag, submission certainty and counts. A missing
or withheld ID fails verification. A lookup for an unknown ID reports the
CLI's `not_found` disposition.

Recovery uses `results provenance --include-occurrences` in the same store
and applies the #365 schedule and crosswalk integrity checks. The V5
provenance manifest identifies the immutable cut and the full scheduled
occurrence file, including rows whose requests have no recorded outcomes.
The result high-water mark is a store-wide cursor. Use the run's status
counts for run-local totals. The status and cut are separate local reads.
Recovery returns the original R schedule, planned occurrence IDs and cut
provenance. Explicit scientific import of existing outcomes continues through
`import_pairwise_decisions_results()`.

The reference pattern follows rubricLLM's durable launch receipt and
fresh-session local status. Requiring the original ID and seal before lookup
keeps the comparison history bound to one dispatch. JudgmentLLM owns the
execution state and all provider-side recovery decisions. The R interface
in this slice is limited to inspection and export.

### Original offline qualification

The installed CLI reports `0.1.0a3`. Its wheel SHA-256 is
`497f194685ce34325e94f0d5361d25504a26152091e6cea6c796ef4626598abb`.
The protected JudgmentLLM commit
`967caa7602bd1c8bb1f4e5bc8c4489a5b8914f9a` has tree
`f360d52aea8f016e6b78272afde0a4b04b64f1e0` and lock SHA-256
`01a11b5fb0bfbd0d738c41cb8947be2b87632645053ed3030311337b0f674469`.
The installed JudgmentLLM package bytes match the verified wheel.

The installed SCHED1 regression creates two runs in one store through the
existing synthetic SDK fixture. The partial exit (3) preserves twelve
recorded outcomes. The interrupted exit (130) leaves its first two outcomes
committed and its process stopped. After deleting the dispatch config and
inputs, a fresh R process recovers all twelve scheduled occurrences for each
run. The V5 cut marks are `12` and `14` in their shared store. The regression
checks the local status file inventory, original attempt and result counts,
and rejection of withheld, unknown and same-store mismatched IDs. Further
checks reject edited settings and schedule seals, edited schedule bytes and
reference overwrite.

Linux qualification used R 4.6.2 and Python 3.11.18 with socket creation
blocked. The installed tests passed 555 assertions in `C` (0050, 0051, 0059,
0060) and 1,357 in `C.UTF-8` (0026, 0047–0051, 0059, 0060). The 16 skips in
`C.UTF-8` concern repository-only documentation inputs. The source
documentation test passed 652 assertions with one historical tasklist skip.
`R CMD check --no-examples --no-tests --no-manual --ignore-vignettes` reported
`Status: OK`. The local pkgdown build rendered the grouped Decisions reference
and the development site using cached assets.

Use the [installed test procedure](p1-installed-check.md#local-linux-replay).
For a focused run with the installed package's tests and a verified console,
set `PAIRWISELLM_TEST_JUDGMENTLLM` to the console's absolute path and run

```sh
Rscript --vanilla -e 'testthat::test_package("pairwiseLLM", filter = "^(0059|0060)-")'
```

## Prepare, recover and reopen Jev Choice

Use the exact `jev_comparative_decisions_bound` wheel from the
[compatibility record](../../inst/judgmentllm-compatibility.json), installed
with its `typesafe` extra. On Linux, save the original scientific schedule with
`write_pairwise_decisions_schedule()` and use its returned presentation path
in a V4 `typesafe/systemone` spec for `jev-1.14.0`. Set auto grouping with a
question limit for live, or single grouping for live or managed bulk-live.
Grouped managed bulk-live is rejected before reserving a run. [JudgmentLLM #250](https://github.com/shmercer/judgmentLLM/pull/250)

Prepare with `prepare_pairwise_decisions_run(..., provider = "typesafe")`.
Start with `start_pairwise_decisions_run(reference)` and the configured
`TYPESAFE_API_KEY`. Set `progress = TRUE` to show lifecycle messages in
scripts. After an interruption, inspect `pairwise_decisions_status(reference)`.
Use `start_pairwise_decisions_run(reference, recover = TRUE)` to recover
retained evidence and execute eligible untouched requests from the original
schedule. Uncertain sends remain held.

Publish a settled cut with `publish_pairwise_decisions_result_cut(reference =
reference, reference_out = "jev-cut.json")`. Reopen with
`import_pairwise_decisions_result_cut("jev-cut.json")` using the original store,
schedule and verified console. The cut preserves the supplied Choice and both
probabilities. Reported zero confidence can enter the model. Omitted and null
confidence are retained separately in audit and excluded from the model.
Use `pairwise_request_usage(cut)` to report usage once per physical request.
Historical independent live references use the exact installation recorded
in the reference.
