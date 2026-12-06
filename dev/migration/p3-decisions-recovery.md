# P3 offline grouped Decisions recovery

This [#351 slice](https://github.com/shmercer/pairwiseLLM/issues/351) uses the
[#365 grouped import contract](p2-decisions-import.md) at pairwiseLLM
`9b2ece6e64c2416a66a26fce25d0098f8df9eb31` for ordinary OpenAI Decisions
RunSpec V4 live runs. It follows the [accepted lifecycle specification](specification.md#execution-modes)
and [P3 roadmap](roadmap.md#p3). The [study-route gate](https://github.com/shmercer/judgmentLLM/issues/113)
requires its own provider qualification.

## Save and recover a run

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

## Offline qualification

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
