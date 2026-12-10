# P4 OpenAI comparative Batch collection progress

The [compatibility record](../../inst/judgmentllm-compatibility.json) lists
`openai_comparative_progress` for [JudgmentLLM #185](https://github.com/shmercer/judgmentllm/pull/185),
merged at `87f0057bb5fcbdfc464cd48ac7b09d3944145838` with tree
`b7ce750a75ebdde6f88b3662ddc252fc33454436`. This is the wheel independently
verified for [rubricLLM #94](https://github.com/shmercer/rubricLLM/pull/94)
at `d0f31138509b076c754d9869b8781802da5719d4`. The wheel was built from the
identical reviewed tree and reports version `0.1.0a3`. Verify SHA-256
`5bbe6f0873e7a83eca86a9d8ececc39bea046af8f2cb31bb95edcd80ba30cfd6`
before installing it in a dedicated environment.

Use the existing [ordinary](p4-openai-ordinary-batch.md) or
[historical sealed](p4-openai-native-collection.md) route with the original
preparation reference and credential. For example, for an ordinary job
that was already submitted:

```r
result <- collect_pairwise_batch(
  original$reference, executable = progress_console, credential = "ordinary",
  wait_seconds = 60, poll_interval_seconds = 37.25, progress = TRUE
)
```

The default `progress = NULL` shows messages in interactive POSIX R when
the console advertises `--progress-jsonl` in `batch collect --help`. With
`progress = TRUE`, a script also shows messages. An explicit request
requires POSIX and a compatible console. With `progress = FALSE`, R
collects quietly. The default is also quiet on Windows, with older consoles
and in scripts. The help check uses the restricted, uncredentialed launcher
environment. Collection sends the credential using the original route.

Messages report elapsed time and available local job and member counts.
JudgmentLLM can report an intermediate update at most once every 10 seconds,
independently of the polling interval. `wait_seconds` bounds the overall
wait and `deadline_seconds` bounds each pass. R reads the best-effort V1
events from a POSIX pipe during the call. The parser drops malformed and
unrecognized records, keeps at most 511 bytes of an unfinished line between
reads, and renders only fixed labels and validated counts. The normal
terminal output limit and ordinary subprocess capture limits still apply.

The terminal JSON and process exit status determine the outcome. Exit 3 can
leave work pending even with zero missing local members. Exit 0 can include
terminal member failures. A missing terminal JSON response is an error.
A missing advisory event can occur even when the terminal response is valid.
Use the original reference for local status, resumed collection and
scientific import. The R progress reader issues no provider requests.

## Executable scope

The focused Linux case uses the same #185 executable for offline
`prepare_pairwise_batch()`, ordinary `submit_pairwise_batch()`, local status,
collection and scientific import. For the tested single-shard GPT-6 Luna
Responses workflow, one executable can serve those operations. The
preparation reference, submission result, and scientific import still record
their existing expected compatibility pins. Quiet collection uses the
expected pin for its credential route. These records identify the expected
contract, so retain the verified wheel digest separately when using the #185
console across operations. The global pin and the original exact-wheel
workflows remain in place. Other routes and platforms need their own
qualification.

### Reopen a store prepared and submitted by #191

For the tested ordinary, single-shard Luna route, #185 can replace the #191
console after submission. Reuse the original reference, store, source files,
schedule and configured credential. Run local status, collection and scientific
import with the #185 console. Pass `backend_pin = "openai_comparative_ordinary"`
to the importer and record the actual #185 wheel digest alongside the run.
The handoff review uses both builds to verify the transition. The continued
workflow needs only the replacement #185 console.

The focused handoff test starts with a disposable #191 preparation and one
accepted upload and create. It checks that #185 reopens the same store, refuses
a replacement synthetic key before a provider read, and collects the original
remote job. The original operation receipt digests are identical. Both
consoles read the same scientific rows, selected attempts and member usage,
including the frozen binary rows. Run installed test `^0067-` with the #191
variables from the ordinary record and the #185 variables below.

## Focused offline verification

Install pairwiseLLM with tests, using the Linux socket filter from the
[installed backend check](p1-installed-check.md) and a task-specific
`TMPDIR`. Point `PAIRWISELLM_TEST_OPENAI_PROGRESS` at the verified #185
console and `PAIRWISELLM_TEST_OPENAI_PROGRESS_FIXTURE` at
`scripts/openai_batch_fixture.py` from its reviewed tree. Set the original
pin and fixture paths as described in the ordinary and sealed records to
exercise the older lanes.

```r
testthat::test_package("pairwiseLLM", filter = "^(0050|0054|0056|0065|0066)-")
```

The installed tests observe progress while the collecting child is alive,
interrupt that child through R, and verify the original receipt bytes and
the upload/create ledger. They exercise partial exit with zero missing local
members, settled exit with a synthetic member failure, scientific admission,
and a missing terminal envelope. A separate child writes 8,640 valid events
over a virtual day, above the 1 MiB capture limit used by ordinary commands.
