
<!-- README-source-md5: ac442f0ef4558de68a8b14c22cf7cc16 -->

<img src="man/figures/pairwiseLLM-banner.jpg"
     alt="pairwiseLLM: comparing two writing samples" width="100%">

# pairwiseLLM: Compare writing samples with LLMs

<!-- badges: start -->

[![Dev
version](https://img.shields.io/badge/dynamic/regex?label=dev%20version&color=green&url=https%3A%2F%2Fraw.githubusercontent.com%2Fshmercer%2FpairwiseLLM%2Fmaster%2FDESCRIPTION&search=%5EVersion%3A%5Cs*(.*)%24&replace=%241&flags=m)](https://github.com/shmercer/pairwiseLLM)
[![CRAN
status](https://www.r-pkg.org/badges/version/pairwiseLLM)](https://CRAN.R-project.org/package=pairwiseLLM)
[![R-CMD-check](https://github.com/shmercer/pairwiseLLM/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/shmercer/pairwiseLLM/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/shmercer/pairwiseLLM/graph/badge.svg)](https://app.codecov.io/gh/shmercer/pairwiseLLM)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://github.com/shmercer/pairwiseLLM/blob/master/LICENSE.md)
[![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
<!-- badges: end -->

`pairwiseLLM` helps you compare writing samples two at a time and turn
those comparisons into relative writing-quality scores. You choose the
aspect of writing to assess (the **trait**); a large language model
(LLM) judges each pair. You can also explore the analysis with the
package’s bundled example results. For new runs using project
references, your selected project folder holds a reference and the
backend retains the assessment record privately. Export the results you
intend to share.

## Choose your starting point

**Stable v1.6.0 for routine use.** Install the [published
release](https://github.com/shmercer/pairwiseLLM/releases/tag/v1.6.0)
using the [installation commands](#installation) and try the [offline
example](#try-an-offline-example). Then follow [Getting
Started](https://shmercer.github.io/pairwiseLLM/articles/getting-started.html)
to work with your own data. The [published
documentation](https://shmercer.github.io/pairwiseLLM/) covers v1.6.0.

**Use JudgmentLLM 0.1.0a4 with pairwiseLLM 1.6.0.9001.** Follow the
[installation guide](https://github.com/shmercer/judgmentLLM/blob/v0.1.0a4/docs/install-judgmentllm-for-r.md),
then run `pairwiseLLM::install_backend()` if the shared backend is
missing. Start with [Compare your own
responses](vignettes/researcher-comparison.Rmd).

| I want to…                                                                    | Start here                                                                                                               |
|-------------------------------------------------------------------------------|--------------------------------------------------------------------------------------------------------------------------|
| Run an editable offline Decisions study and reopen its cut                    | [RStudio study rehearsal](inst/examples/study-handoff/README.md#offline-decisions-from-plan-to-saved-results-in-rstudio) |
| Prepare a Gemini Batch comparison and inspect the request offline             | [Gemini writing comparison walkthrough](inst/examples/study-handoff/README.md)                                           |
| Prepare and recover a native Jev study with an authored presentation schedule | [Native Jev walkthrough](vignettes/provider-controls-and-recovery.Rmd#native-jev-1140-prepare-run-and-recover)           |
| Run and review an Anthropic comparative Batch study                           | [Anthropic comparative study walkthrough](inst/examples/anthropic-comparative/README.md)                                 |
| Run OpenAI comparative Batch in waves and export results                      | [OpenAI wave study walkthrough](inst/examples/openai-wave-study/README.md)                                               |

For saved managed Batch runs, record a local stop with
`stop_pairwise_batch()`. Use `cancel_pairwise_batch()` to request
cancellation of verified OpenAI or Anthropic jobs. Collect from the same
saved reference to verify a named cut. For managed live and bulk-live,
use `stop_pairwise_live_run()`. The [generative
workflow](inst/examples/study-handoff/generative-workflow.md) describes
what may still arrive after a stop.

In an installed development package, locate the bundled guides with
`system.file("examples", package = "pairwiseLLM")`. If the installation
includes vignettes, open *Provider Controls and Recovery* from the
package vignette index for the Jev walkthrough. Start with offline
preparation. Only run submission or live execution when you intend to
send study data and incur provider charges. See [developer installation
and migration](#developer-installation-and-migration) for development
installs and technical references.

## Installation

The package requires **R \>= 4.4**. Choose the source that matches the
version you need.

**GitHub stable (1.6.0, recommended).** Install the published tag with
the command below. The [stable
changelog](https://shmercer.github.io/pairwiseLLM/news/index.html)
covers changes and compatibility notes.

``` r
# install.packages("pak")
pak::pak("shmercer/pairwiseLLM@v1.6.0")
```

**CRAN.** This installs the version currently distributed by CRAN, which
can differ from the GitHub release described here.

``` r
install.packages("pairwiseLLM", repos = "https://cloud.r-project.org")
```

For reproducible analyses, record the tag and resolved commit (or the
exact CRAN version), R and dependency versions, estimator and settings,
and random seeds. Keep the original comparison evidence and saved
artifacts. For provider runs, record the model ID, endpoint, prompt and
request settings. Package pinning alone cannot reproduce a remote model
response, and provider aliases can change.

Optional tools depend on your task. The example below uses `sirt` for a
Bradley–Terry model. Bayesian and adaptive workflows additionally need
CmdStan; setup instructions are in their guides. You can prepare pairs
and prompts without either modeling tool.

## Try an offline example

This example uses **synthetic comparison outcomes** for 20 writing
samples. It makes no LLM requests and needs no API key. Install its
optional modeling package once:

``` r
install.packages("sirt")
```

``` r
library(pairwiseLLM)
data("example_writing_pairs", package = "pairwiseLLM")

# Turn the recorded winners into modeling data, then estimate relative scores.
bt_data <- build_bt_data(example_writing_pairs)
fit <- fit_bt_model(bt_data, engine = "sirt", verbose = FALSE)
scores <- fit$theta |> dplyr::arrange(dplyr::desc(theta))
head(scores, 5)
#> # A tibble: 5 × 3
#>   ID    theta    se
#>   <chr> <dbl> <dbl>
#> 1 S18   2.88  1.16
#> 2 S13   1.91  0.794
#> 3 S20   1.73  0.985
#> 4 S15   1.12  0.842
#> 5 S14   0.921 0.836
```

There is one row per writing sample. `ID` identifies the sample; higher
`theta` means stronger estimated writing on the assessed trait; `se` is
the standard error, a measure of uncertainty in that estimate. The table
is ordered from highest to lowest score. Small score differences should
be considered alongside uncertainty.

These scores are relative to this set of samples. They are **not rubric
grades**, and zero is not a pass/fail threshold. The synthetic example
demonstrates the workflow; it does not validate an LLM or an assessment.

## From your writing samples to scores

1.  **Prepare your data:** one row per sample with a unique `ID` and its
    `text`.
2.  **Choose a trait:** for example, overall quality or organization.
3.  **Collect comparisons:** create fixed pairs, or let adaptive pairing
    select the next pair as evidence accumulates.
4.  **Inspect results and estimate scores:** check failed comparisons
    and model diagnostics before interpreting rankings.
5.  **If needed, calibrate to a rubric:** use completed Bayesian scores
    and human rubric labels. Frequentist BT and Elo fits are not
    rubric-calibration inputs.

Cloud comparisons send your sample text and prompt to the selected
provider and can incur charges. Configure only that provider’s key. The
[Getting Started
guide](https://shmercer.github.io/pairwiseLLM/articles/getting-started.html)
walks through credentials, a small live run, failures, and saving
results.

## Choose your next step

| I want to…                                           | Start with                                                                                                            |
|------------------------------------------------------|-----------------------------------------------------------------------------------------------------------------------|
| Run my first analysis                                | [Getting Started](https://shmercer.github.io/pairwiseLLM/articles/getting-started.html)                               |
| Prepare data or change the judging instructions      | [Data and prompts](https://shmercer.github.io/pairwiseLLM/articles/data-and-prompts.html)                             |
| Choose comparisons as a run progresses               | [Adaptive pairing](https://shmercer.github.io/pairwiseLLM/articles/adaptive-pairing.html)                             |
| Fit Bayesian scores to comparisons already collected | [Bayesian BTL](https://shmercer.github.io/pairwiseLLM/articles/bayesian-btl.html)                                     |
| Convert Bayesian scores to rubric levels             | [Rubric calibration](https://shmercer.github.io/pairwiseLLM/articles/rubric-calibration.html)                         |
| Place separate cohorts on a shared scale             | [Adaptive linking](https://shmercer.github.io/pairwiseLLM/articles/adaptive-linking.html)                             |
| Submit and resume large fixed-pair jobs              | [Batch workflows](https://shmercer.github.io/pairwiseLLM/articles/advanced-batch-workflows.html)                      |
| Estimate costs or recover interrupted work           | [Provider controls and recovery](https://shmercer.github.io/pairwiseLLM/articles/provider-controls-and-recovery.html) |

## Providers and optional setup

A **backend** is the service that runs your chosen model. Live requests
return as they are processed; provider batch jobs are submitted for
later retrieval. Choose according to turnaround, provider support, and
workload, rather than a fixed number-of-pairs threshold.

| Backend     | Service                             | Live | Batch                     | Key environment variable |
|-------------|-------------------------------------|------|---------------------------|--------------------------|
| `openai`    | OpenAI (including opt-in Decisions) | Yes  | Generative endpoints only | `OPENAI_API_KEY`         |
| `anthropic` | Anthropic                           | Yes  | Yes                       | `ANTHROPIC_API_KEY`      |
| `gemini`    | Gemini Developer API                | Yes  | Yes                       | `GEMINI_API_KEY`         |
| `vertex`    | Vertex AI Gemini API                | Yes  | No                        | `VERTEX_API_KEY`         |
| `together`  | Together.ai                         | Yes  | No                        | `TOGETHER_API_KEY`       |
| `typesafe`  | TypeSafe Jev                        | Yes  | No                        | `TYPESAFE_API_KEY`       |
| `ollama`    | Local Ollama server                 | Yes  | No                        | None                     |

Gemini Developer API and Vertex use separate credentials. Ollama needs a
local server and model installation. Model availability and supported
controls can change; see [Backends and Tested Model
Configurations](https://shmercer.github.io/pairwiseLLM/articles/model-compatibility.html)
for dated evidence and official catalogs. The package does not maintain
an exhaustive model allowlist or a current pricing catalog.

### Decision models: a winner and two probabilities

OpenAI Decisions (`endpoint = "decisions"`) and TypeSafe Jev
(`backend = "typesafe"`) return a selected winner and a probability for
each presented sample. Both use live requests, including when processing
many pairs; provider-managed Batch is unsupported. They use the built-in
`decision_cj_v1` instructions, so omit the generative `prompt_template`
argument.

``` r
# Requires OPENAI_API_KEY; sends synthetic text and incurs usage charges.
trait <- trait_description("overall_quality")
decision <- llm_compare_pair(
  "A", "A clear synthetic explanation.", "B", "A vague synthetic explanation.",
  backend = "openai", model = "gpt-6-luna", endpoint = "decisions",
  trait_name = trait$name, trait_description = trait$description
)
decision[c("better_id", "p_sample_1", "p_sample_2")]
# For Jev, use backend = "typesafe", model = "jev-1.13.0",
# endpoint = "systemone", and configure TYPESAFE_API_KEY.
```

These are provider probabilities for this pair and presentation order;
they are not established probabilities that the assessment is correct.
BT scoring continues to use the binary winner. See the [model and
endpoint
checks](https://shmercer.github.io/pairwiseLLM/articles/model-compatibility.html#decision-model-live-qualification)
and [recovery
guide](https://shmercer.github.io/pairwiseLLM/articles/provider-controls-and-recovery.html#decision-models-save-resume-and-inspect)
for tested models, safe resumption, and practical limits.

## All guides and statistical background

Practical guides show what to run and how to read the output. Design
articles explain the estimators, selection rules, assumptions, and
stopping criteria.

### First steps

- [Getting Started with
  pairwiseLLM](https://shmercer.github.io/pairwiseLLM/articles/getting-started.html)
  — try an offline example, interpret scores, then collect your own
  comparisons.

### Data, providers, and batch workflows

- [Data Schemas and Prompt
  Management](https://shmercer.github.io/pairwiseLLM/articles/data-and-prompts.html)
  — understand data transitions and manage built-in or custom prompt
  templates.
- [Provider Controls and
  Recovery](https://shmercer.github.io/pairwiseLLM/articles/provider-controls-and-recovery.html)
  — configure provider-specific controls and recover from partial or
  failed jobs.
- [Backends and Tested Model
  Configurations](https://shmercer.github.io/pairwiseLLM/articles/model-compatibility.html)
  — distinguish implemented backends, accepted identifiers, tested
  configurations, and availability.
- [Advanced: Submitting and Polling Multiple
  Batches](https://shmercer.github.io/pairwiseLLM/articles/advanced-batch-workflows.html)
  — split, submit, resume, and combine multi-batch jobs.

### Adaptive ranking and linking

- [Guide: Adaptive
  Pairing](https://shmercer.github.io/pairwiseLLM/articles/adaptive-pairing.html)
  — run, inspect, save, and resume an adaptive within-set ranking.
- [Guide: Adaptive Warm
  Start](https://shmercer.github.io/pairwiseLLM/articles/adaptive-warm-start.html)
  — follow an offline example from writing features through model
  validation and predictions to BTL/TrueSkill starting scores; compare
  the two ensemble approaches.
- [Design: Adaptive
  Pairing](https://shmercer.github.io/pairwiseLLM/articles/within-set-adaptive-design.html)
  — understand the within-set selection, refitting, and stopping design.
- [Guide: Adaptive
  Linking](https://shmercer.github.io/pairwiseLLM/articles/adaptive-linking.html)
  — place separately ranked sets on a common scale with a practical
  hub-and-spoke workflow.
- [Guide: Linking Saved
  Comparisons](https://shmercer.github.io/pairwiseLLM/articles/linking-sessions.html)
  — fit a link with saved comparisons, inspect the scores, and save or
  resume your work.
- [Design: Adaptive
  Linking](https://shmercer.github.io/pairwiseLLM/articles/adaptive-linking-design.html)
  — understand the three linking models, their assumptions, and
  uncertainty.

### Modeling and bias

- [Guide: CJ Estimation, Reliability, and
  Evaluation](https://shmercer.github.io/pairwiseLLM/articles/adaptive-cj-workflow.html)
  — distinguish adaptive selection, estimator choices, SSR and EAP
  reliability, score recovery, scale dispersion, bootstrap correction,
  and held-out prediction.
- [Guide: BT Bootstrap Bias
  Correction](https://shmercer.github.io/pairwiseLLM/articles/bt-bootstrap.html)
  — simulate fixed or adaptive schedules and inspect corrected scores
  and Monte Carlo error.
- [Guide: Rubric
  Calibration](https://shmercer.github.io/pairwiseLLM/articles/rubric-calibration.html)
  — convert completed CJ results to distribution-matched levels or human
  rubric categories.
- [Standalone Bayesian BTL with
  CmdStan](https://shmercer.github.io/pairwiseLLM/articles/bayesian-btl.html)
  — fit and diagnose Bayesian Bradley–Terry–Luce models outside the
  adaptive workflow.
- [Prompt Template Positional Bias
  Testing](https://shmercer.github.io/pairwiseLLM/articles/prompt-template-bias.html)
  — evaluate forward/reverse consistency and positional preference.

## Research Studies Using pairwiseLLM

Matta, M., Keller-Margulis, M. A., & Mercer, S. H. (2026). *Screening
elementary writing with AI: Evidence for ChatGPT as a feasible
alternative to human ratings and specialized scoring models*
\[Preprint\]. Social Science Research Network.
<https://doi.org/10.2139/ssrn.7630098>

Examines ChatGPT-based comparative judgment writing assessment with 237
students in Grades 3–5. ChatGPT scores closely matched human comparative
judgments and predicted standardized writing performance comparably to
or better than human ratings, writeAlizer, PEG, and curriculum-based
writing measures. No statistically significant differences in predictive
validity were found between emerging bilingual students and their peers.

Mercer, S., & Reed, D. K. (2026). *Validity of large language model
comparative judgment for universal writing screening* \[Preprint\].
EdArXiv. <https://osf.io/preprints/edarxiv/4k9r8_v2>

Examines pairwise writing assessment with seven LLMs using samples from
students in Grades 3–6. Combining several writing samples per student
improved agreement with external assessments, while more expensive
models did not consistently provide better results.

Mercer, S. H. (2026). *Comparative judgment versus direct rubric scoring
with large language models: Effects of human-scored reference samples*
\[Preprint\]. SSRN. <https://doi.org/10.2139/ssrn.7549240>

Compares using human-scored examples to guide direct LLM scoring or to
convert pairwise comparisons into rubric scores. Pairwise comparisons
better preserved differences among essays, while direct scoring more
closely matched the scores assigned by human raters. See the [rubric
calibration
guide](https://shmercer.github.io/pairwiseLLM/articles/rubric-calibration.html#what-the-research-shows)
for the findings and their practical implications.

------------------------------------------------------------------------

## Developer installation and migration

For development, install a specific commit when reproducing a reviewed
study build. Use `master` when testing the current migration branch.
Researchers using approved builds can use the R packages supplied by the
study maintainer.

``` r
# install.packages("pak")
pak::pak("shmercer/pairwiseLLM@master")
```

If you use a development workflow that calls JudgmentLLM, run
`pairwiseLLM::check_setup(provider = "openai", quiet = FALSE)` with your
provider ID. It reports console discovery, version and reviewed build
identity offline. It checks for nonblank API-key variables in your R
session. Provider authentication and route access remain unknown. Use
`?pairwiseLLM::check_setup` for options and diagnostic meanings.

The development function `collect_pairwise_batch()` shows local
collection progress in interactive POSIX R sessions with the reviewed
JudgmentLLM console. Use `progress = TRUE` in scripts or
`progress = FALSE` for quiet collection.

For ordinary Haiku and Sonnet native comparative Batch, see the
development [Anthropic submission, recovery and collection
workflow](dev/migration/p4-anthropic-native-preparation.md#ordinary-submit-recover-and-collect).

For ordinary Gemini Developer native comparative Batch, the reviewed
JudgmentLLM \#256 wheel supports opt-in streamed File collection. Follow
the [configured Gemini Batch
workflow](dev/migration/p4-gemini-native-preparation.md#configured-streamed-result-files)
to collect and reopen a saved run.

For development comparisons with Gemini Developer Decisions,
`prepare_pairwise_decisions_run()` accepts an explicit grouped schedule
for ordinary live execution. See the [Gemini preparation and recovery
workflow](dev/migration/p3-decisions-recovery.md#prepare-start-and-recover-the-original-gemini-schedule).

For development research exports,
`publish_pairwise_decisions_result_cut()` saves a grouped OpenAI or
Gemini comparative Decisions cut and a reference for exact offline
reopening. Follow the [separate research cut
workflow](dev/migration/p3-decisions-recovery.md#publish-a-separate-research-cut)
for the verified JudgmentLLM wheel and source and destination
requirements.

For a verified comparative cut already imported into R, summarize usage
before joining to scientific rows. Grouped traits can share one physical
attempt.

``` r
# cut is the result of import_pairwise_batch_results() or
# import_pairwise_decisions_result_cut() on your original run.
usage <- pairwise_request_usage(cut)
pairwise_request_usage_summary(usage)
```

The summary shows known token sums and how many attempts lack each
counter. It preserves reported zeroes and counts charges by exact amount
and currency, with separate tables for reported and estimated charges.

## Contributing

Contributions to **pairwiseLLM** are very welcome!

- Bug reports (with reproducible examples when possible)

- Feature requests, ideas, and discussion

- Pull requests improving:

  - functionality
  - documentation
  - examples / vignettes
  - test coverage

- Modeling extensions

See the [migration
specification](https://github.com/shmercer/pairwiseLLM/blob/master/dev/migration/specification.md)
for the planned JudgmentLLM integration and scientific compatibility
criteria.

## Reporting issues

If you encounter a problem:

1.  Run:

    ``` r
    devtools::session_info()
    ```

2.  Include:

    - reproducible code
    - the error message
    - the model/backend involved
    - your operating system

3.  Open an issue at: <https://github.com/shmercer/pairwiseLLM/issues>

------------------------------------------------------------------------

## License

MIT License. See `LICENSE`.

------------------------------------------------------------------------

## Package Author and Maintainer

- **Sterett H. Mercer** – *University of British Columbia*<br>
  UBC Faculty Profile: <https://ecps.educ.ubc.ca/sterett-h-mercer/><br>
  ResearchGate: <https://www.researchgate.net/profile/Sterett_Mercer><br>
  Google Scholar:
  <https://scholar.google.ca/citations?user=YJg4svsAAAAJ&hl=en>

------------------------------------------------------------------------

## Citation

For the recommended stable release, use the citation below. For an
installed development build, use `citation("pairwiseLLM")` and record
the exact commit.

> Mercer, S. H. (2026). *pairwiseLLM: Pairwise writing quality
> comparisons with large language models* (Version 1.6.0) \[R package;
> Computer software\]. <https://github.com/shmercer/pairwiseLLM>
