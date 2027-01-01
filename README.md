
<!-- README-source-md5: 3c1efeee1d4b506cdde9f65df47d7336 -->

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

### JudgmentLLM workflows

Use the shared backend to preview fixed comparisons, run them live or
with provider Batch, and reopen the saved original. Start with [Compare
your own responses](vignettes/researcher-comparison.Rmd) and [setup,
providers and prompts](vignettes/judgmentllm-settings.Rmd). These guides
describe the coordinated release candidate, whose package versions and
platform downloads will be supplied with the release.

### Existing workflows (v1.6.0)

Start with the [published v1.6.0
release](https://github.com/shmercer/pairwiseLLM/releases/tag/v1.6.0),
the [offline example](#try-an-offline-example), and [Getting
Started](vignettes/getting-started.Rmd). Continue with the existing
provider, estimation, adaptive pairing, linking and calibration guides
below.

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
[Getting Started guide](vignettes/getting-started.Rmd) walks through
credentials, a small live run, failures, and saving results.

## Choose your next step

| I want to…                                           | Start with                                                                     |
|------------------------------------------------------|--------------------------------------------------------------------------------|
| Run my first analysis                                | [Getting Started](vignettes/getting-started.Rmd)                               |
| Prepare data or change the judging instructions      | [Data and prompts](vignettes/data-and-prompts.Rmd)                             |
| Choose comparisons as a run progresses               | [Adaptive pairing](vignettes/adaptive-pairing.Rmd)                             |
| Fit Bayesian scores to comparisons already collected | [Bayesian BTL](vignettes/bayesian-btl.Rmd)                                     |
| Convert Bayesian scores to rubric levels             | [Rubric calibration](vignettes/rubric-calibration.Rmd)                         |
| Place separate cohorts on a shared scale             | [Adaptive linking](vignettes/adaptive-linking.Rmd)                             |
| Submit and resume large fixed-pair jobs              | [Batch workflows](vignettes/advanced-batch-workflows.Rmd)                      |
| Estimate costs or recover interrupted work           | [Provider controls and recovery](vignettes/provider-controls-and-recovery.Rmd) |

## Providers and optional setup for v1.6.0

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
Configurations](vignettes/model-compatibility.Rmd) for dated evidence
and official catalogs. The package does not maintain an exhaustive model
allowlist or a current pricing catalog.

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
checks](vignettes/model-compatibility.Rmd#decision-model-live-qualification)
and [recovery
guide](vignettes/provider-controls-and-recovery.Rmd#decision-models-save-resume-and-inspect)
for tested models, safe resumption, and practical limits.

## Existing guides and statistical background

Practical guides show what to run and how to read the output. Design
articles explain the estimators, selection rules, assumptions, and
stopping criteria.

### First steps

- [Getting Started with pairwiseLLM](vignettes/getting-started.Rmd) —
  try an offline example, interpret scores, then collect your own
  comparisons.

### Data, providers, and batch workflows

- [Data Schemas and Prompt Management](vignettes/data-and-prompts.Rmd) —
  understand data transitions and manage built-in or custom prompt
  templates.
- [Provider Controls and
  Recovery](vignettes/provider-controls-and-recovery.Rmd) — configure
  provider-specific controls and recover from partial or failed jobs.
- [Backends and Tested Model
  Configurations](vignettes/model-compatibility.Rmd) — distinguish
  implemented backends, accepted identifiers, tested configurations, and
  availability.
- [Advanced: Submitting and Polling Multiple
  Batches](vignettes/advanced-batch-workflows.Rmd) — split, submit,
  resume, and combine multi-batch jobs.

### Adaptive ranking and linking

- [Guide: Adaptive Pairing](vignettes/adaptive-pairing.Rmd) — run,
  inspect, save, and resume an adaptive within-set ranking.
- [Guide: Adaptive Warm Start](vignettes/adaptive-warm-start.Rmd) —
  follow an offline example from writing features through model
  validation and predictions to BTL/TrueSkill starting scores; compare
  the two ensemble approaches.
- [Design: Adaptive Pairing](vignettes/within-set-adaptive-design.Rmd) —
  understand the within-set selection, refitting, and stopping design.
- [Guide: Adaptive Linking](vignettes/adaptive-linking.Rmd) — place
  separately ranked sets on a common scale with a practical
  hub-and-spoke workflow.
- [Guide: Linking Saved Comparisons](vignettes/linking-sessions.Rmd) —
  fit a link with saved comparisons, inspect the scores, and save or
  resume your work.
- [Design: Adaptive Linking](vignettes/adaptive-linking-design.Rmd) —
  understand the three linking models, their assumptions, and
  uncertainty.

### Modeling and bias

- [Guide: CJ Estimation, Reliability, and
  Evaluation](vignettes/adaptive-cj-workflow.Rmd) — distinguish adaptive
  selection, estimator choices, SSR and EAP reliability, score recovery,
  scale dispersion, bootstrap correction, and held-out prediction.
- [Guide: BT Bootstrap Bias Correction](vignettes/bt-bootstrap.Rmd) —
  simulate fixed or adaptive schedules and inspect corrected scores and
  Monte Carlo error.
- [Guide: Rubric Calibration](vignettes/rubric-calibration.Rmd) —
  convert completed CJ results to distribution-matched levels or human
  rubric categories.
- [Standalone Bayesian BTL with CmdStan](vignettes/bayesian-btl.Rmd) —
  fit and diagnose Bayesian Bradley–Terry–Luce models outside the
  adaptive workflow.
- [Prompt Template Positional Bias
  Testing](vignettes/prompt-template-bias.Rmd) — evaluate
  forward/reverse consistency and positional preference.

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
guide](vignettes/rubric-calibration.Rmd#what-the-research-shows) for the
findings and their practical implications.

------------------------------------------------------------------------

## Developer documentation

See [earlier JudgmentLLM workflows and
examples](dev/migration/researcher-documentation.md) for historical
compatibility, source builds, and reproducibility scripts.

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
