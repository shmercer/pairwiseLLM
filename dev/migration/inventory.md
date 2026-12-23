# v1.6.0 migration inventory

The source of record is the [v1.6.0 tree](https://github.com/shmercer/pairwiseLLM/tree/3d31c270fa9757ec12557a50ca24f50b72d8ad93).
The exported surface comes from [NAMESPACE](../../NAMESPACE). Wildcards below
group exported names with the same proposed disposition. Dispositions apply
after P0 and depend on coverage and approval.

## Exported R interfaces

| Exports and important arguments | Current contract and proposed disposition |
| --- | --- |
| `read_samples_df()`, `read_samples_dir()`, `trait_description()`, `make_pairs()`, `sample_pairs()`, `sample_reverse_pairs()`, `alternate_pair_order()`, `randomize_pair_order()`, `compute_reverse_consistency()`, `check_positional_bias()` | **Retain** R input, trait guidance, pairing, orientations and diagnostics. |
| `llm_compare_pair()`, `submit_llm_pairs()` | **Adapt** in P3. Preserve IDs and texts or `pairs`, trait and model selection, explicit backend/endpoint, and supported raw-evidence and progress choices. `prompt_template`, `api_key`, provider-specific `...`, `parallel`, `workers`, `execution_control` and `save_path` need documented translations, replacements or explicit rejection. Existing bulk parallelism and checkpoint behavior vary by route. |
| Seven provider-specific `*_compare_pair_live()` and seven `submit_*_pairs_live()` exports | **Deprecate and remove at 2.0** with backend-oriented replacements. Includes OpenAI, Anthropic, Gemini Developer, Vertex, Together, Ollama and TypeSafe. Migration of legacy Together, Ollama and remaining Vertex capabilities depends on upstream support. |
| `llm_submit_pairs_batch()`, `llm_download_batch_results()`, `llm_submit_pairs_multi_batch()`, `llm_resume_multi_batches()` | **Adapt or replace** in P4. The single Batch convenience wrapper may wait and collect, and `llm_download_batch_results(x, ...)` extracts existing results rather than polling. Preserve useful convenience and offline extraction for supported saved objects. Expose native prepare/submit/status/collect with durable handles. Translate or retire provider kwargs, `include_thoughts`, `batch_size`/`n_segments`, `interval_seconds`, retention/CSV flags, and `openai_max_retries` where contracts differ. |
| `build_*_batch_requests()`, `run_*_batch_pipeline()`, `parse_*_batch_output()`, `*_create_batch()`, `*_get_batch()`, `*_poll_batch_until_complete()`, `anthropic_download_batch_results()`, `gemini_download_batch_results()`, `openai_upload_batch_file()`, `openai_download_batch_output()`, `openai_download_batch_errors()`, `write_openai_batch_file()` | **Deprecate and remove at 2.0** after documenting v1.6.0 workflows and any supported offline historical result import. JudgmentLLM owns provider request construction, job control and parsing. |
| `estimate_llm_pairs_cost()` | **Adapt** the R pilot-design and extrapolation workflow if the backend exposes enough usage/plan evidence. Preserve the meaning of `mode`, `test_strategy`, `n_test`, `seed`, user pricing/discount inputs, budget quantile, and retained pilot/remaining pairs. Estimation currently can execute paid pilot requests. Unknown backend cost or usage stays unavailable. |
| `check_llm_api_keys(verbose = TRUE)` | **Retain or wrap** familiar offline presence reporting. **Replace** private R resolution with public backend auth status for applicable configured-source diagnostics. Provider verification depends on a safe, separately authorized public capability. |
| `set_prompt_template()`, `get_prompt_template()`, `list_prompt_templates()`, `register_prompt_template()`, `remove_prompt_template()`, `build_prompt()` | **Adapt or replace** in P1. Preserve the authoring workflow, named/built-in/custom selection and any losslessly representable templates, including overwrite controls. Replace R rendering with exact backend preview. Preset metadata, custom persistence, full request inspection and unsupported legacy conversions depend on public contracts. |
| `build_bt_data()`, `build_btl_results_data()`, `build_elo_data()`, `fit_bt_model()`, `fit_bayes_btl_mcmc()`, `fit_elo_model()`, `bootstrap_bt_model()`, `scale_separation_reliability()`, `summarize_bt_fit()` | **Retain** estimators, default methods and input semantics. Add a versioned P2 import boundary before these helpers. Some existing projections generate occurrence IDs/timestamps or drop provenance. |
| `make_adaptive_judge_llm()`, `adaptive_rank()`, `adaptive_rank_start()`, `adaptive_rank_run_live()`, `adaptive_rank_resume()` | **Adapt the LLM path** in P5 and retain custom/replay judges. Keep meaningful `adaptive_config`, `btl_config`, `n_steps`, progress, `session_dir`, checkpoint cadence and logs. Map `judge_args`, model/route, trait/template and credential configuration explicitly. New bulk support must respect scientific round boundaries. |
| `make_adaptive_judge_replay()`, `make_adaptive_replay_reservoir()`, `validate_adaptive_replay()`, `save_adaptive_session()`, `load_adaptive_session()`, `validate_session_dir()`, `adaptive_get_logs()`, `adaptive_item_log()`, `adaptive_results_history()`, `adaptive_round_log()`, `adaptive_step_log()`, `summarize_adaptive()`, `summarize_items()`, `summarize_refits()` | **Retain** offline replay, compatible checkpoint loading and reporting. Persist the backend crosswalk as scientific provenance where needed for P5 reconciliation. |
| `prepare_link_input()`, `fit_link()`, `predict_link()`, `start_link_session()`, `resume_link_session()`, `load_link_session()`, `save_link_session()`, `prepare_linked_rubric_reference()`, `fit_rubric_calibration()`, `evaluate_rubric_predictions()` | **Retain** linked evidence, E1/E2/E3 estimation, calibration and integrity gates. Use the P5 judge boundary only where linked workflows request judgments. |
| `extract_warm_start_features()`, `warm_start_feature_schema()`, `warm_start_python_status()`, `prepare_warm_start_model()`, `fit_warm_start_model()`, `make_warm_start_cv_plan()`, `make_warm_start_prior()`, `ensemble_warm_start_models()`, `ensemble_warm_start_algorithms()`, `warm_start_coefficients()`, `list_warm_start_models()`, `register_warm_start_model()`, `remove_warm_start_model()`, `load_warm_start_model()`, `save_warm_start_model()` | **Retain** the scientific feature-extraction and model contracts, including the existing optional Python adapter in `inst/python/`. |
| `ensure_only_ollama_model_loaded()` | **Deprecate and remove at 2.0.** Local daemon/model management has no confirmed installed backend replacement at the examined pin. Document separately from hosted routes. |

## Execution and persistence boundaries

| Source | Migration relevance |
| --- | --- |
| `R/llm_backends.R`, `*_live.R`, `openai_params.R`, `gemini_params.R`, `httr2_retry.R`, `R/custom_id.R` | R resolves/renders/dispatches live requests today. Backend handles construction, controls, retries and physical IDs. Retain scientific occurrence IDs and verify presentation through the crosswalk. |
| `R/api_keys.R` | Legacy private resolver prefers explicit keys then R env vars. Legacy Gemini Developer and Vertex are distinct. Preserve familiar setup and defer aliases, precedence, keyring and ADC to the installed backend. |
| `R/prompt_template.R`, `R/traits.R`, `inst/templates/{default,test1,…,test5}.txt` | Legacy brace substitution for trait and two samples, built-in registry and custom options. Use the bias-tested variants as fixtures. Inspect old tags, placement and exact output instructions before claiming preservation. Keep R trait definitions and transfer rendering to the backend. |
| `R/llm_batch.R`, `R/llm_multi_batch.R`, `*_batch_api.R`, `R/openai_batch_cache.R`, `R/batch_retrieval.R` | Native OpenAI/Anthropic/Gemini transport. Legacy single-job result objects and multi-job `jobs_registry.csv`, request/output JSONL, segment pair RDS and optional results CSV describe v1.6.0 work. They are distinct from JudgmentLLM manifests and stores. |
| `R/decision_prompts.R`, `R/decision_results.R`, `R/openai_decisions.R`, `R/typesafe_live.R`, `R/decision_live.R`, `R/decision_bulk.R`, `R/decision_checkpoint.R` | Legacy Decisions single and managed bulk live. The CSV is a derived view. The `<save_path>.checkpoint` execution journal has an immutable RDS manifest, hash-chained events, workset fingerprints and a writer lock. A CSV alone provides no recovery proof. |
| `R/normalize_results.R`, `R/bt_model.R`, `R/bayes_btl_mcmc.R`, `R/btl_mcmc_ingest.R` | Legacy row/ID normalization supports multiple shapes. `build_bt_data()` projects `object1/object2/result` from observed winners. `build_btl_results_data()` can generate occurrence IDs and synthetic times. Reuse projections only after retaining original identity and source times separately. |
| `R/adaptive_rank.R`, `R/adaptive_run.R`, `R/adaptive_step.R`, `R/adaptive_pairing_strategy.R`, `R/adaptive_persist.R` | R judge callback and transactional step/round boundaries. Scientific RDS session stores state, metadata, step/round/link logs and optional fit and item logs. Introduce a recoverable execution reference without moving science into the provider store. |
| `R/link_session.R`, `R/link_legacy.R`, `R/rubric_*.R`, `R/warm_start_*_io.R`, `R/warm_start_model_artifact.R`, `inst/models/` | Linking has its own `link-session.rds`, allowed methods and integrity guards. Rubric, warm-start and model artifacts remain R scientific data. Existing exclusions for unsupported legacy Phase B formats still apply. |

## Historical backend review at the migration baseline

JudgmentLLM source [`4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139`](https://github.com/shmercer/judgmentLLM/tree/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139)
is the source review pin. The
[CLI contract](https://github.com/shmercer/judgmentLLM/blob/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/docs/cli-spec.md)
documents `validate`, `plan`, `templates preview --pair-uid`, `auth status`,
`run`, `runs list/status`, `resume`, `results export/provenance` and
route-specific `batch` operations. Use generative RunSpec V3 and Decisions
RunSpec V4 where supported, control envelope 1, normalized result schema 1, and
separately versioned plans, renderers and lifecycle audit manifests. This
inspection records the capabilities of the reviewed migration baseline.
For current admitted workflows, see the
[public execution contract](https://github.com/shmercer/judgmentLLM/blob/main/docs/public-execution.md)
and the [installed study guide](../../inst/examples/study-handoff/README.md).
Exact installed-artifact acceptance is tracked separately.

| Area | Observed support and remaining dependency |
| --- | --- |
| Discovery and authoring | `--version` gives a distribution version. The inspected public interface has human-readable `templates list`, `templates init`, and JSON preview, with no demonstrated versioned full capability inventory or machine-readable preset registry. Verify required roles, cache/request metadata and lossless legacy prompt variants. Request narrow public additions if needed. Coordinate [rubricLLM #27](https://github.com/shmercer/rubricLLM/issues/27), [#28](https://github.com/shmercer/rubricLLM/issues/28) and [#29](https://github.com/shmercer/rubricLLM/issues/29). |
| Credentials and launch | Public offline `auth status` exists. Authenticated `auth verify` is proposed. Review the accepted [rubricLLM CLI and launcher](https://github.com/shmercer/rubricLLM/blob/5e67e9b34f92d2a887a42945da981ccfd33cfae7/docs/backend-contract.md) and [credential handoff](https://github.com/shmercer/rubricLLM/blob/5e67e9b34f92d2a887a42945da981ccfd33cfae7/docs/credentials.md) at `5e67e9b34f92d2a887a42945da981ccfd33cfae7`. Reuse behavior where suitable, including direct POSIX exec and Windows executable handling, bounded UTF-8 output and best-effort tree cleanup. Its artifact pin differs. Verify selected-route override and Gemini sealed keyring flows with synthetic evidence. |
| Live, bulk and Decisions | Backend exposes separate live and managed bulk-live modes and conservative same-store recovery. Optional RPM is documented, while production token-rate control is rejected at this pin. Three native Decisions adapters expose forced Choice, with available confidence and probabilities. Verify pairwise live/bulk command scope and qualification per exact route with [JudgmentLLM #113](https://github.com/shmercer/judgmentLLM/issues/113). Decisions-specific scientific compatibility is assessed below. |
| Native Batch | OpenAI Responses and Chat Completions have separate synthetic Batch lifecycles. Anthropic V14 supports offline preparation and local inspection, and public remote controls are disabled at this pin. Gemini Developer V16 has scoped Linux/keyring sealed submit/refresh/collect, with remote cancellation and explicit task retry disabled. Its documented explicit native study output covers rubrics. Anthropic's documented exact native projection also covers rubrics. Pairwise text/synthetic Batch paths establish neither six exact CJ native schemas nor qualified serving. Link exact CJ projection/admission, partial collection, and cache dispositions to [#114](https://github.com/shmercer/judgmentLLM/issues/114), [#103](https://github.com/shmercer/judgmentLLM/issues/103) and [#57](https://github.com/shmercer/judgmentLLM/issues/57). |
| Broader parity | Track supported Vertex live capabilities independently of Gemini Developer. Together.ai and Ollama are lower-priority targets in the [backend provider matrix](https://github.com/shmercer/judgmentLLM/blob/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/docs/provider-matrix.md). Keep unavailable routes visible and use explicit unsupported diagnostics. |

### Frozen Decisions contrast

The legacy [`decision_cj_v1`](../../R/decision_prompts.R) commits
`SAMPLE_1`/`SAMPLE_2` and the `writing_trait` question. PairwiseLLM
defaults TypeSafe to `jev-1.13.0`. The examined JudgmentLLM
[TypeSafe route](https://github.com/shmercer/judgmentLLM/blob/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/docs/typesafe-decisions.md)
targets exact `jev-1.14.0` and its Choice contract uses presented aliases
`essay_01`/`essay_02`. The wire and prompt identities require separate
comparison before a migration may claim equivalent scientific conditions.

The [legacy validator](../../R/decision_results.R) rejects an explicit
selection whose probability trails the other by more than `1e-8`. The
examined [backend Choice normalization](https://github.com/shmercer/judgmentLLM/blob/4ee52b406b318e38cc9b5e0d60af3fb2bb2fe139/src/judgmentllm/decisions/interpretation.py)
maps the supplied choice through presented order and independently carries
probabilities and optional confidence. These are static source findings.
Use the proposed [synthetic acceptance cases](compatibility.md#frozen-decisions-contrast)
before deciding scientific admission. No new provider observation follows
from either branch of this comparison.
