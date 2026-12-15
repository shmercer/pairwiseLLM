# Original #39 comparative study materials

The [original JudgmentLLM #39 sources] contain the unchanged 13 independent
criteria and forced-choice prompt. The prompt is for English argumentative
essays written by ninth-grade German-speaking learners on the statement
“The internet makes traveling unnecessary.” The invented examples in
`essays-synthetic.csv` are on that topic.

To preview the original prompt and Overall Writing Quality criterion using
the current streamed walkthrough, point the preparation script at both
original files. Replace `STUDY_NATIVE_DIR` with the local path to the
original `examples/study-native` directory.

```sh
Rscript --vanilla prepare-comparative.R essays-synthetic.csv \
  STUDY_NATIVE_DIR/sources/cj/criteria_13_traits.yaml \
  STUDY_NATIVE_DIR/sources/cj/prompts/cj_13_independent_score_only.txt \
  overall_writing_quality study-preview
```

The first occurrence `001` presents `001`, then `002`. Occurrence `002`
reverses that order and links back to occurrence `001`. Occurrence `003`
repeats the first presentation with repetition index 1. All three keep
the original left/right IDs and pair ID. This demonstration selects one
criterion and leaves study allocation to the study team.

The earlier synthetic walkthrough ZIP includes copies of the #39 sources
and two CSV exports from a separate run on the earlier ordinary Gemini
route ([pairwiseLLM #409] and [JudgmentLLM #244]). Its early export shows three planned and zero admitted comparisons.
Its later export shows three planned and three admitted. The ZIP's
verification note identifies the exact archived snapshots. To replay them,
use that run's original store, schedule, preparation reference, and its
compatible installed reader. The retained CSVs can be inspected on their
own. The current walkthrough creates and exports a new streamed run.

[original JudgmentLLM #39 sources]: https://github.com/shmercer/judgmentllm/tree/4721f7fa66a84308546ccc6cb7918c714c1ce2a1/examples/study-native/sources/cj

[pairwiseLLM #409]: https://github.com/shmercer/pairwiseLLM/pull/409
[JudgmentLLM #244]: https://github.com/shmercer/judgmentllm/pull/244
