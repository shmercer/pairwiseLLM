# Stable v1.6.0 release and documentation

| Evidence | Identity |
| --- | --- |
| Published GitHub release and scientific reference | [v1.6.0](https://github.com/shmercer/pairwiseLLM/releases/tag/v1.6.0) at [`3d31c270fa9757ec12557a50ca24f50b72d8ad93`](https://github.com/shmercer/pairwiseLLM/commit/3d31c270fa9757ec12557a50ca24f50b72d8ad93) |
| Tag Extended verification | [Run 47570627102](https://github.com/shmercer/pairwiseLLM/actions/runs/47570627102). All five jobs passed. |
| Stable pkgdown build and deploy | [Run 47569547393](https://github.com/shmercer/pairwiseLLM/actions/runs/47569547393) deployed [`28e6444fa200e6801aeeb802b101deb22e354056`](https://github.com/shmercer/pairwiseLLM/commit/28e6444fa200e6801aeeb802b101deb22e354056) to `gh-pages` from the release source above. |
| Published site | [pairwiseLLM documentation](https://shmercer.github.io/pairwiseLLM/). Live pages matched the verified deployment in the release evidence. |
| Archived stable site | SHA-256 `0aa2a7d158c4dc07d2242e9e4b2e43091f1b757284acad5c6744aceef330a226` for the maintainer's `site.tar.gz` snapshot. |

Use `pak::pak("shmercer/pairwiseLLM@v1.6.0")` for stable workflows
through the migration. Record the exact package version and commit when
citing or reproducing an analysis.

## Development builds and the Pages freeze

On the merged development revision, [.github/workflows/pkgdown.yaml](../../.github/workflows/pkgdown.yaml)
retains the `master` push and manual build triggers. Each builds with
`contents: read` and has no deployment step. This freeze applies to the
workflow definition in the migration revision. Historical revisions and
historical workflow reruns retain their own definitions. Preserve the
existing published site, use the migration revision for build verification,
and leave redeployment for a separately approved release. P0 changes the
tracked workflow only.

From a local checkout with package, vignette and pkgdown dependencies and
Pandoc installed, run:

```sh
Rscript --vanilla -e 'pkgdown::build_site()'
```

The generated `docs/` directory is ignored. Open `docs/index.html` to
verify the homepage, release recommendation, version, articles, reference
index and changelog. To use the hosted build entry point locally after
installing dependencies, run
`pkgdown::build_site(new_process = FALSE, install = FALSE)`. Package and
documentation builds use offline examples. pkgdown can contact documentation
services, including its CRAN sidebar lookup. Keep scientific examples
independent of credentials and JudgmentLLM.
