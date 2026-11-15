# Legacy code

Earlier versions of the evaluation pipelines, kept for transparency and
traceability. The current pipelines live in `R/`.

Run every script from the repository root (paths such as `data/raw/` are
relative to it).

## `cached_penalized/`

The cached-data pipelines as they stood at commit `593e820` (2026-10-04), the
last version before the response changed from total score to unpenalized
score. Files are verbatim copies from that commit.

- Response: official alliance score, **including** foul points
  (`blue_score` / `red_score`).
- Input: the cached years in `data/raw/`, written by `R/1_pull_data.R`
  (unchanged since this version, so it is not duplicated here).
- Output: file names carry no response label, e.g.
  `data/pridge_vs_opr/pct_imp_2016_to_2026.rda` and
  `output/pridge_vs_opr_byyear.png`. They do not collide with the current
  pipelines' `..._unpenalized...` files.
- Run order: the `2_*` comparisons first, then `3_`, `4_bootstrap_cis.R`,
  `4_bootstrap_ci_viz.R`, `5_`, which read the comparison results.
- `2_adaptive_pridge_comparison.R` has `years <- 2026` hardcoded for testing.

The current pipelines can also produce total-score results by setting
`response_name <- "score"`.

## `live_api/`

The original pipelines, which call the TBA and Statbotics APIs on every run
(moved here from `R/live_api/`). They were replaced by the cached versions to
be polite to the APIs. Response is total score.

- Need TBA API access configured for scoutR.
- `combine_runs.R` looks for per-year `pct_improvement_<year>.rda` files
  directly under `data/pridge_vs_opr/` and `data/pridge_vs_epa/`; those files
  now sit in the `live_api/` subfolders of each, so the paths need adjusting
  before it will find them.
