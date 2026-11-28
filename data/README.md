# Data

`raw/` holds one file per year of cached TBA and Statbotics data, written by
`pull_data/pull_data.R`. Every other folder holds results from the pipeline
of the same name. All result files are R `.rda` files containing a `result`
table with one row per event.

## Response

- **unpenalized**: an alliance's score minus the foul points it was awarded,
  `score - foulPoints`. The default in scoutR and in every current pipeline.
  A file name containing `unpenalized` uses this response.
- **total**: the official alliance score, including foul points. Used in the
  published paper. Files named `score`, or without a response label, use this
  response. The code that made them is in `legacy/`.

Every cached event with match data has foul-point columns, so scoutR's fallback
to total score (used when foul points are missing) never happens in this data.

## Renamed files

Files from runs before 2026-11-28 were labeled `no_foul_score` for the
unpenalized response. On 2026-11-28 they were renamed to `unpenalized`. Their
contents are unchanged, and they still contain the tag
`score_type = "no_foul_score"`. Each run is listed below by the commit that
added it.

| File | Response | Run |
|---|---|---|
| `pridge_vs_opr/pct_imp_unpenalized_2016_to_2026.rda` | unpenalized | `0caaff4` (2026-10-31) |
| `pridge_vs_epa/pct_imp_unpenalized_2016_to_2026.rda` | unpenalized | `55e7965` (2026-10-29) |
| `bootstrap_results_unpenalized.rda` | unpenalized | `bdff433` (2026-11-02), from the two files above |

There was an earlier version of the OPR file (`83c2c0a`, 2026-10-28), but only
99 of its 1389 events had results. The 2026-10-31 run replaced it: 1383 events
have results, and those 99 events agree with the earlier run to within 1e-13.
The `output/pridge_vs_opr_*_unpenalized.png` plots made in `90aff2c` came from
the 99-event version. They were remade from the current file on 2026-11-28.

### Can the current code reproduce them?

On 2026-11-28 the current pipelines were run on four 2026 events and
compared with the cached results:

- **OPR comparison, and adaptive and ternary vs scalar** (the last two on
  total score, against their total-score files): they match to within 1e-11.
- **EPA comparison and next-match prediction:** they match exactly once two
  roundings in the old code are added back. The current code drops both. The
  old code rounded pRidge coefficients to 2 decimals before predicting, which
  moved pRidge MSE by up to 0.25. It also rounded every output column to 2
  decimals.

## Total-score files

The first three rows are the published paper's results. `legacy/README.md`
explains how to replicate them.

| File | Run | Notes |
|---|---|---|
| `pridge_vs_opr/pct_imp_score_2016_to_2026.rda` | renamed in `83c2c0a` | was `pct_imp_2016_to_2026.rda`, the name the `legacy/cached_penalized/` scripts load |
| `pridge_vs_epa/pct_imp_score_2016_to_2026.rda` | renamed in `83c2c0a` | as above |
| `bootstrap_results_score.rda` | renamed in `83c2c0a` | was `bootstrap_results.rda` |
| `pridge_vs_opr/pct_imp_2016_to_2025.rda` | `e84fd3a` (2026-04-16) | |
| `pridge_vs_opr/pct_imp_2016_to_2025_cached.rda` | `eacb71f` (2026-04-15) | |
| `pridge_vs_epa/pct_imp_2016_to_2025.rda` | `06192ce` (2026-04-16) | |
| `next_match_pred/pct_imp_2016_to_2026.rda` | `86a62e7` (2026-05-05) | |
| `ternary_vs_scalar/pct_imp_2016_to_2026.rda` | `f315cfa` (2026-05-13) | |
| `ternary_vs_scalar/pct_imp_2026_to_2026.rda` | `f315cfa` (2026-05-13) | 2026 only |
| `adaptive_vs_scalar/pct_imp_2026_to_2026.rda` | `a44293e` (2026-05-18) | 2026 only |
| `*/live_api/` | | from `legacy/live_api/` |

## New results

Results from the current pipelines are named by `results_path()` in
`shared/data.R`, e.g. `pridge_vs_opr/pct_imp_unpenalized_2016_to_2026.rda`.
Re-running a pipeline overwrites its renamed file above, and the old version
stays in git history.
Alongside `result`, each file saves a `run_info` list with the response, the
scoutR version, the number of cores and the run time. An event that failed
has its message in the `error` column.
