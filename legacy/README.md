# Legacy code

Earlier versions of the evaluation pipelines, kept for transparency and
traceability. The current pipelines are in the top-level folders (see the
main README).

Run every script from the repository root (paths such as `data/raw/` are
relative to it).

## `cached_penalized/`: the published paper

The pipelines behind the published paper, as they stood at commit `593e820`
(2026-10-04). They are verbatim copies from that commit and byte-identical to
the `R/` folder of the manuscript repository (`GKrotkov/pridge_jsdss`). The one
addition is `2_adaptive_pridge_comparison.R`, which is not in the paper.

- Response: official alliance score, **including** foul points
  (`blue_score` / `red_score`).
- Input: `data/raw/`, built by `1_pull_data.R`. The raw files are
  byte-identical to the manuscript repository's.
- Output: file names carry no response label, e.g.
  `data/pridge_vs_opr/pct_imp_2016_to_2026.rda`.

### Replicating the paper

All of the paper's results come from three files, plus `data/raw/year_2025.rda`
for its lambda cross-validation example:

| The paper loads | Here, the identical file is |
|---|---|
| `data/pridge_vs_opr/pct_imp_2016_to_2026.rda` | `data/pridge_vs_opr/pct_imp_score_2016_to_2026.rda` |
| `data/pridge_vs_epa/pct_imp_2016_to_2026.rda` | `data/pridge_vs_epa/pct_imp_score_2016_to_2026.rda` |
| `data/bootstrap_results.rda` | `data/bootstrap_results_score.rda` |

The files were renamed with a `score` label in commit `83c2c0a`. To rebuild
them from `data/raw/`, run these from the repository root:

```bash
Rscript legacy/cached_penalized/2_pridge_opr_comparison.R  # hours
Rscript legacy/cached_penalized/2_pridge_epa_comparison.R  # hours
Rscript legacy/cached_penalized/4_bootstrap_cis.R
```

They write the paper's file names, so their output can be compared directly
with the `score` files. On 2026-11-28, the OPR and EPA functions were run on
four events, and their results were identical to the paper's files.

- **The bootstrap is only reproducible up to Monte Carlo noise.** The overall
  intervals come from `set.seed(449)` and reproduce exactly. The per-year
  intervals use one random-number stream per core, so on a machine with a
  different core count they can differ in the last reported digit.
- **Do not re-run `1_pull_data.R` or `pull_data/pull_data.R`.** They re-fetch
  from the APIs and overwrite any year cached more than a week ago, which would
  replace the paper's inputs. The originals stay in git history.
- **To remake the figures without re-running:** the `3_`, `4_bootstrap_ci_viz.R`
  and `5_` scripts load the unlabeled names. Copy the three `score` files to
  those names first.
- `2_adaptive_pridge_comparison.R` has `years <- 2026` hardcoded for testing.

## `live_api/`

The original pipelines, which call the TBA and Statbotics APIs on every run
(moved here from `R/live_api/`). They were replaced by the cached versions to
be polite to the APIs. Response is total score.

- Need TBA API access configured for scoutR.
- `combine_runs.R` looks for per-year `pct_improvement_<year>.rda` files
  directly under `data/pridge_vs_opr/` and `data/pridge_vs_epa/`; those files
  now sit in the `live_api/` subfolders of each, so the paths need adjusting
  before it will find them.
