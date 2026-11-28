# pRidge_eval

Evaluating the Prior Ridge (pRidge) model against OPR & EPA baselines for FRC data

Functions to fit Prior Ridge coefficients and do lambda cross validation can be found in the [scoutR package](https://github.com/GKrotkov/scoutR).

Every pipeline evaluates pRidge on unpenalized score (alliance score minus
foul points), matching the scoutR default. Run scripts from the repository
root (opening `pRidge_eval.Rproj` does this).

| Folder | What it does |
|---|---|
| `pull_data/` | Caches TBA and Statbotics data to `data/raw/`. Run this first. |
| `pridge_vs_baselines/` | pRidge vs OPR (cross-validated) and vs EPA (next-match prediction). Run the scripts in numbered order. |
| `next_match_pred/` | pRidge vs EPA and OPR, both by next-match prediction |
| `adaptive_vs_scalar/` | Adaptive per-team lambda vs a single lambda |
| `ternary_vs_scalar/` | Per-team lambda chosen from three values vs a single lambda |
| `shared/` | Helpers the pipelines source: data loading (`data.R`), fitting (`fit.R`), scoring and parallel runs (`evaluate.R`), next-match prediction (`next_match.R`) |
| `data/` | Cached inputs and results. `data/README.md` records which response each file uses and where it came from. |
| `legacy/` | Earlier pipelines on total score. `legacy/README.md` explains how to replicate the published paper. |

The comparison scripts in `pridge_vs_baselines/1_*`, `next_match_pred/`,
`adaptive_vs_scalar/` and `ternary_vs_scalar/` take hours. They use all but
one core, through forked processes (macOS and Linux only).
