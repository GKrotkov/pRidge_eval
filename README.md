# pRidge_eval

Evaluating the Prior Ridge (pRidge) model against OPR & EPA baselines for FRC data

Functions to fit Prior Ridge coefficients and do lambda cross validation can be found in the [scoutR package](https://github.com/GKrotkov/scoutR).

The current pipelines are in `R/` and evaluate pRidge on unpenalized score (alliance score minus foul points), matching the scoutR default.

Earlier versions are kept under `legacy/` for traceability (see `legacy/README.md`):

- `legacy/cached_penalized/`: the cached-data pipelines as run on total (penalized) score.
- `legacy/live_api/`: the original versions that call the TBA and Statbotics APIs every run. We have adopted an offline computation version to be polite to the APIs.
