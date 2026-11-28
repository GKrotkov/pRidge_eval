# pRidge vs EPA: next-match-prediction MSE and winner accuracy per event.
# next_match_pred/ runs the same fits and also reports OPR.

library(scoutR)
for (f in c("data", "fit", "evaluate", "next_match")) source(sprintf("shared/%s.R", f))

epa_comparison <- function(event) {
    nm <- next_match_comparison(event)
    data.frame(pct_imp = pct_improvement(nm$epa_mse, nm$pridge_mse),
               dplyr::select(nm, -starts_with("opr")))
}

load_events() |>
    evaluate_events(epa_comparison) |>
    save_results("pridge_vs_epa")
