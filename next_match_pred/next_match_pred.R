# pRidge vs EPA and OPR, all by next-match-prediction MSE and winner accuracy

library(scoutR)
for (f in c("data", "fit", "evaluate", "next_match")) source(sprintf("shared/%s.R", f))

next_match_pred <- function(event) {
    nm <- next_match_comparison(event)
    data.frame(pridge_epa_pct_imp = pct_improvement(nm$epa_mse, nm$pridge_mse),
               pridge_opr_pct_imp = pct_improvement(nm$opr_mse, nm$pridge_mse),
               nm)
}

load_events() |>
    evaluate_events(next_match_pred) |>
    save_results("next_match_pred")
