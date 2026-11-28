# pRidge vs OPR: 4-fold cross-validated MSE and winner accuracy per event

library(scoutR)
for (f in c("data", "fit", "evaluate")) source(sprintf("shared/%s.R", f))

opr_comparison <- function(event) {
    require_matches(event, at_least = 4)
    design <- event_design(event)
    priors <- by_team(start_epas(event), design)

    cv <- cross_validate(design, event_response(event), function(train, test) {
        pridge <- fit_scalar_pridge(train$design, train$response, priors)
        opr <- opr_coefs(train$design, train$response)
        c(pridge_mse = mse(pridge$coefs, test$design, test$response),
          opr_mse    = mse(opr,          test$design, test$response),
          lambda_opt = pridge$lambda,
          pridge_acc = winner_accuracy(pridge$coefs, test$design, test$response),
          opr_acc    = winner_accuracy(opr,          test$design, test$response))
    })
    data.frame(pct_imp = pct_improvement(cv$opr_mse, cv$pridge_mse), cv)
}

load_events() |>
    evaluate_events(opr_comparison) |>
    save_results("pridge_vs_opr")
