# Adaptive (per-team) lambda pRidge vs scalar lambda pRidge, by 4-fold
# cross-validated MSE per event

library(scoutR)
for (f in c("data", "fit", "evaluate")) source(sprintf("shared/%s.R", f))

# Adaptive pRidge, one reweighting step: team j's penalty is lambda * w_j with
# w_j = 1 / (pilot_j^2 + eps), where `pilot` holds scalar pRidge coefficients.
# Teams with large pilot coefficients are shrunk less. lambda is re-chosen by LOOCV.
fit_adaptive_pridge <- function(design, response, priors, pilot, eps = 1e-6) {
    weights <- 1 / (pilot^2 + eps)
    loocv_mses <- sapply(LAMBDA_GRID, function(lambda) {
        scoutR:::pridge_loocv(design, response, lambda * weights, priors)
    })
    lambda <- LAMBDA_GRID[which.min(loocv_mses)]
    prior_ridge(design, response, lambda * weights, priors)
}

adaptive_vs_scalar <- function(event) {
    require_matches(event, at_least = 4)
    design <- event_design(event)
    priors <- by_team(start_epas(event), design)

    cv <- cross_validate(design, event_response(event), function(train, test) {
        scalar <- fit_scalar_pridge(train$design, train$response, priors)
        adaptive <- fit_adaptive_pridge(train$design, train$response, priors,
                                        pilot = scalar$coefs)
        c(scalar_mse   = mse(scalar$coefs, test$design, test$response),
          adaptive_mse = mse(adaptive,     test$design, test$response),
          lambda_opt   = scalar$lambda)
    })
    data.frame(pct_imp = pct_improvement(cv$scalar_mse, cv$adaptive_mse), cv)
}

load_events() |>
    evaluate_events(adaptive_vs_scalar) |>
    save_results("adaptive_vs_scalar")
