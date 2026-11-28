# Ternary (per-team) lambda pRidge vs scalar lambda pRidge, by 4-fold
# cross-validated MSE per event

library(scoutR)
for (f in c("data", "fit", "evaluate")) source(sprintf("shared/%s.R", f))

loocv_mse <- function(design, response, lambdas, priors) {
    scoutR:::pridge_loocv(design, response, lambdas, priors, mse = TRUE)
}

# Ternary pRidge: each team's lambda is the grid minimum, the scalar LOOCV
# lambda (lambda_star), or the grid maximum.
#  1. Start every team at lambda_star.
#  2. Greedy coordinate descent: give each team in turn whichever of the three
#     options minimizes LOOCV MSE, until a pass changes nothing or improves
#     MSE by less than `tol`.
#  3. Re-choose lambda_star over the grid for the teams still assigned to it.
# Returns the per-team lambdas.
fit_ternary_lambdas <- function(design, response, priors, lambda_star,
                                max_passes = 10, tol = 1e-4) {
    options <- c(min(LAMBDA_GRID), lambda_star, max(LAMBDA_GRID))
    lambdas <- rep(lambda_star, ncol(design))
    current_mse <- loocv_mse(design, response, lambdas, priors)

    for (pass in seq_len(max_passes)) {
        previous_mse <- current_mse
        n_changed <- 0
        for (team in seq_along(lambdas)) {
            option_mses <- sapply(options, function(option) {
                loocv_mse(design, response, replace(lambdas, team, option), priors)
            })
            best <- options[which.min(option_mses)]
            n_changed <- n_changed + (best != lambdas[team])
            lambdas[team] <- best
            current_mse <- min(option_mses)
        }
        if (n_changed == 0 || previous_mse - current_mse < tol) break
    }

    at_star <- lambdas == lambda_star
    if (any(at_star) && !all(at_star)) {
        star_mses <- sapply(LAMBDA_GRID, function(lambda) {
            loocv_mse(design, response, replace(lambdas, at_star, lambda), priors)
        })
        lambdas[at_star] <- LAMBDA_GRID[which.min(star_mses)]
    }
    lambdas
}

ternary_vs_scalar <- function(event) {
    require_matches(event, at_least = 4)
    design <- event_design(event)
    priors <- by_team(start_epas(event), design)

    cv <- cross_validate(design, event_response(event), function(train, test) {
        scalar <- fit_scalar_pridge(train$design, train$response, priors)
        lambdas <- fit_ternary_lambdas(train$design, train$response, priors,
                                       lambda_star = scalar$lambda)
        ternary <- prior_ridge(train$design, train$response, lambdas, priors)
        c(scalar_mse  = mse(scalar$coefs, test$design, test$response),
          ternary_mse = mse(ternary,      test$design, test$response),
          lambda_opt  = scalar$lambda)
    })
    data.frame(pct_imp = pct_improvement(cv$scalar_mse, cv$ternary_mse), cv)
}

load_events() |>
    evaluate_events(ternary_vs_scalar) |>
    save_results("ternary_vs_scalar")
