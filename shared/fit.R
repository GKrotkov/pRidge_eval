# Fitting pRidge and its baselines on a design matrix (see event_design()).

LAMBDA_GRID <- eval(formals(scoutR::fit_pridge)$grid)

# scoutR::fit_pridge(), but on a design matrix rather than matches, so a
# training subset keeps every team's column (a team with no training matches
# gets its prior), and returning the LOOCV-chosen lambda as well.
fit_scalar_pridge <- function(design, response, priors) {
    mses <- scoutR::pridge_lambda_cv(design, response, priors, LAMBDA_GRID,
                                     plot_mses = FALSE, n_cores = 1)
    lambda <- LAMBDA_GRID[which.min(mses)]
    list(coefs = scoutR::prior_ridge(design, response, lambda, priors),
         lambda = lambda)
}

opr_coefs <- function(design, response) {
    setNames(coef(lm(response ~ 0 + design)), colnames(design))
}
