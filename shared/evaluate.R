# Scoring fitted coefficients, and running an evaluation over every event.
# Designs and responses are stacked blue alliances then red (see event_design()).

mse <- function(coefs, design, response) {
    mean((drop(design %*% coefs) - response)^2)
}

winner_accuracy <- function(coefs, design, response) {
    blue <- seq_len(nrow(design) / 2)
    predicted <- drop(design %*% coefs)
    mean((predicted[blue] > predicted[-blue]) == (response[blue] > response[-blue]))
}

pct_improvement <- function(baseline_mse, model_mse) {
    100 * (baseline_mse - model_mse) / baseline_mse
}

# Mean over k folds of fold_metrics(train, test), a named numeric vector.
# Folds split matches, so both alliances of a match land in the same fold.
cross_validate <- function(design, response, fold_metrics, k = 4) {
    set.seed(449)
    n_matches <- nrow(design) / 2
    fold_of_match <- sample(rep(seq_len(k), length.out = n_matches))

    per_fold <- sapply(seq_len(k), function(fold) {
        test <- rep(fold_of_match == fold, 2)
        fold_metrics(
            train = list(design = design[!test, ], response = response[!test]),
            test  = list(design = design[test, ],  response = response[test])
        )
    })
    as.list(rowMeans(per_fold))
}

# Run evaluate(event) on every event in parallel, one result row per event,
# joined to the event's metadata. A failed event keeps its error message.
evaluate_events <- function(events, evaluate,
                            n_cores = parallel::detectCores() - 1) {
    started <- Sys.time()
    rows <- parallel::mclapply(events$keys, function(key) {
        tryCatch(as.data.frame(evaluate(events$data[[key]])),
                 error = function(e) data.frame(error = conditionMessage(e)))
    }, mc.cores = n_cores, mc.preschedule = FALSE)

    result <- dplyr::bind_rows(data.frame(error = character()), rows) |>
        dplyr::mutate(key = events$keys) |>
        dplyr::left_join(events$metadata, by = "key") |>
        dplyr::relocate(key, year, week) |>
        dplyr::relocate(error, .after = dplyr::last_col())
    run_time <- Sys.time() - started
    attr(result, "run_info") <- list(n_cores = n_cores, run_time = run_time)
    cat(sum(is.na(result$error)), "of", nrow(result), "events evaluated in",
        format(run_time), "\n")
    result
}

require_matches <- function(event, at_least = 1) {
    if (is.null(event$matches)) stop("no data: ", event$error_message)
    if (nrow(event$matches) < at_least) stop("too few matches")
}
