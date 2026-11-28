# Next-match prediction: for each qual match i, fit on matches 1..(i - 1) and
# predict match i. This is the fair way to compare a regression like pRidge
# with EPA, an Elo-style rating updated after every match.

# Each team's pre-match EPA for every qual match it played
pre_match_epas <- function(event) {
    purrr::map(event$team_matches, function(tm) data.frame(
        team = tm$team,
        match = as.integer(sub(".*_qm", "", tm$match)),
        time = tm$time,
        epa = tm$epa$total_points
    )) |>
        purrr::list_rbind() |>
        dplyr::arrange(time)
}

# The EPA each team carried into match i: its pre-match EPA from its latest
# match at or before i
epas_entering <- function(epas, i) {
    latest <- epas[epas$match <= i, ] |>
        dplyr::slice_max(match, by = team, with_ties = FALSE)
    setNames(latest$epa, latest$team)
}

# The EPA each team carried into the event, the pRidge prior
first_epas <- function(epas) {
    first <- dplyr::slice_min(epas, time, by = team, with_ties = FALSE)
    setNames(first$epa, first$team)
}

# Squared error predicting the blue alliance's score, and whether the
# predicted winner won. `design` and `response` hold match i's two rows.
score_next_match <- function(coefs, design, response) {
    c(sq_error = (response[1] - sum(design[1, ] * coefs))^2,
      correct = winner_accuracy(coefs, design, response))
}

# Next-match MSE and winner accuracy for pRidge, EPA and OPR, plus summary
# statistics of the lambdas pRidge chose along the way.
next_match_comparison <- function(event) {
    require_matches(event)
    design <- event_design(event)
    response <- event_response(event)
    epas <- pre_match_epas(event)
    priors <- by_team(first_epas(epas), design)

    n_matches <- nrow(event$matches)
    # Start once OPR is estimable (one row per team), plus two matches margin
    first <- floor(length(event$teams) / 2) + 2
    if (n_matches < first) stop("too few matches")

    per_match <- sapply(first:n_matches, function(i) {
        past <- c(seq_len(i - 1), n_matches + seq_len(i - 1))
        now <- c(i, n_matches + i)
        pridge <- fit_scalar_pridge(design[past, ], response[past], priors)
        predictors <- list(
            pridge = pridge$coefs,
            epa = by_team(epas_entering(epas, i), design),
            opr = opr_coefs(design[past, ], response[past])
        )
        c(lambda = pridge$lambda,
          unlist(lapply(predictors, score_next_match, design[now, ], response[now])))
    })

    lambdas <- per_match["lambda", ]
    metric <- function(model, stat) mean(per_match[paste0(model, ".", stat), ])
    data.frame(
        pridge_mse = metric("pridge", "sq_error"),
        epa_mse    = metric("epa", "sq_error"),
        opr_mse    = metric("opr", "sq_error"),
        pridge_acc = metric("pridge", "correct"),
        epa_acc    = metric("epa", "correct"),
        opr_acc    = metric("opr", "correct"),
        lambda_mean = mean(lambdas), lambda_median = median(lambdas),
        lambda_sd = sd(lambdas), lambda_max = max(lambdas), lambda_min = min(lambdas)
    )
}
