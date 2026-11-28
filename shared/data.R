# Loading cached events, building model inputs, and saving results.
# Run every script from the repository root.

# Alliance score minus the foul points awarded to it (scoutR's default).
# Total-score analyses are kept in legacy/.
RESPONSE <- "unpenalized"

YEARS <- setdiff(2016:2026, 2020:2021)  # no qualifying events in 2020-21

load_year <- function(year) {
    path <- sprintf("data/raw/year_%d.rda", year)
    if (!file.exists(path)) stop(path, " is missing; run pull_data/pull_data.R")
    load(path)
    year_data
}

# Every event in `years`: keys, cached data by key, and TBA event metadata
load_events <- function(years = YEARS) {
    by_year <- lapply(years, load_year)
    data <- do.call(c, lapply(by_year, `[[`, "event_data"))
    list(keys = names(data), data = data,
         metadata = dplyr::bind_rows(lapply(by_year, `[[`, "events_metadata")))
}

# Model inputs for one event. Rows are alliances, blue alliances then red,
# so row i and row n_matches + i are the two sides of match i.
event_design <- function(event) as.matrix(scoutR::lineup_design_matrix(event$matches))
event_response <- function(event) unname(scoutR:::pridge_response(event$matches, RESPONSE))

# Reorder (and trim) named team values to match the design matrix columns
by_team <- function(values, design) {
    values[match(colnames(design), scoutR:::tf(names(values)))]
}

# Pre-event Statbotics EPA, the pRidge prior
start_epas <- function(event) {
    epas <- sapply(event$team_events, function(te) te$epa$stats$start)
    names(epas) <- sapply(event$team_events, function(te) te$team)
    epas
}

# e.g. data/pridge_vs_opr/pct_imp_unpenalized_2016_to_2026.rda
results_path <- function(pipeline, years = YEARS) {
    sprintf("data/%s/pct_imp_%s_%d_to_%d.rda",
            pipeline, RESPONSE, min(years), max(years))
}

save_results <- function(result, pipeline, years = YEARS) {
    path <- results_path(pipeline, years)
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    run_info <- c(attr(result, "run_info"), response = RESPONSE,
                  scoutR_version = as.character(packageVersion("scoutR")))
    save(result, run_info, file = path)
    cat("Saved", path, "\n")
}
