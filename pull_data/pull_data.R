# Cache every qualifying event's TBA and Statbotics data to data/raw/, one
# file per year, so the pipelines never call the APIs. Years fetched in the
# last week are skipped; delete a year's file to re-fetch it.

library(scoutR)
source("shared/data.R")

MAX_AGE_DAYS <- 7

fetch_event <- function(key) {
    cat("  ", key, "\n")
    tryCatch(list(
        matches = event_matches(key, match_type = "quals"),
        team_events = team_events_sb(event = key),     # pre-event EPA (priors)
        team_matches = team_matches_sb(event = key, elim = FALSE),  # EPA by match
        teams = event_teams(key, keys = TRUE),
        fetch_success = TRUE, fetch_timestamp = Sys.time(), error_message = NA
    ), error = function(e) {
        warning("Failed to fetch ", key, ": ", conditionMessage(e))
        list(fetch_success = FALSE, fetch_timestamp = Sys.time(),
             error_message = conditionMessage(e))
    })
}

fetch_year <- function(year) {
    started <- Sys.time()
    qualifiers <- events(year, official = TRUE) |>
        dplyr::filter(event_type %in% c(0, 1))  # regionals and districts
    cat(year, ":", nrow(qualifiers), "qualifying events\n")

    event_data <- lapply(setNames(qualifiers$key, qualifiers$key), function(key) {
        Sys.sleep(0.1)  # be polite to the APIs
        fetch_event(key)
    })
    failed <- names(Filter(function(e) !e$fetch_success, event_data))
    if (length(failed) > 0) cat("  failed:", failed, "\n")

    list(year = year, events_metadata = qualifiers, event_data = event_data,
         fetch_metadata = list(
             fetch_timestamp = Sys.time(), execution_time = Sys.time() - started,
             n_events_total = nrow(qualifiers),
             n_events_success = length(event_data) - length(failed),
             n_events_failed = length(failed), failed_events = failed))
}

is_fresh <- function(year) {
    path <- sprintf("data/raw/year_%d.rda", year)
    file.exists(path) && difftime(Sys.time(), load_year(year)$fetch_metadata$fetch_timestamp,
                                  units = "days") <= MAX_AGE_DAYS
}

dir.create("data/raw", showWarnings = FALSE, recursive = TRUE)
for (year in YEARS) {
    if (is_fresh(year)) {
        cat(year, ": fetched within", MAX_AGE_DAYS, "days, skipping\n")
        next
    }
    year_data <- fetch_year(year)
    save(year_data, file = sprintf("data/raw/year_%d.rda", year))
}
