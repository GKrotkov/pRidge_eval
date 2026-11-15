# Shared helpers for the pRidge evaluation pipelines.
#
# Response vectors come from scoutR:::pridge_response(matches, response_name),
# so the pipelines evaluate exactly the response that scoutR::fit_pridge() fits:
# "unpenalized" (score minus foul points, the scoutR default) or "score"
# (official total, including foul points).

# Comparison results file, e.g.
# data/pridge_vs_opr/pct_imp_unpenalized_2016_to_2026.rda
results_path <- function(baseline, response_name, years){
    paste0("data/pridge_vs_", baseline, "/pct_imp_", response_name, "_",
           min(years), "_to_", max(years), ".rda")
}

# Load one cached year written by 1_pull_data.R
load_year_data <- function(year, data_dir = "data/raw/"){
    filename <- file.path(data_dir, paste0("year_", year, ".rda"))

    if (!file.exists(filename)) {
        stop("No data file found for year ", year,
             ". Run 1_pull_data.R first.")
    }

    load(filename)  # Loads 'year_data' object
    return(year_data)
}

# Load the cached years and flatten them into per-event lookups.
# Returns event_keys, event_data_lookup (keyed by event) and qualifier_events
# (event metadata for joining onto results).
load_events <- function(years, data_dir = "data/raw/"){
    all_year_data <- lapply(years, function(year){
        cat("Loading data for year", year, "...")
        year_data <- load_year_data(year, data_dir)
        cat(" Done\n")
        year_data
    })

    event_data_lookup <- do.call(
        c, lapply(all_year_data, function(yd){yd$event_data})
    )
    qualifier_events <- dplyr::bind_rows(
        lapply(all_year_data, function(yd){yd$events_metadata})
    )

    list(event_keys = names(event_data_lookup),
         event_data_lookup = event_data_lookup,
         qualifier_events = qualifier_events)
}
