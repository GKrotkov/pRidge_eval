# Bootstrap 95% CIs for pRidge's mean % improvement over OPR and EPA,
# overall and by year

library(tidyverse)
library(glue)
library(parallel)
source("shared/data.R")

B <- 1e6
n_cores <- max(1, detectCores() %/% 2)

bootstrap_ci <- function(pct_imp) {
    means <- replicate(B, mean(sample(pct_imp, replace = TRUE), na.rm = TRUE))
    quantile(means, c(0.025, 0.5, 0.975))
}

# Rows: Overall, then each year. Columns: year, n_events, lower, median, upper
bootstrap_bounds <- function(pipeline) {
    load(results_path(pipeline))
    by_year <- split(result$pct_imp, result$year)

    cl <- makeCluster(n_cores)
    on.exit(stopCluster(cl))
    clusterSetRNGStream(cl, iseed = 449)
    clusterExport(cl, c("bootstrap_ci", "B"))

    bounds <- rbind(bootstrap_ci(result$pct_imp),
                    do.call(rbind, parLapply(cl, by_year, bootstrap_ci)))
    tibble(year = c("Overall", names(by_year)),
           n_events = c(nrow(result), lengths(by_year)),
           lower = bounds[, 1], median = bounds[, 2], upper = bounds[, 3])
}

set.seed(449)
bounds_opr <- bootstrap_bounds("pridge_vs_opr")
bounds_epa <- bootstrap_bounds("pridge_vs_epa")

ci_label <- function(b) glue("({round(b$lower, 1)}%, {round(b$median, 1)}%, {round(b$upper, 1)}%)")
bounds_tbl <- tibble(`Year` = bounds_opr$year,
                     `# Events` = bounds_opr$n_events,
                     `OPR Baseline` = ci_label(bounds_opr),
                     `EPA Baseline` = ci_label(bounds_epa))

response_name <- RESPONSE
save(bounds_opr, bounds_epa, bounds_tbl, response_name,
     file = sprintf("data/bootstrap_results_%s.rda", RESPONSE))
