# Distributions of the lambdas pRidge chose in the OPR and EPA comparisons

library(tidyverse)
source("shared/data.R")

load(results_path("pridge_vs_opr"))
vs_opr <- select(result, key, opt_opr = lambda_opt)
load(results_path("pridge_vs_epa"))
vs_epa <- select(result, key, mean_epa = lambda_mean, median_epa = lambda_median,
                 sd_epa = lambda_sd, max_epa = lambda_max, min_epa = lambda_min)

lambdas <- inner_join(vs_opr, vs_epa, by = "key") |>
    pivot_longer(-key, names_to = "type", values_to = "lambda")

lambda_density <- function(lambdas) {
    ggplot(lambdas, aes(x = lambda, color = type)) +
        geom_density() +
        theme_bw()
}

lambda_density(lambdas)
lambda_density(filter(lambdas, type %in% c("max_epa", "min_epa", "sd_epa", "opt_opr")))
