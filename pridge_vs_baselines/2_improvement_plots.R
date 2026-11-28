# Plots of pRidge % improvement over OPR and EPA, and a winner-accuracy table

library(tidyverse)
library(ggbeeswarm)
library(gt)
source("shared/data.R")

load_result <- function(pipeline) {
    load(results_path(pipeline))
    result
}
vs_opr <- load_result("pridge_vs_opr")
vs_epa <- load_result("pridge_vs_epa")

improvement_plot <- function(result, baseline, metric, by,
                             breaks = waiver()) {
    result$period <- as.character(if (by == "year") result$year else result$week + 1)
    ggplot(result, aes(x = period, y = pct_imp / 100)) +
        geom_boxplot(width = 0.6, alpha = 0.8, fill = "darkred") +
        geom_quasirandom(alpha = 0.4, shape = 21, size = 1, width = 0.4) +
        geom_hline(yintercept = 0, lty = 2) +
        coord_flip() +
        theme_bw() +
        scale_y_continuous(breaks = breaks, labels = scales::percent) +
        scale_x_discrete(limits = rev) +
        labs(title = sprintf("pRidge %% improvement over %s by %s", baseline,
                             if (by == "year") "year" else "competition week"),
             subtitle = sprintf("By %s per event (%s score)", metric, RESPONSE),
             x = str_to_title(by), y = "% Improvement")
}

save_plot <- function(plot, name) {
    ggsave(sprintf("output/%s_%s.png", name, RESPONSE), plot,
           width = 6, height = 6, units = "in")
}

for (by in c("year", "week")) {
    improvement_plot(vs_opr, "OPR", "cross-validated MSE", by) |>
        save_plot(paste0("pridge_vs_opr_by", by))
    improvement_plot(vs_epa, "EPA", "next-match-prediction MSE", by,
                     breaks = seq(-0.6, 0.7, by = 0.2)) |>
        save_plot(paste0("pridge_vs_epa_by", by))
}

# Not apples to apples: EPA accuracy is from next-match prediction, OPR and
# pRidge accuracy from cross-validation.
accuracy <- vs_opr |>
    group_by(Year = year) |>
    summarize(`# Events` = n(),
              OPR = mean(opr_acc, na.rm = TRUE),
              pRidge = mean(pridge_acc, na.rm = TRUE)) |>
    left_join(vs_epa |> group_by(Year = year) |>
                  summarize(EPA = mean(epa_acc, na.rm = TRUE)),
              by = "Year") |>
    relocate(EPA, .before = pRidge)

models <- c("OPR", "EPA", "pRidge")
best_model <- models[apply(accuracy[models], 1, which.max)]
n_events <- accuracy$`# Events`

table <- gt(accuracy) |>
    tab_header(title = "pRidge accuracy comparisons",
               subtitle = paste("Response:", RESPONSE, "score")) |>
    fmt_percent(columns = all_of(models)) |>
    grand_summary_rows(columns = all_of(models),
                       fns = list(Overall ~ sum(. * n_events) / sum(n_events)),
                       fmt = ~ fmt_percent(.))
for (model in models) {
    table <- tab_style(table, cell_text(weight = "bold"),
                       cells_body(columns = model, rows = best_model == model))
}
table
