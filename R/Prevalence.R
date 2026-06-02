library(dplyr)
library(ggplot2)
library(scales)
library(rlang)

plot_prevalence = function(data, outcome_var, outcome_name = NULL) {
  
  outcome_var = enquo(outcome_var)
  
  if (is.null(outcome_name)) {
    outcome_name = quo_name(outcome_var)
  }
  
  plot_df = data |>
    group_by(eventname, subtype) |>
    summarise(
      cnt = sum(!is.na(!!outcome_var)),
      disorder_cnt = sum(!!outcome_var == 1, na.rm = TRUE),
      pct = disorder_cnt / cnt,
      .groups = "drop"
    ) |>
    mutate(
      label = paste0(disorder_cnt, "/", cnt, " (", percent(pct, accuracy = 0.1), ")")
    )
  
  ggplot(plot_df, aes(x = eventname, y = pct, fill = subtype)) +
    geom_col(position = position_dodge(width = 0.9), width = 0.6) +
    geom_text(
      aes(label = label),
      position = position_dodge(width = 0.9),
      vjust = -0.2,
      size = 2
    ) +
    scale_y_continuous(labels = percent_format()) +
    labs(
      x = "Visit Year",
      y = paste0("Prevalence of ", outcome_name),
      fill = "Subtype"
    ) 
}
