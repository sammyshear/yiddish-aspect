here::i_am("src/Plots.R")
library(readr)
library(dplyr)
library(DescTools)
library(ggplot2)
library(knitr)

plot_and_sum <- function(my_tab, my_plot_path) {
  my_chi <- chisq.test(my_tab)
  my_sum <- tibble(
    n = sum(my_tab),
    cramers_v = CramerV(my_tab),
    chi_sq = unname(my_chi$statistic),
    p_value = my_chi$p.value
  )

  my_p <- my_chi$stdres |>
    as.table() |>
    as.data.frame(responseName = "residual") |>
    ggplot(aes(x = prefix, y = verb_tag, fill = residual)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(residual, 1))) +
    xlab("Prefix") +
    ylab("Tag") +
    scale_fill_gradient2(
      low = "firebrick",
      mid = "white",
      high = "steelblue",
      midpoint = 0
    ) +
    theme_minimal() +
    labs(
      title = "Association between prefix and base verb's semantic tag",
      subtitle = sprintf(
        "Cramér's V = %.3f | p = %.3g | N = %d",
        my_sum$cramers_v,
        my_sum$p_value,
        my_sum$n
      ),
      fill = "Standardized\nresidual"
    )

  ggsave(my_plot_path, my_p)
  my_sum
}

data_df <- read_csv(
  here::here("data/for_analysis/data.csv"),
  show_col_types = FALSE
)

true_tab <- data_df |>
  filter(perfective == "TRUE", !is.na(prefix), !is.na(verb_tag)) |>
  with(table(prefix, verb_tag))

true_or_uncertain_tab <- data_df |>
  filter(perfective != "FALSE", !is.na(prefix), !is.na(verb_tag)) |>
  with(table(prefix, verb_tag))

true_sum <- plot_and_sum(
  true_tab,
  here::here("outputs/plots/perfective_plot.png")
)
true_or_uncertain_sum <- plot_and_sum(
  true_or_uncertain_tab,
  here::here("outputs/plots/perfective_and_uncertain_plot.png")
)

cat(
  kable(true_sum, "latex"),
  file = here::here("outputs/tex/perfective_table.tex")
)

cat(
  kable(true_or_uncertain_sum, "latex"),
  file = here::here("outputs/tex/perfective_and_uncertain_table.tex")
)
