here::i_am("src/prep/MergeCompleted.R")
library(readr)
library(dplyr)

csvs <- list.files(
  here::here("data/work/completed"),
  full.names = TRUE,
  pattern = "*.csv"
)

merged <- lapply(csvs, read_csv, show_col_types = FALSE) |> bind_rows()

merged <- merged |>
  select(
    -(c(context_before_role, context_before, context_after, context_after_role))
  )

write_csv(merged, here::here("data/for_analysis/data.csv"))
