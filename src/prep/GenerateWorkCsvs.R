here::i_am("src/prep/GenerateWorkCsvs.R")
library(dplyr)
library(readr)

source(here::here("src/prep/AnnotationExtras.R"), local = TRUE)

generate_work_csvs <- function(my_base_csv, num_rows, my_work_dir) {
  my_df <- read_csv(my_base_csv, col_types = "cccccc")

  my_df <- add_annotation_columns(my_df)

  my_shuffled_df <- my_df[sample(seq_len(nrow(my_df))), ]

  my_split_dfs <- split(
    my_shuffled_df,
    cut(seq_len(nrow(my_shuffled_df)),
      breaks = seq(1, nrow(my_shuffled_df), num_rows)
    )
  )

  lapply(seq_along(my_split_dfs), function(x) {
    df <- my_split_dfs[[x]]

    write_csv(df, paste0(my_work_dir, "df", x, ".csv"))
  })
}

generate_work_csvs("data/pre/matched.csv", 50, "data/work/todo/")
