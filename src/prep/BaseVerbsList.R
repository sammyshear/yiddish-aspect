here::i_am("src/prep/BaseVerbsList.R")
library(readr)

source(here::here("src/prep/AnnotationExtras.R"), local = TRUE)

matched_df <- read_csv("data/pre/matched.csv", col_types = "cccccc")

matched_df <- add_annotation_columns(matched_df)

distinct_df <- matched_df |>
  distinct(verb, .keep_all = TRUE) |>
  select(prefix, verb)

write_delim(distinct_df, "data/work/verbs.txt",
  delim = ":", col_names = FALSE
)
