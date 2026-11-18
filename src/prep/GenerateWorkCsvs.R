library(dplyr)
library(readr)
library(stringr)

generate_work_csvs <- function(my_base_csv, num_rows, my_work_dir) {
  my_df <- read_csv(my_base_csv, col_types = "cc")

  # add prefix and verb columns
  my_df <- my_df |>
    rowwise() |>
    mutate(
      prefix = str_match(
        utterance, # nolint: object_usage_linter.
        "\\b(oys|op|on|tsu|ayn|oyf|iber|avek|durkh|tsunoyf|unter|arop|arum|arayn)(\\w{2,}(n|t))\\b" # nolint: line_length_linter.
      )[[2]]
    ) |>
    mutate(
      verb = str_match(
        utterance,
        "\\b(oys|op|on|tsu|ayn|oyf|iber|avek|durkh|tsunoyf|unter|arop|arum|arayn)(\\w{2,}(n|t))\\b" # nolint: line_length_linter.
      )[[3]]
    ) |>
    as_tibble()


  # filter out any utterances with too little internal context
  my_df <- my_df |>
    filter_out(str_length(utterance) - str_length(prefix) - str_length(verb) < 30) # nolint: object_usage_linter, line_length_linter.

  # add all NA columsn for semantic tags and aspect boolean
  my_df <- my_df |>
    mutate(verb_tag = NA) |>
    mutate(perfective = NA)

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
