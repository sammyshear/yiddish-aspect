here::i_am("src/prep/AnnotationExtras.R")
library(dplyr)
library(stringr)

add_annotation_columns <- function(my_df) {
  # add prefix and verb columns
  my_df <- my_df |>
    rowwise() |>
    mutate(
      prefix = str_match(
        utterance, # nolint: object_usage_linter.
        "\\b(oys|op|oyf|far|tse|der|tsu|ayn|ba)(\\w{2,}(n|t))\\b" # nolint: line_length_linter.
      )[[2]]
    ) |>
    mutate(
      verb = str_match(
        utterance,
        "\\b(oys|op|oyf|far|tse|der|tsu|ayn|ba)(\\w{2,}(n|t))\\b" # nolint: line_length_linter.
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

  my_df
}
