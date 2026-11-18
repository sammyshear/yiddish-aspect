library(stringr)
library(dplyr)
library(readr)

clean_speakers <- function(my_csv) {
  my_df <- read_csv(my_csv, col_types = "ccc")
  my_df <- my_df |>
    mutate(
      filename = str_replace_all(
        filename, # nolint: object_usage_linter.
        regex("(data)|(raw)|((un)?reviewed)|\\/|(Tape\\d\\.la\\.txt)"),
        ""
      )
    ) |>
    mutate(
      filename = str_replace_all(
        filename,
        "(?<=\\w)(_)(?<=\\w)",
        " "
      )
    ) |>
    mutate(
      filename = str_replace_all(
        filename,
        "_",
        ""
      )
    ) |>
    mutate(filename = str_squish(filename))

  # add immediately adjacent rows of utterances as context columns
  my_df <- my_df |>
    mutate(
      speaker_role =
        if_else(speaker == filename, "interviewee", "interviewer"), # nolint: object_usage_linter
      .after = speaker
    ) |>
    mutate(
      context_before_role = lag(speaker_role), # nolint: object_usage_linter.
      context_before = lag(utterance), # nolint: object_usage_linter.
      .by = filename,
      .before = utterance
    ) |>
    mutate(
      context_after = lead(utterance), # nolint: object_usage_linter.
      context_after_role = lead(speaker_role), # nolint: object_usage_linter.
      .by = filename,
      .after = utterance
    )


  my_df <- my_df |>
    rowwise() |>
    filter(filename == speaker) |> # nolint: object_usage_linter.
    select(-filename) |>
    as_tibble()

  my_df
}

match_utterances <- function(my_df) {
  # remove known unwanted matches (i.e. tsuzamen), then filter to regex
  my_new_df <- my_df |>
    filter_out(
      str_detect(utterance, "\\btsuzamen\\b") # nolint: object_usage_linter.
    ) |>
    filter(
      str_detect(utterance, "\\b(oys|op|on|tsu|ayn|oyf|iber|avek|durkh|tsunoyf|unter|arop|arum|arayn)(\\w{2,}(n|t))\\b") # nolint: line_length_linter
    )

  my_new_df
}

matched <- match_utterances(clean_speakers("data/pre/merged.csv"))

write_csv(matched, "data/pre/matched.csv", quote = "all")
