here::i_am("src/prep/PotentialUtteranceCsv.R")
library(stringr)
library(dplyr)
library(readr)

source(here::here("src/prep/AnnotationExtras.R"), local = TRUE)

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
    ) |>
    select(-speaker_role)


  my_df <- my_df |>
    rowwise() |>
    filter(filename == speaker) |> # nolint: object_usage_linter.
    select(-filename) |>
    as_tibble()

  my_df
}

match_utterances <- function(my_df) {
  excluded_word_pattern <- paste0(
    "\\b(?:tsuzamen|ban(?:en)?|badoyern|antisemitn?|bakant|",
    "\\w+(?:shaft|keyt|heyt|hayt|erin)|barakn|banditn?|oysern?|",
    "tseykhn|fartroyert|tseltn?|derinen|tsevishn|farsht|balet|",
    "onderhalbn|farzamlungen)\\b"
  )

  my_df |>
    filter(str_detect(utterance, prefixed_verb_pattern)) |>
    filter_out(str_detect(utterance, excluded_word_pattern))
}

matched <- match_utterances(clean_speakers("data/pre/merged.csv"))

write_csv(matched, "data/pre/matched.csv", quote = "all")
