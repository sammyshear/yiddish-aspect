here::i_am("src/prep/AnnotationExtras.R")
library(dplyr)
library(stringr)

prefixed_verb_pattern <- paste0(
  "\\b(oys|op|on|tsu|ayn|oyf|iber|avek|durkh|tsunoyf|far|tse|ba|",
  "der|ant|unter|arop|arum|arayn)(\\w{2,}(n|t))\\b"
)

add_word_columns_for_annotation <- function(my_df) {
  captures <- str_match_all(my_df$utterance, prefixed_verb_pattern)
  counts <- vapply(captures, nrow, integer(1))
  matched <- do.call(rbind, captures)

  # Keep the position among all matches, even if another match is filtered out.
  as_tibble(my_df)[rep(seq_len(nrow(my_df)), counts), ] |>
    mutate(
      prefix = if (length(counts)) matched[, 2] else character(),
      verb = if (length(counts)) matched[, 3] else character(),
      match_index = sequence(counts)
    ) |>
    filter(!is.na(prefix)) |>
    filter_out(str_length(utterance) - str_length(prefix) - str_length(verb) < 30)
}

generate_word_matches <- function(my_df) {
  add_word_columns_for_annotation(my_df) |>
    mutate(word = paste0(prefix, verb)) |>
    select(word, prefix, verb, speaker, context_before_role, context_before,
           utterance, context_after, context_after_role, match_index)
}
