here::i_am("src/prep/GenerateWorkCsvs.R")
library(dplyr)
library(readr)
library(withr)

source(here::here("src/prep/WordAnnotations.R"), local = TRUE)

balance_word_order <- function(words, matches_by_word, completed_words = character()) {
  words <- arrange(words, word)
  word_count <- nrow(words)
  completed <- words$word %in% completed_words
  by_prefix <- split(seq_len(word_count), words$prefix)
  prefix_sizes <- lengths(by_prefix)
  prefix_counts <- vapply(by_prefix, function(indices) sum(completed[indices]), integer(1))
  by_prefix <- lapply(by_prefix, function(indices) indices[!completed[indices]])

  speakers_by_word <- lapply(matches_by_word[words$word], function(matches) {
    unique(matches$speaker[!is.na(matches$speaker) & nzchar(matches$speaker)])
  })
  speakers <- unique(unlist(speakers_by_word, use.names = FALSE))
  speaker_ids <- lapply(speakers_by_word, match, table = speakers)
  speaker_counts <- tabulate(as.integer(unlist(speaker_ids[completed], use.names = FALSE)),
                             nbins = length(speakers))
  tie_order <- with_seed(42L, sample.int(word_count))
  result <- c(which(completed), integer(sum(!completed)))

  for (position in sum(completed) + seq_len(sum(!completed))) {
    # Scale shortfalls by the inventory size so prefix ties use exact counts.
    shortfall <- position * prefix_sizes - word_count * prefix_counts
    shortfall[prefix_counts == prefix_sizes] <- -Inf
    prefix <- which.max(shortfall)
    candidates <- by_prefix[[prefix]]

    coverage <- lapply(speaker_ids[candidates], function(ids) speaker_counts[ids])
    new_speakers <- vapply(coverage, function(counts) sum(counts == 0L), integer(1))
    speaker_weight <- vapply(coverage, function(counts) {
      sum(1 / (1 + counts)) / max(1L, length(counts))
    }, numeric(1))
    best <- order(-new_speakers, -speaker_weight, tie_order[candidates])[[1L]]
    word <- candidates[[best]]

    result[[position]] <- word
    prefix_counts[[prefix]] <- prefix_counts[[prefix]] + 1L
    by_prefix[[prefix]] <- candidates[-best]
    ids <- speaker_ids[[word]]
    speaker_counts[ids] <- speaker_counts[ids] + 1L
  }
  words[result, ]
}

generate_work_csvs <- function(my_base_csv, my_work_dir, annotations_path = NULL) {
  my_df <- read_csv(my_base_csv, col_types = "cccccc")
  stop_for_problems(my_df)

  matches <- generate_word_matches(my_df)
  my_words_df <- matches |>
    distinct(word, prefix, verb) |>
    mutate(verb_tag = NA, perfective = NA)
  if (anyDuplicated(my_words_df$word)) {
    stop("Multiple prefix/verb pairs share a word. Resolve the word key before exporting.")
  }

  completed_words <- character()
  if (!is.null(annotations_path)) {
    annotations <- read_word_annotations(annotations_path)
    completed_words <- annotations$word[annotations$status == "Complete"]
  }

  utterance_dir <- file.path(my_work_dir, "word_utterances")
  dir.create(utterance_dir, recursive = TRUE, showWarnings = FALSE)

  matches_by_word <- split(matches, matches$word)
  my_words_df <- balance_word_order(my_words_df, matches_by_word, completed_words)
  expected <- paste0("word_", my_words_df$word, "_df.csv", recycle0 = TRUE)
  for (i in seq_along(expected)) {
    write_csv(matches_by_word[[my_words_df$word[[i]]]], file.path(utterance_dir, expected[[i]]))
  }
  write_csv(my_words_df, file.path(my_work_dir, "all_words_df.csv"))

  existing <- list.files(utterance_dir, pattern = "^word_.+_df\\.csv$")
  stale <- file.path(utterance_dir, setdiff(existing, expected))
  stale <- stale[!dir.exists(stale)]
  if (length(stale)) {
    removed <- file.remove(stale)
    if (any(!removed)) {
      stop("Could not remove stale word CSVs: ", paste(basename(stale[!removed]), collapse = ", "))
    }
  }
}

generate_work_csvs("data/pre/matched.csv", "data/work/", "data/for_analysis/annotations.csv")
