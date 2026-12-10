here::i_am("src/prep/WordAnnotations.R")
source(here::here("src/prep/AnnotationExtras.R"), local = TRUE)

read_annotation_csv <- function(path, columns) {
  data <- readr::read_csv(path, col_types = readr::cols(.default = "c"),
                          na = "", trim_ws = FALSE, show_col_types = FALSE)
  readr::stop_for_problems(data)
  missing <- setdiff(columns, names(data))
  if (length(missing)) {
    stop(basename(path), " is missing columns: ", paste(missing, collapse = ", "))
  }
  data
}

word_columns <- c("word", "prefix", "verb")
utterance_columns <- c("speaker", "context_before_role", "context_before",
                       "utterance", "context_after", "context_after_role")
match_columns <- c(word_columns, utterance_columns, "match_index")

check_word_keys <- function(words) {
  if (anyNA(words[word_columns]) ||
      any(!stringr::str_detect(words$word, "^\\w+$")) ||
      any(words$word != paste0(words$prefix, words$verb)) ||
      anyDuplicated(words$word)) {
    stop("Word keys must be unique spellings with a consistent prefix and verb. Resolve the export before annotating.")
  }
}

load_word_inputs <- function(root = here::here()) {
  work <- file.path(root, "data/work")
  words <- read_annotation_csv(file.path(work, "all_words_df.csv"), word_columns)
  words <- words[word_columns]
  check_word_keys(words)
  shared <- file.path(root, "data/pre/matched.csv")
  matches <- NULL
  if (file.exists(shared)) {
    matches <- generate_word_matches(read_annotation_csv(shared, utterance_columns))
    keys <- distinct(matches, word, prefix, verb)
    check_word_keys(keys)
    if (nrow(keys) != nrow(words) || nrow(inner_join(words, keys, by = word_columns)) != nrow(words)) {
      stop("The inventory and data/pre/matched.csv disagree. Regenerate the work CSVs before annotating.")
    }
  }
  list(words = words, matches = matches, work = work)
}

word_examples <- function(inputs, word) {
  key <- inputs$words[match(word, inputs$words$word), , drop = FALSE]
  if (length(word) != 1L || is.na(key$word)) stop("Unknown word.")
  matches <- inputs$matches
  if (is.null(matches)) {
    path <- file.path(inputs$work, "word_utterances", paste0("word_", word, "_df.csv"))
    matches <- read_annotation_csv(path, match_columns)
    matches$match_index <- readr::parse_integer(matches$match_index)
    readr::stop_for_problems(matches$match_index)
    if (anyNA(matches$match_index) || any(matches$match_index < 1L)) {
      stop("Invalid match positions in ", path)
    }
  } else {
    matches <- matches[matches$word == word, , drop = FALSE]
  }
  if (!nrow(matches) || anyNA(matches[word_columns]) ||
      any(matches$word != key$word | matches$prefix != key$prefix | matches$verb != key$verb)) {
    stop("Utterance keys disagree with the inventory for ", word, ".")
  }
  matches[match_columns]
}

annotation_columns <- c("word", "frame_id", "perfective", "status", "note")

read_word_annotations <- function(path) {
  if (!file.exists(path)) {
    return(tibble::as_tibble(setNames(rep(list(character()), length(annotation_columns)),
                                     annotation_columns)))
  }
  rows <- read_annotation_csv(path, annotation_columns)[annotation_columns]
  if (anyNA(rows$word) || anyDuplicated(rows$word) ||
      any(!rows$status %in% c("Complete", "Needs review")) ||
      any(rows$status == "Complete" & (is.na(rows$frame_id) | is.na(rows$perfective)))) {
    stop("Invalid word keys or statuses in ", path)
  }
  rows
}

join_word_annotations <- function(data, annotations) {
  left_join(data, annotations, by = "word", relationship = "many-to-one")
}

save_word_annotation <- function(path, row, original) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  lock <- paste0(path, ".lock")
  if (!dir.create(lock, showWarnings = FALSE)) {
    stop("Could not lock the annotations file. Retry after the other save finishes.")
  }
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  current <- read_word_annotations(path)
  existing <- current[current$word == row$word, , drop = FALSE]
  if (!identical(as.list(existing), as.list(original))) {
    stop("This word changed in another session. Reopen the app before revising it.")
  }
  updated <- bind_rows(current[current$word != row$word, , drop = FALSE], row)
  temp <- tempfile(".annotations-", tmpdir = dirname(path))
  on.exit(unlink(temp), add = TRUE)
  readr::write_csv(updated, temp, na = "")
  if (!file.rename(temp, path)) stop("Could not replace ", path)
  updated
}

load_annotated_words <- function(root = here::here()) {
  inputs <- load_word_inputs(root)
  annotations <- read_word_annotations(file.path(root, "data/for_analysis/annotations.csv"))
  matches <- inputs$matches
  if (is.null(matches)) {
    matches <- bind_rows(lapply(inputs$words$word, function(word) word_examples(inputs, word)))
  }
  list(
    words = join_word_annotations(inputs$words, annotations),
    matches = join_word_annotations(matches, annotations),
    unmatched_annotations = anti_join(annotations, inputs$words, by = "word")
  )
}
