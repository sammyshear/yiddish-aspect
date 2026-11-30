here::i_am("src/prep/txt2csv.R")
library(devtools)
library(stringr)
library(readr)
library(dplyr)

txt2csv <- function(my_dir, my_csv_filepath) {
  my_files <- list.files(my_dir,
    full.names = TRUE,
    pattern = "*.txt", recursive = TRUE
  )

  my_txts <- my_files |>
    lapply(
      str_replace_all, "\"", "\"\""
    ) |>
    lapply(
      read_delim,
      col_names = c("speaker", "start", "end", "utterance"),
      col_select = all_of(c("speaker", "utterance")),
      delim = "\t",
      col_types = "c__c",
      id = "filename",
      quote = ""
    )

  my_txts_merged <- bind_rows(my_txts)


  write_csv(my_txts_merged, paste0(my_csv_filepath, ".csv"), quote = "all")
  message(paste0(
    "Your CSV file is called ", paste0(my_csv_filepath, ".csv"),
    " and can be found in ", getwd()
  ))
}

txt2csv("data/raw", "data/pre/merged")
