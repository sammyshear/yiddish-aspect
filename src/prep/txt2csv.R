library(devtools)
library(stringr)
library(readr)
library(dplyr)

txt2csv <- function(mydir, mycsvfilepath) {
  myfiles <- list.files(mydir,
    full.names = TRUE,
    pattern = "*.txt", recursive = TRUE
  )

  mytxts <- myfiles |>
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

  mytxtsdf <- bind_rows(mytxts)


  write_csv(mytxtsdf, paste0(mycsvfilepath, ".csv"), quote = "all")
  message(paste0(
    "Your CSV file is called ", paste0(mycsvfilepath, ".csv"),
    " and can be found in ", getwd()
  ))
}

txt2csv("data/raw", "data/pre/merged")
