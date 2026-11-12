#' Compiling several text files into a single CSV file
library(devtools)
library(readr)
library(dplyr)

txt2csv <- function(mydir, mycsvfilepath) {
  # Get the names of all the txt files (and only txt files)
  myfiles <- list.files(mydir,
    full.names = TRUE,
    pattern = "*.txt", recursive = TRUE
  )

  # create a list of dataframes containing the text
  mytxts <- lapply(
    myfiles, read_delim,
    col_names = c("speaker", "start", "end", "utterance"),
    col_select = all_of(c("speaker", "utterance")),
    delim = "\t",
    col_types = "c__c",
    id = "filename"
  )

  mytxtsdf <- bind_rows(mytxts)


  write.table(mytxtsdf,
    file = paste0(mycsvfilepath, ".csv"),
    sep = ",", row.names = FALSE, col.names = TRUE
  )
  # now check your folder to see the csv file
  message(paste0(
    "Your CSV file is called ", paste0(mycsvfilepath, ".csv"),
    " and can be found in ", getwd()
  ))
}

txt2csv("data/raw", "data/pre/merged")
