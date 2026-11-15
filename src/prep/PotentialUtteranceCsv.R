library(stringr)
library(dplyr)
library(readr)

cleanspeakers <- function(mycsv) {
  mydf <- read_csv(mycsv, col_types = "ccc")
  mydf <- mydf |>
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

  mydf <- mydf |>
    rowwise() |>
    filter(filename == speaker) |> # nolint: object_usage_linter.
    select(-filename) |>
    as_tibble()

  mydf
}

matchutterances <- function(mydf) {
  mynewdf <- mydf |>
    filter(
      str_detect(utterance, "\\b(oys|op|on|tsu|ayn|oyf|iber|avek|durkh|tsunoyf|unter|arop|arum|arayn)(\\w{2,}(n|t))\\b") # nolint: line_length_linter, object_usage_linter.
    )

  mynewdf
}

matched <- matchutterances(cleanspeakers("data/pre/merged.csv"))

write_csv(matched, "data/pre/matched.csv", quote = "all")
