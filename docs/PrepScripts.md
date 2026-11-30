# Prep Scripts

These are the R scripts used for prepping the data, both before the manual annotation and any other post-annotation prep for the statistical analysis.

## txt2csv.R

This script grabs every raw transcript (which are stored as `txt` files) in `data/raw` and converts it into one big `csv` file called `data/pre/merged.csv` which contains the source filename, the speaker, and the utterance on a line. It defines a function `txt2csv` which is called at the bottom of the file to create the merged `csv` file with the relevant parameters. If the directory structure differs such that `data/raw` and `data/pre` are not the correct paths, the function call can be changed to match.

> [!NOTE]
> The transcripts are basically already in a `tsv` format (with a `\t` delimiter), but were not designed in a way that they are automatically parsable, which is why there is some manipulation required for the `read_delim` call.

### function txt2csv

This function first recursively globs every `txt` file in the supplied directory (`my_dir`), escapes all quotes present in each file with the `readr` double quote method, reads those individual files into their own dataframes with `readr`, and finally merges those dataframes into a single one which is written to the final `csv` file (at `my_csv_filepath`).

#### Parameters

- `my_dir`: the path to the directory to take raw `txt` files from.
- `my_csv_filepath`: the path to save the final `csv` file to, including a file name, but not the file extension.

## PotentialUtterancesCsv.R

This script is designed to read a `csv` file in the format which `txt2csv.R` produces and clean the resulting dataframe to only include an interviewee's utterances which match a Regular Expression to determine a use of the tested construction within the utterance (a matched utterance does not mean that the construction is used for the "perfective aspect," just that it follows that shape). The dataframe also includes adjacent utterances for additional context and whether that adjacent context was spoken by the interviewee or interviewer (different for each side). The final "matched" dataframe is written to a new `csv`, in this case called `data/pre/matched.csv`. It defines two functions: `clean_speakers` and `match_utterances` which are called in tandem at the bottom of the file.

### function clean_speakers

This function reads a `csv` file (`my_csv`), performs an operation to clean the filename column to be identical to the speaker column, adds adjacent utterances to each row as context columns with identified speaker roles, then drops rows where the speaker of the main utterance is not the interviewee, drops the `filename` column, and returns the final dataframe.

#### Parameters

- `my_csv`: the path to the input `csv` file (should be in the format of a `csv` file created by `txt2csv.R`)

### function match_utterances

This function reads a dataframe (`my_df`) and drops all rows where the utterance does not match a Regular Expression `\\b(oys|op|oyf|far|tse|der|tsu|ayn|ba)(\\w{2,}(n|t))\\b` which filters to only utterances that use the prefix+verb construction I am testing. It then additionally drops any already known false positive matches and returns the final dataframe.

#### Parameters

- `my_df`: the dataframe that should have its utterances matched with the regex.

## AnnotationExtras.R

This script includes the function `add_annotation_columns` used in other scripts.

### function add_annotation_columns

This function adds four columns to a dataframe (`my_df`): the prefix, the verb without the prefix, an empty column for an annotator to enter semantic tags, and an empty column for an annotator to input whether something is perfective or not. It also filters out any sentences with "insufficient" context (the utterance without the verb has a length less than 30).

#### Parameters

- `my_df`: the dataframe intended for modification.

## GenerateWorkCsvs.R

This script generates the `csv` files used for the manual annotation process, which is intended to be done in batches of 50 utterances. It uses the function `add_annotation_columns` (stored in `AnnotationExtras.R`) to add columns to further help with and also contain the annotations, and defines the function `generate_work_csvs` which reads a "matched" `csv` and produces new `csv` files for each annotation batch.

> [!WARNING]
> The batches are intended to contain a random selection of utterances so that no batch contains only or primarily one speaker in case not every utterance is required or able to be annotated. This is designed to ensure some level of speaker variation within what does get annotated (and allow for preliminary statistical analysis before all batches are complete), but because of this choice, any regeneration of the work `csv` files will potentially lead to repeated utterances and/or loss of utterances if not all batches are (re)annotated after the regeneration. If any batch is complete but not all intended batches, you should presumably not regenerate the files.

### function generate_work_csvs

This function reads a `csv` file (`my_base_csv`), in this case in the format of `merged.csv` from `PotentialUtterances.R`, adds the annotation columns from `add_annotation_columns`, then shuffles the rows and splits the dataframe into `csv` files with `num_rows` maximum rows each, stored in the directory at the path of `my_work_dir`.

#### Parameters

- `my_base_csv`: the input `csv` file.
- `num_rows`: the number of rows to set as the maximum in a batch.
- `my_work_dir`: the output path for all of the `csv` files.

## BaseVerbsList.R

This script uses the `add_annotation_columns` function and provides a `txt` file in `data/work` with a list of all verbs and their matched prefixes. It is not intended for any specific data preparation tasks, rather it serves as the way to decide on which semantic tags are relevant to include in the testing.
