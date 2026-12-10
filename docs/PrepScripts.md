# Prep Scripts

These are the R scripts used for prepping the data, both before the manual annotation and any other post-annotation prep for the statistical analysis.

## txt2csv.R

### Function txt2csv(my_dir, my_csv_filepath)

- my_dir — Directory to search recursively for .txt transcripts.
- my_csv_filepath — Output path without the .csv extension.
- Writes filename, speaker, and utterance columns to the output CSV.

## PotentialUtteranceCsv.R

### Function clean_speakers(my_csv)

- my_csv — Path to the merged transcript CSV.
- Returns Interviewee utterances with the preceding and following utterances and their speaker roles.

### Function match_utterances(my_df)

- my_df — Data frame containing an utterance column.
- Returns Rows with at least one match to prefixed_verb_pattern, excluding whole utterances containing standalone tsuzamen, ban, or banen.

### Variable matched

- Candidate utterance table written to data/pre/matched.csv.

## AnnotationExtras.R

### Variable prefixed_verb_pattern

- Shared regular expression for candidate filtering and word extraction. Capture groups 1 and 2 contain the prefix and verb, respectively.

### Function add_word_columns_for_annotation(my_df)

- my_df — Candidate utterance data frame containing an utterance column.
- Returns One row per match, including repeated occurrences of the same word, with prefix, verb, and match_index. The match_index is the 1-based position among all matches in the utterance before filtering. Drops matches with fewer than 30 characters remaining after subtracting the matched word’s length.

### Function generate_word_matches(my_df)

- my_df — Candidate utterance table with speaker and context columns.
- Returns word, prefix, verb, speaker, context_before_role, context_before, utterance, context_after, context_after_role, and match_index. The word key is prefix and verb concatenated.

## GenerateWorkCsvs.R

### Function generate_work_csvs(my_base_csv, my_work_dir)

- my_base_csv — Path to the candidate utterance CSV.
- my_work_dir — Directory for the generated exports.
- Writes all_words_df.csv with one row per spelling and blank annotation fields, plus word_utterances/word_X_df.csv with one row per matched occurrence of spelling X.
- Stops if one spelling maps to multiple prefix and verb pairs.

## WordAnnotations.R

### Variables

- word_columns — word, prefix, and verb.
- utterance_columns — Speaker, utterance, and surrounding context fields.
- match_columns — Word columns, utterance columns, and match_index.
- annotation_columns — word, frame_id, perfective, status, and note.

### Function read_annotation_csv(path, columns)

- path — Path to the CSV.
- columns — Required column names.
- Returns The parsed table with character columns and empty fields read as missing values. Stops on parsing problems or missing required columns.

### Function check_word_keys(words)

- words — Data frame containing the three word columns.
- Stops if a key is missing, duplicated, contains a non-word character, or differs from the concatenated prefix and verb.

### Function load_word_inputs(root = here::here())

- root — Project directory.
- Returns words, matches, and work. If the shared candidate CSV is present, the function derives the matches and checks them against the inventory. Otherwise, matches is NULL.

### Function word_examples(inputs, word)

- inputs — Result of load_word_inputs().
- word — Exact spelling from the inventory.
- Returns The word’s match rows from the shared table or its per-word CSV.

### Function read_word_annotations(path)

- path — Path to annotations.csv.
- Returns Validated annotation rows, or an empty table with the annotation columns if the file is absent.

### Function join_word_annotations(data, annotations)

- data — Word inventory or utterance match table containing word.
- annotations — Annotation table with one row per saved word.
- Returns A left join by word that preserves the input rows and enforces at most one annotation per word.

### Function save_word_annotation(path, row, original)

- path — Path to annotations.csv.
- row — New or revised annotation for a single word.
- original — Previously loaded annotation for that word, or a zero-row annotation table.
- Returns The updated annotation table after writing it. Stops if the saved row changed since it was loaded.

### Function load_annotated_words(root = here::here())

- root — Project directory.
- Returns words with one row per inventory word, matches with one row per matched occurrence, and unmatched_annotations with saved decisions absent from the current inventory.
