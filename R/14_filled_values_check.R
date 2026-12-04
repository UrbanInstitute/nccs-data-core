# R/14_filled_values_check.R
#
# Stops an upload that would blank or remove what users can download today.
#
# Why this exists: on 24 November 2026 the corrected pre-2012 CORE files
# were uploaded after a comparison of rows and returns only. The files had
# the right returns, but about 2.3 million values that were filled in the
# published files were blank in the new ones, because the newest NCCS file's
# copy of a return was kept even where it was blank (ADR 0057, amended).
# A column-by-column count of filled values would have shown it in minutes.
# This file is that count, run by the upload itself.
#
# Terms used in this file
#
#   live folder         An S3 folder users download from, for example
#                       processed_legacy/core/. "Storage" and "key" are
#                       defined at the top of R/11_harmonized_upload.R.
#   published file      A data file as it sits in the live folder now.
#   replacement file    The local file with the same key that the upload
#                       would put in its place.
#   return              One (ein, tax_period) pair. A published file may
#                       hold several rows for one return.
#   blank               NA, or text of length zero (`is_blank_value()`). In
#                       a CSV file, a cell that holds nothing or the two
#                       letters NA is blank, because R and the pipeline
#                       read both as "no value".
#   loss                One of three things, counted per published file:
#                       1. A lost value: a return and column where the
#                          published file has a value and the replacement
#                          file is blank, or no longer has the column. A
#                          value that changes to another value is not a
#                          lost value.
#                       2. An absent return: a return that is in the
#                          published file and not in the replacement file.
#                          The table of losses shows it under the column
#                          name "(return absent)".
#                       3. A lost row without a key: a published row
#                          with a blank ein or tax_period for which the
#                          replacement file has no row with the same
#                          value in every published column. Such a row
#                          cannot be matched by its key, so it must be
#                          there unchanged. Shown as "(rows without ein
#                          or tax_period)".
#   returns digest      The sha256 of the sorted list of the returns one
#                       loss affects. Two losses with the same count but
#                       different returns have different digests. For a
#                       lost row without a key, the list holds the whole
#                       content of each lost row.
#   reviewed loss       A loss that a person has looked at and accepted,
#                       written as one row of
#                       data/lookups/reviewed_filled_value_losses.csv with
#                       the reason. The row names the live folder, the
#                       key, the column, the exact count, the returns
#                       digest and the sha256 of the published file. So
#                       it covers those returns in that version of the
#                       published file, and nothing else.
#
# What this file does: it compares every replacement data file (CSV) with
# the published file of the same key and stops when any loss is not a
# reviewed loss. It also stops when a replacement parquet file does not
# hold what the CSV file beside it holds: the same columns, the same number
# of rows, and in every row the same values and the same blanks. The upload
# sends both files, so the parquet file is tied to the CSV file that was
# compared. The same holds for the published pair: the check stops when
# the published parquet file does not hold what the published CSV file
# holds. It writes nothing to S3.
#
# What this file does not do:
#   - It does not compare values that changed to another value. The
#     comparison for the release note covers those.
#   - It is not the whole of the checks before a release. The copies of
#     the published files (R/13_pre_2012_copy_aside.R) and the counts of
#     changed values for the release note are separate steps.
#   - It does not cover the upload of the current CORE files, 2012 onward
#     (`run_upload()` in R/08_upload.R). Only the pre-2012 CORE upload and
#     the merged panel upload run it.
#
# Usage (from the repo root), to run the check on its own before asking
# for the go-ahead to upload:
#   Rscript R/14_filled_values_check.R <live_folder_name> <replacement_root>
#
#   live_folder_name   processed_legacy or processed_merged
#   replacement_root   for example data/processed_legacy

source(file.path("R", "utils.R"))
source(file.path("R", "transforms", "repeated_returns.R"))
source(file.path("R", "13_pre_2012_copy_aside.R"))

# ---- Constants ----

REVIEWED_LOSSES_PATH <- file.path("data", "lookups", "reviewed_filled_value_losses.csv")

# A data file is core_{year}_{form}.csv. The dictionary files end in
# _dictionary.csv and do not match.
DATA_FILE_PATTERN <- "^core_\\d{4}_[A-Za-z0-9]+\\.csv$"

# A parquet copy of a data file is core_{year}_{form}.parquet.
PARQUET_FILE_PATTERN <- "^core_\\d{4}_[A-Za-z0-9]+\\.parquet$"

# The names the table of losses uses, in its `column` column, for the two
# kinds of loss that are not about one column.
RETURN_ABSENT_LABEL <- "(return absent)"
ROWS_WITHOUT_KEY_LABEL <- "(rows without ein or tax_period)"

# The columns of the table of losses.
LOSS_COLUMNS <- c("key", "column", "values_lost", "returns_digest", "published_sha256")

# What separates the values of one row when a whole row is written as one
# text. It is a character no data value holds.
VALUE_SEPARATOR <- "\x1f"

# How far a number with a decimal part in a parquet file may be from the
# number in the CSV file, as a share of the number. Reading the same digits
# twice can differ in the last binary place, which is about 2 parts in
# 10^16. This allows 1 part in 10^14. Whole numbers get no allowance: see
# `whole_number_digits()`.
NUMBER_TOLERANCE <- 1e-14

# Below this size a decimal-capable number column holds every whole number
# exactly, so two whole numbers below it can be compared digit by digit.
LARGEST_EXACT_WHOLE_NUMBER <- 2^53

# How a number is written when nothing about its spelling carries meaning:
# no leading zeros, an optional decimal part, an optional exponent. Text
# such as "00123" is not a number here, because its zeros are part of it.
# The pipeline has no written list of which columns are numbers and which
# are identifiers, so the check cannot tell an amount written "0100" from
# an identifier such as a ZIP code. It treats both as text and stops. A
# stop on an amount costs a person a few minutes; passing an identifier
# that lost its zeros would publish a wrong value.
PLAIN_NUMBER_PATTERN <- "^-?(0|[1-9][0-9]*)(\\.[0-9]+)?([eE][+-]?[0-9]+)?$"

# How many losses the error message lists before it points to the full
# table.
LOSSES_SHOWN_IN_MESSAGE <- 10L

# ---- Comparing one published file with its replacement ----

#' Read a data file with every column as text
#'
#' @param path A CSV data file.
#' @return A data.table in which every column is text and a blank cell is
#'   NA.
#' @details Reading as text keeps the comparison about "filled or blank"
#'   only. No value is converted, so no conversion can hide a blank. A
#'   cell that holds the two letters NA is read as blank, as the pipeline
#'   and R's own readers do.
read_rows_as_text <- function(path) {
  rows_as_text <- data.table::fread(path, colClasses = "character", na.strings = c("", "NA"))

  return(rows_as_text)
}

#' Give each row the text that identifies its return
#'
#' @param rows A table with the columns `ein` and `tax_period`.
#' @return A character vector, one entry per row: `ein`, a bar and
#'   `tax_period`. NA where either is blank, because such a row cannot be
#'   matched to a return.
#' @details Stops when `ein` or `tax_period` is absent.
return_identifiers <- function(rows) {
  absent_columns <- setdiff(RETURN_KEY_COLUMNS, names(rows))

  if (length(absent_columns) > 0L) {
    stop("The file has no column: ", paste(absent_columns, collapse = ", "))
  }

  identifiers <- paste(rows$ein, rows$tax_period, sep = "|")

  cannot_be_matched <- is_blank_value(rows$ein) | is_blank_value(rows$tax_period)
  identifiers[cannot_be_matched] <- NA_character_

  return(identifiers)
}

#' Give the digest of a set of returns
#'
#' @param identifiers Return identifiers, from `return_identifiers()`.
#' @return The sha256 of the sorted, distinct identifiers, as text.
#' @details Ties a reviewed loss to the returns it was reviewed for. The
#'   same count on other returns gives another digest.
digest_of_returns <- function(identifiers) {
  sorted_identifiers <- sort(unique(identifiers))

  returns_digest <- digest::digest(
    paste(sorted_identifiers, collapse = "\n"),
    algo = "sha256",
    serialize = FALSE
  )

  return(returns_digest)
}

#' Describe one loss as a row of the table of losses
#'
#' @param column_name The column that loses values, or one of the two
#'   labels `RETURN_ABSENT_LABEL` and `ROWS_WITHOUT_KEY_LABEL`.
#' @param identifiers The identifiers of the returns the loss affects.
#' @param values_lost The size of the loss. By default the number of
#'   distinct returns in `identifiers`.
#' @return A one-row tibble: `column`, `values_lost`, `returns_digest`.
#' @details A loss of size zero is still described; the caller drops it.
describe_one_loss <- function(column_name, identifiers, values_lost = length(unique(identifiers))) {
  one_loss <- tibble::tibble(
    column = column_name,
    values_lost = as.integer(values_lost),
    returns_digest = digest_of_returns(identifiers)
  )

  return(one_loss)
}

#' Find the returns that lose their value in one column
#'
#' @param column_name The column to look at.
#' @param published_rows The published file's rows, kept only where the
#'   return is also in the replacement file.
#' @param published_identifiers The return identifier of each of those
#'   rows.
#' @param matched_replacement_rows The replacement file's rows, lined up
#'   with `published_rows`: row i is the same return as published row i.
#' @return A one-row tibble for this column: `column`, `values_lost` and
#'   `returns_digest` (see `describe_one_loss()`).
#' @details A return loses its value when a published row has a value and
#'   the replacement row is blank. A column that the replacement file does
#'   not have counts as blank on every row.
find_loss_in_column <- function(column_name,
                                published_rows,
                                published_identifiers,
                                matched_replacement_rows) {
  published_has_value <- !is_blank_value(published_rows[[column_name]])

  replacement_is_blank <- rep(TRUE, nrow(published_rows))

  if (column_name %in% names(matched_replacement_rows)) {
    replacement_is_blank <- is_blank_value(matched_replacement_rows[[column_name]])
  }

  returns_losing_value <- published_identifiers[published_has_value & replacement_is_blank]

  return(describe_one_loss(column_name, returns_losing_value))
}

#' Give one column of a table as text, or blanks when it is absent
#'
#' @param column_name The column wanted.
#' @param rows A table read by `read_rows_as_text()`.
#' @return A character vector with one entry per row. A blank value, or
#'   every value of a column the table does not have, is text of length
#'   zero.
#' @details Used to write a whole row as one text.
column_as_text_or_blank <- function(column_name, rows) {
  if (!column_name %in% names(rows)) {
    return(rep("", nrow(rows)))
  }

  column_text <- as.character(rows[[column_name]])
  column_text[is_blank_value(column_text)] <- ""

  return(column_text)
}

#' Write each row of a table as one text
#'
#' @param rows A table read by `read_rows_as_text()`.
#' @param column_names The columns to write, in this order.
#' @return A character vector with one entry per row: the values of the
#'   named columns, separated by `VALUE_SEPARATOR`.
#' @details Two rows give the same text only when they hold the same value
#'   in every named column.
rows_as_one_text <- function(rows, column_names) {
  columns_as_text <- purrr::map(column_names, column_as_text_or_blank, rows = rows)
  row_text <- do.call(paste, c(columns_as_text, sep = VALUE_SEPARATOR))

  # paste() of no rows gives one empty text; a table with no rows has none.
  return(row_text[seq_len(nrow(rows))])
}

#' Find the published rows without a key that the replacement lacks
#'
#' @param published_rows_without_key The published rows whose `ein` or
#'   `tax_period` is blank.
#' @param replacement_rows_without_key The replacement rows whose `ein`
#'   or `tax_period` is blank.
#' @return A one-row tibble: `column` (`ROWS_WITHOUT_KEY_LABEL`),
#'   `values_lost` (the number of lost rows) and `returns_digest`.
#' @details A published row is lost when the replacement has no row with
#'   the same value in every published column. When the published file
#'   holds the same row three times and the replacement twice, one row is
#'   lost. The digest covers the content of each lost row.
find_lost_rows_without_key <- function(published_rows_without_key, replacement_rows_without_key) {
  published_text <- rows_as_one_text(published_rows_without_key, names(published_rows_without_key))
  replacement_text <- rows_as_one_text(replacement_rows_without_key, names(published_rows_without_key))

  # Number the copies of identical rows, so the second copy of a published
  # row is matched only by a second copy in the replacement.
  published_numbered <- paste(published_text, data.table::rowidv(published_text), sep = VALUE_SEPARATOR)
  replacement_numbered <- paste(replacement_text, data.table::rowidv(replacement_text), sep = VALUE_SEPARATOR)

  lost_rows <- setdiff(published_numbered, replacement_numbered)

  return(describe_one_loss(ROWS_WITHOUT_KEY_LABEL, lost_rows))
}

#' Find every loss of one published file
#'
#' @param published_rows The published file, read by `read_rows_as_text()`.
#' @param replacement_rows The replacement file, read the same way.
#' @return A tibble with one row per loss: `column`, `values_lost` and
#'   `returns_digest`. No rows when nothing is lost. The three kinds of
#'   loss are defined at the top of this file.
#' @details When the published file holds several rows for a return, the
#'   return counts as having a value if any of those rows has one.
count_filled_values_lost <- function(published_rows, replacement_rows) {
  published_identifiers <- return_identifiers(published_rows)
  replacement_identifiers <- return_identifiers(replacement_rows)

  # Returns that are in the published file and not in the replacement.
  is_published_return <- !is.na(published_identifiers)
  is_absent <- is_published_return & !published_identifiers %in% replacement_identifiers
  absent_returns <- describe_one_loss(RETURN_ABSENT_LABEL, published_identifiers[is_absent])

  # Rows that cannot be matched to a return must be there unchanged.
  rows_without_key <- find_lost_rows_without_key(
    published_rows[!is_published_return],
    replacement_rows[is.na(replacement_identifiers)]
  )

  # Line the replacement rows up with the published rows, return by return.
  is_in_both_files <- is_published_return & !is_absent
  published_in_both <- published_rows[is_in_both_files]
  identifiers_in_both <- published_identifiers[is_in_both_files]
  matched_replacement_rows <- replacement_rows[match(identifiers_in_both, replacement_identifiers)]

  # Lost values, column by column.
  columns_to_compare <- setdiff(names(published_rows), RETURN_KEY_COLUMNS)

  lost_values <- purrr::map(
    columns_to_compare,
    find_loss_in_column,
    published_rows = published_in_both,
    published_identifiers = identifiers_in_both,
    matched_replacement_rows = matched_replacement_rows
  )

  every_loss <- dplyr::bind_rows(absent_returns, rows_without_key, lost_values)
  every_loss <- every_loss[every_loss$values_lost > 0L, ]

  return(every_loss)
}

# ---- The parquet copy of a replacement file ----

#' Say whether a column's type holds whole numbers only
#'
#' @param values One column's values, of any type.
#' @return TRUE for a whole-number column, of the ordinary or the 64-bit
#'   kind. FALSE for every other type.
is_whole_number_column <- function(values) {
  return(is.integer(values) || inherits(values, "integer64"))
}

#' Give values as numbers where they can be read as numbers
#'
#' @param values One column's values, of any type.
#' @return A numeric vector, NA where a value is no number.
#' @details A number column is used as it is. Text is read as a number
#'   only when it is a plain number (`PLAIN_NUMBER_PATTERN`). The pipeline
#'   stores a number column as text when one file of the family holds text
#'   there, so text in a parquet file can be a number too.
values_as_numbers <- function(values) {
  if (is.numeric(values)) {
    return(as.numeric(values))
  }

  values_as_text <- as.character(values)
  numbers <- suppressWarnings(as.numeric(values_as_text))
  numbers[!grepl(PLAIN_NUMBER_PATTERN, values_as_text)] <- NA_real_

  return(numbers)
}

#' Write whole numbers as plain digits, so they can be compared exactly
#'
#' @param values One column's values, of any type.
#' @return A character vector: the digits of each value that is a whole
#'   number, such as "100" for 100, "1e2" and "100.0". NA where a value is
#'   not a whole number, or is too large to be written exactly.
#' @details A value gives digits only below `LARGEST_EXACT_WHOLE_NUMBER`,
#'   because above it a decimal-capable number no longer holds every whole
#'   number. Without this, 100000000000000 and 100000000000001 would count
#'   as the same value under `NUMBER_TOLERANCE`. `is_same_value()` says
#'   how larger whole numbers are compared.
whole_number_digits <- function(values) {
  numbers <- values_as_numbers(values)
  is_exact_whole_number <- !is.na(numbers) &
    numbers == round(numbers) &
    abs(numbers) < LARGEST_EXACT_WHOLE_NUMBER

  digits <- rep(NA_character_, length(numbers))
  digits[is_exact_whole_number] <- sprintf("%.0f", numbers[is_exact_whole_number])

  # A zero with a minus sign is the same number as zero.
  digits[digits %in% "-0"] <- "0"

  return(digits)
}

#' Say whether filled parquet values equal the CSV file's values
#'
#' @param csv_text The CSV file's values as text, none of them blank.
#' @param parquet_values The parquet copy's values for the same rows.
#' @return A logical vector, one entry per value: TRUE where the two hold
#'   the same value.
#' @details Two values are the same in four cases. First, they are the
#'   same text. Second, either is a whole number below
#'   `LARGEST_EXACT_WHOLE_NUMBER` (`whole_number_digits()`), and both have
#'   the same digits, so that "1e+05" equals 100000 and no whole number
#'   equals another. Third, both are larger whole numbers, the parquet
#'   column is a decimal-capable number column, and the two numbers are
#'   exactly equal. Fourth, one of them has a decimal part, the CSV text is
#'   a plain number (`PLAIN_NUMBER_PATTERN`), the parquet column can hold a
#'   decimal part, and the parquet value is that number within
#'   `NUMBER_TOLERANCE`. CSV text with leading zeros never equals a number:
#'   a parquet file that stores "00123" as 123 has lost the zeros.
is_same_value <- function(csv_text, parquet_values) {
  is_same_text <- csv_text == as.character(parquet_values)

  # Whole numbers must have the same digits.
  csv_digits <- whole_number_digits(csv_text)
  parquet_digits <- whole_number_digits(parquet_values)
  either_has_digits <- !is.na(csv_digits) | !is.na(parquet_digits)
  both_have_digits <- !is.na(csv_digits) & !is.na(parquet_digits)
  is_same_whole_number <- rep(FALSE, length(csv_text))
  is_same_whole_number[both_have_digits] <- csv_digits[both_have_digits] == parquet_digits[both_have_digits]

  # Whole numbers too large for digits must be exactly equal, and only a
  # decimal-capable number column is compared this way. Text and 64-bit
  # whole numbers of this size are equal only as the same text.
  csv_numbers <- values_as_numbers(csv_text)
  parquet_numbers <- values_as_numbers(parquet_values)
  both_are_numbers <- !is.na(csv_numbers) & !is.na(parquet_numbers)
  either_has_decimal_part <- both_are_numbers &
    (csv_numbers != round(csv_numbers) | parquet_numbers != round(parquet_numbers))
  is_decimal_capable_column <- is.double(parquet_values) && !is_whole_number_column(parquet_values)
  is_same_large_whole_number <- both_are_numbers &
    !either_has_digits &
    !either_has_decimal_part &
    is_decimal_capable_column &
    csv_numbers == parquet_numbers

  # Numbers with a decimal part may differ in the last binary place.
  allowed_difference <- NUMBER_TOLERANCE * abs(parquet_numbers)
  is_close <- abs(csv_numbers - parquet_numbers) <= allowed_difference
  can_hold_decimal_part <- !is_whole_number_column(parquet_values)
  is_same_decimal_number <- both_are_numbers &
    !either_has_digits &
    either_has_decimal_part &
    can_hold_decimal_part &
    is_close

  return(is_same_text | is_same_whole_number | is_same_large_whole_number | is_same_decimal_number)
}

#' Say whether one parquet column holds what the CSV column holds
#'
#' @param column_name The column to compare.
#' @param csv_rows The CSV file, read by `read_rows_as_text()`.
#' @param parquet_rows The parquet copy, with the same number of rows in
#'   the same order.
#' @return TRUE when, row by row, both are blank or both hold the same
#'   value. FALSE otherwise.
#' @details Comparing row by row is the point: two columns with the same
#'   number of filled values can still hold them on different rows.
is_same_column <- function(column_name, csv_rows, parquet_rows) {
  csv_text <- csv_rows[[column_name]]
  parquet_values <- parquet_rows[[column_name]]

  csv_is_blank <- is_blank_value(csv_text)
  parquet_is_blank <- is_blank_value(parquet_values)

  if (!identical(csv_is_blank, parquet_is_blank)) {
    return(FALSE)
  }

  is_filled <- !csv_is_blank

  return(all(is_same_value(csv_text[is_filled], parquet_values[is_filled])))
}

#' Stop when a parquet copy does not hold what its CSV file holds
#'
#' @param csv_rows The replacement CSV file, read by `read_rows_as_text()`.
#' @param parquet_path Where the parquet copy would be.
#' @param parquet_label How the error message names the parquet file, so
#'   the reader can tell a replacement file from a published one.
#' @return TRUE, invisibly. Stops when the parquet copy has other columns,
#'   another number of rows, or a column that differs in any row
#'   (`is_same_column()`), and names what differs.
#' @details The upload sends the parquet copy with the CSV file, but only
#'   the CSV file is compared with the published file. This ties the two
#'   together. When there is no parquet copy, there is nothing to send and
#'   nothing to compare.
stop_if_parquet_differs_from_csv <- function(csv_rows, parquet_path, parquet_label = "The parquet file") {
  if (!file.exists(parquet_path)) {
    return(invisible(TRUE))
  }

  parquet_rows <- tibble::as_tibble(arrow::read_parquet(parquet_path))

  if (!setequal(names(parquet_rows), names(csv_rows))) {
    stop(
      parquet_label, " and its CSV file have different columns: ",
      paste(union(setdiff(names(csv_rows), names(parquet_rows)), setdiff(names(parquet_rows), names(csv_rows))), collapse = ", ")
    )
  }

  if (nrow(parquet_rows) != nrow(csv_rows)) {
    stop(parquet_label, " has ", nrow(parquet_rows), " rows and its CSV file has ", nrow(csv_rows), " rows.")
  }

  is_same <- purrr::map_lgl(names(csv_rows), is_same_column, csv_rows = csv_rows, parquet_rows = parquet_rows)

  if (!all(is_same)) {
    stop(
      parquet_label, " and its CSV file differ in: ",
      paste(names(csv_rows)[!is_same], collapse = ", ")
    )
  }

  return(invisible(TRUE))
}

# ---- Comparing every replacement file with the live folder ----

#' List the keys of the replacement data files
#'
#' @param replacement_root The local folder the upload would send, laid out
#'   like the live folder.
#' @return A character vector of keys, for example
#'   "2005/990pf/core_2005_990pf.csv", sorted.
#' @details Stops when the folder holds no data file, because a check that
#'   compared nothing would look like a check that passed. Stops when a
#'   parquet file has no CSV file beside it, because the check reaches a
#'   parquet file only through its CSV file.
list_replacement_data_keys <- function(replacement_root) {
  files_in_root <- list.files(replacement_root, recursive = TRUE)

  data_keys <- sort(files_in_root[grepl(DATA_FILE_PATTERN, basename(files_in_root))])

  if (length(data_keys) == 0L) {
    stop("No data file found under ", replacement_root, ". Nothing was compared and nothing was uploaded.")
  }

  # A parquet file is only checked through the CSV file beside it.
  parquet_keys <- files_in_root[grepl(PARQUET_FILE_PATTERN, basename(files_in_root))]
  parquet_keys_alone <- setdiff(sub("\\.parquet$", ".csv", parquet_keys), data_keys)

  if (length(parquet_keys_alone) > 0L) {
    stop(
      "A parquet file has no CSV file beside it, so it cannot be checked: ",
      paste(sub("\\.csv$", ".parquet", parquet_keys_alone), collapse = ", "),
      ". Nothing was uploaded."
    )
  }

  return(data_keys)
}

#' Find the losses of one key
#'
#' @param key The key of a replacement data file.
#' @param live_storage The live folder's storage.
#' @param replacement_root The local folder the upload would send.
#' @param scratch_root Local folder for the short-lived download of the
#'   published file.
#' @return A tibble: `key`, `column`, `values_lost`, `returns_digest`,
#'   `published_sha256` (the sha256 of the published file compared). No
#'   rows when nothing is lost, or when the live folder has neither a CSV
#'   file nor a parquet file with this key (a new file replaces nothing).
#' @details First stops if the replacement parquet copy does not hold what
#'   the replacement CSV file holds (`stop_if_parquet_differs_from_csv()`),
#'   for a new file too. Stops if the live folder has the parquet file
#'   and not the CSV file, or if the published parquet file does not hold
#'   what the published CSV file holds: the comparison reads the CSV file,
#'   so the CSV file must stand for both. Stops if the live folder has a
#'   parquet file and the replacement has none, because the upload deletes
#'   nothing and the old parquet file would stay beside the new CSV file.
#'   The downloaded published files are removed afterwards.
count_filled_values_lost_for_key <- function(key, live_storage, replacement_root, scratch_root) {
  replacement_rows <- read_rows_as_text(file.path(replacement_root, key))

  parquet_key <- sub("\\.csv$", ".parquet", key)
  replacement_parquet_path <- file.path(replacement_root, parquet_key)

  stop_if_parquet_differs_from_csv(replacement_rows, replacement_parquet_path)

  if (!live_storage$exists(key)) {
    # A file is new only when neither form of it is published.
    if (live_storage$exists(parquet_key)) {
      stop("The live folder has a parquet file and no CSV file for this key, so there is nothing to compare with.")
    }

    no_losses <- tibble::tibble(
      key = character(0), column = character(0), values_lost = integer(0),
      returns_digest = character(0), published_sha256 = character(0)
    )

    return(no_losses)
  }

  published_path <- file.path(scratch_root, key)
  live_storage$download(key, published_path)

  published_rows <- read_rows_as_text(published_path)
  published_sha256 <- sha256_of_file(published_path)
  unlink(published_path)

  # The published CSV file stands for the published parquet file only if
  # the two hold the same.
  if (live_storage$exists(parquet_key)) {
    published_parquet_path <- file.path(scratch_root, parquet_key)
    live_storage$download(parquet_key, published_parquet_path)
    on.exit(unlink(published_parquet_path), add = TRUE)

    stop_if_parquet_differs_from_csv(published_rows, published_parquet_path, "The published parquet file")

    # The upload sends files and deletes none. Without a replacement
    # parquet file, the old parquet file would stay beside the new CSV file.
    if (!file.exists(replacement_parquet_path)) {
      stop("The live folder has a parquet file for this key and the replacement has none, so the old parquet file would stay beside the new CSV file.")
    }
  }

  losses_of_file <- count_filled_values_lost(published_rows, replacement_rows)

  losses_for_key <- tibble::tibble(
    key = rep(key, nrow(losses_of_file)),
    column = losses_of_file$column,
    values_lost = losses_of_file$values_lost,
    returns_digest = losses_of_file$returns_digest,
    published_sha256 = rep(published_sha256, nrow(losses_of_file))
  )

  return(losses_for_key)
}

#' Count the lost values of every replacement data file
#'
#' @param live_storage The live folder's storage.
#' @param replacement_root The local folder the upload would send.
#' @param scratch_root Local folder for the short-lived downloads.
#' @param workers How many files to compare at once. NULL reads the
#'   environment variable `NCCS_CHECK_WORKERS`, then `NCCS_WORKERS`, then
#'   uses all cores but one.
#' @return A tibble with one row per loss: `key`, `column`, `values_lost`,
#'   `returns_digest`.
#' @details The files are compared several at once (`parallel_map()`, the
#'   pipeline's own helper) because one after another the 100 files of a
#'   live folder take about 25 minutes. Stops when the comparison of any
#'   file fails, and names the file and the reason. A file that could not
#'   be compared is never read as "nothing lost".
find_filled_values_lost <- function(live_storage,
                                    replacement_root,
                                    scratch_root = tempfile("filled_values_check_"),
                                    workers = NULL) {
  data_keys <- list_replacement_data_keys(replacement_root)

  losses_by_key <- parallel_map(
    data_keys,
    purrr::safely(purrr::partial(
      count_filled_values_lost_for_key,
      live_storage = live_storage,
      replacement_root = replacement_root,
      scratch_root = scratch_root
    )),
    resolve_workers("NCCS_CHECK_WORKERS", workers)
  )

  # A worker that died returns something that is not a safely() result.
  was_compared <- purrr::map_lgl(losses_by_key, is_compared_result)

  if (!all(was_compared)) {
    stop(
      "The published file could not be compared for:\n",
      paste(purrr::map2_chr(data_keys[!was_compared], losses_by_key[!was_compared], describe_failed_comparison), collapse = "\n"),
      "\nNothing was uploaded."
    )
  }

  all_losses <- dplyr::bind_rows(purrr::map(losses_by_key, "result"))

  return(all_losses)
}

#' Say whether one file's comparison finished
#'
#' @param safely_result What `purrr::safely()` returned for one key, or
#'   whatever a failed worker left in its place.
#' @return TRUE when the comparison finished without an error and gave a
#'   table of losses.
#' @details `parallel_map()` puts an error object in the list when a worker
#'   process dies, and an error object is a list too. A result
#'   that is not a table with the columns of the table of losses is not
#'   read as "nothing lost".
is_compared_result <- function(safely_result) {
  if (!is.list(safely_result)) {
    return(FALSE)
  }

  finished_without_error <- is.null(safely_result$error)
  gave_table_of_losses <- identical(names(safely_result$result), LOSS_COLUMNS)

  return(finished_without_error && gave_table_of_losses)
}

#' Describe one failed comparison for the error message
#'
#' @param key The key whose comparison failed.
#' @param safely_result What was left in place of the comparison's result.
#' @return One line: the key and the reason, when a reason is known.
#' @details The reason is the error message the comparison raised. A worker
#'   that died leaves an error object or nothing; the line then says so.
describe_failed_comparison <- function(key, safely_result) {
  reason <- "the comparison did not return a table of losses"

  if (inherits(safely_result, "condition")) {
    reason <- conditionMessage(safely_result)
  }

  if (is.list(safely_result) && inherits(safely_result$error, "condition")) {
    reason <- conditionMessage(safely_result$error)
  }

  return(sprintf("  %s: %s", key, reason))
}

# ---- Reviewed losses ----

#' Read the reviewed losses
#'
#' @param reviewed_losses_path The CSV file of reviewed losses.
#' @return A tibble: `live_folder`, `key`, `column`, `values_lost`
#'   (integer), `returns_digest`, `published_sha256` and `reason`.
#' @details Stops when a column is absent or a reason is blank. A reviewed
#'   loss with no reason is not reviewed.
read_reviewed_losses <- function(reviewed_losses_path = REVIEWED_LOSSES_PATH) {
  reviewed_losses <- tibble::as_tibble(data.table::fread(
    reviewed_losses_path,
    colClasses = "character",
    na.strings = ""
  ))

  expected_columns <- c("live_folder", "key", "column", "values_lost", "returns_digest", "published_sha256", "reason")
  absent_columns <- setdiff(expected_columns, names(reviewed_losses))

  if (length(absent_columns) > 0L) {
    stop("The reviewed losses file has no column: ", paste(absent_columns, collapse = ", "))
  }

  if (any(is_blank_value(reviewed_losses$reason))) {
    stop("Every reviewed loss needs a reason: ", reviewed_losses_path)
  }

  reviewed_losses$values_lost <- as.integer(reviewed_losses$values_lost)

  return(reviewed_losses)
}

#' Keep the losses that no person has reviewed
#'
#' @param losses The losses found: `key`, `column`, `values_lost`,
#'   `returns_digest`.
#' @param reviewed_losses The reviewed losses, from
#'   `read_reviewed_losses()`.
#' @param live_folder The live folder the losses were found in, as text
#'   (the storage's `uri`).
#' @return The rows of `losses` with no reviewed loss for the same live
#'   folder, key, column, count, returns digest and published file.
#' @details All of them must be equal. A reviewed loss of 40 values does
#'   not cover a loss of 41, or a loss of 40 values on other returns, or
#'   the same loss against a later version of the published file: those
#'   have not been looked at.
find_unreviewed_losses <- function(losses, reviewed_losses, live_folder) {
  reviewed_here <- reviewed_losses[reviewed_losses$live_folder == live_folder, ]

  unreviewed_losses <- dplyr::anti_join(
    losses,
    reviewed_here,
    by = c("key", "column", "values_lost", "returns_digest", "published_sha256")
  )

  return(unreviewed_losses)
}

# ---- The check the upload runs ----

#' Describe unreviewed losses for the error message
#'
#' @param unreviewed_losses The losses to describe: `key`, `column`,
#'   `values_lost`.
#' @return One string that lists the largest losses, one per line.
#' @details Lists `LOSSES_SHOWN_IN_MESSAGE` losses at most; the full table
#'   is written to a file that the error message names.
describe_losses <- function(unreviewed_losses) {
  largest_first <- unreviewed_losses[order(-unreviewed_losses$values_lost), ]
  losses_shown <- utils::head(largest_first, LOSSES_SHOWN_IN_MESSAGE)

  loss_lines <- sprintf(
    "  %s, column %s: %d returns",
    losses_shown$key, losses_shown$column, losses_shown$values_lost
  )

  return(paste(loss_lines, collapse = "\n"))
}

#' Stop the upload when it would blank or remove what is published now
#'
#' @details
#' Called by `run_upload_legacy()` and `run_upload_merged()` in
#' `R/08_upload.R` before they send anything, in a trial run too, so a
#' trial run says whether the real upload would be stopped.
#'
#' Every loss found is written to `filled_values_lost.csv` in `logs_dir`,
#' reviewed or not, so each run leaves a record. The check passes only
#' when every loss is a reviewed loss for the same returns.
#'
#' To accept a loss, a person looks at it, adds a row with the reason to
#' `data/lookups/reviewed_filled_value_losses.csv`, and has that row
#' reviewed in a pull request like any other change.
#'
#' @param live_storage The live folder's storage.
#' @param replacement_root The local folder the upload would send.
#' @param logs_dir Local folder for the table of losses.
#' @param reviewed_losses_path The CSV file of reviewed losses.
#' @param scratch_root Local folder for the short-lived downloads.
#' @param workers How many files to compare at once; see
#'   `find_filled_values_lost()`.
#' @return The losses found, invisibly: `key`, `column`, `values_lost`,
#'   `returns_digest`.
#'   Stops when any of them is not a reviewed loss.
stop_if_filled_values_lost <- function(live_storage,
                                       replacement_root,
                                       logs_dir,
                                       reviewed_losses_path = REVIEWED_LOSSES_PATH,
                                       scratch_root = tempfile("filled_values_check_"),
                                       workers = NULL) {
  losses <- find_filled_values_lost(live_storage, replacement_root, scratch_root, workers)

  # Leave a record of this run, whatever the outcome.
  dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)
  losses_path <- file.path(logs_dir, "filled_values_lost.csv")
  data.table::fwrite(losses, losses_path)

  unreviewed_losses <- find_unreviewed_losses(
    losses,
    read_reviewed_losses(reviewed_losses_path),
    live_storage$uri
  )

  if (nrow(unreviewed_losses) > 0L) {
    stop(
      "The upload would blank or remove what is published now, in ",
      nrow(unreviewed_losses), " file and column pairs (",
      sum(unreviewed_losses$values_lost), " returns). Nothing was uploaded.\n",
      describe_losses(unreviewed_losses), "\n",
      "Full table: ", losses_path, "\n",
      "Fix the cause, or record each loss with its reason in ", reviewed_losses_path, "."
    )
  }

  return(invisible(losses))
}

# ---- Command line ----

if (sys.nframe() == 0) {
  arguments <- commandArgs(trailingOnly = TRUE)

  live_folder_name <- arguments[[1]]
  replacement_root <- arguments[[2]]

  if (!live_folder_name %in% names(PRE_2012_LIVE_S3_URIS)) {
    stop("The live folder must be one of: ", paste(names(PRE_2012_LIVE_S3_URIS), collapse = ", "))
  }

  losses <- stop_if_filled_values_lost(
    s3_storage(PRE_2012_LIVE_S3_URIS[[live_folder_name]]),
    replacement_root,
    logs_dir = file.path("data", "logs", "filled_values_check", live_folder_name)
  )

  message(
    "Filled values check passed: ", nrow(losses), " reviewed file and column pairs, ",
    sum(losses$values_lost), " returns."
  )
}
