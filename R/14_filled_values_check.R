# R/14_filled_values_check.R
#
# Stops an upload that would blank values users can download today.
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
#   blank               NA, or text of length zero (`is_blank_value()`).
#   lost value          A return and column where a published file has a
#                       value and the replacement file is blank, or no
#                       longer has the column. Only returns that are in
#                       both files are compared. A value that changes to
#                       another value is not a lost value.
#   reviewed loss       A lost-value count that a person has looked at and
#                       accepted, written as one row of
#                       data/lookups/reviewed_filled_value_losses.csv with
#                       the reason. The row names the live folder, the
#                       key, the column and the exact count.
#
# What this file does: it compares every replacement data file (CSV) with
# the published file of the same key and stops when any lost-value count is
# not a reviewed loss. It writes nothing to S3.
#
# What this file does not do: it does not compare values that changed, and
# it does not count returns that are in only one of the two files. The
# quality checks and the release note's comparison cover those.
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

# How many lost-value counts the error message lists before it points to
# the full table.
LOSSES_SHOWN_IN_MESSAGE <- 10L

# ---- Comparing one published file with its replacement ----

#' Read a data file with every column as text
#'
#' @param path A CSV data file.
#' @return A data.table in which every column is text and a blank cell is
#'   NA.
#' @details Reading as text keeps the comparison about "filled or blank"
#'   only. No value is converted, so no conversion can hide a blank.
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

#' Count the returns that lose their value in one column
#'
#' @param column_name The column to count.
#' @param published_rows The published file's rows, kept only where the
#'   return is also in the replacement file.
#' @param published_identifiers The return identifier of each of those
#'   rows.
#' @param matched_replacement_rows The replacement file's rows, lined up
#'   with `published_rows`: row i is the same return as published row i.
#' @return The number of returns with a value in a published row and a
#'   blank in the replacement row, as one integer.
#' @details A column that the replacement file does not have counts as
#'   blank on every row.
count_returns_losing_column <- function(column_name,
                                        published_rows,
                                        published_identifiers,
                                        matched_replacement_rows) {
  published_has_value <- !is_blank_value(published_rows[[column_name]])

  replacement_is_blank <- rep(TRUE, nrow(published_rows))

  if (column_name %in% names(matched_replacement_rows)) {
    replacement_is_blank <- is_blank_value(matched_replacement_rows[[column_name]])
  }

  returns_losing_value <- unique(published_identifiers[published_has_value & replacement_is_blank])

  return(length(returns_losing_value))
}

#' Count the lost values of one published file, column by column
#'
#' @param published_rows The published file, read by `read_rows_as_text()`.
#' @param replacement_rows The replacement file, read the same way.
#' @return A tibble with one row per column that loses a value: `column`
#'   and `values_lost` (the number of returns). No rows when nothing is
#'   lost.
#' @details Only returns in both files are compared. Rows that cannot be
#'   matched to a return (blank `ein` or `tax_period`) are left out. When
#'   the published file holds several rows for a return, the return counts
#'   as having a value if any of those rows has one.
count_filled_values_lost <- function(published_rows, replacement_rows) {
  published_identifiers <- return_identifiers(published_rows)
  replacement_identifiers <- return_identifiers(replacement_rows)

  # Line the replacement rows up with the published rows, return by return.
  replacement_row_of_published <- match(published_identifiers, replacement_identifiers)
  is_in_both_files <- !is.na(published_identifiers) & !is.na(replacement_row_of_published)

  published_in_both <- published_rows[is_in_both_files]
  identifiers_in_both <- published_identifiers[is_in_both_files]
  matched_replacement_rows <- replacement_rows[replacement_row_of_published[is_in_both_files]]

  # Count column by column.
  columns_to_compare <- setdiff(names(published_rows), RETURN_KEY_COLUMNS)

  values_lost <- purrr::map_int(
    columns_to_compare,
    count_returns_losing_column,
    published_rows = published_in_both,
    published_identifiers = identifiers_in_both,
    matched_replacement_rows = matched_replacement_rows
  )

  lost_by_column <- tibble::tibble(column = columns_to_compare, values_lost = values_lost)
  lost_by_column <- lost_by_column[lost_by_column$values_lost > 0L, ]

  return(lost_by_column)
}

# ---- Comparing every replacement file with the live folder ----

#' List the keys of the replacement data files
#'
#' @param replacement_root The local folder the upload would send, laid out
#'   like the live folder.
#' @return A character vector of keys, for example
#'   "2005/990pf/core_2005_990pf.csv", sorted.
#' @details Stops when the folder holds no data file, because a check that
#'   compared nothing would look like a check that passed.
list_replacement_data_keys <- function(replacement_root) {
  files_in_root <- list.files(replacement_root, recursive = TRUE)

  data_keys <- sort(files_in_root[grepl(DATA_FILE_PATTERN, basename(files_in_root))])

  if (length(data_keys) == 0L) {
    stop("No data file found under ", replacement_root, ". Nothing was compared and nothing was uploaded.")
  }

  return(data_keys)
}

#' Count the lost values of one key
#'
#' @param key The key of a replacement data file.
#' @param live_storage The live folder's storage.
#' @param replacement_root The local folder the upload would send.
#' @param scratch_root Local folder for the short-lived download of the
#'   published file.
#' @return A tibble: `key`, `column`, `values_lost`. No rows when nothing
#'   is lost, or when the live folder has no file with this key (a new
#'   file replaces nothing).
#' @details The downloaded published file is removed afterwards.
count_filled_values_lost_for_key <- function(key, live_storage, replacement_root, scratch_root) {
  no_losses <- tibble::tibble(key = character(0), column = character(0), values_lost = integer(0))

  if (!live_storage$exists(key)) {
    return(no_losses)
  }

  published_path <- file.path(scratch_root, key)
  live_storage$download(key, published_path)

  lost_by_column <- count_filled_values_lost(
    read_rows_as_text(published_path),
    read_rows_as_text(file.path(replacement_root, key))
  )

  unlink(published_path)

  losses_for_key <- tibble::tibble(
    key = rep(key, nrow(lost_by_column)),
    column = lost_by_column$column,
    values_lost = lost_by_column$values_lost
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
#' @return A tibble with one row per key and column that loses a value:
#'   `key`, `column`, `values_lost`.
#' @details The files are compared several at once (`parallel_map()`, the
#'   pipeline's own helper) because one after another the 100 files of a
#'   live folder take about 25 minutes. Stops when the comparison of any
#'   file fails, and names the file. A file that could not be compared is
#'   never read as "nothing lost".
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
      "The published file could not be compared for: ",
      paste(data_keys[!was_compared], collapse = ", "),
      ". Nothing was uploaded."
    )
  }

  all_losses <- dplyr::bind_rows(purrr::map(losses_by_key, "result"))

  return(all_losses)
}

#' Say whether one file's comparison finished
#'
#' @param safely_result What `purrr::safely()` returned for one key, or
#'   whatever a failed worker left in its place.
#' @return TRUE when the comparison finished without an error.
#' @details `parallel_map()` puts an error object in the list when a worker
#'   process dies, so the shape is checked before the content.
is_compared_result <- function(safely_result) {
  has_safely_shape <- is.list(safely_result) && all(c("result", "error") %in% names(safely_result))

  was_compared <- has_safely_shape && is.null(safely_result$error)

  return(was_compared)
}

# ---- Reviewed losses ----

#' Read the reviewed losses
#'
#' @param reviewed_losses_path The CSV file of reviewed losses.
#' @return A tibble: `live_folder`, `key`, `column`, `values_lost`
#'   (integer) and `reason`.
#' @details Stops when a column is absent or a reason is blank. A reviewed
#'   loss with no reason is not reviewed.
read_reviewed_losses <- function(reviewed_losses_path = REVIEWED_LOSSES_PATH) {
  reviewed_losses <- tibble::as_tibble(data.table::fread(
    reviewed_losses_path,
    colClasses = "character",
    na.strings = ""
  ))

  expected_columns <- c("live_folder", "key", "column", "values_lost", "reason")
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
#' @param losses The losses found: `key`, `column`, `values_lost`.
#' @param reviewed_losses The reviewed losses, from
#'   `read_reviewed_losses()`.
#' @param live_folder The live folder the losses were found in, as text
#'   (the storage's `uri`).
#' @return The rows of `losses` with no reviewed loss for the same live
#'   folder, key, column and count.
#' @details The count must be equal. A reviewed loss of 40 values does not
#'   cover a loss of 41: the extra one has not been looked at.
find_unreviewed_losses <- function(losses, reviewed_losses, live_folder) {
  reviewed_here <- reviewed_losses[reviewed_losses$live_folder == live_folder, ]

  unreviewed_losses <- dplyr::anti_join(
    losses,
    reviewed_here,
    by = c("key", "column", "values_lost")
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

#' Stop the upload when it would blank values that are published now
#'
#' @details
#' Called by `run_upload_legacy()` and `run_upload_merged()` in
#' `R/08_upload.R` before they send anything, in a trial run too, so a
#' trial run says whether the real upload would be stopped.
#'
#' Every loss found is written to `filled_values_lost.csv` in `logs_dir`,
#' reviewed or not, so each run leaves a record. The check passes only
#' when every loss is a reviewed loss with the same count.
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
#' @return The losses found, invisibly: `key`, `column`, `values_lost`.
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
      "The upload would blank values that are published now, in ",
      nrow(unreviewed_losses), " file and column pairs (",
      sum(unreviewed_losses$values_lost), " values). Nothing was uploaded.\n",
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
    sum(losses$values_lost), " values."
  )
}
