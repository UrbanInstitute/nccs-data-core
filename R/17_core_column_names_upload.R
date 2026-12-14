# R/17_core_column_names_upload.R
#
# Uploads the table of old and new CORE column names to S3 (ADR 0043,
# amendment of 2026-12-08; backlog row 9m).
#
# What it does: copies the name table, as CSV and parquet, and its
# dictionary to
#
#     s3://nccsdata/lookups/core-column-names/<version>/
#     s3://nccsdata/lookups/core-column-names/latest/
#
# and writes the folder record `_manifest.json` into both folders.
#
# What it does not do: it does not make or check the table. It refuses
# to upload unless R/15 and R/16 both passed on the exact files in the
# output folder. It never changes a version that is already published.
#
# Running the upload again is safe. A second run writes nothing when both
# folders are complete. When the first run stopped part way, the second
# run finishes it: the folder record is the last file written to a
# folder, so a folder with a record held every file when it was written.
#
# Outline
#
#   1. Confirm the output folder is ready.     check_ready_to_upload()
#   2. Write the folder record.                make_folder_record()
#   3. Stop if the version is already published with other files.
#                                              compare_with_published_version()
#   4. Upload to the version folder, unless it is already there.
#                                              upload_to_one_folder()
#   5. Upload to the latest folder, unless it already holds this version
#      or a newer one.                         latest_folder_needs_upload()
#
# Terms used in this file, added to those at the top of
# R/15_core_column_names.R and R/16_core_column_names_value_check.R
#
#   output folder    The local folder that R/15 and R/16 wrote into.
#   version          The name of one published copy of the table, for
#                    example v2026_12. A version is never changed after
#                    it is published. A corrected table gets a new one.
#   latest folder    A copy of the newest version, for readers who do not
#                    need a fixed version.
#   folder record    The small file `_manifest.json` that says what a
#                    published folder holds and what it was made from
#                    (ADR 0014).
#
# Usage, from the repo root, after R/15 and R/16 have passed:
#
#   Rscript R/17_core_column_names_upload.R check  <output_folder> <version>
#   Rscript R/17_core_column_names_upload.R upload <output_folder> <version>
#
#   check   Reads only. Says whether the output folder is ready and what
#           the upload would do.
#   upload  Writes to S3. Run it only with the maintainer's go.

source(file.path("R", "16_core_column_names_value_check.R"))

# ---- Constants ----

NAME_TABLE_S3_URI <- "s3://nccsdata/lookups/core-column-names"

NAME_TABLE_FILES <- c(
  "core_column_names.csv",
  "core_column_names.parquet",
  "core_column_names_dictionary.csv"
)

FOLDER_RECORD_FILE <- "_manifest.json"

LATEST_FOLDER <- "latest"

NOT_PUBLISHED <- "not_published"

SAME_FILES_PUBLISHED <- "same_files_published"

OTHER_FILES_PUBLISHED <- "other_files_published"

# The start of an input's address in the folder record (ADR 0014).
REPO_URI_PREFIX <- "repo://"

PRE_2012_CORE_S3_URI_PREFIX <- paste0("s3://nccsdata/", PUBLISHED_PRE_2012_CORE_PREFIX)

# ---- Step 1: is the output folder ready? ----

#' Read one of the two records in the output folder
#'
#' @details
#' A missing record reads as a record that did not pass, so the upload
#' refuses a folder where a step never ran.
#'
#' @param output_folder The output folder.
#' @param record_file The record's file name.
#' @return The record, as a list.
read_record <- function(output_folder, record_file) {
  record_path <- file.path(output_folder, record_file)

  if (!file.exists(record_path)) {
    return(list(passed = FALSE))
  }

  record <- jsonlite::fromJSON(record_path, simplifyVector = FALSE)

  return(record)
}

#' Read both records in the output folder
#'
#' @details
#' The one place that says which two records an upload depends on.
#'
#' @param output_folder The output folder.
#' @return A list of two records: `core_lookup`, which R/15 wrote when it
#'   made the name table, and `value_check`, which R/16 wrote.
read_both_records <- function(output_folder) {
  records <- list(
    core_lookup = read_record(output_folder, CORE_LOOKUP_RECORD),
    value_check = read_record(output_folder, VALUE_CHECK_RECORD)
  )

  return(records)
}

#' Give the files whose sha256 on disk differs from the one a record gives
#'
#' @param described_files Files as a record describes them: a list of
#'   lists with `key` and `sha256`.
#' @param root The folder the keys are relative to.
#' @return The keys of the files that differ or are absent.
files_not_as_recorded <- function(described_files, root) {
  keys <- purrr::map_chr(described_files, "key")

  recorded_sha256 <- purrr::map_chr(described_files, "sha256")

  sha256_on_disk <- purrr::map_chr(file.path(root, keys), sha256_of_file)

  is_as_recorded <- !is.na(sha256_on_disk) & sha256_on_disk == recorded_sha256

  return(keys[!is_as_recorded])
}

#' Say why an output folder is not ready to upload
#'
#' @details
#' Ready means four things. The checks R/15 ran when it made the table
#' passed.
#' The value check (R/16) passed. The files on disk are the files both records describe.
#' The name files in this checkout are the ones the table was made
#' from, so the commit written into the folder record is a true one.
#'
#' @param output_folder The output folder.
#' @return Failure messages. No messages when the folder is ready.
check_ready_to_upload <- function(output_folder) {
  records <- read_both_records(output_folder)

  core_lookup_record <- records$core_lookup

  check_record <- records$value_check

  if (!isTRUE(core_lookup_record$passed)) {
    return("The step that makes the name table (R/15) has no record that it passed.")
  }

  if (!isTRUE(check_record$passed)) {
    return("The value check (R/16) has no record that it passed.")
  }

  changed_since_core_lookup <- files_not_as_recorded(core_lookup_record$files, output_folder)

  changed_since_value_check <- files_not_as_recorded(list(check_record$name_table), output_folder)

  changed_name_files <- files_not_as_recorded(core_lookup_record$inputs, ".")

  failures <- c(
    sprintf("%s is not the file R/15 wrote.", changed_since_core_lookup),
    sprintf("%s is not the file the value check passed.", changed_since_value_check),
    sprintf("%s in this checkout is not the file the table was made from.", changed_name_files)
  )

  return(failures)
}

# ---- Step 2: the folder record ----

#' Describe one file of the name table for the folder record
#'
#' @param file The file name.
#' @param output_folder The output folder.
#' @return A list with `file`, `sha256`, `bytes`, `row_count` and
#'   `columns`.
describe_published_file <- function(file, output_folder) {
  path <- file.path(output_folder, file)

  is_parquet <- tools::file_ext(file) == "parquet"

  if (is_parquet) {
    rows <- arrow::read_parquet(path)
  } else {
    rows <- readr::read_csv(path, col_types = readr::cols(.default = "c"))
  }

  described_file <- list(
    file = file,
    sha256 = sha256_of_file(path),
    bytes = as.numeric(file.size(path)),
    row_count = nrow(rows),
    columns = as.list(names(rows))
  )

  return(described_file)
}

#' Turn one file of the record R/15 wrote into an input of the folder record
#'
#' @details
#' ADR 0014 names each input by where it is kept: `repo://` for a file in
#' this repository, `s3://` for a published file.
#'
#' @param described_input A list with `key` and `sha256`.
#' @param kept_at Where the key is kept: `REPO_URI_PREFIX` or
#'   `PRE_2012_CORE_S3_URI_PREFIX`.
#' @return A list with `uri` and `sha256`.
input_for_folder_record <- function(described_input, kept_at) {
  uri <- paste0(kept_at, described_input$key)

  return(list(uri = uri, sha256 = described_input$sha256))
}

#' Make the folder record of one version
#'
#' @details
#' The record has no time stamp of the upload. Two uploads of the same
#' files give the same record, so a repeated upload changes nothing.
#' `built_at` is the time R/15 made the table.
#'
#' @param output_folder The output folder.
#' @param version The version, for example "v2026_12".
#' @param git_sha The commit of this repository at the upload.
#' @return The folder record, as a list ready for `jsonlite::write_json()`.
make_folder_record <- function(output_folder, version, git_sha) {
  records <- read_both_records(output_folder)

  core_lookup_record <- records$core_lookup

  check_record <- records$value_check

  described_files <- purrr::map(NAME_TABLE_FILES, describe_published_file, output_folder = output_folder)

  names(described_files) <- NAME_TABLE_FILES

  name_file_inputs <- purrr::map(core_lookup_record$inputs, input_for_folder_record, kept_at = REPO_URI_PREFIX)

  # R/15 worked out each name's tax years from these files.
  pre_2012_core_inputs <- purrr::map(
    core_lookup_record$pre_2012_core_files,
    input_for_folder_record,
    kept_at = PRE_2012_CORE_S3_URI_PREFIX
  )

  harmonized_column_map_input <- list(
    uri = core_lookup_record$harmonized_column_map$url,
    sha256 = core_lookup_record$harmonized_column_map$sha256
  )

  folder_record <- list(
    vintage = version,
    built_at = core_lookup_record$built_at,
    git_sha = git_sha,
    inputs = c(name_file_inputs, pre_2012_core_inputs, list(harmonized_column_map_input)),
    files = described_files,
    checks = list(
      core_lookup_passed = core_lookup_record$passed,
      value_check_passed = check_record$passed,
      pairs_checked = check_record$pairs_checked,
      returns_compared = check_record$returns_compared
    )
  )

  return(folder_record)
}

#' Write the folder record into the output folder
#'
#' @param folder_record The folder record.
#' @param output_folder The output folder.
#' @return The path of the written file.
write_folder_record <- function(folder_record, output_folder) {
  record_path <- file.path(output_folder, FOLDER_RECORD_FILE)

  jsonlite::write_json(folder_record, record_path, auto_unbox = TRUE, pretty = TRUE, digits = NA)

  return(record_path)
}

# ---- Step 3: what is already published ----

#' Read the folder record of one published folder
#'
#' @param folder The folder in the storage: a version or "latest".
#' @param storage The storage of the published folder.
#' @return The folder record, as a list. NULL when the folder has none.
read_published_folder_record <- function(folder, storage) {
  record_key <- file.path(folder, FOLDER_RECORD_FILE)

  if (!storage$exists(record_key)) {
    return(NULL)
  }

  local_copy <- tempfile("published_folder_record_", fileext = ".json")

  storage$download(record_key, local_copy)

  published_record <- jsonlite::fromJSON(local_copy, simplifyVector = FALSE)

  return(published_record)
}

#' Compare the files to upload with what the version already holds
#'
#' @details
#' Compares the sha256 of each file in the published folder record with
#' the sha256 in the new one.
#'
#' @param folder_record The folder record of the files to upload.
#' @param storage The storage of the published folder.
#' @return `NOT_PUBLISHED`, `SAME_FILES_PUBLISHED` or
#'   `OTHER_FILES_PUBLISHED`.
compare_with_published_version <- function(folder_record, storage) {
  published_record <- read_published_folder_record(folder_record$vintage, storage)

  if (is.null(published_record)) {
    return(NOT_PUBLISHED)
  }

  published_sha256 <- purrr::map_chr(published_record$files, "sha256")

  new_sha256 <- purrr::map_chr(folder_record$files, "sha256")

  if (identical(published_sha256, new_sha256)) {
    return(SAME_FILES_PUBLISHED)
  }

  return(OTHER_FILES_PUBLISHED)
}

#' Give the files of the name table that a published folder does not hold
#'
#' @details
#' Downloads each file and compares its sha256 with the local file. A
#' folder record alone does not show that the files beside it are whole.
#'
#' @param folder The folder in the storage: a version or "latest".
#' @param output_folder The output folder.
#' @param storage The storage of the published folder.
#' @return The names of the files that are missing or differ from the
#'   local file. No names when the folder holds all of them.
files_missing_or_changed <- function(folder, output_folder, storage) {
  local_sha256 <- purrr::map_chr(file.path(output_folder, NAME_TABLE_FILES), sha256_of_file)

  published_sha256 <- purrr::map_chr(
    file.path(folder, NAME_TABLE_FILES),
    sha256_of_stored_file,
    storage = storage,
    scratch_root = tempfile("read_back_")
  )

  is_same_file <- !is.na(published_sha256) & published_sha256 == local_sha256

  return(NAME_TABLE_FILES[!is_same_file])
}

# ---- Step 4: the upload to one folder ----

#' Upload one file, read it back, and stop when it differs
#'
#' @param local_path The local file.
#' @param key Where to put it in the storage.
#' @param storage The storage of the published folder.
#' @return The key written.
upload_and_read_back <- function(local_path, key, storage) {
  storage$upload(local_path, key)

  published_sha256 <- sha256_of_stored_file(key, storage, scratch_root = tempfile("read_back_"))

  if (!identical(published_sha256, sha256_of_file(local_path))) {
    stop("The file read back from ", storage$uri, "/", key, " differs from the local file.")
  }

  return(key)
}

#' Upload the files of the name table and the folder record to one folder
#'
#' @details
#' Each file is read back after it is uploaded. The folder record goes
#' last, so it is written only after every other file was read back and
#' found equal to the local file.
#'
#' @param folder The folder in the storage: the version or "latest".
#' @param output_folder The output folder.
#' @param storage The storage of the published folder.
#' @return The keys written.
upload_to_one_folder <- function(folder, output_folder, storage) {
  files_to_upload <- c(NAME_TABLE_FILES, FOLDER_RECORD_FILE)

  keys <- file.path(folder, files_to_upload)

  local_paths <- file.path(output_folder, files_to_upload)

  written_keys <- purrr::map2_chr(local_paths, keys, upload_and_read_back, storage = storage)

  return(written_keys)
}

# ---- Step 5: the latest folder ----

#' Say whether the latest folder needs the files of this version
#'
#' @details
#' It does not when it holds a newer version: an upload of an older
#' version run again must not put the older table back. Version names
#' sort by date (v2026_12 comes before v2027_01). It does not when it
#' already holds this version with every file whole.
#'
#' @param version The version being uploaded.
#' @param output_folder The output folder.
#' @param storage The storage of the published folder.
#' @return TRUE or FALSE.
latest_folder_needs_upload <- function(version, output_folder, storage) {
  latest_record <- read_published_folder_record(LATEST_FOLDER, storage)

  if (is.null(latest_record)) {
    return(TRUE)
  }

  holds_newer_version <- latest_record$vintage > version

  holds_this_version <- latest_record$vintage == version

  holds_every_file <- length(files_missing_or_changed(LATEST_FOLDER, output_folder, storage)) == 0

  needs_upload <- !holds_newer_version && !(holds_this_version && holds_every_file)

  return(needs_upload)
}

# ---- All steps ----

#' Upload the name table as one version and as the latest folder
#'
#' @details
#' Stops when the output folder is not ready, when the version is already
#' published with other files, and when the version has its folder record
#' but one of its files is missing or has changed. Writes only what is
#' not there yet, so a run that stopped part way can be run again.
#'
#' @param output_folder The output folder.
#' @param storage The storage of the published folder.
#' @param version The version, for example "v2026_12".
#' @param git_sha The commit of this repository at the upload.
#' @return The keys written. No keys when nothing was written.
upload_core_column_names <- function(output_folder, storage, version, git_sha) {
  failures <- check_ready_to_upload(output_folder)

  if (length(failures) > 0) {
    stop("The output folder is not ready to upload. ", paste(failures, collapse = " "))
  }

  folder_record <- make_folder_record(output_folder, version, git_sha)

  published_state <- compare_with_published_version(folder_record, storage)

  is_new_version <- published_state == NOT_PUBLISHED

  is_published_version <- published_state == SAME_FILES_PUBLISHED

  if (published_state == OTHER_FILES_PUBLISHED) {
    stop("Version ", version, " is already published with other files. Use a new version.")
  }

  # The version folder first, so the latest folder never holds a version
  # that is not there.
  version_keys <- character(0)

  if (is_new_version) {
    write_folder_record(folder_record, output_folder)

    version_keys <- upload_to_one_folder(version, output_folder, storage)
  }

  if (is_published_version) {
    damaged_files <- files_missing_or_changed(version, output_folder, storage)

    if (length(damaged_files) > 0) {
      stop(
        "Version ", version, " has its folder record, but ",
        paste(damaged_files, collapse = ", "),
        " is missing or has changed. Nothing was written. Find out what changed the folder before any upload."
      )
    }

    # The latest folder gets the folder record the version already has.
    storage$download(file.path(version, FOLDER_RECORD_FILE), file.path(output_folder, FOLDER_RECORD_FILE))
  }

  latest_keys <- character(0)

  if (latest_folder_needs_upload(version, output_folder, storage)) {
    latest_keys <- upload_to_one_folder(LATEST_FOLDER, output_folder, storage)
  }

  return(c(version_keys, latest_keys))
}

# ---- Command line ----

if (sys.nframe() == 0) {
  arguments <- commandArgs(trailingOnly = TRUE)

  step <- arguments[[1]]

  output_folder <- arguments[[2]]

  version <- arguments[[3]]

  storage <- s3_storage(NAME_TABLE_S3_URI)

  git_sha <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)

  if (step == "check") {
    failures <- check_ready_to_upload(output_folder)

    purrr::walk(failures, message)

    folder_record <- make_folder_record(output_folder, version, git_sha)

    message("Ready to upload: ", length(failures) == 0)

    message("State of ", version, " on S3: ", compare_with_published_version(folder_record, storage))

    message("The latest folder needs these files: ", latest_folder_needs_upload(version, output_folder, storage))
  }

  if (step == "upload") {
    written_keys <- upload_core_column_names(output_folder, storage, version, git_sha)

    message("Files written: ", length(written_keys))

    purrr::walk(written_keys, message)
  }
}
