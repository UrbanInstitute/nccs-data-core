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
# What it does not do: it does not build or check the table. It refuses
# to upload unless R/15 and R/16 both passed on the exact files in the
# output folder. It never changes a version that is already published.
#
# Outline
#
#   1. Confirm the output folder is ready.     check_ready_to_upload()
#   2. Write the folder record.                build_folder_record()
#   3. Stop if the version is already published with other files.
#                                              compare_with_published_version()
#   4. Upload to the version folder, then to the latest folder.
#                                              upload_core_column_names()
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
#' Ready means four things. The build (R/15) passed. The value check
#' (R/16) passed. The files on disk are the files both records describe.
#' The name files in this checkout are the ones the table was built
#' from, so the commit written into the folder record is a true one.
#'
#' @param output_folder The output folder.
#' @return Failure messages. No messages when the folder is ready.
check_ready_to_upload <- function(output_folder) {
  build_record <- read_record(output_folder, CORE_COLUMN_NAMES_BUILD_RECORD)

  check_record <- read_record(output_folder, VALUE_CHECK_RECORD)

  if (!isTRUE(build_record$passed)) {
    return("The build of the name table (R/15) has no record that it passed.")
  }

  if (!isTRUE(check_record$passed)) {
    return("The value check (R/16) has no record that it passed.")
  }

  changed_since_build <- files_not_as_recorded(build_record$files, output_folder)

  changed_since_value_check <- files_not_as_recorded(list(check_record$name_table), output_folder)

  changed_name_files <- files_not_as_recorded(build_record$inputs, ".")

  failures <- c(
    sprintf("%s is not the file the build wrote.", changed_since_build),
    sprintf("%s is not the file the value check passed.", changed_since_value_check),
    sprintf("%s in this checkout is not the file the table was built from.", changed_name_files)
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

#' Turn one input of the build record into an input of the folder record
#'
#' @param described_input A list with `key` and `sha256`.
#' @return A list with `uri` and `sha256`.
input_for_folder_record <- function(described_input) {
  return(list(uri = described_input$key, sha256 = described_input$sha256))
}

#' Build the folder record of one version
#'
#' @details
#' The record has no time stamp of the upload. Two uploads of the same
#' files give the same record, so a repeated upload changes nothing.
#' `built_at` is the time R/15 built the table.
#'
#' @param output_folder The output folder.
#' @param version The version, for example "v2026_12".
#' @param git_sha The commit of this repository at the upload.
#' @return The folder record, as a list ready for `jsonlite::write_json()`.
build_folder_record <- function(output_folder, version, git_sha) {
  build_record <- read_record(output_folder, CORE_COLUMN_NAMES_BUILD_RECORD)

  check_record <- read_record(output_folder, VALUE_CHECK_RECORD)

  described_files <- purrr::map(NAME_TABLE_FILES, describe_published_file, output_folder = output_folder)

  names(described_files) <- NAME_TABLE_FILES

  name_file_inputs <- purrr::map(build_record$inputs, input_for_folder_record)

  published_f9_input <- list(
    uri = build_record$published_f9_table$url,
    sha256 = build_record$published_f9_table$sha256
  )

  folder_record <- list(
    vintage = version,
    built_at = build_record$built_at,
    git_sha = git_sha,
    inputs = c(name_file_inputs, list(published_f9_input)),
    files = described_files,
    checks = list(
      build_passed = build_record$passed,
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

# ---- Step 3: never change a published version ----

#' Compare the files to upload with what the version already holds
#'
#' @details
#' Compares the sha256 of each file in the published folder record with
#' the sha256 in the new one.
#'
#' @param folder_record The folder record of the files to upload.
#' @param storage The storage of the published folder.
#' @param scratch_root A local folder for the downloaded record.
#' @return `NOT_PUBLISHED`, `SAME_FILES_PUBLISHED` or
#'   `OTHER_FILES_PUBLISHED`.
compare_with_published_version <- function(folder_record, storage, scratch_root) {
  published_record_key <- file.path(folder_record$vintage, FOLDER_RECORD_FILE)

  if (!storage$exists(published_record_key)) {
    return(NOT_PUBLISHED)
  }

  local_copy <- file.path(scratch_root, "published_folder_record.json")

  storage$download(published_record_key, local_copy)

  published_record <- jsonlite::fromJSON(local_copy, simplifyVector = FALSE)

  published_sha256 <- purrr::map_chr(published_record$files, "sha256")

  new_sha256 <- purrr::map_chr(folder_record$files, "sha256")

  if (identical(published_sha256, new_sha256)) {
    return(SAME_FILES_PUBLISHED)
  }

  return(OTHER_FILES_PUBLISHED)
}

# ---- Step 4: the upload ----

#' Upload the files of the name table and the folder record to one folder
#'
#' @details
#' After the upload, reads every file back and stops when one differs
#' from the local file.
#'
#' @param folder The folder in the storage: the version or "latest".
#' @param output_folder The output folder.
#' @param storage The storage of the published folder.
#' @return The keys written.
upload_to_one_folder <- function(folder, output_folder, storage) {
  files_to_upload <- c(NAME_TABLE_FILES, FOLDER_RECORD_FILE)

  keys <- file.path(folder, files_to_upload)

  local_paths <- file.path(output_folder, files_to_upload)

  purrr::walk2(local_paths, keys, storage$upload)

  # Read every file back and compare it with the local file.
  local_sha256 <- purrr::map_chr(local_paths, sha256_of_file)

  stored_sha256 <- purrr::map_chr(keys, sha256_of_stored_file, storage = storage, scratch_root = tempfile("read_back_"))

  if (!identical(stored_sha256, local_sha256)) {
    stop("A file read back from ", storage$uri, "/", folder, " differs from the local file.")
  }

  return(keys)
}

#' Upload the name table as one version and as the latest folder
#'
#' @details
#' Stops when the output folder is not ready, and when the version is
#' already published with other files. When the version already holds
#' the same files, nothing is written.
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

  folder_record <- build_folder_record(output_folder, version, git_sha)

  published_state <- compare_with_published_version(folder_record, storage, tempdir())

  if (published_state == OTHER_FILES_PUBLISHED) {
    stop("Version ", version, " is already published with other files. Use a new version.")
  }

  if (published_state == SAME_FILES_PUBLISHED) {
    return(character(0))
  }

  write_folder_record(folder_record, output_folder)

  # The version folder first, so the latest folder never points at a
  # version that is not there.
  version_keys <- upload_to_one_folder(version, output_folder, storage)

  latest_keys <- upload_to_one_folder(LATEST_FOLDER, output_folder, storage)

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

    folder_record <- build_folder_record(output_folder, version, git_sha)

    message("Ready to upload: ", length(failures) == 0)

    message("State of ", version, " on S3: ", compare_with_published_version(folder_record, storage, tempdir()))
  }

  if (step == "upload") {
    written_keys <- upload_core_column_names(output_folder, storage, version, git_sha)

    message("Files written: ", length(written_keys))

    purrr::walk(written_keys, message)
  }
}
