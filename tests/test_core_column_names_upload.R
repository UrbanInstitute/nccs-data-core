# tests/test_core_column_names_upload.R
# Tests for R/17_core_column_names_upload.R (ADR 0043, amendment of
# 2026-12-08): the name table is uploaded only when both checks passed on
# the exact file being uploaded, and a published version is never changed.
# A local folder stands in for S3.
# Run from repo root:  Rscript tests/test_core_column_names_upload.R

suppressPackageStartupMessages({
  library(here)
})

source(here("R", "17_core_column_names_upload.R"))

if (!exists("PASS")) PASS <- 0L
if (!exists("FAIL")) FAIL <- 0L

check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) FALSE)
  if (ok) { PASS <<- PASS + 1L; cat("  ok  ", label, "\n") }
  else    { FAIL <<- FAIL + 1L; cat("  FAIL", label, "\n") }
}

# ---- Small inputs ----

# Write an output folder as R/15 and R/16 leave it: the three files of the
# name table and the two records, both saying "passed".
write_small_output_folder <- function(old_names = c("TOTREV", "EIN")) {
  output_folder <- tempfile("name_table_output_")
  dir.create(output_folder)

  name_table <- tibble::tibble(old_name = old_names, current_name = tolower(old_names))
  readr::write_csv(name_table, file.path(output_folder, "core_column_names.csv"))
  arrow::write_parquet(name_table, file.path(output_folder, "core_column_names.parquet"))

  dictionary <- tibble::tibble(column = names(name_table), description = "text")
  readr::write_csv(dictionary, file.path(output_folder, "core_column_names_dictionary.csv"))

  described_files <- purrr::map(NAME_TABLE_FILES, describe_file_for_record, replacement_root = output_folder)

  core_lookup_record <- list(passed = TRUE, files = described_files, inputs = list())
  jsonlite::write_json(core_lookup_record, file.path(output_folder, CORE_LOOKUP_RECORD), auto_unbox = TRUE)

  check_record <- list(passed = TRUE, name_table = described_files[[1]], returns_compared = 10)
  jsonlite::write_json(check_record, file.path(output_folder, VALUE_CHECK_RECORD), auto_unbox = TRUE)

  return(output_folder)
}

upload_to_new_folder <- function(output_folder, published_folder = tempfile("published_")) {
  upload_core_column_names(output_folder, folder_storage(published_folder), "v2026_12", "abc123")

  return(published_folder)
}

# ---- Ready to upload ----

check(
  "a folder where both checks passed on the files on disk is ready",
  length(check_ready_to_upload(write_small_output_folder())) == 0
)

check(
  "a table that changed after the value check is not ready, and the upload stops",
  {
    output_folder <- write_small_output_folder()
    readr::write_csv(tibble::tibble(old_name = "OTHER"), file.path(output_folder, "core_column_names.csv"))

    failures <- check_ready_to_upload(output_folder)
    upload_error <- tryCatch(upload_to_new_folder(output_folder), error = conditionMessage)

    any(grepl("value check", failures)) && grepl("not ready", upload_error)
  }
)

check(
  "a value check that failed is not ready",
  {
    output_folder <- write_small_output_folder()
    record_path <- file.path(output_folder, VALUE_CHECK_RECORD)
    check_record <- jsonlite::fromJSON(record_path, simplifyVector = FALSE)
    check_record$passed <- FALSE
    jsonlite::write_json(check_record, record_path, auto_unbox = TRUE)

    length(check_ready_to_upload(output_folder)) == 1
  }
)

check(
  "a folder with no record of the value check is not ready, and the upload stops",
  {
    output_folder <- write_small_output_folder()
    unlink(file.path(output_folder, VALUE_CHECK_RECORD))

    upload_error <- tryCatch(upload_to_new_folder(output_folder), error = conditionMessage)

    length(check_ready_to_upload(output_folder)) == 1 && grepl("not ready", upload_error)
  }
)

check(
  "a folder with no record from the step that makes the table is not ready, and the upload stops",
  {
    output_folder <- write_small_output_folder()
    unlink(file.path(output_folder, CORE_LOOKUP_RECORD))

    upload_error <- tryCatch(upload_to_new_folder(output_folder), error = conditionMessage)

    length(check_ready_to_upload(output_folder)) == 1 && grepl("not ready", upload_error)
  }
)

# ---- Upload ----

check(
  "the upload writes the version folder and the latest folder, with a record that gives each file's sha256, rows and columns",
  {
    output_folder <- write_small_output_folder()
    published_folder <- upload_to_new_folder(output_folder)

    expected_files <- c(NAME_TABLE_FILES, "_manifest.json")
    folder_record <- jsonlite::fromJSON(file.path(published_folder, "v2026_12", "_manifest.json"), simplifyVector = FALSE)
    table_entry <- folder_record$files[["core_column_names.csv"]]

    setequal(list.files(file.path(published_folder, "v2026_12")), expected_files) &&
      setequal(list.files(file.path(published_folder, "latest")), expected_files) &&
      folder_record$vintage == "v2026_12" &&
      folder_record$git_sha == "abc123" &&
      table_entry$sha256 == sha256_of_file(file.path(output_folder, "core_column_names.csv")) &&
      table_entry$row_count == 2 &&
      identical(unlist(table_entry$columns), c("old_name", "current_name")) &&
      folder_record$checks$returns_compared == 10
  }
)

check(
  "a second upload of the same files changes nothing; a different table under the same version stops",
  {
    output_folder <- write_small_output_folder()
    published_folder <- upload_to_new_folder(output_folder)
    record_path <- file.path(published_folder, "v2026_12", "_manifest.json")
    first_record <- readLines(record_path)

    keys_written_again <- upload_core_column_names(output_folder, folder_storage(published_folder), "v2026_12", "abc123")
    record_is_unchanged <- identical(readLines(record_path), first_record) && length(keys_written_again) == 0

    other_output_folder <- write_small_output_folder(old_names = "CONT")
    second_error <- tryCatch(upload_to_new_folder(other_output_folder, published_folder), error = conditionMessage)

    record_is_unchanged && grepl("already published", second_error)
  }
)

check(
  "the upload stops when a file read back differs from the local file",
  {
    storage_that_damages_files <- folder_storage(tempfile("published_"))
    intact_upload <- storage_that_damages_files$upload
    storage_that_damages_files$upload <- function(local_path, key) {
      intact_upload(local_path, key)
      cat("damage", file = file.path(storage_that_damages_files$uri, key), append = TRUE)
    }

    upload_error <- tryCatch(
      upload_core_column_names(write_small_output_folder(), storage_that_damages_files, "v2026_12", "abc123"),
      error = conditionMessage
    )

    version_has_no_folder_record <- !file.exists(file.path(storage_that_damages_files$uri, "v2026_12", "_manifest.json"))

    grepl("differs from the local file", upload_error) && version_has_no_folder_record
  }
)

check(
  "a second upload completes a latest folder that the first upload left incomplete, and leaves the version alone",
  {
    output_folder <- write_small_output_folder()
    published_folder <- upload_to_new_folder(output_folder)
    unlink(file.path(published_folder, "latest", "core_column_names.parquet"))

    # The second upload runs from a later commit.
    keys_written_again <- upload_core_column_names(output_folder, folder_storage(published_folder), "v2026_12", "def456")

    version_record <- readLines(file.path(published_folder, "v2026_12", "_manifest.json"))
    latest_record <- readLines(file.path(published_folder, "latest", "_manifest.json"))

    all(startsWith(keys_written_again, "latest/")) &&
      file.exists(file.path(published_folder, "latest", "core_column_names.parquet")) &&
      identical(latest_record, version_record)
  }
)

check(
  "the upload stops when a published version has its folder record but one of its files has changed",
  {
    output_folder <- write_small_output_folder()
    published_folder <- upload_to_new_folder(output_folder)
    cat("damage", file = file.path(published_folder, "v2026_12", "core_column_names.csv"), append = TRUE)

    upload_error <- tryCatch(upload_to_new_folder(output_folder, published_folder), error = conditionMessage)

    grepl("core_column_names.csv is missing or has changed", upload_error)
  }
)

check(
  "a second upload of an older version does not replace a newer version in the latest folder",
  {
    older_output_folder <- write_small_output_folder()
    published_folder <- upload_to_new_folder(older_output_folder)
    newer_output_folder <- write_small_output_folder(old_names = "CONT")
    upload_core_column_names(newer_output_folder, folder_storage(published_folder), "v2027_01", "abc123")

    upload_to_new_folder(older_output_folder, published_folder)
    latest_record <- jsonlite::fromJSON(file.path(published_folder, "latest", "_manifest.json"), simplifyVector = FALSE)

    latest_record$vintage == "v2027_01"
  }
)

check(
  "the folder record names each source file by where it is kept: this repository, S3 or the web",
  {
    output_folder <- write_small_output_folder()
    record_path <- file.path(output_folder, CORE_LOOKUP_RECORD)
    core_lookup_record <- jsonlite::fromJSON(record_path, simplifyVector = FALSE)
    core_lookup_record$inputs <- list(list(key = "data/crosswalks/names.csv", sha256 = "a"))
    core_lookup_record$pre_2012_core_files <- list(list(key = "1999/990pf/core_1999_990pf.parquet", sha256 = "b"))
    core_lookup_record$harmonized_column_map <- list(url = "https://example.org/names.csv", sha256 = "c")
    jsonlite::write_json(core_lookup_record, record_path, auto_unbox = TRUE)

    folder_record <- make_folder_record(output_folder, "v2026_12", "abc123")

    identical(
      purrr::map_chr(folder_record$inputs, "uri"),
      c(
        "repo://data/crosswalks/names.csv",
        "s3://nccsdata/processed_legacy/core/1999/990pf/core_1999_990pf.parquet",
        "https://example.org/names.csv"
      )
    )
  }
)

check(
  "a name file in the checkout that differs from the one the table was made from is not ready",
  {
    output_folder <- write_small_output_folder()
    record_path <- file.path(output_folder, CORE_LOOKUP_RECORD)
    core_lookup_record <- jsonlite::fromJSON(record_path, simplifyVector = FALSE)
    core_lookup_record$inputs <- list(list(key = unname(PRE_2012_NAME_FILES[["legacy_pz"]]), sha256 = "of-an-older-file"))
    jsonlite::write_json(core_lookup_record, record_path, auto_unbox = TRUE)

    failures <- check_ready_to_upload(output_folder)

    length(failures) == 1 && grepl("in this checkout", failures)
  }
)

# ---- Standalone summary ----

if (!exists("TEST_RUN_ALL")) {
  cat(sprintf("\n=== %d passed, %d failed ===\n", PASS, FAIL))
  if (!interactive() && FAIL > 0L) quit(status = 1L)
}
