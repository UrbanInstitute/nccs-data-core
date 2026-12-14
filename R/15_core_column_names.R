# R/15_core_column_names.R
#
# Builds one table that answers "what is this old column called now?" for
# both old CORE formats (ADR 0043, amendment of 2026-12-08; backlog row 9m).
#
# Terms used in this file
#
#   old format          One of two sets of old column names:
#                       "nccs_pre_2012", the names in the NCCS CORE files
#                       for 1989 to 2011 (for example TOTREV), and
#                       "harmonized_f9", the F9_ names of the harmonized
#                       files (for example F9_10_ASSET_TOT_EOY).
#   current column      A column of the current CORE (2012 onward) or of
#                       the pre-2012 CORE.
#   name file           One of three reviewed CSV files in data/crosswalks/
#                       that this table is made from. Two hold the NCCS
#                       names (charity and nonprofit files, private
#                       foundation files). One holds the F9_ names.
#   source form         The rows a mapping applies to: "990", "990ez",
#                       "legacy_pz" (pre-2012 charity and nonprofit files),
#                       "legacy_pf" (pre-2012 private foundation files) or
#                       "all".
#   source file year    The year in the name of an NCCS file. The file
#                       CORE-1989-...-PZ.csv has source file year 1989.
#   tax year            The year a return's period ends. An NCCS file of
#                       one source file year holds returns of several tax
#                       years, so the two kinds of year are kept apart.
#   year text           Years written as runs, oldest first, for example
#                       "1989-1992; 1994-2011".
#   value change        What the pre-2012 step does to a value as it
#                       renames the column, for example writing the EIN
#                       with a dash. The table names it in `transform`.
#   name table          The table this file builds: core_column_names.csv
#                       and core_column_names.parquet.
#   build record        _build_core_column_names.json in the output folder.
#                       It lists every file written and read, each with its
#                       sha256, and says whether every check passed.
#   published listing   The list S3 gives of the pre-2012 CORE parquet
#                       files as published: each file's key and size in
#                       bytes.
#   key                 A file's path below the pre-2012 CORE folder, for
#                       example 1989/990combined/core_1989_990combined.parquet.
#
# Before any year is worked out, the build compares the local pre-2012
# CORE files with the published listing. A missing, extra or different
# file stops the build, because the tax years of every row come from these
# files and one absent file would quietly shorten them.
#
# What this file does not do: it does not check values against the NCCS
# files (check 4 of the amendment; that check reads every NCCS file and is
# a separate step, R/16_core_column_names_value_check.R), it does not
# write to S3, and it does not upload anything.
#
# Usage (from the repo root, where the pre-2012 CORE has been built):
#   Rscript R/15_core_column_names.R <pre_2012_core_root> <output_folder>
#
#   pre_2012_core_root  The local folder of the pre-2012 CORE, for example
#                       data/processed_legacy.
#   output_folder       Where the name table, its dictionary and the build
#                       record are written.

source(file.path("R", "12_harmonized_all_years.R"))

# ---- Constants ----

PRE_2012_NAME_FILES <- c(
  legacy_pz = file.path("data", "crosswalks", "legacy_pz_crosswalk_FINAL.csv"),
  legacy_pf = file.path("data", "crosswalks", "legacy_pf_crosswalk_FINAL.csv")
)

# The pre-2012 CORE folder name of each source form.
PRE_2012_FORM_FOLDERS <- c(legacy_pz = "990combined", legacy_pf = "990pf")

HARMONIZED_COLUMN_MAP_URL <- "https://nccsdata.s3.us-east-1.amazonaws.com/harmonized/core/dd/HARMONIZED-COLUMN-MAP.csv"

BUCKET_URL <- "https://nccsdata.s3.us-east-1.amazonaws.com/"

PUBLISHED_PRE_2012_CORE_PREFIX <- "processed_legacy/core/"

# A pre-2012 CORE parquet file's key: tax year, form folder, file name.
# Folders of earlier versions (_superseded-...) do not match.
PRE_2012_FILE_KEY_PATTERN <- "^(\\d{4})/(990combined|990pf)/core_\\1_\\2\\.parquet$"

CURRENT_CORE_URL_TEMPLATE <- "https://nccsdata.s3.us-east-1.amazonaws.com/processed/core/%d/%s/core_%d_%s.csv"

# The year of the current CORE file whose header check 1 reads. The F9_
# rows for Form 990 and Form 990-EZ cover 2012 to 2024.
CURRENT_CORE_HEADER_YEAR <- 2024L

NAME_TABLE_COLUMNS <- c(
  "old_format", "old_name", "source_form", "current_name", "years",
  "source_file_years", "transform", "status", "note"
)

NAME_TABLE_COLUMN_DESCRIPTIONS <- c(
  old_format = "Which set of old names the row belongs to: nccs_pre_2012 (NCCS CORE files, 1989 to 2011) or harmonized_f9 (the F9_ names of the harmonized files).",
  old_name = "The column name in the old format.",
  source_form = "The rows the mapping applies to: 990, 990ez, legacy_pz (pre-2012 charity and nonprofit files), legacy_pf (pre-2012 private foundation files) or all.",
  current_name = "The column in the current CORE or the pre-2012 CORE. Blank when there is none.",
  years = "The tax years the mapping covers. A tax year is the year the return's period ends.",
  source_file_years = "For nccs_pre_2012 rows: the years in the names of the NCCS files that hold the old column. Blank for harmonized_f9 rows.",
  transform = "How the value in the current column differs from the value in the old column: ein_dashed, tax_period, subsection_code, indicator_to_logical, efile_indicator, amount_to_number or none.",
  status = "mapped; empty (the old column is in the harmonized files and is blank in every row); not_carried (an NCCS column that the CORE does not hold).",
  note = "A plain sentence for every row that is not mapped, and for rows that need a caution."
)

# The value change the pre-2012 step applies to a current column, by the
# column's exact name. Any other column whose name ends in _cd is a yes or
# no letter, and every remaining column is read as a number. This mirrors
# apply_transforms() in R/03_legacy_harmonize.R.
VALUE_CHANGE_BY_COLUMN_NAME <- c(
  ein = "ein_dashed",
  tax_period = "tax_period",
  subsection_cd = "subsection_code",
  efile_indicator = "efile_indicator"
)

ALLOWED_VALUE_CHANGES <- c(
  "ein_dashed", "tax_period", "subsection_code", "indicator_to_logical",
  "efile_indicator", "amount_to_number", "none"
)

NOTE_FROM_BMF <- "This column came from the BMF, not from the return. The CORE does not carry it. Read it from the Unified BMF."

NOTE_NO_CURRENT_COLUMN <- "No CORE column holds this."

NOTE_SEVERAL_OLD_COLUMNS <- "The current column takes its value from more than one old column. For each return, the pre-2012 step used the first of them that was filled, in the order of the columns in the NCCS file. So for some returns the current column holds another old column than this one."

# Old columns whose pairing is known to be wrong in meaning. The pre-2012
# CORE does hold their values in the current column, so the row stays
# "mapped", and the note warns the reader. Backlog row 9p in nccs-contracts
# tracks the review; remove an entry here when its pairing is corrected.
CAUTION_BY_OLD_NAME <- c(
  RETE_BOY = "Caution: RETE_BOY is retained earnings at the beginning of the year, not net rental income. The pre-2012 CORE holds its values in net_rent_real. Do not read net_rent_real as net rental income for returns from the NCCS files of 1997 to 2010. NCCS is reviewing this pairing."
)

CORE_LOOKUP_RECORD <- "_build_core_column_names.json"

# ---- Year text ----

#' Turn one run of years into the years it covers
#'
#' @param run_text One run, for example "1989-1992" or "2011".
#' @return The whole years in the run, as integers.
expand_one_year_run <- function(run_text) {
  run_ends <- as.integer(stringr::str_split_1(stringr::str_trim(run_text), "-"))

  return(seq(run_ends[[1]], run_ends[[length(run_ends)]]))
}

#' Turn a year text into the years it covers
#'
#' @details
#' The name files separate runs with a comma, this table with a semicolon.
#' Both are read.
#'
#' @param year_text One year text, for example "1989-1992, 1994-2011".
#' @return The whole years, as integers. No years for a blank text.
expand_year_text <- function(year_text) {
  if (is.na(year_text) || stringr::str_trim(year_text) == "") {
    return(integer(0))
  }

  runs <- stringr::str_split_1(year_text, "[,;]")

  years <- purrr::map(runs, expand_one_year_run) |>
    purrr::list_c()

  return(years)
}

#' Write a year text again with this table's separator
#'
#' @param year_text One year text as a name file holds it.
#' @return The same years as a year text, runs separated by a semicolon.
rewrite_year_text <- function(year_text) {
  return(format_year_coverage(expand_year_text(year_text)))
}

# ---- Reading the inputs ----

#' Read one name file with every column as text
#'
#' @param path The name file.
#' @return A tibble. A blank cell is an empty string, never NA, so that a
#'   blank can be tested the same way in every column.
read_name_file <- function(path) {
  name_file <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(0)
  )

  return(name_file)
}

#' List the local pre-2012 CORE parquet files
#'
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @return A tibble with one row per file: `key`, `bytes`, `tax_year` and
#'   `source_form`. Files in folders of earlier versions are left out.
list_local_pre_2012_files <- function(pre_2012_core_root) {
  all_keys <- list.files(pre_2012_core_root, recursive = TRUE)

  keys <- sort(stringr::str_subset(all_keys, PRE_2012_FILE_KEY_PATTERN))

  key_parts <- stringr::str_match(keys, PRE_2012_FILE_KEY_PATTERN)

  form_of_folder <- rlang::set_names(names(PRE_2012_FORM_FOLDERS), PRE_2012_FORM_FOLDERS)

  local_files <- tibble::tibble(
    key = keys,
    bytes = as.numeric(file.size(file.path(pre_2012_core_root, keys))),
    tax_year = as.integer(key_parts[, 2]),
    source_form = unname(form_of_folder[key_parts[, 3]])
  )

  return(local_files)
}

#' Read one page of a bucket listing into its files and the mark of the next page
#'
#' @details
#' S3 answers a listing request with XML, at most 1,000 files to a page.
#' The two things needed are read with patterns, so no XML package is
#' loaded.
#'
#' @param listing_xml The XML text of one page.
#' @return A list: `files`, a tibble with `full_key` and `bytes`,
#'   and `next_page_mark`, NA on the last page.
parse_bucket_listing_page <- function(listing_xml) {
  file_parts <- stringr::str_match_all(
    listing_xml,
    "<Key>([^<]+)</Key>.*?<Size>(\\d+)</Size>"
  )[[1]]

  files <- tibble::tibble(
    full_key = file_parts[, 2],
    bytes = as.numeric(file_parts[, 3])
  )

  next_page_mark <- stringr::str_match(
    listing_xml,
    "<NextContinuationToken>([^<]+)</NextContinuationToken>"
  )[, 2]

  return(list(files = files, next_page_mark = next_page_mark))
}

#' Fetch one page of the public listing of the bucket
#'
#' @param prefix The folder to list.
#' @param page_mark The mark S3 gave for this page, NA for the first page.
#' @return The XML text of the page. Stops when the request fails.
fetch_bucket_listing_page <- function(prefix, page_mark) {
  query <- c("list-type=2", paste0("prefix=", prefix))

  if (!is.na(page_mark)) {
    query <- c(query, paste0("continuation-token=", page_mark))
  }

  # --get with --data-urlencode lets curl escape the page mark, which
  # holds characters that are not allowed in an address as they are.
  query_arguments <- as.vector(rbind("--data-urlencode", shQuote(query)))

  listing_lines <- suppressWarnings(system2(
    "curl",
    c("--silent", "--fail", "--max-time", "60", "--get", query_arguments, shQuote(BUCKET_URL)),
    stdout = TRUE
  ))

  request_failed <- length(listing_lines) == 0 || !is.null(attr(listing_lines, "status"))

  if (request_failed) {
    stop("Could not read the listing of ", prefix, " from ", BUCKET_URL, call. = FALSE)
  }

  return(paste(listing_lines, collapse = ""))
}

#' Fetch every page of the public listing of one folder
#'
#' @param prefix The folder to list.
#' @param page_mark The mark of the page to start from, NA for the first.
#' @return A tibble with `full_key` and `bytes`, one row per file.
fetch_bucket_listing <- function(prefix, page_mark = NA_character_) {
  page <- parse_bucket_listing_page(fetch_bucket_listing_page(prefix, page_mark))

  if (is.na(page$next_page_mark)) {
    return(page$files)
  }

  later_files <- fetch_bucket_listing(prefix, page$next_page_mark)

  return(dplyr::bind_rows(page$files, later_files))
}

#' Keep the pre-2012 CORE parquet files of a bucket listing
#'
#' @param listed_files A listing, as `fetch_bucket_listing()` returns it.
#' @param prefix The folder that was listed.
#' @return The published listing: a tibble with `key` and `bytes`.
published_pre_2012_files_from_listing <- function(listed_files, prefix = PUBLISHED_PRE_2012_CORE_PREFIX) {
  published_files <- listed_files |>
    dplyr::mutate(key = stringr::str_remove(full_key, stringr::fixed(prefix))) |>
    dplyr::filter(stringr::str_detect(key, PRE_2012_FILE_KEY_PATTERN)) |>
    dplyr::select(key, bytes) |>
    dplyr::arrange(key)

  return(published_files)
}

#' Input check: the local pre-2012 CORE files are the published ones
#'
#' @details
#' The tax years of every row come from these files. A file that is
#' missing locally would shorten the years without any other check
#' noticing, so every difference is a failure: a published file that is
#' not local, a local file that is not published, and a file whose size
#' differs.
#'
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param published_files The published listing.
#' @return Failure messages, one per file that differs. No messages when
#'   the two lists hold the same files with the same sizes.
check_local_files_match_published <- function(local_files, published_files) {
  keys_only_published <- setdiff(published_files$key, local_files$key)

  keys_only_local <- setdiff(local_files$key, published_files$key)

  files_in_both <- dplyr::inner_join(
    local_files,
    published_files,
    by = "key",
    suffix = c("_local", "_published")
  )

  files_of_other_size <- dplyr::filter(files_in_both, bytes_local != bytes_published)

  failures <- c(
    sprintf("Input check: the published file %s is not in the local folder.", keys_only_published),
    sprintf("Input check: the local file %s is not published.", keys_only_local),
    sprintf(
      "Input check: %s is %.0f bytes locally and %.0f bytes as published.",
      files_of_other_size$key, files_of_other_size$bytes_local, files_of_other_size$bytes_published
    )
  )

  return(failures)
}

#' Stop the build when the local pre-2012 CORE files are not the published ones
#'
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param published_files The published listing.
#' @return Nothing. Stops with every failure message when the lists differ.
stop_unless_local_files_match_published <- function(local_files, published_files) {
  failures <- check_local_files_match_published(local_files, published_files)

  if (length(failures) > 0) {
    stop(
      "The local pre-2012 CORE is not the published one. Nothing was written.\n",
      paste(failures, collapse = "\n"),
      call. = FALSE
    )
  }

  return(invisible(NULL))
}

#' Count the rows of one pre-2012 CORE file by source file year
#'
#' @param key The file's key.
#' @param tax_year The tax year of the file, which is its folder's name.
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @return A tibble with `source_form`, `source_file_year`, `tax_year` and
#'   `row_count`.
count_rows_of_one_pre_2012_file <- function(key, tax_year, source_form, pre_2012_core_root) {
  path <- file.path(pre_2012_core_root, key)

  row_counts <- arrow::read_parquet(path, col_select = "source_file_year") |>
    dplyr::count(source_file_year, name = "row_count") |>
    dplyr::mutate(
      source_form = source_form,
      source_file_year = as.integer(source_file_year),
      tax_year = as.integer(tax_year)
    )

  return(row_counts)
}

#' Count the rows of the pre-2012 CORE by source form, source file year and tax year
#'
#' @details
#' This is what links the two kinds of year. A row of the pre-2012 CORE
#' sits in the folder of its tax year and carries the source file year of
#' the NCCS file it came from. Every file in `local_files` is read; none
#' is skipped.
#'
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @return A tibble with `source_form`, `source_file_year`, `tax_year` and
#'   `row_count`.
count_pre_2012_rows_by_year <- function(local_files, pre_2012_core_root) {
  files_to_count <- dplyr::select(local_files, key, tax_year, source_form)

  row_counts <- purrr::pmap(
    files_to_count,
    count_rows_of_one_pre_2012_file,
    pre_2012_core_root = pre_2012_core_root
  ) |>
    purrr::list_rbind()

  return(row_counts)
}

# ---- Rows for the F9_ names ----

#' Make the name table rows for the F9_ names
#'
#' @details
#' The published F9_ table leaves `transform` blank, because the harmonized
#' files copy the current CORE value unchanged. This table does not allow a
#' blank, so a blank becomes "none". The `years` of these rows are already
#' tax years: the build of the harmonized files tests them against each
#' return's tax year.
#'
#' @param f9_name_file The F9_ name file, as `read_name_file()` returns it.
#' @return A tibble with the columns in `NAME_TABLE_COLUMNS`.
rows_for_f9_names <- function(f9_name_file) {
  f9_rows <- f9_name_file |>
    dplyr::mutate(
      old_format = "harmonized_f9",
      source_file_years = "",
      transform = dplyr::if_else(transform == "", "none", transform)
    ) |>
    dplyr::select(dplyr::all_of(NAME_TABLE_COLUMNS))

  return(f9_rows)
}

# ---- Rows for the original NCCS names ----

#' Name the value change the pre-2012 step applies to a current column
#'
#' @param current_names Current column names. A blank name gets "none".
#' @return One value change per name, from `ALLOWED_VALUE_CHANGES`.
value_change_for_current_names <- function(current_names) {
  named_change <- unname(VALUE_CHANGE_BY_COLUMN_NAME[current_names])

  is_indicator <- stringr::str_ends(current_names, "_cd")

  value_changes <- dplyr::case_when(
    current_names == "" ~ "none",
    !is.na(named_change) ~ named_change,
    is_indicator ~ "indicator_to_logical",
    TRUE ~ "amount_to_number"
  )

  return(value_changes)
}

#' Give the tax years of the pre-2012 CORE rows that came from some NCCS files
#'
#' @param source_file_years_text The source file years, as a year text.
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @return A year text of tax years. An empty string when the pre-2012 CORE
#'   holds no row from those files.
tax_years_of_source_files <- function(source_file_years_text, source_form, rows_by_year) {
  wanted_file_years <- expand_year_text(source_file_years_text)

  wanted_form <- source_form

  tax_years <- rows_by_year |>
    dplyr::filter(
      .data$source_form == wanted_form,
      .data$source_file_year %in% wanted_file_years
    ) |>
    dplyr::pull(tax_year)

  return(format_year_coverage(tax_years))
}

#' Make the name table rows for the original NCCS names of one source form
#'
#' @details
#' `years` is worked out from the pre-2012 CORE and never copied from the
#' name file: the name file's `years_present` holds source file years.
#'
#' @param name_file One pre-2012 name file, as `read_name_file()` returns it.
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @return A tibble with the columns in `NAME_TABLE_COLUMNS`.
rows_for_nccs_names <- function(name_file, source_form, rows_by_year) {
  # A second name, because `source_form` becomes a column below and would
  # hide the argument.
  form_of_name_file <- source_form

  named_rows <- name_file |>
    dplyr::transmute(
      old_format = "nccs_pre_2012",
      old_name = source_column,
      source_form = form_of_name_file,
      current_name = harmonized_name,
      source_file_years = purrr::map_chr(years_present, rewrite_year_text),
      transform = value_change_for_current_names(harmonized_name),
      status = dplyr::if_else(harmonized_name == "", "not_carried", "mapped"),
      is_from_bmf = candidate_match_type == "skipped_bmf_origin"
    )

  # A current column fed by several old columns needs a caution.
  rows_with_counts <- named_rows |>
    dplyr::add_count(current_name, name = "old_names_for_current_name")

  # A known wrong pairing has its own caution, which comes before the
  # general one. The look-up gives NA for every other old column.
  noted_rows <- rows_with_counts |>
    dplyr::mutate(
      own_caution = unname(CAUTION_BY_OLD_NAME[old_name]),
      note = dplyr::case_when(
        status == "not_carried" & is_from_bmf ~ NOTE_FROM_BMF,
        status == "not_carried" ~ NOTE_NO_CURRENT_COLUMN,
        !is.na(own_caution) ~ own_caution,
        old_names_for_current_name > 1 ~ NOTE_SEVERAL_OLD_COLUMNS,
        TRUE ~ ""
      )
    )

  rows_with_tax_years <- noted_rows |>
    dplyr::mutate(
      years = purrr::map_chr(
        source_file_years,
        tax_years_of_source_files,
        source_form = form_of_name_file,
        rows_by_year = rows_by_year
      )
    ) |>
    dplyr::select(dplyr::all_of(NAME_TABLE_COLUMNS))

  return(rows_with_tax_years)
}

# ---- The whole table ----

#' Build the name table from the three name files
#'
#' @param f9_name_file The F9_ name file.
#' @param pre_2012_name_files A named list of the two pre-2012 name files;
#'   the names are the source forms "legacy_pz" and "legacy_pf".
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @return The name table, sorted by old format, source form and old name.
build_core_column_names <- function(f9_name_file, pre_2012_name_files, rows_by_year) {
  nccs_rows <- purrr::imap(
    pre_2012_name_files,
    rows_for_nccs_names,
    rows_by_year = rows_by_year
  ) |>
    purrr::list_rbind()

  name_table <- dplyr::bind_rows(nccs_rows, rows_for_f9_names(f9_name_file)) |>
    dplyr::arrange(old_format, source_form, old_name, years)

  return(name_table)
}

# ---- Checks ----

#' Describe name table rows in an error message
#'
#' @param rows Some rows of the name table.
#' @return One string per row: old format, source form and old name.
describe_rows <- function(rows) {
  return(paste(rows$old_format, rows$source_form, rows$old_name, sep = " / "))
}

#' Write one failure message per row
#'
#' @param before The text before the row's description.
#' @param rows Some rows of the name table.
#' @param after The text after the row's description.
#' @return One message per row. No messages when there are no rows.
failure_per_row <- function(before, rows, after) {
  if (nrow(rows) == 0) {
    return(character(0))
  }

  return(paste0(before, describe_rows(rows), after))
}

#' Check 1: every current name is a column of the CORE file for its form
#'
#' @param name_table The name table.
#' @param core_headers A named list: for each source form, the column names
#'   of the CORE file that form's rows point to.
#' @return Failure messages, one per row whose current name is not a column
#'   of that file. No messages when every name is found.
check_current_names_exist <- function(name_table, core_headers) {
  rows_with_a_current_name <- name_table |>
    dplyr::filter(current_name != "", source_form %in% names(core_headers))

  is_found <- purrr::map2_lgl(
    rows_with_a_current_name$current_name,
    core_headers[rows_with_a_current_name$source_form],
    `%in%`
  )

  rows_not_found <- rows_with_a_current_name[!is_found, ]

  if (nrow(rows_not_found) == 0) {
    return(character(0))
  }

  failures <- paste0(
    "Check 1: the current name ", rows_not_found$current_name,
    " is not a column of the CORE file for ", describe_rows(rows_not_found), "."
  )

  return(failures)
}

#' Check 2: one old format, old name, source form and span of years appears once
#'
#' @param name_table The name table.
#' @return Failure messages, one per repeated row.
check_rows_are_unique <- function(name_table) {
  repeated_rows <- name_table |>
    dplyr::count(old_format, old_name, source_form, years, name = "times") |>
    dplyr::filter(times > 1)

  if (nrow(repeated_rows) == 0) {
    return(character(0))
  }

  failures <- paste0(
    "Check 2: ", describe_rows(repeated_rows), " appears ", repeated_rows$times,
    " times for the years ", repeated_rows$years, "."
  )

  return(failures)
}

#' Check 3: the F9_ rows equal the published F9_ table
#'
#' @details
#' The two may differ only in `transform`, where the published table is
#' blank and this table says "none", and in the columns this table adds.
#'
#' @param name_table The name table.
#' @param harmonized_column_map The published table, as `read_name_file()`
#'   returns it.
#' @return A failure message when the rows differ, else no messages.
check_f9_rows_match_published <- function(name_table, harmonized_column_map) {
  compared_columns <- c("old_name", "source_form", "current_name", "years", "transform", "status", "note")

  built_rows <- name_table |>
    dplyr::filter(old_format == "harmonized_f9") |>
    dplyr::select(dplyr::all_of(compared_columns)) |>
    dplyr::arrange(old_name, source_form, years)

  published_rows <- rows_for_f9_names(harmonized_column_map) |>
    dplyr::select(dplyr::all_of(compared_columns)) |>
    dplyr::arrange(old_name, source_form, years)

  if (identical(as.data.frame(built_rows), as.data.frame(published_rows))) {
    return(character(0))
  }

  return("Check 3: the harmonized_f9 rows differ from the published HARMONIZED-COLUMN-MAP.csv.")
}

#' Check 5: tax years come from the pre-2012 CORE, and no value change is blank
#'
#' @details
#' A row for an original NCCS name must have tax years. An empty `years`
#' means the pre-2012 CORE holds no row from the NCCS files that carry the
#' old column, which would make the row untestable.
#'
#' @param name_table The name table.
#' @return Failure messages, one per row that breaks either rule.
check_years_and_value_changes <- function(name_table) {
  rows_without_tax_years <- name_table |>
    dplyr::filter(old_format == "nccs_pre_2012", years == "")

  rows_with_bad_change <- name_table |>
    dplyr::filter(!transform %in% ALLOWED_VALUE_CHANGES)

  failures <- c(
    failure_per_row("Check 5: no tax years could be worked out for ", rows_without_tax_years, "."),
    failure_per_row("Check 5: the value change of ", rows_with_bad_change, " is blank or not in the list.")
  )

  return(failures)
}

#' Run checks 1, 2, 3 and 5 on the name table
#'
#' @param name_table The name table.
#' @param core_headers See `check_current_names_exist()`.
#' @param harmonized_column_map See `check_f9_rows_match_published()`.
#' @return Every failure message. No messages when all four checks pass.
check_core_column_names <- function(name_table, core_headers, harmonized_column_map) {
  failures <- c(
    check_current_names_exist(name_table, core_headers),
    check_rows_are_unique(name_table),
    check_f9_rows_match_published(name_table, harmonized_column_map),
    check_years_and_value_changes(name_table)
  )

  return(failures)
}

# ---- Reading the CORE headers ----

#' Read the column names of a CSV file on the web without downloading it all
#'
#' @details
#' Asks for the first 256 KB only. A CORE header is a few KB. The request
#' stops after 60 seconds.
#'
#' @param url The file's address.
#' @return The column names. Stops when the request fails.
read_header_from_url <- function(url) {
  # A failed request is handled just below, so R's own warning about the
  # exit status is not shown as well.
  first_bytes <- suppressWarnings(system2(
    "curl",
    c("--silent", "--fail", "--max-time", "60", "--range", "0-262143", shQuote(url)),
    stdout = TRUE
  ))

  request_failed <- length(first_bytes) == 0 || !is.null(attr(first_bytes, "status"))

  if (request_failed) {
    stop("Could not read the header of ", url, call. = FALSE)
  }

  column_names <- names(readr::read_csv(I(first_bytes[[1]]), n_max = 0, show_col_types = FALSE))

  return(column_names)
}

#' Read the column names of one pre-2012 CORE file
#'
#' @details
#' Every file of one form has the same columns, so the newest file stands
#' for the form.
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @return The column names of the newest file of that form.
read_pre_2012_header <- function(source_form, pre_2012_core_root) {
  form_folder <- PRE_2012_FORM_FOLDERS[[source_form]]

  files_of_form <- list.files(
    pre_2012_core_root,
    pattern = sprintf("^core_\\d{4}_%s\\.parquet$", form_folder),
    recursive = TRUE,
    full.names = TRUE
  )

  newest_file <- sort(files_of_form)[[length(files_of_form)]]

  return(names(arrow::read_parquet(newest_file, as_data_frame = FALSE)))
}

#' Give the address of one current CORE file
#'
#' @param form "990" or "990ez".
#' @param year The tax year.
#' @return The file's public address.
current_core_url <- function(form, year = CURRENT_CORE_HEADER_YEAR) {
  return(sprintf(CURRENT_CORE_URL_TEMPLATE, year, form, year, form))
}

#' Read the headers check 1 needs: two pre-2012 forms and two current forms
#'
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @return A named list of column names, named by source form.
read_core_headers <- function(pre_2012_core_root) {
  pre_2012_headers <- purrr::map(
    rlang::set_names(names(PRE_2012_FORM_FOLDERS)),
    read_pre_2012_header,
    pre_2012_core_root = pre_2012_core_root
  )

  current_forms <- rlang::set_names(c("990", "990ez"))

  current_headers <- purrr::map(purrr::map_chr(current_forms, current_core_url), read_header_from_url)

  return(c(pre_2012_headers, current_headers))
}

# ---- Writing ----

#' Write the name table, its dictionary and the build record
#'
#' @param name_table The name table.
#' @param failures Every failure message from the checks.
#' @param output_folder Where to write.
#' @param input_paths The name files the table was made from.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param pre_2012_core_keys The keys of the pre-2012 CORE files read.
#' @param harmonized_column_map_path The downloaded copy of the published F9_ table.
#' @return The build record, as a list. Also written to the output folder.
write_core_column_names <- function(name_table,
                                    failures,
                                    output_folder,
                                    input_paths,
                                    pre_2012_core_root,
                                    pre_2012_core_keys,
                                    harmonized_column_map_path) {
  dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)

  readr::write_csv(name_table, file.path(output_folder, "core_column_names.csv"), na = "")

  arrow::write_parquet(name_table, file.path(output_folder, "core_column_names.parquet"))

  dictionary <- tibble::tibble(
    column = names(NAME_TABLE_COLUMN_DESCRIPTIONS),
    description = unname(NAME_TABLE_COLUMN_DESCRIPTIONS)
  )

  readr::write_csv(dictionary, file.path(output_folder, "core_column_names_dictionary.csv"))

  written_keys <- c("core_column_names.csv", "core_column_names.parquet", "core_column_names_dictionary.csv")

  build_record <- list(
    built_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    row_count = nrow(name_table),
    rows_by_old_format = as.list(table(name_table$old_format)),
    files = purrr::map(written_keys, describe_file_for_record, replacement_root = output_folder),
    inputs = purrr::map(input_paths, describe_file_for_record, replacement_root = "."),
    pre_2012_core_files = purrr::map(pre_2012_core_keys, describe_file_for_record, replacement_root = pre_2012_core_root),
    harmonized_column_map = list(
      url = HARMONIZED_COLUMN_MAP_URL,
      bytes = as.numeric(file.size(harmonized_column_map_path)),
      sha256 = sha256_of_file(harmonized_column_map_path)
    ),
    checks_run = c(1L, 2L, 3L, 5L),
    failures = as.list(failures),
    passed = length(failures) == 0
  )

  jsonlite::write_json(
    build_record,
    file.path(output_folder, CORE_LOOKUP_RECORD),
    auto_unbox = TRUE, pretty = TRUE, digits = NA
  )

  return(build_record)
}

#' Build, check and write the name table
#'
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param output_folder Where to write.
#' @return The build record.
run_core_column_names <- function(pre_2012_core_root, output_folder) {
  # The local pre-2012 CORE must be the published one before it is read.
  local_files <- list_local_pre_2012_files(pre_2012_core_root)

  published_files <- published_pre_2012_files_from_listing(
    fetch_bucket_listing(PUBLISHED_PRE_2012_CORE_PREFIX)
  )

  stop_unless_local_files_match_published(local_files, published_files)

  # Build the table.
  name_table <- build_core_column_names(
    f9_name_file = read_name_file(NAME_TABLE_SOURCE_PATH),
    pre_2012_name_files = purrr::map(as.list(PRE_2012_NAME_FILES), read_name_file),
    rows_by_year = count_pre_2012_rows_by_year(local_files, pre_2012_core_root)
  )

  # Download the published F9_ table, so the record can give its sha256.
  harmonized_column_map_path <- tempfile("harmonized_column_map_", fileext = ".csv")

  utils::download.file(HARMONIZED_COLUMN_MAP_URL, harmonized_column_map_path, quiet = TRUE)

  # Check and write.
  failures <- check_core_column_names(
    name_table,
    core_headers = read_core_headers(pre_2012_core_root),
    harmonized_column_map = read_name_file(harmonized_column_map_path)
  )

  build_record <- write_core_column_names(
    name_table,
    failures,
    output_folder,
    input_paths = c(NAME_TABLE_SOURCE_PATH, unname(PRE_2012_NAME_FILES)),
    pre_2012_core_root = pre_2012_core_root,
    pre_2012_core_keys = local_files$key,
    harmonized_column_map_path = harmonized_column_map_path
  )

  return(build_record)
}

# ---- Command line ----

if (sys.nframe() == 0) {
  arguments <- commandArgs(trailingOnly = TRUE)

  build_record <- run_core_column_names(arguments[[1]], arguments[[2]])

  purrr::walk(build_record$failures, message)

  message("Table of old and new CORE column names: ", if (build_record$passed) "passed" else "FAILED")

  if (!build_record$passed) {
    quit(status = 1L)
  }
}
