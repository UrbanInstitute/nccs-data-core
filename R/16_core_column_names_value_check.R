# R/16_core_column_names_value_check.R
#
# Checks the values behind the table of old and new CORE column names
# (ADR 0043, amendment of 2026-12-08, check 4; backlog row 9m).
#
# The name table says, for each original NCCS column, which current column
# holds it and how the value changes on the way. A check of column names
# cannot catch a wrong value change or a mapping to the wrong column. This
# step reads the NCCS files and the pre-2012 CORE and compares the values.
#
# Terms used in this file, added to those at the top of
# R/15_core_column_names.R
#
#   NCCS file year      All NCCS files of one source form that have one
#                       source file year. For the charity and nonprofit
#                       form that is two files, for private foundations one.
#   feeds               An old column feeds a current column when the name
#                       table maps it to that current column. Several old
#                       columns can feed one current column.
#   changed old value   The value of an old column after the value change
#                       the name table records for it.
#   comparison          The result for one old column in one NCCS file
#                       year: how many returns were compared and on how
#                       many the changed old value differs from the current
#                       column's value.
#
# Which returns are compared. The pre-2012 step keeps one row per return,
# the newest file's copy, and fills that row's blank values from older
# copies. So a return is compared for an old column only when all of this
# holds:
#   - the pre-2012 CORE row for the return came from this NCCS file year;
#   - the return is in this NCCS file year once (when it is there twice,
#     the file does not say which copy the pre-2012 CORE kept);
#   - the changed old value is not blank (a blank may have been filled
#     from an older file);
#   - no other old column that feeds the same current column is filled
#     (when two are filled, the pre-2012 step keeps the first).
#
# Check 4 fails a row of the name table when a compared return differs in
# any NCCS file year, and when no return could be compared at all. A wrong
# value change usually turns every value blank, so it shows as the second
# kind of failure.
#
# What this file does not do: it does not build or change the name table,
# it does not write to S3, and it does not upload anything.
#
# Usage (from the repo root, on a computer that holds the NCCS files and
# the pre-2012 CORE, after R/15_core_column_names.R has run):
#   Rscript R/16_core_column_names_value_check.R <nccs_source_root> <pre_2012_core_root> <output_folder>
#
#   nccs_source_root    The folder of the NCCS source files, for example
#                       data/raw/legacy/core.
#   pre_2012_core_root  The local folder of the pre-2012 CORE, for example
#                       data/processed_legacy.
#   output_folder       The folder that holds core_column_names.csv. The
#                       comparisons and the record of this check are
#                       written there.

source(file.path("R", "15_core_column_names.R"))
source(file.path("R", "03_legacy_harmonize.R"))

# ---- Constants ----

# The two old columns that identify a return, as the NCCS files name them
# once their column names are in lower case.
NCCS_EIN_COLUMN <- "ein"

NCCS_PERIOD_END_COLUMN <- "taxper"

# Put before each pre-2012 CORE column name when NCCS rows and CORE rows
# sit in one table, because some old and current names are the same.
CORE_COLUMN_PREFIX <- "core__"

VALUE_COMPARISONS_FILE <- "core_column_names_value_check.csv"

VALUE_CHECK_RECORD <- "_check_values_core_column_names.json"

VALUE_CHECK_LOG <- "core_column_names_value_check_log.txt"

# ---- The value changes ----

#' Read a column of yes or no letters as TRUE or FALSE
#'
#' @details
#' Gives `transform_indicators()` the same call shape as the value changes
#' that work on one fixed column.
#'
#' @param rows A data.table with the column `value`.
#' @return The data.table, changed in place.
change_indicator_column <- function(rows) {
  return(transform_indicators(rows, "value"))
}

#' Read a column of dollar amounts as numbers
#'
#' @details
#' Gives `transform_financial_amounts()` the same call shape as the value
#' changes that work on one fixed column.
#'
#' @param rows A data.table with the column `value`.
#' @return The data.table, changed in place.
change_amount_column <- function(rows) {
  return(transform_financial_amounts(rows, "value"))
}

# For each value change the name table can record: the function of the
# pre-2012 step that makes the change, and the column name that function
# works on. The check calls the pre-2012 step's own functions, so the two
# cannot come to differ.
VALUE_CHANGE_STEPS <- list(
  ein_dashed = list(column = "ein", change = transform_ein),
  tax_period = list(column = "tax_period", change = transform_tax_period),
  subsection_code = list(column = "subsection_cd", change = transform_subsection_cd),
  efile_indicator = list(column = "efile_indicator", change = transform_efile_indicator),
  indicator_to_logical = list(column = "value", change = change_indicator_column),
  amount_to_number = list(column = "value", change = change_amount_column)
)

#' Apply one value change to old values
#'
#' @details
#' The value change "none" returns the values as they are. Any other value
#' change must be in `VALUE_CHANGE_STEPS`.
#'
#' @param old_values The values of an old column, as text.
#' @param value_change One value change from `ALLOWED_VALUE_CHANGES`.
#' @return The changed old values, in the same order.
apply_value_change <- function(old_values, value_change) {
  if (value_change == "none") {
    return(old_values)
  }

  step <- VALUE_CHANGE_STEPS[[value_change]]

  rows <- data.table::data.table(old_values)

  data.table::setnames(rows, step$column)

  step$change(rows)

  return(rows[[step$column]])
}

# ---- Comparing one NCCS file year ----

#' Say which text values are filled
#'
#' @param text_values Values as text.
#' @return TRUE for each value that is neither missing nor an empty string.
is_filled_text <- function(text_values) {
  return(!is.na(text_values) & text_values != "")
}

#' Say which changed old values equal the current column's values
#'
#' @details
#' The pre-2012 CORE holds some columns as numbers that the value change
#' leaves as text (the period end is one). When the current column is a
#' number, both sides are compared as numbers. A blank current value never
#' equals a filled old value.
#'
#' @param changed_old_values The changed old values.
#' @param core_values The current column's values for the same returns.
#' @return TRUE for each return where the two are equal.
is_same_core_value <- function(changed_old_values, core_values) {
  if (is.numeric(core_values)) {
    is_equal <- suppressWarnings(as.numeric(changed_old_values)) == core_values
  } else {
    is_equal <- as.character(changed_old_values) == as.character(core_values)
  }

  return(!is.na(is_equal) & is_equal)
}

#' Keep the NCCS rows of returns that are in the NCCS file year once
#'
#' @details
#' Adds the two columns the pre-2012 CORE identifies a return by, made
#' with the pre-2012 step's own value changes. A row without a usable EIN
#' or period end is dropped: it cannot be matched to a pre-2012 CORE row.
#'
#' @param nccs_rows The rows of one NCCS file year, every column as text,
#'   column names in lower case.
#' @return The rows of returns that appear once, with the added columns
#'   `return_ein` and `return_tax_period`.
keep_returns_found_once <- function(nccs_rows) {
  identified_rows <- nccs_rows |>
    dplyr::mutate(
      return_ein = apply_value_change(.data[[NCCS_EIN_COLUMN]], "ein_dashed"),
      return_tax_period = apply_value_change(.data[[NCCS_PERIOD_END_COLUMN]], "tax_period")
    ) |>
    dplyr::filter(!is.na(return_ein), is_filled_text(return_tax_period))

  rows_found_once <- identified_rows |>
    dplyr::add_count(return_ein, return_tax_period, name = "copies_in_file_year") |>
    dplyr::filter(copies_in_file_year == 1) |>
    dplyr::select(-copies_in_file_year)

  return(rows_found_once)
}

#' Put each return's NCCS row beside its pre-2012 CORE row
#'
#' @param nccs_rows The rows of one NCCS file year.
#' @param core_rows The pre-2012 CORE rows that came from that file year,
#'   with `ein`, `tax_period` and the current columns to compare.
#' @return One row per return that is in both, holding the old columns
#'   under their own names and the current columns under their names with
#'   `CORE_COLUMN_PREFIX` in front.
join_nccs_rows_to_core_rows <- function(nccs_rows, core_rows) {
  core_rows_to_join <- core_rows |>
    dplyr::rename_with(~ paste0(CORE_COLUMN_PREFIX, .x)) |>
    dplyr::mutate(
      return_ein = .data[[paste0(CORE_COLUMN_PREFIX, "ein")]],
      return_tax_period = as.character(.data[[paste0(CORE_COLUMN_PREFIX, "tax_period")]])
    )

  joined_rows <- dplyr::inner_join(
    keep_returns_found_once(nccs_rows),
    core_rows_to_join,
    by = c("return_ein", "return_tax_period")
  )

  return(joined_rows)
}

#' Say on which returns another old column that feeds the same current column is filled
#'
#' @param old_name The old column being compared.
#' @param current_name The current column it feeds.
#' @param joined_rows The table from `join_nccs_rows_to_core_rows()`.
#' @param name_rows The name table rows of this source form.
#' @return TRUE for each return where one of the other old columns is filled.
has_another_filled_old_column <- function(old_name, current_name, joined_rows, name_rows) {
  old_names_that_feed <- name_rows$old_name[name_rows$current_name == current_name]

  other_old_columns <- intersect(
    setdiff(tolower(old_names_that_feed), tolower(old_name)),
    names(joined_rows)
  )

  is_filled_by_column <- purrr::map(joined_rows[other_old_columns], is_filled_text)

  return(purrr::reduce(is_filled_by_column, `|`, .init = rep(FALSE, nrow(joined_rows))))
}

#' Compare one old column with the current column it feeds
#'
#' @param old_name The old column, as the name table writes it.
#' @param current_name The current column.
#' @param transform The value change the name table records.
#' @param joined_rows The table from `join_nccs_rows_to_core_rows()`.
#' @param name_rows The name table rows of this source form.
#' @return A one-row tibble, the comparison: `old_name`, `current_name`,
#'   `returns_compared` and `returns_different`.
compare_one_old_column <- function(old_name, current_name, transform, joined_rows, name_rows) {
  changed_old_values <- apply_value_change(joined_rows[[tolower(old_name)]], transform)

  core_values <- joined_rows[[paste0(CORE_COLUMN_PREFIX, current_name)]]

  is_blank_old_value <- is.na(changed_old_values)

  is_compared <- !is_blank_old_value &
    !has_another_filled_old_column(old_name, current_name, joined_rows, name_rows)

  is_different <- is_compared & !is_same_core_value(changed_old_values, core_values)

  comparison <- tibble::tibble(
    old_name = old_name,
    current_name = current_name,
    returns_compared = sum(is_compared),
    returns_different = sum(is_different)
  )

  return(comparison)
}

#' Compare every old column of one NCCS file year with the pre-2012 CORE
#'
#' @details
#' An old column that this NCCS file year does not hold gives no
#' comparison.
#'
#' @param nccs_rows The rows of one NCCS file year, every column as text,
#'   column names in lower case.
#' @param core_rows The pre-2012 CORE rows that came from that file year.
#' @param name_rows The mapped name table rows for the original NCCS names
#'   of this source form.
#' @return A tibble of comparisons, one row per old column the file year
#'   holds.
compare_values_of_file_year <- function(nccs_rows, core_rows, name_rows) {
  joined_rows <- join_nccs_rows_to_core_rows(nccs_rows, core_rows)

  name_rows_in_file_year <- name_rows |>
    dplyr::filter(tolower(old_name) %in% names(nccs_rows)) |>
    dplyr::select(old_name, current_name, transform)

  comparisons <- purrr::pmap(
    name_rows_in_file_year,
    compare_one_old_column,
    joined_rows = joined_rows,
    name_rows = name_rows
  ) |>
    purrr::list_rbind()

  return(comparisons)
}

# ---- Check 4 ----

#' Keep the name table rows check 4 tests
#'
#' @param name_table The name table.
#' @return The rows for original NCCS names that have a current column.
rows_to_check_values_of <- function(name_table) {
  return(dplyr::filter(name_table, old_format == "nccs_pre_2012", status == "mapped"))
}

#' Check 4: changed old values equal the current column's values
#'
#' @param comparisons Every comparison, with `source_form` and
#'   `source_file_year` added.
#' @param name_table The name table.
#' @return Failure messages: one per row with a return that differs, and
#'   one per row for which no return could be compared. No messages when
#'   every row passes.
check_values_match <- function(comparisons, name_table) {
  # The file years are listed first: once `returns_different` is summed
  # below, its name means the total and no longer the count of one year.
  totals <- comparisons |>
    dplyr::summarise(
      file_years_that_differ = paste(source_file_year[returns_different > 0], collapse = ", "),
      returns_compared = sum(returns_compared),
      returns_different = sum(returns_different),
      .by = c(source_form, old_name)
    )

  checked_rows <- rows_to_check_values_of(name_table) |>
    dplyr::left_join(totals, by = c("source_form", "old_name")) |>
    dplyr::mutate(
      returns_compared = dplyr::coalesce(returns_compared, 0),
      returns_different = dplyr::coalesce(returns_different, 0)
    )

  rows_that_differ <- dplyr::filter(checked_rows, returns_different > 0)

  rows_never_compared <- dplyr::filter(checked_rows, returns_compared == 0)

  failures <- c(
    failure_per_row(
      "Check 4: the values of ",
      rows_that_differ,
      sprintf(
        " differ from %s on %.0f returns (NCCS file years %s).",
        rows_that_differ$current_name, rows_that_differ$returns_different, rows_that_differ$file_years_that_differ
      )
    ),
    failure_per_row("Check 4: no return could be compared for ", rows_never_compared, ".")
  )

  return(failures)
}

# ---- Reading the two sides ----

#' Read one NCCS file the way the pre-2012 step reads it
#'
#' @details
#' Uses the pre-2012 step's own reader and its period end rebuild, so the
#' 1999 charity file gets the same period ends here as in the pre-2012
#' CORE.
#'
#' @param path The NCCS file.
#' @param logger A log4r logger.
#' @return The file's rows, every column as text, names in lower case.
read_one_nccs_file <- function(path, logger) {
  nccs_rows <- read_legacy_source(path, logger)

  check_or_rebuild_legacy_period_end(nccs_rows, basename(path), logger)

  return(nccs_rows)
}

#' Read the rows of one NCCS file year
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param source_file_year The source file year.
#' @param nccs_source_root The folder of the NCCS source files.
#' @param logger A log4r logger.
#' @return A tibble of the rows of every NCCS file of that form and year.
read_nccs_rows_of_file_year <- function(source_form, source_file_year, nccs_source_root, logger) {
  files_of_form <- list_legacy_sources(PRE_2012_FORM_FOLDERS[[source_form]], nccs_source_root)

  is_of_file_year <- stringr::str_starts(basename(files_of_form), sprintf("CORE-%d-", source_file_year))

  nccs_rows <- purrr::map(files_of_form[is_of_file_year], read_one_nccs_file, logger = logger) |>
    data.table::rbindlist(use.names = TRUE, fill = TRUE) |>
    tibble::as_tibble()

  return(nccs_rows)
}

#' Read the rows of one pre-2012 CORE file that came from one source file year
#'
#' @param path The pre-2012 CORE parquet file.
#' @param source_file_year The source file year.
#' @param columns The columns to read.
#' @return A tibble of those rows and columns.
read_core_rows_of_one_file <- function(path, source_file_year, columns) {
  wanted_source_file_year <- source_file_year

  core_rows <- arrow::read_parquet(path, col_select = dplyr::all_of(c(columns, "source_file_year"))) |>
    dplyr::filter(.data$source_file_year == wanted_source_file_year) |>
    dplyr::select(dplyr::all_of(columns))

  return(core_rows)
}

#' Read the pre-2012 CORE rows that came from one NCCS file year
#'
#' @details
#' Only the files of the tax years that hold such rows are read.
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param source_file_year The source file year.
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param current_names The current columns to read.
#' @return A tibble with `ein`, `tax_period` and the current columns.
read_core_rows_of_file_year <- function(source_form,
                                        source_file_year,
                                        rows_by_year,
                                        local_files,
                                        pre_2012_core_root,
                                        current_names) {
  is_wanted_count <- rows_by_year$source_form == source_form &
    rows_by_year$source_file_year == source_file_year

  tax_years_to_read <- rows_by_year$tax_year[is_wanted_count]

  is_file_to_read <- local_files$source_form == source_form &
    local_files$tax_year %in% tax_years_to_read

  core_rows <- purrr::map(
    file.path(pre_2012_core_root, local_files$key[is_file_to_read]),
    read_core_rows_of_one_file,
    source_file_year = source_file_year,
    columns = union(c("ein", "tax_period"), current_names)
  ) |>
    purrr::list_rbind()

  return(core_rows)
}

#' Read both sides of one NCCS file year and compare them
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param source_file_year The source file year.
#' @param name_table The name table.
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param nccs_source_root The folder of the NCCS source files.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param logger A log4r logger.
#' @return The comparisons of that file year, with `source_form` and
#'   `source_file_year` added.
compare_one_file_year <- function(source_form,
                                  source_file_year,
                                  name_table,
                                  rows_by_year,
                                  local_files,
                                  nccs_source_root,
                                  pre_2012_core_root,
                                  logger) {
  form_of_file_year <- source_form

  name_rows <- rows_to_check_values_of(name_table) |>
    dplyr::filter(.data$source_form == form_of_file_year)

  nccs_rows <- read_nccs_rows_of_file_year(source_form, source_file_year, nccs_source_root, logger)

  core_rows <- read_core_rows_of_file_year(
    source_form, source_file_year, rows_by_year, local_files, pre_2012_core_root,
    current_names = unique(name_rows$current_name)
  )

  comparisons <- compare_values_of_file_year(nccs_rows, core_rows, name_rows) |>
    dplyr::mutate(source_form = source_form, source_file_year = source_file_year)

  return(comparisons)
}

# ---- The whole check ----

#' Run check 4 and write the comparisons and the record of the check
#'
#' @details
#' The record names the name table that was checked by its sha256, so a
#' later step can tell whether the table it is about to publish is the one
#' that passed.
#'
#' @param nccs_source_root The folder of the NCCS source files.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param output_folder The folder that holds core_column_names.csv.
#' @return The record of the check, as a list. Also written to the output
#'   folder.
run_core_column_names_value_check <- function(nccs_source_root, pre_2012_core_root, output_folder) {
  logger <- create_logger(file.path(output_folder, VALUE_CHECK_LOG))

  # The local pre-2012 CORE must be the published one before it is read.
  local_files <- list_local_pre_2012_files(pre_2012_core_root)

  published_files <- published_pre_2012_files_from_listing(
    fetch_bucket_listing(PUBLISHED_PRE_2012_CORE_PREFIX)
  )

  stop_unless_local_files_match_published(local_files, published_files)

  # Compare every NCCS file year that the pre-2012 CORE holds rows from.
  name_table <- read_name_file(file.path(output_folder, "core_column_names.csv"))

  rows_by_year <- count_pre_2012_rows_by_year(local_files, pre_2012_core_root)

  comparisons <- purrr::pmap(
    dplyr::distinct(rows_by_year, source_form, source_file_year),
    compare_one_file_year,
    name_table = name_table,
    rows_by_year = rows_by_year,
    local_files = local_files,
    nccs_source_root = nccs_source_root,
    pre_2012_core_root = pre_2012_core_root,
    logger = logger
  ) |>
    purrr::list_rbind()

  failures <- check_values_match(comparisons, name_table)

  # Write the comparisons and the record.
  readr::write_csv(comparisons, file.path(output_folder, VALUE_COMPARISONS_FILE))

  check_record <- list(
    checked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    name_table = describe_file_for_record("core_column_names.csv", replacement_root = output_folder),
    comparisons = describe_file_for_record(VALUE_COMPARISONS_FILE, replacement_root = output_folder),
    rows_checked = nrow(rows_to_check_values_of(name_table)),
    returns_compared = sum(comparisons$returns_compared),
    failures = as.list(failures),
    passed = length(failures) == 0
  )

  jsonlite::write_json(
    check_record,
    file.path(output_folder, VALUE_CHECK_RECORD),
    auto_unbox = TRUE, pretty = TRUE, digits = NA
  )

  return(check_record)
}

# ---- Command line ----

if (sys.nframe() == 0) {
  arguments <- commandArgs(trailingOnly = TRUE)

  check_record <- run_core_column_names_value_check(arguments[[1]], arguments[[2]], arguments[[3]])

  purrr::walk(check_record$failures, message)

  message("Values behind the table of old and new CORE column names: ", if (check_record$passed) "passed" else "FAILED")

  if (!check_record$passed) {
    quit(status = 1L)
  }
}
