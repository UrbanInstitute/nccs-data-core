# R/16_core_column_names_value_check.R
#
# Tests the list of old and new CORE column names against the data
# (ADR 0043, amendment of 2026-12-08, check 4; backlog row 9m).
#
# ---- What this step does ----
#
# The name table (built by R/15_core_column_names.R) holds pairs such as
#
#     old column TOTREV  ->  current column total_revenue
#
# This step asks, for each pair: does total_revenue in the pre-2012 CORE
# really hold what TOTREV held in the NCCS files? It reads both, finds
# the same tax returns in each, and compares the two columns return by
# return.
#
# ---- Terms used in this file ----
#
# These add to the terms at the top of R/15_core_column_names.R.
#
#   pair            One row of the name table: an old column and the
#                   current column that holds it.
#   value change    How the pre-2012 step rewrites a value when it copies
#                   it. The name table records one for each pair. Example:
#                   "amount_to_number" turns the text (1,200) into -1200.
#   expected value  An old value after its value change. It is what the
#                   current column should hold. For (1,200) the expected
#                   value is -1200.
#   comparison      The result for one pair in the NCCS files of one year:
#                   how many returns were compared, and on how many the
#                   current column does not hold the expected value.
#
# ---- A worked example ----
#
#   NCCS file of 1998              pre-2012 CORE
#   EIN        TAXPER  TOTREV      ein         tax_period  total_revenue
#   010000001  199812  (1,200)     01-0000001  199812      -1200
#
# The return is the same one in both (same EIN, same period end). The
# expected value of (1,200) is -1200. The current column holds -1200. The
# return is compared, and it does not differ.
#
# ---- Returns that are left out, and why ----
#
# The pre-2012 CORE keeps one row per return. A return is compared for a
# pair only when the step can be sure which old value that row came from.
# Four kinds of return are left out.
#
# 1. The pre-2012 CORE row came from the NCCS files of another year.
#    The same return is often in the files of several years. The pre-2012
#    CORE keeps the copy from the newest year, so only that year's files
#    are compared with it.
#
# 2. The return is in the NCCS files of that year twice.
#    The files do not say which of the two copies the pre-2012 CORE kept.
#
# 3. The expected value is blank.
#    The pre-2012 step fills a blank from an older year's copy of the
#    return, so the current column may rightly hold a value here.
#
# 4. Another old column was used for this return.
#    Sometimes two old columns are paired with the same current column.
#    The current column can hold only one of them. The pre-2012 step uses
#    the first one that is filled, going by the order of the columns in
#    the NCCS file. Example, with P6UNRELB before Q78A in the file:
#
#        P6UNRELB  Q78A    the current column holds
#        Y         N       Y   (P6UNRELB comes first and is filled)
#        (blank)   N       N   (P6UNRELB is blank, so Q78A is used)
#
#    The first return is compared for P6UNRELB only, the second for Q78A
#    only.
#
# ---- When the step reports a failure ----
#
# For a pair, in either of two cases:
#
#   - On some compared return, the current column does not hold the
#     expected value.
#   - No return could be compared at all, in any year.
#
# The second case has two known causes. The name table may record the
# wrong value change: a wrong one usually gives a blank expected value on
# every return. Or the old column is never the first filled one (see 4
# above), so the pre-2012 CORE does not hold its values at all.
#
# ---- What this step does not do ----
#
# It only reads and compares. It changes no data file: not the NCCS
# files, not the pre-2012 CORE. Where a function below "keeps", "drops" or
# "empties" something, it does so in a copy held in memory for the
# comparison. It does not build or change the name table, and it does not
# write to S3.
#
# ---- Usage ----
#
# From the repo root, on a computer that holds the NCCS files and the
# pre-2012 CORE, after R/15_core_column_names.R has run:
#
#   Rscript R/16_core_column_names_value_check.R <nccs_source_root> <pre_2012_core_root> <output_folder>
#
#   nccs_source_root    The folder of the NCCS files, for example
#                       data/raw/legacy/core.
#   pre_2012_core_root  The local folder of the pre-2012 CORE, for example
#                       data/processed_legacy.
#   output_folder       The folder that holds core_column_names.csv. The
#                       step writes its comparisons and its record there.

source(file.path("R", "15_core_column_names.R"))
source(file.path("R", "03_legacy_harmonize.R"))

# ---- Constants ----

# The two old columns that identify a return. The reader of the NCCS files
# puts every column name in lower case, so they are in lower case here.
NCCS_EIN_COLUMN <- "ein"

NCCS_PERIOD_END_COLUMN <- "taxper"

# Some old and current columns have the same name (ein is one). When a
# return's NCCS row and its pre-2012 CORE row sit side by side in one
# table, the CORE columns get this prefix so the names stay apart.
CORE_COLUMN_PREFIX <- "core__"

# Each value change is made by a function of the pre-2012 step. Each of
# those functions looks for its values in a column with a fixed name. This
# gives that name for each value change. The last two functions accept any
# name, so a plain one is used.
COLUMN_NAME_FOR_VALUE_CHANGE <- c(
  ein_dashed = "ein",
  tax_period = "tax_period",
  subsection_code = "subsection_cd",
  efile_indicator = "efile_indicator",
  indicator_to_logical = "old_value",
  amount_to_number = "old_value"
)

VALUE_COMPARISONS_FILE <- "core_column_names_value_check.csv"

VALUE_CHECK_RECORD <- "_check_values_core_column_names.json"

VALUE_CHECK_LOG <- "core_column_names_value_check_log.txt"

# ---- Expected values ----

#' Work out the expected values of old values
#'
#' @details
#' Applies one value change with the pre-2012 step's own function, so this
#' check and the pre-2012 step cannot come to disagree about what a value
#' change does.
#'
#' | Value change           | Old value   | Expected value |
#' |------------------------|-------------|----------------|
#' | `ein_dashed`           | `123456789` | `12-3456789`   |
#' | `tax_period`           | ` 199812 `  | `199812`       |
#' | `subsection_code`      | `03`        | `3`            |
#' | `indicator_to_logical` | `Y`         | `TRUE`         |
#' | `efile_indicator`      | `E`         | `TRUE`         |
#' | `amount_to_number`     | `(1,200)`   | `-1200`        |
#' | `none`                 | `kept`      | `kept`         |
#'
#' @param old_values The values of an old column, as text.
#' @param value_change One value change from `ALLOWED_VALUE_CHANGES`.
#' @return The expected values, in the same order.
apply_value_change <- function(old_values, value_change) {
  if (value_change == "none") {
    return(old_values)
  }

  # The pre-2012 step's functions work on a table, so the old values go
  # into a table of one column under the name the function looks for.
  column_name <- COLUMN_NAME_FOR_VALUE_CHANGE[[value_change]]

  one_column_table <- data.table::data.table(old_values)

  data.table::setnames(one_column_table, column_name)

  # Each function rewrites the column inside the table.
  switch(
    value_change,
    ein_dashed = transform_ein(one_column_table),
    tax_period = transform_tax_period(one_column_table),
    subsection_code = transform_subsection_cd(one_column_table),
    efile_indicator = transform_efile_indicator(one_column_table),
    indicator_to_logical = transform_indicators(one_column_table, column_name),
    amount_to_number = transform_financial_amounts(one_column_table, column_name)
  )

  expected_values <- one_column_table[[column_name]]

  return(expected_values)
}

#' Say which text values are filled
#'
#' @details
#' The pre-2012 step treats a missing value and an empty string alike, as
#' blank. This does the same.
#'
#' @param text_values Values as text.
#' @return TRUE for each filled value, FALSE for each blank.
is_filled_text <- function(text_values) {
  is_missing <- is.na(text_values)

  is_empty_string <- !is_missing & text_values == ""

  return(!is_missing & !is_empty_string)
}

# ---- Old columns that share a current column ----

#' Where two old columns share one current column, keep the one the pre-2012 step picked
#'
#' @details
#' The situation. Sometimes two old columns are paired with the same
#' current column. `p6unrelb` and `q78a` are an example: both hold the
#' answer to "did the organization have unrelated business income?". The
#' current column has room for one answer per return, so the pre-2012
#' step picks one. Its rule: read the old columns from left to right, as
#' they sit in the NCCS file, and take the first one that is filled.
#'
#' What this function does. It copies that rule. In each row it keeps the
#' first filled column and empties the others. Afterwards, any value still
#' in one of these old columns is a value the pre-2012 CORE should hold.
#'
#' Why. Without it, the check would compare a value the pre-2012 step
#' never picked with the current column, and report a difference that is
#' not real.
#'
#' Example. Each row is one return. `p6unrelb` is left of `q78a` in the
#' file.
#'
#' | Return | In the file: `p6unrelb` | `q78a` | Afterwards: `p6unrelb` | `q78a`  |
#' |--------|-------------------------|--------|------------------------|---------|
#' | 1      | `Y`                     | `N`    | `Y`                    | (empty) |
#' | 2      | (empty)                 | `N`    | (empty)                | `N`     |
#'
#' Return 1: both are filled, and `p6unrelb` is further left, so the
#' pre-2012 step picked `Y`. The `N` is emptied, because the pre-2012 CORE
#' never received it. Return 2: `p6unrelb` is empty, so the pre-2012 step
#' picked the `N` from `q78a`. Nothing is emptied.
#'
#' @param nccs_rows The rows of one NCCS file, with the columns in the
#'   order of the file.
#' @param old_columns The old columns that share one current column, in
#'   lower case.
#' @return The rows. In each row, only the first filled one of those
#'   columns still has its value.
keep_first_filled_old_column <- function(nccs_rows, old_columns) {
  columns_in_file_order <- intersect(names(nccs_rows), old_columns)

  earlier_column_is_filled <- rep(FALSE, nrow(nccs_rows))

  # A loop, because each column's result depends on the columns before it:
  # `earlier_column_is_filled` is carried from one column to the next.
  for (column in columns_in_file_order) {
    this_column_is_filled <- is_filled_text(nccs_rows[[column]])

    nccs_rows[[column]][earlier_column_is_filled] <- NA

    earlier_column_is_filled <- earlier_column_is_filled | this_column_is_filled
  }

  return(nccs_rows)
}

#' Apply the picking rule to every current column that has several old columns
#'
#' @details
#' `keep_first_filled_old_column()` handles one current column. This
#' function calls it once for each current column in the name table, so a
#' whole NCCS file is handled in one go.
#'
#' Steps:
#'
#' 1. Group the old columns by the current column they are paired with.
#'    Most groups hold one old column. A few hold two or more.
#' 2. For each group, keep the first filled old column in each row and
#'    empty the others. A group of one is left as it is.
#'
#' The result is a copy of the file's rows in memory, used only for the
#' comparison. No file is changed.
#'
#' Run it on one NCCS file at a time. The charity file and the nonprofit
#' file of one year can have their columns in different orders, and the
#' order decides which old column is picked.
#'
#' @param nccs_rows The rows of one NCCS file, every column as text,
#'   column names in lower case, columns in the order of the file.
#' @param pairs The pairs of the file's source form.
#' @return The rows. Every value still in an old column is one the
#'   pre-2012 step picked.
keep_old_values_the_core_uses <- function(nccs_rows, pairs) {
  old_columns_in_lower_case <- tolower(pairs$old_name)

  old_columns_by_current_column <- split(old_columns_in_lower_case, pairs$current_name)

  rows_with_used_values <- purrr::reduce(
    old_columns_by_current_column,
    keep_first_filled_old_column,
    .init = nccs_rows
  )

  return(rows_with_used_values)
}

# ---- Finding the same return on both sides ----

#' Drop the returns that the check cannot match with certainty
#'
#' @details
#' This prepares the NCCS rows for matching with the pre-2012 CORE. It
#' returns rows, not a count, and it does not judge whether any value is
#' right. The counting happens later, in `compare_one_pair()`.
#'
#' Steps:
#'
#' 1. Add the two columns that identify a return in the pre-2012 CORE:
#'    the EIN with a dash (`return_ein`) and the period end
#'    (`return_tax_period`). They are made with the pre-2012 step's own
#'    value changes, so they match the pre-2012 CORE exactly.
#' 2. Drop rows without a usable EIN or period end. They cannot be matched
#'    to a pre-2012 CORE row.
#' 3. Drop every return that is in these files more than once. The
#'    pre-2012 CORE kept one of the copies, and the files do not say which.
#'    Comparing the wrong copy would report a difference that is not real.
#'
#' Example, for the NCCS files of one year:
#'
#' | EIN         | Period end | Kept?                           |
#' |-------------|------------|---------------------------------|
#' | `010000001` | `199812`   | Yes. In the files once.         |
#' | `010000003` | `199812`   | No. In the files twice.         |
#' | `010000003` | `199812`   | No. In the files twice.         |
#' | `010000004` | (empty)    | No. No period end to match on.  |
#'
#' The result is a copy of the rows in memory, used only for the
#' comparison. No file is changed.
#'
#' @param nccs_rows The rows of the NCCS files of one year, every column
#'   as text, column names in lower case.
#' @return The rows of returns that are in the files once, with the added
#'   columns `return_ein` and `return_tax_period`.
keep_returns_found_once <- function(nccs_rows) {
  identified_rows <- nccs_rows |>
    dplyr::mutate(
      return_ein = apply_value_change(.data[[NCCS_EIN_COLUMN]], "ein_dashed"),
      return_tax_period = apply_value_change(.data[[NCCS_PERIOD_END_COLUMN]], "tax_period")
    )

  usable_rows <- identified_rows |>
    dplyr::filter(
      is_filled_text(return_ein),
      is_filled_text(return_tax_period)
    )

  rows_found_once <- usable_rows |>
    dplyr::add_count(return_ein, return_tax_period, name = "copies_of_return") |>
    dplyr::filter(copies_of_return == 1) |>
    dplyr::select(-copies_of_return)

  return(rows_found_once)
}

#' Put each return's NCCS row beside its pre-2012 CORE row
#'
#' @param nccs_rows The rows of the NCCS files of one year.
#' @param core_rows The pre-2012 CORE rows that came from those files,
#'   with `ein`, `tax_period` and the current columns to compare.
#' @return One row per return that is on both sides. The old columns keep
#'   their names. The current columns have `CORE_COLUMN_PREFIX` in front
#'   of theirs.
join_nccs_rows_to_core_rows <- function(nccs_rows, core_rows) {
  core_ein_column <- paste0(CORE_COLUMN_PREFIX, "ein")

  core_period_end_column <- paste0(CORE_COLUMN_PREFIX, "tax_period")

  # The pre-2012 CORE holds the period end as a number, the NCCS side as
  # text. Both are text here, so the two can be matched.
  core_rows_to_join <- core_rows |>
    dplyr::rename_with(~ paste0(CORE_COLUMN_PREFIX, .x)) |>
    dplyr::mutate(
      return_ein = .data[[core_ein_column]],
      return_tax_period = as.character(.data[[core_period_end_column]])
    )

  nccs_rows_to_join <- keep_returns_found_once(nccs_rows)

  joined_rows <- dplyr::inner_join(
    nccs_rows_to_join,
    core_rows_to_join,
    by = c("return_ein", "return_tax_period")
  )

  return(joined_rows)
}

# ---- Comparing ----

#' Say on which returns the current column holds the expected value
#'
#' @details
#' This is the comparison at the centre of the check. It answers: after
#' the value change, is the old value what the current column holds?
#'
#' The two sides do not always have the same type. The period end is one
#' case: the value change leaves it as text ("199812") and the pre-2012
#' CORE holds it as a number (199812). So when the current column is a
#' number, both sides are compared as numbers. Otherwise both are compared
#' as text.
#'
#' A blank current value never counts as equal.
#'
#' @param expected_values The expected values.
#' @param core_values The current column's values for the same returns.
#' @return TRUE for each return where the current column holds the
#'   expected value.
core_holds_expected_value <- function(expected_values, core_values) {
  if (is.numeric(core_values)) {
    expected_as_numbers <- suppressWarnings(as.numeric(expected_values))

    is_equal <- expected_as_numbers == core_values
  } else {
    is_equal <- as.character(expected_values) == as.character(core_values)
  }

  # Comparing with a blank gives NA. That counts as not equal.
  is_known_equal <- !is.na(is_equal) & is_equal

  return(is_known_equal)
}

#' Compare one pair on the returns of one year
#'
#' @param old_name The old column, as the name table writes it.
#' @param current_name The current column.
#' @param transform The value change the name table records for the pair.
#' @param joined_rows The table from `join_nccs_rows_to_core_rows()`.
#' @return A one-row tibble, the comparison: `old_name`, `current_name`,
#'   `returns_compared` and `returns_different`.
compare_one_pair <- function(old_name, current_name, transform, joined_rows) {
  old_column <- tolower(old_name)

  core_column <- paste0(CORE_COLUMN_PREFIX, current_name)

  expected_values <- apply_value_change(joined_rows[[old_column]], transform)

  core_values <- joined_rows[[core_column]]

  # A blank expected value is not compared: the pre-2012 step may have
  # filled the current column from an older year's copy of the return.
  is_compared <- !is.na(expected_values)

  holds_expected_value <- core_holds_expected_value(expected_values, core_values)

  is_different <- is_compared & !holds_expected_value

  comparison <- tibble::tibble(
    old_name = old_name,
    current_name = current_name,
    returns_compared = sum(is_compared),
    returns_different = sum(is_different)
  )

  return(comparison)
}

#' Compare every pair on the returns of one year
#'
#' @details
#' A pair whose old column is not in that year's NCCS files gives no
#' comparison.
#'
#' @param nccs_rows The rows of the NCCS files of one year, every column
#'   as text, column names in lower case, already passed through
#'   `keep_old_values_the_core_uses()`.
#' @param core_rows The pre-2012 CORE rows that came from those files.
#' @param pairs The pairs of this source form.
#' @return A tibble of comparisons, one row per pair whose old column the
#'   files hold.
compare_pairs_of_one_year <- function(nccs_rows, core_rows, pairs) {
  joined_rows <- join_nccs_rows_to_core_rows(nccs_rows, core_rows)

  old_column_is_in_files <- tolower(pairs$old_name) %in% names(nccs_rows)

  pairs_to_compare <- pairs[old_column_is_in_files, c("old_name", "current_name", "transform")]

  comparisons <- purrr::pmap(
    pairs_to_compare,
    compare_one_pair,
    joined_rows = joined_rows
  ) |>
    purrr::list_rbind()

  return(comparisons)
}

# ---- Check 4 ----

#' Keep the pairs that check 4 tests
#'
#' @details
#' Check 4 covers the original NCCS names only, and of those only the rows
#' that have a current column (status "mapped").
#'
#' @param name_table The name table.
#' @return The pairs to test.
pairs_to_check <- function(name_table) {
  pairs <- name_table |>
    dplyr::filter(
      old_format == "nccs_pre_2012",
      status == "mapped"
    )

  return(pairs)
}

#' Check 4: the current column holds the expected value
#'
#' @param comparisons Every comparison of every year, with `source_form`
#'   and `source_file_year` added.
#' @param name_table The name table.
#' @return Failure messages: one for each pair with a return that differs,
#'   and one for each pair for which no return could be compared. No
#'   messages when every pair passes.
check_values_match <- function(comparisons, name_table) {
  # Add the comparisons of all years up, pair by pair.
  #
  # The years that differ are listed first, on purpose. Once
  # `returns_different` is summed on the line below, that name means the
  # total of all years and no longer the count of one year.
  totals <- comparisons |>
    dplyr::summarise(
      years_that_differ = paste(source_file_year[returns_different > 0], collapse = ", "),
      returns_compared = sum(returns_compared),
      returns_different = sum(returns_different),
      .by = c(source_form, old_name)
    )

  # A pair with no comparison in any year has no total. It counts as zero
  # returns compared.
  checked_pairs <- pairs_to_check(name_table) |>
    dplyr::left_join(totals, by = c("source_form", "old_name")) |>
    dplyr::mutate(
      returns_compared = dplyr::coalesce(returns_compared, 0),
      returns_different = dplyr::coalesce(returns_different, 0)
    )

  pairs_that_differ <- dplyr::filter(checked_pairs, returns_different > 0)

  pairs_never_compared <- dplyr::filter(checked_pairs, returns_compared == 0)

  text_after_pairs_that_differ <- sprintf(
    " differ from %s on %.0f returns (NCCS files of %s).",
    pairs_that_differ$current_name,
    pairs_that_differ$returns_different,
    pairs_that_differ$years_that_differ
  )

  failures <- c(
    failure_per_row("Check 4: the values of ", pairs_that_differ, text_after_pairs_that_differ),
    failure_per_row("Check 4: no return could be compared for ", pairs_never_compared, ".")
  )

  return(failures)
}

# ---- Reading the two sides ----

#' Read one NCCS file the way the pre-2012 step reads it
#'
#' @details
#' Three steps. The first two are the pre-2012 step's own functions, so
#' this check sees a file exactly as the pre-2012 step does.
#'
#' 1. Read the file with every column as text.
#' 2. Check the period end, and rebuild it for the 1999 charity file,
#'    where it is damaged.
#' 3. Keep only the old values the pre-2012 step uses.
#'
#' @param path The NCCS file.
#' @param pairs The pairs of the file's source form.
#' @param logger A log4r logger.
#' @return A tibble of the file's rows.
read_one_nccs_file <- function(path, pairs, logger) {
  nccs_rows <- read_legacy_source(path, logger)

  # Changes `nccs_rows` in place.
  check_or_rebuild_legacy_period_end(nccs_rows, basename(path), logger)

  nccs_rows_as_tibble <- tibble::as_tibble(nccs_rows)

  rows_with_used_values <- keep_old_values_the_core_uses(nccs_rows_as_tibble, pairs)

  return(rows_with_used_values)
}

#' Read the NCCS files of one source form and one year
#'
#' @details
#' For charities and nonprofits a year has two files, for private
#' foundations one. The rows of both are returned as one table. A column
#' that only one of the files has is blank for the rows of the other.
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param source_file_year The year in the names of the NCCS files.
#' @param nccs_source_root The folder of the NCCS files.
#' @param pairs The pairs of this source form.
#' @param logger A log4r logger.
#' @return A tibble of the rows of those files.
read_nccs_rows_of_one_year <- function(source_form, source_file_year, nccs_source_root, pairs, logger) {
  form_folder <- PRE_2012_FORM_FOLDERS[[source_form]]

  files_of_form <- list_legacy_sources(form_folder, nccs_source_root)

  start_of_file_name <- sprintf("CORE-%d-", source_file_year)

  is_file_of_year <- stringr::str_starts(basename(files_of_form), start_of_file_name)

  nccs_rows <- purrr::map(
    files_of_form[is_file_of_year],
    read_one_nccs_file,
    pairs = pairs,
    logger = logger
  ) |>
    purrr::list_rbind()

  return(nccs_rows)
}

#' Read the rows of one pre-2012 CORE file that came from the NCCS files of one year
#'
#' @param path The pre-2012 CORE parquet file.
#' @param source_file_year The year in the names of the NCCS files.
#' @param columns The columns to return.
#' @return A tibble of those rows and columns.
read_core_rows_of_one_file <- function(path, source_file_year, columns) {
  wanted_source_file_year <- source_file_year

  columns_to_read <- c(columns, "source_file_year")

  all_rows <- arrow::read_parquet(path, col_select = dplyr::all_of(columns_to_read))

  core_rows <- all_rows |>
    dplyr::filter(.data$source_file_year == wanted_source_file_year) |>
    dplyr::select(dplyr::all_of(columns))

  return(core_rows)
}

#' Read the pre-2012 CORE rows that came from the NCCS files of one year
#'
#' @details
#' The pre-2012 CORE has one file per tax year, and the NCCS files of one
#' year hold returns of several tax years. `rows_by_year` says which tax
#' years, so only those files are read.
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param source_file_year The year in the names of the NCCS files.
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param current_names The current columns to read.
#' @return A tibble with `ein`, `tax_period` and the current columns.
read_core_rows_of_one_year <- function(source_form,
                                       source_file_year,
                                       rows_by_year,
                                       local_files,
                                       pre_2012_core_root,
                                       current_names) {
  # Which tax years hold rows from these NCCS files?
  count_is_of_form <- rows_by_year$source_form == source_form

  count_is_of_year <- rows_by_year$source_file_year == source_file_year

  tax_years_to_read <- rows_by_year$tax_year[count_is_of_form & count_is_of_year]

  # Which pre-2012 CORE files are those?
  file_is_of_form <- local_files$source_form == source_form

  file_is_of_wanted_tax_year <- local_files$tax_year %in% tax_years_to_read

  keys_to_read <- local_files$key[file_is_of_form & file_is_of_wanted_tax_year]

  columns <- union(c("ein", "tax_period"), current_names)

  core_rows <- purrr::map(
    file.path(pre_2012_core_root, keys_to_read),
    read_core_rows_of_one_file,
    source_file_year = source_file_year,
    columns = columns
  ) |>
    purrr::list_rbind()

  return(core_rows)
}

#' Read both sides for one source form and one year, and compare them
#'
#' @param source_form "legacy_pz" or "legacy_pf".
#' @param source_file_year The year in the names of the NCCS files.
#' @param name_table The name table.
#' @param rows_by_year The counts from `count_pre_2012_rows_by_year()`.
#' @param local_files The local files, from `list_local_pre_2012_files()`.
#' @param nccs_source_root The folder of the NCCS files.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param logger A log4r logger.
#' @return The comparisons of that form and year, with `source_form` and
#'   `source_file_year` added.
compare_one_form_and_year <- function(source_form,
                                      source_file_year,
                                      name_table,
                                      rows_by_year,
                                      local_files,
                                      nccs_source_root,
                                      pre_2012_core_root,
                                      logger) {
  # A second name, because `source_form` is also a column of the pairs and
  # would hide the argument inside filter().
  wanted_source_form <- source_form

  pairs <- pairs_to_check(name_table) |>
    dplyr::filter(.data$source_form == wanted_source_form)

  nccs_rows <- read_nccs_rows_of_one_year(source_form, source_file_year, nccs_source_root, pairs, logger)

  core_rows <- read_core_rows_of_one_year(
    source_form,
    source_file_year,
    rows_by_year,
    local_files,
    pre_2012_core_root,
    current_names = unique(pairs$current_name)
  )

  comparisons <- compare_pairs_of_one_year(nccs_rows, core_rows, pairs) |>
    dplyr::mutate(
      source_form = source_form,
      source_file_year = source_file_year
    )

  return(comparisons)
}

# ---- The whole check ----

#' Run check 4, and write the comparisons and the record of the check
#'
#' @details
#' Writes two files to the output folder: every comparison as a CSV file,
#' and a small record that says whether the check passed. The record names
#' the name table it checked by its sha256, so a later step can tell
#' whether the table it is about to publish is the one that passed.
#'
#' @param nccs_source_root The folder of the NCCS files.
#' @param pre_2012_core_root The local folder of the pre-2012 CORE.
#' @param output_folder The folder that holds core_column_names.csv.
#' @return The record of the check, as a list.
run_core_column_names_value_check <- function(nccs_source_root, pre_2012_core_root, output_folder) {
  logger <- create_logger(file.path(output_folder, VALUE_CHECK_LOG))

  # The local pre-2012 CORE must be the published one before it is read.
  local_files <- list_local_pre_2012_files(pre_2012_core_root)

  published_listing <- fetch_bucket_listing(PUBLISHED_PRE_2012_CORE_PREFIX)

  published_files <- published_pre_2012_files_from_listing(published_listing)

  stop_unless_local_files_match_published(local_files, published_files)

  # Compare, for each source form, the NCCS files of every year that the
  # pre-2012 CORE holds rows from.
  name_table <- read_name_file(file.path(output_folder, "core_column_names.csv"))

  rows_by_year <- count_pre_2012_rows_by_year(local_files, pre_2012_core_root)

  forms_and_years <- dplyr::distinct(rows_by_year, source_form, source_file_year)

  comparisons <- purrr::pmap(
    forms_and_years,
    compare_one_form_and_year,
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
    pairs_checked = nrow(pairs_to_check(name_table)),
    returns_compared = sum(comparisons$returns_compared),
    failures = as.list(failures),
    passed = length(failures) == 0
  )

  jsonlite::write_json(
    check_record,
    file.path(output_folder, VALUE_CHECK_RECORD),
    auto_unbox = TRUE,
    pretty = TRUE,
    digits = NA
  )

  return(check_record)
}

# ---- Command line ----

if (sys.nframe() == 0) {
  arguments <- commandArgs(trailingOnly = TRUE)

  check_record <- run_core_column_names_value_check(arguments[[1]], arguments[[2]], arguments[[3]])

  purrr::walk(check_record$failures, message)

  result_word <- if (check_record$passed) "passed" else "FAILED"

  message("Values behind the table of old and new CORE column names: ", result_word)

  if (!check_record$passed) {
    quit(status = 1L)
  }
}
