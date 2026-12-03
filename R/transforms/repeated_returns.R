# R/transforms/repeated_returns.R
# One return, one row (ADR 0057; legacy pipeline).
#
# Why this exists: each yearly NCCS CORE file carried forward returns from
# earlier files, so the same return (same EIN, same period end) appears in
# two or more yearly files. The legacy pipeline assigns rows to years by the
# period end, so those copies land in the same output file. For 2005 that
# was 60,293 repeated rows among 324,768 charity rows.
#
# Terms used in this file:
#   - A "return" is one (ein, tax_period) pair.
#   - A "copy" is one row for a return. A return that sits in three NCCS
#     files has three copies.
#   - The "newest copy" is the copy from the NCCS file with the highest
#     source_file_year. The other copies are the "older copies".
#   - A value is "blank" when it is NA, or when it is text of length zero.
#
# The rule, in two parts:
#   1. Keep the newest copy of each return, since a later NCCS file carries
#      any correction NCCS made.
#   2. Where a value is blank in the newest copy, take it from the next
#      newest copy that has one. A blank value never replaces a real one.
#      Without this, a return repeated in the 2011 NCCS files lost every
#      column those files do not carry (lobbying amounts, the
#      supplemental balance sheet columns), although the 2010 files had
#      them.
#
# One exception: membership dues are never filled. The 2011 NCCS files have
# no dues column because they count dues inside program service revenue. In
# every return checked (12,890 with dues above zero, tax years 2009 to
# 2011), the 2011 file's program service revenue equals the older copy's
# program service revenue plus its dues. Filling dues there would count the
# same dollars twice.

# The columns that identify a return.
RETURN_KEY_COLUMNS <- c("ein", "tax_period")

# Columns that describe where the kept row came from. They always describe
# the newest copy, so they are never filled from an older copy.
COLUMNS_ABOUT_THE_KEPT_ROW <- c("source_file_year", "source_subsection_class")

# Columns whose amount a newer NCCS file reports inside another column. A
# blank there means "counted elsewhere", not "not known", so it stays blank.
COLUMNS_COUNTED_ELSEWHERE_IN_NEWER_FILES <- c("membership_dues_assessments_sec170")

# Every column that is never filled from an older copy.
NEVER_FILLED_COLUMNS <- c(COLUMNS_ABOUT_THE_KEPT_ROW, COLUMNS_COUNTED_ELSEWHERE_IN_NEWER_FILES)

#' Say which values of a column are blank
#'
#' @param column_values One column of a table, as a vector.
#' @return A logical vector, TRUE where the value is blank.
#' @details A value is blank when it is NA. A text value is also blank when
#'   it has length zero, because both are written to the CSV file as nothing.
is_blank_value <- function(column_values) {
  is_missing <- is.na(column_values)

  if (is.character(column_values)) {
    is_missing <- is_missing | column_values == ""
  }

  return(is_missing)
}

#' Fill the blank values of one column from the older copies
#'
#' @param column_name The column to fill.
#' @param newest_copy_per_return A data.table with one row per return: the
#'   newest copy. It is changed in place.
#' @param older_copies A data.table of every other copy, ordered so that for
#'   each return the newer copies come first.
#' @return The row numbers of `newest_copy_per_return` that were filled, as
#'   an integer vector. It has length zero when nothing was filled.
#' @details For each return whose value is blank in the newest copy, the
#'   value comes from the first older copy that has one. A return with no
#'   such copy stays blank.
fill_column_from_older_copies <- function(column_name, newest_copy_per_return, older_copies) {
  rows_to_fill <- which(is_blank_value(newest_copy_per_return[[column_name]]))

  older_copy_has_value <- !is_blank_value(older_copies[[column_name]])

  if (length(rows_to_fill) == 0L || !any(older_copy_has_value)) {
    return(integer(0))
  }

  # older_copies is ordered newest first within a return, so the first row
  # kept for each return is the next newest copy that has a value.
  older_values <- older_copies[older_copy_has_value, c(RETURN_KEY_COLUMNS, column_name), with = FALSE]
  next_newest_value <- unique(older_values, by = RETURN_KEY_COLUMNS)

  returns_to_fill <- newest_copy_per_return[rows_to_fill, RETURN_KEY_COLUMNS, with = FALSE]
  matching_row <- next_newest_value[returns_to_fill, on = RETURN_KEY_COLUMNS, which = TRUE]

  has_match <- !is.na(matching_row)
  filled_rows <- rows_to_fill[has_match]

  data.table::set(
    newest_copy_per_return,
    i = filled_rows,
    j = column_name,
    value = next_newest_value[[column_name]][matching_row[has_match]]
  )

  return(filled_rows)
}

#' Describe the filled values per column in one line, for the run log
#'
#' @param values_filled_by_column The attribute of the same name that
#'   `drop_repeated_returns()` attaches: a named integer vector.
#' @param n_columns_shown How many columns to name, starting with the
#'   column that had the most filled values.
#' @return One string such as "dues=40591, cash=21680 (2 columns in all)",
#'   or "none" when nothing was filled.
#' @details The log names only the columns with the most filled values, so
#'   that one line stays readable when a hundred columns were filled.
describe_values_filled_by_column <- function(values_filled_by_column, n_columns_shown = 10L) {
  if (length(values_filled_by_column) == 0L) {
    return("none")
  }

  largest_first <- sort(values_filled_by_column, decreasing = TRUE)
  columns_shown <- utils::head(largest_first, n_columns_shown)

  column_text <- paste0(names(columns_shown), "=", columns_shown, collapse = ", ")
  description <- sprintf("%s (%d columns in all)", column_text, length(values_filled_by_column))

  return(description)
}

#' Keep one row per return: the newest copy, with its blank values filled
#'
#' @param rows A data.table holding at least `ein`, `tax_period` and
#'   `source_file_year` (the year of the NCCS CORE file the row came from).
#' @return The same rows with one row per (`ein`, `tax_period`). Four
#'   attributes record what was done: `n_dropped` (rows dropped),
#'   `n_values_filled` (values taken from an older copy),
#'   `n_returns_filled` (returns with at least one such value) and
#'   `values_filled_by_column` (a named integer vector, one entry for each
#'   column with at least one filled value).
#' @details
#' When a return appears more than once, the row from the highest
#' `source_file_year` is kept, since a later file carries any correction
#' NCCS made. A value that is blank in that row is then taken from the next
#' newest copy that has one (ADR 0057 Decision 2). `source_file_year` and
#' `source_subsection_class` always describe the newest copy. Membership
#' dues are never filled, because the 2011 NCCS files count them inside
#' program service revenue (see `NEVER_FILLED_COLUMNS`).
#'
#' Rows whose `tax_period` is missing are never treated as repeats and are
#' all kept.
#'
#' Stops with an error if `source_file_year` is absent, because without it
#' there is no way to say which copy is newer.
drop_repeated_returns <- function(rows) {
  if (!"source_file_year" %in% names(rows)) {
    stop("drop_repeated_returns needs source_file_year to know which copy is newer")
  }

  # Split off the rows that cannot be matched to a return.
  has_period <- !is.na(rows$tax_period)
  rows_with_period <- rows[has_period]
  rows_without_period <- rows[!has_period]

  # Part 1: the newest copy of each return.
  data.table::setorder(rows_with_period, ein, tax_period, -source_file_year)
  is_older_copy <- duplicated(rows_with_period, by = RETURN_KEY_COLUMNS)
  newest_copy_per_return <- rows_with_period[!is_older_copy]
  older_copies <- rows_with_period[is_older_copy]

  # Part 2: fill what is blank in the newest copy from the older copies.
  columns_to_fill <- setdiff(names(rows), c(RETURN_KEY_COLUMNS, NEVER_FILLED_COLUMNS))
  filled_rows_by_column <- purrr::map(
    purrr::set_names(columns_to_fill),
    fill_column_from_older_copies,
    newest_copy_per_return = newest_copy_per_return,
    older_copies = older_copies
  )

  values_filled_by_column <- lengths(filled_rows_by_column)
  values_filled_by_column <- values_filled_by_column[values_filled_by_column > 0L]
  n_returns_filled <- length(unique(unlist(filled_rows_by_column, use.names = FALSE)))

  # Put the unmatched rows back and record what was done.
  kept_rows <- data.table::rbindlist(list(newest_copy_per_return, rows_without_period), use.names = TRUE)
  data.table::setattr(kept_rows, "n_dropped", nrow(rows) - nrow(kept_rows))
  data.table::setattr(kept_rows, "n_values_filled", sum(values_filled_by_column))
  data.table::setattr(kept_rows, "n_returns_filled", n_returns_filled)
  data.table::setattr(kept_rows, "values_filled_by_column", values_filled_by_column)

  return(kept_rows)
}
