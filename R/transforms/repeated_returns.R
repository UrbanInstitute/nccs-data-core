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
#   - A "return" is one (ein, tax_period) pair. A row whose ein or
#     tax_period is blank cannot be matched to a return. Such a row is
#     always kept as it is: it is never dropped as a repeat and never
#     filled.
#   - A "copy" is one row for a return. A return that sits in three NCCS
#     files has three copies.
#   - The copies of a return have one order: the copy from the NCCS file
#     with the highest source_file_year comes first. Two copies from the
#     same file year keep the order they were read in. The pipeline reads
#     the files in name order, so for one year the charities file comes
#     before the nonprofit file.
#   - The "newest copy" is the first copy in that order. The others are
#     the "older copies", in that order.
#   - A value is "blank" when it is NA, or when it is text of length zero.
#     A zero and a FALSE are values.
#
# The rule, in two parts:
#   1. Keep the newest copy of each return, since a later NCCS file carries
#      any correction NCCS made.
#   2. Where a value is blank in the newest copy, take it from the first
#      older copy that has one. A blank value never replaces a real one.
#      Without this, a return repeated in the 2011 NCCS files lost every
#      column those files do not carry (lobbying amounts, the
#      supplemental balance sheet columns), although the 2010 files had
#      them.
#
# One exception: membership dues. The 2011 NCCS files have no dues column
# because they count dues inside program service revenue. In every return
# checked (12,890 with dues above zero, tax years 2009 to 2011), the 2011
# file's program service revenue equals the older copy's program service
# revenue plus its dues. So when a return's program service revenue comes
# from a 2011 file, its dues stay blank: filling them would count the same
# dollars twice. When the program service revenue comes from an earlier
# file, which reports dues apart, blank dues are filled like any other
# value.

# The columns that identify a return.
RETURN_KEY_COLUMNS <- c("ein", "tax_period")

# Columns that describe where the kept row came from. They always describe
# the newest copy, so they are never filled from an older copy.
NEVER_FILLED_COLUMNS <- c("source_file_year", "source_subsection_class")

# Columns whose amount the NCCS files report inside another column from a
# given file year on. For each such column: the first file year, and the
# column that holds the amount from then on.
COUNTED_INSIDE_ANOTHER_COLUMN <- list(
  membership_dues_assessments_sec170 = list(
    first_file_year = 2011L,
    inside_column = "program_service_revenue"
  )
)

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

#' Say which copies report a column's amount inside another column
#'
#' @param column_name A column named in `COUNTED_INSIDE_ANOTHER_COLUMN`.
#' @param copies A data.table of copies, with `source_file_year`.
#' @return A logical vector, one entry per copy: TRUE where the copy comes
#'   from a file that counts this column's amount inside another column,
#'   and that other column has a value in the copy.
#' @details When the table does not have the other column at all, a copy
#'   from such a file counts as TRUE, so that nothing is filled on a guess.
has_amount_inside_another_column <- function(column_name, copies) {
  first_file_year <- COUNTED_INSIDE_ANOTHER_COLUMN[[column_name]]$first_file_year
  inside_column <- COUNTED_INSIDE_ANOTHER_COLUMN[[column_name]]$inside_column

  is_from_newer_file <- copies$source_file_year >= first_file_year

  if (!inside_column %in% names(copies)) {
    return(is_from_newer_file)
  }

  return(is_from_newer_file & !is_blank_value(copies[[inside_column]]))
}

#' Say which returns must keep a column blank
#'
#' @param column_name A column named in `COUNTED_INSIDE_ANOTHER_COLUMN`.
#' @param newest_copy_per_return The newest copy of each return, before
#'   any value is filled.
#' @param older_copies Every other copy.
#' @return A logical vector, one entry per row of
#'   `newest_copy_per_return`: TRUE where the column must stay blank.
#' @details The column stays blank when any copy of the return reports the
#'   amount inside another column (`has_amount_inside_another_column()`).
#'   Copies are ordered newest file first, so that other column's value in
#'   the kept row then comes from such a copy, and it already holds the
#'   amount.
find_returns_kept_blank <- function(column_name, newest_copy_per_return, older_copies) {
  newest_has_it_inside <- has_amount_inside_another_column(column_name, newest_copy_per_return)

  older_with_it_inside <- older_copies[
    has_amount_inside_another_column(column_name, older_copies),
    RETURN_KEY_COLUMNS,
    with = FALSE
  ]
  row_in_older <- unique(older_with_it_inside)[
    newest_copy_per_return[, RETURN_KEY_COLUMNS, with = FALSE],
    on = RETURN_KEY_COLUMNS,
    which = TRUE
  ]

  return(newest_has_it_inside | !is.na(row_in_older))
}

#' Fill the blank values of one column from the older copies
#'
#' @param column_name The column to fill.
#' @param newest_copy_per_return A data.table with one row per return: the
#'   newest copy. It is changed in place.
#' @param older_copies A data.table of every other copy, in the order of
#'   copies defined at the top of this file.
#' @param rows_kept_blank_by_column A named list. For a column that must
#'   stay blank on some returns, a logical vector with one entry per row
#'   of `newest_copy_per_return` (see `find_returns_kept_blank()`).
#' @return The row numbers of `newest_copy_per_return` that were filled, as
#'   an integer vector. It has length zero when nothing was filled.
#' @details For each return whose value is blank in the newest copy, the
#'   value comes from the first older copy that has one. A return with no
#'   such copy stays blank. A blank also stays blank on the rows that
#'   `rows_kept_blank_by_column` names for this column.
fill_column_from_older_copies <- function(column_name,
                                          newest_copy_per_return,
                                          older_copies,
                                          rows_kept_blank_by_column = list()) {
  is_blank_in_newest <- is_blank_value(newest_copy_per_return[[column_name]])
  stays_blank <- rep(FALSE, nrow(newest_copy_per_return))

  if (column_name %in% names(rows_kept_blank_by_column)) {
    stays_blank <- rows_kept_blank_by_column[[column_name]]
  }

  rows_to_fill <- which(is_blank_in_newest & !stays_blank)

  older_copy_has_value <- !is_blank_value(older_copies[[column_name]])

  if (length(rows_to_fill) == 0L || !any(older_copy_has_value)) {
    return(integer(0))
  }

  # older_copies is in the order of copies, so the first row kept for each
  # return is the first older copy that has a value.
  older_values <- older_copies[older_copy_has_value, c(RETURN_KEY_COLUMNS, column_name), with = FALSE]
  first_older_value <- unique(older_values, by = RETURN_KEY_COLUMNS)

  returns_to_fill <- newest_copy_per_return[rows_to_fill, RETURN_KEY_COLUMNS, with = FALSE]
  matching_row <- first_older_value[returns_to_fill, on = RETURN_KEY_COLUMNS, which = TRUE]

  has_match <- !is.na(matching_row)
  filled_rows <- rows_to_fill[has_match]

  data.table::set(
    newest_copy_per_return,
    i = filled_rows,
    j = column_name,
    value = first_older_value[[column_name]][matching_row[has_match]]
  )

  return(filled_rows)
}

#' Work out is_501c3 again where a subsection code is present
#'
#' @param rows A data.table, after `drop_repeated_returns()`. It is changed
#'   in place.
#' @return The same table. Where `subsection_cd` has a value, `is_501c3`
#'   says whether that value is 3. Where `subsection_cd` is blank,
#'   `is_501c3` keeps the answer it had.
#' @details The pipeline works out `is_501c3` file by file, before any
#'   value is filled. A row whose subsection code was filled from an older
#'   copy would otherwise keep the answer for a blank code. A table without
#'   both columns is returned unchanged.
repair_is_501c3_after_fill <- function(rows) {
  has_both_columns <- all(c("subsection_cd", "is_501c3") %in% names(rows))

  if (!has_both_columns) {
    return(rows)
  }

  rows[!is.na(subsection_cd), is_501c3 := subsection_cd == 3L]

  return(rows)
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
#' @return The same rows with one row per return. Five
#'   attributes record what was done: `n_dropped` (rows dropped),
#'   `n_same_year_copies` (dropped rows from the same file year as an
#'   earlier copy of the return, where reading order decided),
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
#' dues are not filled when the return's program service revenue comes
#' from a 2011 NCCS file, which counts them inside that revenue
#' (`COUNTED_INSIDE_ANOTHER_COLUMN`).
#'
#' Two copies from the same file year keep the order they were read in, so
#' the copy read first is the newest copy.
#'
#' Rows whose `ein` or `tax_period` is blank cannot be matched to a return.
#' They are never treated as repeats, never filled, and all kept.
#'
#' Stops with an error if `source_file_year` is absent, because without it
#' there is no way to say which copy is newer.
drop_repeated_returns <- function(rows) {
  if (!"source_file_year" %in% names(rows)) {
    stop("drop_repeated_returns needs source_file_year to know which copy is newer")
  }

  # Split off the rows that cannot be matched to a return.
  can_be_matched <- !is_blank_value(rows$ein) & !is_blank_value(rows$tax_period)
  rows_of_returns <- rows[can_be_matched]
  rows_never_matched <- rows[!can_be_matched]

  # Part 1: the newest copy of each return. setorder() keeps the reading
  # order of copies from the same file year.
  data.table::setorder(rows_of_returns, ein, tax_period, -source_file_year)
  is_older_copy <- duplicated(rows_of_returns, by = RETURN_KEY_COLUMNS)
  newest_copy_per_return <- rows_of_returns[!is_older_copy]
  older_copies <- rows_of_returns[is_older_copy]

  # Copies that share a file year with an earlier copy of the same return.
  # Reading order alone decided between them, so the run log counts them.
  is_same_year_copy <- duplicated(rows_of_returns, by = c(RETURN_KEY_COLUMNS, "source_file_year"))

  # Before anything is filled, note which returns must keep a column blank
  # because another column already holds its amount.
  columns_counted_inside <- intersect(names(COUNTED_INSIDE_ANOTHER_COLUMN), names(rows))
  rows_kept_blank_by_column <- purrr::map(
    purrr::set_names(columns_counted_inside),
    find_returns_kept_blank,
    newest_copy_per_return = newest_copy_per_return,
    older_copies = older_copies
  )

  # Part 2: fill what is blank in the newest copy from the older copies.
  columns_to_fill <- setdiff(names(rows), c(RETURN_KEY_COLUMNS, NEVER_FILLED_COLUMNS))
  filled_rows_by_column <- purrr::map(
    purrr::set_names(columns_to_fill),
    fill_column_from_older_copies,
    newest_copy_per_return = newest_copy_per_return,
    older_copies = older_copies,
    rows_kept_blank_by_column = rows_kept_blank_by_column
  )

  values_filled_by_column <- lengths(filled_rows_by_column)
  values_filled_by_column <- values_filled_by_column[values_filled_by_column > 0L]
  n_returns_filled <- length(unique(unlist(filled_rows_by_column, use.names = FALSE)))

  # Put the unmatched rows back and record what was done.
  kept_rows <- data.table::rbindlist(list(newest_copy_per_return, rows_never_matched), use.names = TRUE)
  data.table::setattr(kept_rows, "n_dropped", nrow(rows) - nrow(kept_rows))
  data.table::setattr(kept_rows, "n_same_year_copies", sum(is_same_year_copy))
  data.table::setattr(kept_rows, "n_values_filled", sum(values_filled_by_column))
  data.table::setattr(kept_rows, "n_returns_filled", n_returns_filled)
  data.table::setattr(kept_rows, "values_filled_by_column", values_filled_by_column)

  return(kept_rows)
}
