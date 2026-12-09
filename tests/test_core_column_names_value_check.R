# tests/test_core_column_names_value_check.R
# Tests for R/16_core_column_names_value_check.R (ADR 0043, amendment of
# 2026-12-08, check 4): the values of each original NCCS column, after the
# value change the name table records, equal the values of the current
# column in the pre-2012 CORE. Small tables written in this file stand in
# for one NCCS file year and for the pre-2012 CORE rows that came from it.
# Run from repo root:  Rscript tests/test_core_column_names_value_check.R
#
# "Name table", "value change", "source form" and "source file year" are
# defined at the top of R/15_core_column_names.R. "Pair", "expected value" and
# "comparison" are defined at the top of R/16_core_column_names_value_check.R.

suppressPackageStartupMessages({
  library(here)
})

source(here("R", "16_core_column_names_value_check.R"))

if (!exists("PASS")) PASS <- 0L
if (!exists("FAIL")) FAIL <- 0L

check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) FALSE)
  if (ok) { PASS <<- PASS + 1L; cat("  ok  ", label, "\n") }
  else    { FAIL <<- FAIL + 1L; cat("  FAIL", label, "\n") }
}

# ---- Small inputs ----

# Two old columns (P6UNRELB, Q78A) feed one current column.
small_name_rows <- tibble::tribble(
  ~old_name,  ~current_name,     ~transform,
  "EIN",      "ein",             "ein_dashed",
  "TAXPER",   "tax_period",      "tax_period",
  "TOTREV",   "total_revenue",   "amount_to_number",
  "P6UNRELB", "unrelated_cd",    "indicator_to_logical",
  "Q78A",     "unrelated_cd",    "indicator_to_logical"
) |>
  dplyr::mutate(old_format = "nccs_pre_2012", source_form = "legacy_pz", status = "mapped")

# One NCCS file year. Return 3 is in the file twice. Return 4 has both old
# columns of the shared current column filled: the pre-2012 step takes
# P6UNRELB, which comes first in the file. Return 5 has a blank amount.
small_nccs_rows <- tibble::tribble(
  ~ein,        ~taxper,  ~totrev,   ~p6unrelb, ~q78a,
  "010000001", "198912", "(1,200)", "Y",       NA,
  "010000002", "198912", "500",     NA,        "N",
  "010000003", "198912", "7",       NA,        NA,
  "010000003", "198912", "8",       NA,        NA,
  "010000004", "198912", "40",      "Y",       "N",
  "010000005", "198912", NA,        NA,        NA
)

# The pre-2012 CORE rows whose source file year is that file's year. The
# period end is a whole number there. Return 5's amount was filled from an
# older file's copy of the return.
small_core_rows <- tibble::tribble(
  ~ein,         ~tax_period, ~total_revenue, ~unrelated_cd,
  "01-0000001", 198912L,     -1200,          TRUE,
  "01-0000002", 198912L,     500,            FALSE,
  "01-0000003", 198912L,     7,              NA,
  "01-0000004", 198912L,     40,             TRUE,
  "01-0000005", 198912L,     99,             NA
)

comparison_of <- function(old_name, comparisons) {
  return(comparisons[comparisons$old_name == old_name, ])
}

# The file as the check reads it: only the old values the pre-2012 step takes.
small_nccs_rows_as_filed <- small_nccs_rows

small_nccs_rows <- keep_old_values_the_core_uses(small_nccs_rows_as_filed, small_name_rows)

small_comparisons <- compare_pairs_of_one_year(small_nccs_rows, small_core_rows, small_name_rows) |>
  dplyr::mutate(source_form = "legacy_pz", source_file_year = 1989L)

# ---- The value changes, as the decision record lists them ----

check(
  "each value change gives the value the decision record shows",
  identical(apply_value_change("123456789", "ein_dashed"), "12-3456789") &&
    identical(apply_value_change("03", "subsection_code"), 3L) &&
    identical(apply_value_change("Y", "indicator_to_logical"), TRUE) &&
    identical(apply_value_change("E", "efile_indicator"), TRUE) &&
    identical(apply_value_change("(1,200)", "amount_to_number"), -1200) &&
    identical(apply_value_change(" 198912 ", "tax_period"), "198912") &&
    identical(apply_value_change("kept", "none"), "kept")
)

# ---- Comparing one file year ----

check(
  "values that agree are compared and none differs",
  sum(small_comparisons$returns_compared) > 0 && all(small_comparisons$returns_different == 0)
)

check(
  "a return that is in the NCCS file twice is not compared, and neither is a blank old value",
  comparison_of("TOTREV", small_comparisons)$returns_compared == 3
)

check(
  "a return with two filled old columns for one current column is compared for the first in the file only",
  comparison_of("P6UNRELB", small_comparisons)$returns_compared == 2 &&
    comparison_of("Q78A", small_comparisons)$returns_compared == 1
)

check(
  "which old column is first follows the order of the columns in the file",
  {
    rows_in_other_order <- dplyr::relocate(small_nccs_rows_as_filed, q78a, .before = p6unrelb)

    rows_taken <- keep_old_values_the_core_uses(rows_in_other_order, small_name_rows)

    identical(rows_taken$q78a[[5]], "N") && is.na(rows_taken$p6unrelb[[5]]) &&
      identical(rows_taken$p6unrelb[[1]], "Y") && identical(rows_taken$totrev, small_nccs_rows_as_filed$totrev)
  }
)

check(
  "a period end held as text equals the same period end held as a whole number",
  comparison_of("TAXPER", small_comparisons)$returns_compared == 4 &&
    comparison_of("TAXPER", small_comparisons)$returns_different == 0
)

check(
  "an old column that the NCCS file does not hold gives no comparison",
  nrow(compare_pairs_of_one_year(dplyr::select(small_nccs_rows, -totrev), small_core_rows, small_name_rows)) == 4
)

# ---- Check 4 ----

check(
  "check 4 passes when every mapped row was compared and nothing differs",
  length(check_values_match(small_comparisons, small_name_rows)) == 0
)

check(
  "check 4 names the row when the current column holds other values",
  {
    core_rows_with_other_amounts <- dplyr::mutate(small_core_rows, total_revenue = total_revenue + 1)

    comparisons <- compare_pairs_of_one_year(small_nccs_rows, core_rows_with_other_amounts, small_name_rows) |>
      dplyr::mutate(source_form = "legacy_pz", source_file_year = 1989L)

    failures <- check_values_match(comparisons, small_name_rows)

    length(failures) == 1 && grepl("TOTREV", failures) && grepl("3 returns", failures) && grepl("1989", failures)
  }
)

check(
  "check 4 counts a blank current value as different, and names only the NCCS file year that differs",
  {
    core_rows_with_a_blank <- dplyr::mutate(small_core_rows, total_revenue = dplyr::if_else(ein == "01-0000002", NA_real_, total_revenue))

    comparisons_of_1990 <- compare_pairs_of_one_year(small_nccs_rows, core_rows_with_a_blank, small_name_rows) |>
      dplyr::mutate(source_form = "legacy_pz", source_file_year = 1990L)

    failures <- check_values_match(dplyr::bind_rows(small_comparisons, comparisons_of_1990), small_name_rows)

    length(failures) == 1 && grepl("TOTREV", failures) && grepl("on 1 returns", failures) &&
      grepl("1990", failures) && !grepl("1989", failures)
  }
)

check(
  "check 4 fails a mapped row whose old column is in no NCCS file, once",
  {
    row_for_absent_column <- dplyr::mutate(small_name_rows[3, ], old_name = "GONE")

    failures <- check_values_match(small_comparisons, dplyr::bind_rows(small_name_rows, row_for_absent_column))

    length(failures) == 1 && grepl("no return could be compared for .*GONE", failures)
  }
)

check(
  "check 4 fails a row with the wrong value change, because nothing can be compared",
  {
    name_rows_with_wrong_change <- small_name_rows |>
      dplyr::mutate(transform = dplyr::if_else(old_name == "TOTREV", "indicator_to_logical", transform))

    comparisons <- compare_pairs_of_one_year(small_nccs_rows, small_core_rows, name_rows_with_wrong_change) |>
      dplyr::mutate(source_form = "legacy_pz", source_file_year = 1989L)

    failures <- check_values_match(comparisons, name_rows_with_wrong_change)

    length(failures) == 1 && grepl("TOTREV", failures) && grepl("no return", failures)
  }
)

check(
  "check 4 tests only the mapped rows for the original NCCS names",
  {
    name_table_with_other_rows <- dplyr::bind_rows(
      small_name_rows,
      tibble::tibble(old_format = "nccs_pre_2012", source_form = "legacy_pz", old_name = "NTEE1", current_name = "", transform = "none", status = "not_carried"),
      tibble::tibble(old_format = "harmonized_f9", source_form = "990", old_name = "F9_X", current_name = "x", transform = "none", status = "mapped")
    )

    length(check_values_match(small_comparisons, name_table_with_other_rows)) == 0
  }
)

# ---- Reading both sides from files ----

check(
  "one NCCS file year is read from its files and compared with the pre-2012 CORE rows that came from it",
  {
    work_folder <- tempfile("value_check_")
    nccs_folder <- file.path(work_folder, "nccs")
    core_folder <- file.path(work_folder, "core")
    core_key <- "1989/990combined/core_1989_990combined.parquet"
    dir.create(nccs_folder, recursive = TRUE)
    dir.create(dirname(file.path(core_folder, core_key)), recursive = TRUE)

    # The charity file and the nonprofit file of 1989 make one NCCS file year.
    names_as_nccs_writes_them <- dplyr::rename_with(small_nccs_rows_as_filed, toupper)
    readr::write_csv(names_as_nccs_writes_them[1:3, ], file.path(nccs_folder, "CORE-1989-501C3-CHARITIES-PZ.csv"), na = "")
    # The nonprofit file has its columns in another order and one more column.
    nonprofit_rows <- names_as_nccs_writes_them[4:6, ] |>
      dplyr::mutate(NAME = "an organization") |>
      dplyr::select(NAME, TOTREV, dplyr::everything())
    readr::write_csv(nonprofit_rows, file.path(nccs_folder, "CORE-1989-501CE-NONPROFIT-PZ.csv"), na = "")

    # Return 1 is in the pre-2012 CORE from the 1990 file, so it is not compared.
    core_rows_on_disk <- dplyr::mutate(small_core_rows, source_file_year = c(1990L, 1989L, 1989L, 1989L, 1989L))
    arrow::write_parquet(core_rows_on_disk, file.path(core_folder, core_key))

    # A private foundation file of the same tax year, with other columns, must not be read.
    foundation_key <- "1989/990pf/core_1989_990pf.parquet"
    dir.create(dirname(file.path(core_folder, foundation_key)))
    arrow::write_parquet(core_rows_on_disk[, c("ein", "source_file_year")], file.path(core_folder, foundation_key))

    comparisons <- compare_one_form_and_year(
      source_form = "legacy_pz",
      source_file_year = 1989L,
      name_table = small_name_rows,
      rows_by_year = tibble::tibble(source_form = "legacy_pz", source_file_year = c(1989L, 1990L), tax_year = c(1989L, 1990L)),
      local_files = list_local_pre_2012_files(core_folder),
      nccs_source_root = nccs_folder,
      pre_2012_core_root = core_folder,
      logger = log4r::logger(threshold = "FATAL")
    )

    comparison_of("TOTREV", comparisons)$returns_compared == 2 &&
      all(comparisons$returns_different == 0) &&
      all(comparisons$source_file_year == 1989L)
  }
)

check(
  "the 1999 charity file is read with its period end rebuilt, as in the pre-2012 CORE",
  {
    nccs_folder <- tempfile("value_check_1999_")
    dir.create(nccs_folder)

    damaged_rows <- tibble::tibble(EIN = "010000001", TAXPER = "199012", FISYR = "1999", ACCPER = "6")
    readr::write_csv(damaged_rows, file.path(nccs_folder, "CORE-1999-501C3-CHARITIES-PZ.csv"))

    nccs_rows <- read_nccs_rows_of_one_year("legacy_pz", 1999L, nccs_folder, small_name_rows, log4r::logger(threshold = "FATAL"))

    identical(nccs_rows$taxper, "199906")
  }
)

# ---- Standalone summary ----

if (!exists("TEST_RUN_ALL")) {
  cat(sprintf("\n=== %d passed, %d failed ===\n", PASS, FAIL))
  if (!interactive() && FAIL > 0L) quit(status = 1L)
}
