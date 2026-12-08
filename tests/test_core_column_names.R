# tests/test_core_column_names.R
# Tests for R/15_core_column_names.R (ADR 0043, amendment of 2026-12-08):
# the table of old and new CORE column names. Small tables written in this
# file stand in for the three name files and for the pre-2012 CORE.
# Run from repo root:  Rscript tests/test_core_column_names.R
#
# "Old format", "name file", "source form", "source file year", "tax year",
# "year text" and "value change" are defined at the top of
# R/15_core_column_names.R.

suppressPackageStartupMessages({
  library(here)
})

source(here("R", "15_core_column_names.R"))

if (!exists("PASS")) PASS <- 0L
if (!exists("FAIL")) FAIL <- 0L

check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) FALSE)
  if (ok) { PASS <<- PASS + 1L; cat("  ok  ", label, "\n") }
  else    { FAIL <<- FAIL + 1L; cat("  FAIL", label, "\n") }
}

# ---- Small inputs ----

# Charity and nonprofit name file: two old columns feed one current column,
# one column comes from the BMF, one has no current column.
small_pz_name_file <- tibble::tribble(
  ~source_column, ~harmonized_name,                  ~candidate_match_type, ~years_present,
  "EIN",          "ein",                             "exact_source_name",   "1989-1990",
  "TAXPER",       "tax_period",                      "description_jaccard", "1989-1990",
  "SUBSECCD",     "subsection_cd",                   "description_jaccard", "1989-1990",
  "TOTREV",       "total_revenue",                   "description_jaccard", "1989-1990",
  "P6UNRELB",     "unrelated_business_income_1k_cd", "description_jaccard", "1989",
  "Q78A",         "unrelated_business_income_1k_cd", "opted_in_from_dropped", "1990",
  "NTEE1",        "",                                "skipped_bmf_origin",  "1989-1990",
  "DOCCD",        "",                                "below_threshold",     "1990"
)

small_pf_name_file <- tibble::tribble(
  ~source_column, ~harmonized_name, ~candidate_match_type, ~years_present,
  "EIN",          "ein",            "exact_source_name",   "1989, 1991",
  "P1TOTREV",     "total_revenue",  "description_jaccard", "1989, 1991"
)

small_f9_name_file <- tibble::tribble(
  ~old_name,           ~source_form, ~current_name,     ~years,      ~transform, ~status,  ~note,
  "F9_08_REV_TOT_TOT", "990",        "total_revenue",   "2012-2024", "",         "mapped", "",
  "F9_08_REV_TOT_TOT", "legacy_pz",  "total_revenue",   "1989-2011", "",         "mapped", "",
  "F9_00_GROUP_X",     "all",        "",                "all",       "",         "empty",  "No column in the current CORE holds this."
)

# The 1989 NCCS file holds returns for tax years 1987 to 1989, the 1990
# file for 1989 and 1990. Private foundation files exist for 1989 and 1991.
small_rows_by_year <- tibble::tribble(
  ~source_form, ~source_file_year, ~tax_year, ~row_count,
  "legacy_pz",  1989L,             1987L,     5L,
  "legacy_pz",  1989L,             1988L,     40L,
  "legacy_pz",  1989L,             1989L,     60L,
  "legacy_pz",  1990L,             1989L,     30L,
  "legacy_pz",  1990L,             1990L,     70L,
  "legacy_pf",  1989L,             1988L,     10L,
  "legacy_pf",  1991L,             1991L,     10L
)

small_name_table <- build_core_column_names(
  f9_name_file = small_f9_name_file,
  pre_2012_name_files = list(legacy_pz = small_pz_name_file, legacy_pf = small_pf_name_file),
  rows_by_year = small_rows_by_year
)

row_of <- function(old_format, source_form, old_name) {
  wanted_old_format <- old_format
  wanted_source_form <- source_form
  wanted_old_name <- old_name

  one_row <- small_name_table |>
    dplyr::filter(
      .data$old_format == wanted_old_format,
      .data$source_form == wanted_source_form,
      .data$old_name == wanted_old_name
    )

  return(one_row)
}

small_core_headers <- list(
  legacy_pz = c("ein", "tax_period", "subsection_cd", "total_revenue", "unrelated_business_income_1k_cd"),
  legacy_pf = c("ein", "total_revenue"),
  `990` = c("ein", "total_revenue")
)

# ---- Year text ----

check("a run of years is expanded", identical(expand_year_text("1989-1991"), 1989:1991))

check(
  "runs separated by a comma or a semicolon are both read",
  identical(expand_year_text("1989-1990, 1994"), c(1989L, 1990L, 1994L)) &&
    identical(expand_year_text("1989-1990; 1994"), c(1989L, 1990L, 1994L))
)

check("a blank year text has no years", length(expand_year_text("")) == 0)

check(
  "a name file's year text is rewritten with a semicolon",
  rewrite_year_text("1989-1992, 1994-2011") == "1989-1992; 1994-2011"
)

# ---- The shape of the table ----

check("the table has the nine columns, in order", identical(names(small_name_table), NAME_TABLE_COLUMNS))

check("every input row gives one row", nrow(small_name_table) == 8 + 2 + 3)

check(
  "both old formats are present",
  setequal(unique(small_name_table$old_format), c("nccs_pre_2012", "harmonized_f9"))
)

# ---- Two kinds of year ----

check(
  "source file years come from the name file",
  row_of("nccs_pre_2012", "legacy_pz", "TOTREV")$source_file_years == "1989-1990"
)

check(
  "tax years come from the pre-2012 CORE, and reach back before the first source file year",
  row_of("nccs_pre_2012", "legacy_pz", "TOTREV")$years == "1987-1990"
)

check(
  "a column held by the 1989 file only covers the tax years of that file's returns",
  row_of("nccs_pre_2012", "legacy_pz", "P6UNRELB")$years == "1987-1989"
)

check(
  "a column held by the 1990 file only covers the tax years of that file's returns",
  row_of("nccs_pre_2012", "legacy_pz", "Q78A")$years == "1989-1990"
)

check(
  "private foundation tax years are worked out from private foundation rows only",
  row_of("nccs_pre_2012", "legacy_pf", "P1TOTREV")$years == "1988; 1991"
)

check(
  "the F9_ rows keep their tax years and have no source file years",
  row_of("harmonized_f9", "legacy_pz", "F9_08_REV_TOT_TOT")$years == "1989-2011" &&
    row_of("harmonized_f9", "legacy_pz", "F9_08_REV_TOT_TOT")$source_file_years == ""
)

# ---- Value changes ----

check("the EIN is written with a dash", row_of("nccs_pre_2012", "legacy_pz", "EIN")$transform == "ein_dashed")

check("the period end has its own change", row_of("nccs_pre_2012", "legacy_pz", "TAXPER")$transform == "tax_period")

check(
  "the subsection code is not treated as a yes or no letter",
  row_of("nccs_pre_2012", "legacy_pz", "SUBSECCD")$transform == "subsection_code"
)

check(
  "a column whose current name ends in _cd is a yes or no letter",
  row_of("nccs_pre_2012", "legacy_pz", "Q78A")$transform == "indicator_to_logical"
)

check("any other mapped column is read as a number", row_of("nccs_pre_2012", "legacy_pz", "TOTREV")$transform == "amount_to_number")

check(
  "a blank value change in the F9_ name file becomes none",
  all(small_name_table$transform[small_name_table$old_format == "harmonized_f9"] == "none")
)

check("no value change is blank", all(small_name_table$transform %in% ALLOWED_VALUE_CHANGES))

check(
  "the named changes are the ones apply_transforms() applies by column name",
  identical(
    value_change_for_current_names(c("ein", "tax_period", "subsection_cd", "efile_indicator", "x_cd", "x", "")),
    c("ein_dashed", "tax_period", "subsection_code", "efile_indicator", "indicator_to_logical", "amount_to_number", "none")
  )
)

# ---- Status and notes ----

check(
  "a column from the BMF is not carried, and the note says where to read it",
  row_of("nccs_pre_2012", "legacy_pz", "NTEE1")$status == "not_carried" &&
    row_of("nccs_pre_2012", "legacy_pz", "NTEE1")$note == NOTE_FROM_BMF
)

check(
  "a column with no current column is not carried, with a note",
  row_of("nccs_pre_2012", "legacy_pz", "DOCCD")$status == "not_carried" &&
    row_of("nccs_pre_2012", "legacy_pz", "DOCCD")$note == NOTE_NO_CURRENT_COLUMN
)

check(
  "two old columns that feed one current column both carry the caution",
  row_of("nccs_pre_2012", "legacy_pz", "P6UNRELB")$note == NOTE_SEVERAL_OLD_COLUMNS &&
    row_of("nccs_pre_2012", "legacy_pz", "Q78A")$note == NOTE_SEVERAL_OLD_COLUMNS
)

check("a mapped column with one old name has no note", row_of("nccs_pre_2012", "legacy_pz", "TOTREV")$note == "")

check(
  "every row that is not mapped has a note",
  all(small_name_table$note[small_name_table$status != "mapped"] != "")
)

# ---- The checks ----

check(
  "the small table passes checks 1, 2, 3 and 5",
  length(check_core_column_names(small_name_table, small_core_headers, small_f9_name_file)) == 0
)

check(
  "check 1 names a current name that is not a column of the CORE file",
  {
    headers_without_revenue <- small_core_headers
    headers_without_revenue$legacy_pf <- "ein"
    failures <- check_current_names_exist(small_name_table, headers_without_revenue)
    length(failures) == 1 && grepl("total_revenue", failures) && grepl("legacy_pf / P1TOTREV", failures, fixed = TRUE)
  }
)

check(
  "check 2 names a row that appears twice",
  {
    failures <- check_rows_are_unique(dplyr::bind_rows(small_name_table, small_name_table[1, ]))
    length(failures) == 1 && grepl("appears 2 times", failures)
  }
)

check(
  "check 3 fails when an F9_ row differs from the published table",
  {
    changed_published <- small_f9_name_file
    changed_published$current_name[[1]] <- "total_expenses"
    length(check_f9_rows_match_published(small_name_table, changed_published)) == 1
  }
)

check(
  "check 5 fails when the pre-2012 CORE holds no row from the files that carry a column",
  {
    no_private_foundation_rows <- dplyr::filter(small_rows_by_year, source_form != "legacy_pf")
    table_without_years <- build_core_column_names(
      small_f9_name_file,
      list(legacy_pz = small_pz_name_file, legacy_pf = small_pf_name_file),
      no_private_foundation_rows
    )
    failures <- check_years_and_value_changes(table_without_years)
    length(failures) == 2 && all(grepl("no tax years", failures))
  }
)

check(
  "check 5 fails for a value change that is not in the list",
  {
    table_with_blank_change <- small_name_table
    table_with_blank_change$transform[[1]] <- ""
    length(check_years_and_value_changes(table_with_blank_change)) == 1
  }
)

# ---- Counting the pre-2012 CORE, and writing ----

pre_2012_root <- tempfile("pre_2012_core_")

write_small_core_file <- function(tax_year, form_folder, source_file_years) {
  folder <- file.path(pre_2012_root, tax_year, form_folder)
  dir.create(folder, recursive = TRUE)
  rows <- tibble::tibble(ein = "12-3456789", total_revenue = 1, source_file_year = source_file_years)
  arrow::write_parquet(rows, file.path(folder, sprintf("core_%d_%s.parquet", tax_year, form_folder)))
  return(invisible(NULL))
}

write_small_core_file(1988L, "990combined", c(1989L, 1989L))
write_small_core_file(1989L, "990combined", c(1989L, 1990L, 1990L))
write_small_core_file(1988L, "990pf", 1989L)

counted_rows <- count_pre_2012_rows_by_year(pre_2012_root)

check(
  "rows are counted by source form, source file year and tax year",
  nrow(counted_rows) == 4 &&
    dplyr::filter(counted_rows, source_form == "legacy_pz", source_file_year == 1990L, tax_year == 1989L)$row_count == 2 &&
    dplyr::filter(counted_rows, source_form == "legacy_pf")$tax_year == 1988L
)

check(
  "the header of a pre-2012 form is read from its newest file",
  identical(read_pre_2012_header("legacy_pz", pre_2012_root), c("ein", "total_revenue", "source_file_year"))
)

# ---- Reading a header from an address ----

small_csv_path <- tempfile("small_core_", fileext = ".csv")

readr::write_csv(tibble::tibble(ein = "12-3456789", total_revenue = 1), small_csv_path)

check(
  "the header of a CSV file is read from its address",
  identical(read_header_from_url(paste0("file://", small_csv_path)), c("ein", "total_revenue"))
)

check(
  "an address that cannot be read stops the build, and the message names it",
  {
    absent_address <- paste0("file://", tempfile("absent_"))
    message_text <- tryCatch(read_header_from_url(absent_address), error = conditionMessage)
    grepl("Could not read the header", message_text) && grepl(absent_address, message_text, fixed = TRUE)
  }
)

check(
  "the address of a current CORE file holds the form and the year twice",
  current_core_url("990ez", 2024L) ==
    "https://nccsdata.s3.us-east-1.amazonaws.com/processed/core/2024/990ez/core_2024_990ez.csv"
)

output_folder <- tempfile("core_column_names_")

passing_record <- write_core_column_names(small_name_table, character(0), output_folder, NAME_TABLE_SOURCE_PATH)

check(
  "the table is written as CSV and parquet with the same rows, plus a dictionary",
  {
    csv_rows <- read_name_file(file.path(output_folder, "core_column_names.csv"))
    parquet_rows <- arrow::read_parquet(file.path(output_folder, "core_column_names.parquet"))
    identical(as.data.frame(csv_rows), as.data.frame(parquet_rows)) &&
      nrow(readr::read_csv(file.path(output_folder, "core_column_names_dictionary.csv"), show_col_types = FALSE)) == 9
  }
)

check(
  "the build record says the checks passed and lists three files with their sha256",
  {
    record_on_disk <- jsonlite::read_json(file.path(output_folder, CORE_COLUMN_NAMES_BUILD_RECORD))
    isTRUE(record_on_disk$passed) && length(record_on_disk$files) == 3 &&
      nchar(record_on_disk$files[[1]]$sha256) == 64 && record_on_disk$row_count == 13
  }
)

check(
  "the build record says the checks failed when a failure is passed in",
  isFALSE(write_core_column_names(small_name_table, "Check 2: repeated.", output_folder, NAME_TABLE_SOURCE_PATH)$passed)
)

# ---- The three real name files ----

real_pz_name_file <- read_name_file(PRE_2012_NAME_FILES[["legacy_pz"]])

check(
  "the real charity and nonprofit name file has the four columns the build reads",
  all(c("source_column", "harmonized_name", "candidate_match_type", "years_present") %in% names(real_pz_name_file))
)

check(
  "every year text in the real name files can be read",
  {
    real_pf_name_file <- read_name_file(PRE_2012_NAME_FILES[["legacy_pf"]])
    all_year_texts <- c(real_pz_name_file$years_present, real_pf_name_file$years_present)
    all(lengths(purrr::map(all_year_texts, expand_year_text)) > 0)
  }
)

# ---- Standalone summary ----

if (!exists("TEST_RUN_ALL")) {
  cat(sprintf("\n=== %d passed, %d failed ===\n", PASS, FAIL))
  if (!interactive() && FAIL > 0L) quit(status = 1L)
}
