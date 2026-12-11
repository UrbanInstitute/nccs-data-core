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
  "DOCCD",        "",                                "below_threshold",     "1990",
  "RETE_BOY",     "net_rent_real",                   "description_jaccard", "1990"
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
  legacy_pz = c("ein", "tax_period", "subsection_cd", "total_revenue", "unrelated_business_income_1k_cd", "net_rent_real"),
  legacy_pf = c("ein", "total_revenue"),
  `990` = c("ein", "total_revenue")
)

nccs_row <- function(old_name, source_form = "legacy_pz") {
  return(row_of("nccs_pre_2012", source_form, old_name))
}

# ---- Two kinds of year ----

check(
  "tax years come from the pre-2012 CORE and reach back before the first source file year",
  nccs_row("TOTREV")$source_file_years == "1989-1990" && nccs_row("TOTREV")$years == "1987-1990"
)

check(
  "a column held by one NCCS file covers only the tax years of that file's returns",
  nccs_row("P6UNRELB")$years == "1987-1989" && nccs_row("Q78A")$years == "1989-1990"
)

check(
  "private foundation tax years are worked out from private foundation rows only",
  nccs_row("P1TOTREV", "legacy_pf")$years == "1988; 1991"
)

check(
  "the F9_ rows keep their tax years and have no source file years",
  row_of("harmonized_f9", "legacy_pz", "F9_08_REV_TOT_TOT")$years == "1989-2011" &&
    all(small_name_table$source_file_years[small_name_table$old_format == "harmonized_f9"] == "")
)

# ---- Value changes ----

check(
  "each column gets the value change the pre-2012 step applies to it",
  identical(
    value_change_for_current_names(c("ein", "tax_period", "subsection_cd", "efile_indicator", "x_cd", "x", "")),
    c("ein_dashed", "tax_period", "subsection_code", "efile_indicator", "indicator_to_logical", "amount_to_number", "none")
  )
)

check(
  "a blank value change in the F9_ name file becomes none",
  all(small_name_table$transform[small_name_table$old_format == "harmonized_f9"] == "none")
)

# ---- Status and notes ----

check(
  "a column from the BMF is not carried, and the note says where to read it",
  nccs_row("NTEE1")$status == "not_carried" && nccs_row("NTEE1")$note == NOTE_FROM_BMF
)

check(
  "a column with no current column is not carried, with a note",
  nccs_row("DOCCD")$status == "not_carried" && nccs_row("DOCCD")$note == NOTE_NO_CURRENT_COLUMN
)

check(
  "old columns that feed one current column carry the caution, and other mapped columns have no note",
  nccs_row("P6UNRELB")$note == NOTE_SEVERAL_OLD_COLUMNS &&
    nccs_row("Q78A")$note == NOTE_SEVERAL_OLD_COLUMNS &&
    nccs_row("TOTREV")$note == ""
)

check(
  "an old column with a known wrong pairing carries its own caution",
  nccs_row("RETE_BOY")$status == "mapped" &&
    nccs_row("RETE_BOY")$note == CAUTION_BY_OLD_NAME[["RETE_BOY"]] &&
    grepl("retained earnings", nccs_row("RETE_BOY")$note)
)

# ---- Checks 1, 2, 3 and 5 ----

check(
  "the small table passes every check",
  length(check_core_column_names(small_name_table, small_core_headers, small_f9_name_file)) == 0
)

check(
  "check 1 names a current name that is not a column of the CORE file",
  {
    headers_without_revenue <- small_core_headers
    headers_without_revenue$legacy_pf <- "ein"
    failures <- check_current_names_exist(small_name_table, headers_without_revenue)
    length(failures) == 1 && grepl("legacy_pf / P1TOTREV", failures, fixed = TRUE)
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
  "check 5 fails when no tax years can be worked out for a column",
  {
    table_without_years <- build_core_column_names(
      small_f9_name_file,
      list(legacy_pz = small_pz_name_file, legacy_pf = small_pf_name_file),
      dplyr::filter(small_rows_by_year, source_form != "legacy_pf")
    )
    failures <- check_years_and_value_changes(table_without_years)
    length(failures) == 2 && all(grepl("no tax years", failures))
  }
)

check(
  "check 5 fails for a blank value change",
  {
    table_with_blank_change <- small_name_table
    table_with_blank_change$transform[[1]] <- ""
    length(check_years_and_value_changes(table_with_blank_change)) == 1
  }
)

# ---- The local pre-2012 CORE files must be the published ones ----

pre_2012_root <- tempfile("pre_2012_core_")

write_small_core_file <- function(tax_year, form_folder, source_file_years, root = pre_2012_root) {
  folder <- file.path(root, tax_year, form_folder)
  dir.create(folder, recursive = TRUE)
  rows <- tibble::tibble(ein = "12-3456789", source_file_year = source_file_years)
  arrow::write_parquet(rows, file.path(folder, sprintf("core_%d_%s.parquet", tax_year, form_folder)))
  return(invisible(NULL))
}

write_small_core_file(1988L, "990combined", c(1989L, 1989L))
write_small_core_file(1989L, "990combined", c(1989L, 1990L, 1990L))
write_small_core_file(1988L, "990pf", 1989L)

# A folder of an earlier version, which the build must leave alone.
write_small_core_file(1988L, "990pf", 1989L, root = file.path(pre_2012_root, "_superseded-2026-11"))

local_files <- list_local_pre_2012_files(pre_2012_root)

check(
  "the local files are listed by key, without earlier versions",
  identical(
    local_files$key,
    c(
      "1988/990combined/core_1988_990combined.parquet",
      "1988/990pf/core_1988_990pf.parquet",
      "1989/990combined/core_1989_990combined.parquet"
    )
  )
)

counted_rows <- count_pre_2012_rows_by_year(local_files, pre_2012_root)

check(
  "rows are counted by source form, source file year and tax year",
  nrow(counted_rows) == 4 &&
    dplyr::filter(counted_rows, source_form == "legacy_pz", source_file_year == 1990L, tax_year == 1989L)$row_count == 2 &&
    dplyr::filter(counted_rows, source_form == "legacy_pf")$tax_year == 1988L
)

listing_page <- parse_bucket_listing_page(paste0(
  "<ListBucketResult><NextContinuationToken>mark+1/2=</NextContinuationToken>",
  "<Contents><Key>processed_legacy/core/1988/990pf/core_1988_990pf.csv</Key><Size>11</Size></Contents>",
  "<Contents><Key>processed_legacy/core/1988/990pf/core_1988_990pf.parquet</Key><Size>22</Size></Contents>",
  "<Contents><Key>processed_legacy/core/_superseded-2026-11/1988/990pf/core_1988_990pf.parquet</Key>",
  "<Size>33</Size></Contents></ListBucketResult>"
))

check(
  "the published listing keeps the pre-2012 CORE parquet files only, with their sizes",
  {
    published_from_page <- published_pre_2012_files_from_listing(listing_page$files)
    identical(published_from_page$key, "1988/990pf/core_1988_990pf.parquet") && published_from_page$bytes == 22
  }
)

check("a page of the listing gives the mark of the next page", listing_page$next_page_mark == "mark+1/2=")

published_like_local <- dplyr::select(local_files, key, bytes)

check(
  "local files that equal the published listing pass",
  is.null(stop_unless_local_files_match_published(local_files, published_like_local))
)

check(
  "a published file that is missing locally stops the build and is named",
  {
    message_text <- tryCatch(
      stop_unless_local_files_match_published(local_files[-1, ], published_like_local),
      error = conditionMessage
    )
    grepl("Nothing was written", message_text) &&
      grepl("core_1988_990combined.parquet is not in the local folder", message_text)
  }
)

check(
  "a local file that is not published fails",
  grepl("is not published", check_local_files_match_published(local_files, published_like_local[-3, ]))
)

check(
  "a file whose size differs from the published one fails",
  {
    published_of_other_size <- published_like_local
    published_of_other_size$bytes[[2]] <- published_of_other_size$bytes[[2]] + 1
    failures <- check_local_files_match_published(local_files, published_of_other_size)
    length(failures) == 1 && grepl("1988/990pf/core_1988_990pf.parquet is", failures)
  }
)

# ---- Writing ----

output_folder <- tempfile("core_column_names_")

write_small_table <- function(failures) {
  build_record <- write_core_column_names(
    small_name_table,
    failures,
    output_folder,
    input_paths = NAME_TABLE_SOURCE_PATH,
    pre_2012_core_root = pre_2012_root,
    pre_2012_core_keys = local_files$key,
    published_f9_path = NAME_TABLE_SOURCE_PATH
  )

  return(build_record)
}

failing_record <- write_small_table("Check 2: repeated.")

passing_record <- write_small_table(character(0))

check(
  "the table is written as CSV and parquet with the same rows",
  identical(
    as.data.frame(read_name_file(file.path(output_folder, "core_column_names.csv"))),
    as.data.frame(arrow::read_parquet(file.path(output_folder, "core_column_names.parquet")))
  )
)

check(
  "the build record says whether the checks passed",
  isTRUE(passing_record$passed) && isFALSE(failing_record$passed)
)

check(
  "the build record gives a sha256 for every file written, every file read and the published F9_ table",
  {
    record_on_disk <- jsonlite::read_json(file.path(output_folder, CORE_COLUMN_NAMES_BUILD_RECORD))
    length(record_on_disk$files) == 3 &&
      length(record_on_disk$pre_2012_core_files) == 3 &&
      nchar(record_on_disk$pre_2012_core_files[[1]]$sha256) == 64 &&
      record_on_disk$published_f9_table$sha256 == sha256_of_file(NAME_TABLE_SOURCE_PATH)
  }
)

# ---- The real name files ----

check(
  "every year text in the two real pre-2012 name files can be read",
  {
    real_name_files <- purrr::map(PRE_2012_NAME_FILES, read_name_file)
    all_year_texts <- c(real_name_files$legacy_pz$years_present, real_name_files$legacy_pf$years_present)
    all(lengths(purrr::map(all_year_texts, expand_year_text)) > 0)
  }
)

# ---- Standalone summary ----

if (!exists("TEST_RUN_ALL")) {
  cat(sprintf("\n=== %d passed, %d failed ===\n", PASS, FAIL))
  if (!interactive() && FAIL > 0L) quit(status = 1L)
}
