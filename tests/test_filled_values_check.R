# tests/test_filled_values_check.R
# Tests for R/14_filled_values_check.R: the check that stops an upload
# which would blank values that are published now. A local folder stands
# in for S3.
# Run from repo root:  Rscript tests/test_filled_values_check.R
#
# "Live folder", "published file", "replacement file", "lost value" and
# "reviewed loss" are defined at the top of R/14_filled_values_check.R.

suppressPackageStartupMessages({
  library(here)
})

source(here("R", "08_upload.R"))
source(here("R", "14_filled_values_check.R"))

if (!exists("PASS")) PASS <- 0L
if (!exists("FAIL")) FAIL <- 0L

check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) FALSE)
  if (ok) { PASS <<- PASS + 1L; cat("  ok  ", label, "\n") }
  else    { FAIL <<- FAIL + 1L; cat("  FAIL", label, "\n") }
}

error_message <- function(expr) {
  tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))
}

# ---- Small tables ----
#
# The published table holds return A twice (two NCCS files' copies, only
# the first has an employee count), return B, return C (not in the
# replacement) and one row with no tax period.

published_table <- function() {
  return(data.table::data.table(
    ein           = c("11-1111111", "11-1111111", "22-2222222", "33-3333333", "44-4444444"),
    tax_period    = c("201012",     "201012",     "201012",     "201012",     NA),
    total_revenue = c("100",        "150",        "7",          "9",          "1"),
    n_employees   = c("40",         NA,           "3",          "8",          "5"),
    old_column    = c("x",          "x",          NA,           "x",          "x")
  ))
}

# The replacement keeps A and B and adds return D. Compared with the
# published table: A's employee count is blank (a lost value), B's revenue
# changed (not a lost value), and `old_column` is gone (A had a value).
replacement_table <- function() {
  return(data.table::data.table(
    ein           = c("11-1111111", "22-2222222", "55-5555555", "44-4444444"),
    tax_period    = c("201012",     "201012",     "201012",     NA),
    total_revenue = c("150",        "8",          "2",          "1"),
    n_employees   = c(NA,           "3",          NA,           NA),
    new_column    = c("y",          "y",          "y",          "y")
  ))
}

cat("\n[count_filled_values_lost: one published file against its replacement]\n")
{
  lost_by_column <- count_filled_values_lost(published_table(), replacement_table())

  lost_count <- function(column_name) {
    return(lost_by_column$values_lost[lost_by_column$column == column_name])
  }

  check("a value that is blank in the replacement is a lost value, counted once per return",
        identical(lost_count("n_employees"), 1L))
  check("a column the replacement no longer has loses every value it had",
        identical(lost_count("old_column"), 1L))
  check("a value that changed to another value is not a lost value",
        !"total_revenue" %in% lost_by_column$column)
  check("a return that is only in the published file is not counted",
        sum(lost_by_column$values_lost) == 2L)
  check("nothing is lost when the replacement equals the published file",
        nrow(count_filled_values_lost(published_table(), published_table())) == 0L)
  check("a blank that is filled is not a lost value",
        nrow(count_filled_values_lost(replacement_table(), published_table()[, !"old_column"])) == 1L)
  check("text of length zero counts as blank",
        {
          zero_length_text <- replacement_table()
          zero_length_text[ein == "22-2222222", n_employees := ""]
          sum(count_filled_values_lost(published_table(), zero_length_text)$values_lost) == 3L
        })
  check("a file with no ein column stops the check",
        grepl("has no column: ein", error_message(count_filled_values_lost(published_table()[, !"ein"], replacement_table()))))
}

# ---- A small live folder and a replacement folder ----

key_2010 <- "2010/990combined/core_2010_990combined.csv"
key_2011 <- "2011/990combined/core_2011_990combined.csv"
key_2010_dictionary <- "2010/990combined/core_2010_990combined_dictionary.csv"

write_table <- function(root, key, rows) {
  path <- file.path(root, key)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(rows, path)
  return(invisible(path))
}

write_reviewed_losses <- function(path, reviewed_rows) {
  data.table::fwrite(reviewed_rows, path)
  return(path)
}

# The live folder publishes 2010 only. The replacement folder holds a 2010
# file that loses two values, a 2011 file that is new, and a dictionary.
make_check_folders <- function() {
  top <- tempfile("filled_values_check_")
  live_root <- file.path(top, "live")
  replacement_root <- file.path(top, "replacement")

  write_table(live_root, key_2010, published_table())
  write_table(replacement_root, key_2010, replacement_table())
  write_table(replacement_root, key_2011, replacement_table())
  write_table(replacement_root, key_2010_dictionary, data.table::data.table(harmonized_name = "ein"))

  folders <- list(
    live_root = live_root,
    replacement_root = replacement_root,
    logs_dir = file.path(top, "logs", "filled_values_check"),
    reviewed_path = file.path(top, "reviewed.csv"),
    storage = folder_storage(live_root)
  )

  write_reviewed_losses(folders$reviewed_path, tibble::tibble(
    live_folder = character(0), key = character(0), column = character(0),
    values_lost = integer(0), reason = character(0)
  ))

  return(folders)
}

run_check <- function(folders) {
  return(stop_if_filled_values_lost(
    folders$storage,
    folders$replacement_root,
    logs_dir = folders$logs_dir,
    reviewed_losses_path = folders$reviewed_path,
    workers = 1L
  ))
}

both_losses_reviewed <- function(folders, n_employees_count = 1L) {
  return(tibble::tibble(
    live_folder = folders$storage$uri,
    key         = key_2010,
    column      = c("n_employees", "old_column"),
    values_lost = c(n_employees_count, 1L),
    reason      = "Looked at for the test."
  ))
}

cat("\n[find_filled_values_lost: every replacement data file against the live folder]\n")
{
  folders <- make_check_folders()

  check("the data files are listed and the dictionary is left out",
        identical(list_replacement_data_keys(folders$replacement_root), c(key_2010, key_2011)))
  check("a folder with no data file stops the check",
        grepl("No data file found", error_message(list_replacement_data_keys(tempfile("empty_")))))

  losses <- find_filled_values_lost(folders$storage, folders$replacement_root, workers = 1L)

  check("the losses name the key and the column",
        identical(sort(paste(losses$key, losses$column)), sort(paste(key_2010, c("n_employees", "old_column")))))
  check("a file that is new in the live folder loses nothing",
        !key_2011 %in% losses$key)
  check("a file that is new in the live folder gives a table with no rows",
        nrow(count_filled_values_lost_for_key(key_2011, folders$storage, folders$replacement_root, tempfile("scratch_"))) == 0L)
  check("the downloaded published file is removed after the comparison",
        {
          scratch_root <- tempfile("scratch_")
          count_filled_values_lost_for_key(key_2010, folders$storage, folders$replacement_root, scratch_root)
          length(list.files(scratch_root, recursive = TRUE)) == 0L
        })
  check("a comparison that finished counts as compared",
        is_compared_result(list(result = 1L, error = NULL)))
  check("a comparison that raised an error does not count as compared",
        !is_compared_result(list(result = NULL, error = simpleError("no ein"))))
  check("what a failed worker leaves behind does not count as compared",
        !is_compared_result(simpleError("worker died")))
  check("the same losses are found with two files compared at once",
        nrow(find_filled_values_lost(folders$storage, folders$replacement_root, workers = 2L)) == 2L)

  unreadable_folders <- make_check_folders()
  write_table(unreadable_folders$live_root, key_2010, published_table()[, !"ein"])
  check("a published file that cannot be compared stops the check and is named",
        {
          unreadable_message <- error_message(
            find_filled_values_lost(unreadable_folders$storage, unreadable_folders$replacement_root, workers = 1L)
          )
          grepl("could not be compared", unreadable_message) && grepl(key_2010, unreadable_message, fixed = TRUE)
        })
}

cat("\n[reviewed losses: only an exact, explained count is accepted]\n")
{
  folders <- make_check_folders()
  losses <- find_filled_values_lost(folders$storage, folders$replacement_root, workers = 1L)

  reviewed <- both_losses_reviewed(folders)

  check("a loss with a reviewed row of the same count is accepted",
        nrow(find_unreviewed_losses(losses, reviewed, folders$storage$uri)) == 0L)
  check("a reviewed row with a different count does not cover the loss",
        {
          other_count <- both_losses_reviewed(folders, n_employees_count = 2L)
          identical(find_unreviewed_losses(losses, other_count, folders$storage$uri)$column, "n_employees")
        })
  check("a reviewed row for another live folder does not cover the loss",
        nrow(find_unreviewed_losses(losses, reviewed, "s3://another/folder")) == 2L)

  no_reason <- both_losses_reviewed(folders)
  no_reason$reason[1] <- ""
  check("a reviewed loss with no reason stops the check",
        grepl("needs a reason", error_message(read_reviewed_losses(write_reviewed_losses(folders$reviewed_path, no_reason)))))
  check("a reviewed losses file without the count column stops the check",
        grepl("has no column: values_lost",
              error_message(read_reviewed_losses(write_reviewed_losses(folders$reviewed_path, dplyr::select(both_losses_reviewed(folders), -"values_lost"))))))
  check("the reviewed losses file in the repository can be read",
        is.integer(read_reviewed_losses(here("data", "lookups", "reviewed_filled_value_losses.csv"))$values_lost))
}

cat("\n[stop_if_filled_values_lost: the check the upload runs]\n")
{
  folders <- make_check_folders()
  stop_message <- error_message(run_check(folders))

  check("the check stops when a value would be blanked, and says nothing was uploaded",
        grepl("would blank values that are published now", stop_message) &&
          grepl("Nothing was uploaded", stop_message))
  check("the message counts the file and column pairs and the values",
        grepl("in 2 file and column pairs (2 values)", stop_message, fixed = TRUE))
  check("the message names the file and the column",
        grepl(paste0(key_2010, ", column n_employees: 1 returns"), stop_message, fixed = TRUE))
  check("every loss is written to a table, also when the check stops",
        nrow(data.table::fread(file.path(folders$logs_dir, "filled_values_lost.csv"))) == 2L)

  write_reviewed_losses(folders$reviewed_path, both_losses_reviewed(folders))
  check("the check passes when every loss is reviewed, and returns the losses",
        nrow(run_check(folders)) == 2L)

  one_left_folders <- make_check_folders()
  write_reviewed_losses(one_left_folders$reviewed_path, both_losses_reviewed(one_left_folders)[1, ])
  check("the check stops when one loss is left without a review",
        grepl("in 1 file and column pairs (1 values)", error_message(run_check(one_left_folders)), fixed = TRUE))

  clean_folders <- make_check_folders()
  write_table(clean_folders$replacement_root, key_2010, published_table())
  check("the check passes when nothing is lost",
        nrow(run_check(clean_folders)) == 0L)
}

cat("\n[the two uploads run the check before they send anything]\n")
{
  # A live folder whose copy-aside is finished, so the upload gets past
  # the copy-aside check and reaches this one.
  #
  # Every call below is a trial run (dry_run = TRUE). The check runs the
  # same way in a trial run and a real one. If someone removed the check,
  # a real run in this test would send the test files to the real S3
  # folder; a trial run sends nothing.
  make_copied_check_folders <- function() {
    folders <- make_check_folders()
    work_root <- file.path(dirname(folders$live_root), "work")

    write_copy_aside_plan(
      folders$storage,
      file.path(work_root, "originals"),
      file.path(work_root, "copy_aside_plan.json"),
      years = 2010L
    )
    run_pre_2012_copy_aside(work_root, folders$storage, "Small files for the test.")

    return(folders)
  }

  legacy_folders <- make_copied_check_folders()
  check("the pre-2012 CORE upload stops when it would blank a published value",
        grepl(
          "would blank values that are published now",
          error_message(run_upload_legacy(
            dry_run = TRUE,
            enable_upload = TRUE,
            live_storage = legacy_folders$storage,
            processed_root = legacy_folders$replacement_root
          ))
        ))

  merged_folders <- make_copied_check_folders()
  check("the merged panel upload stops when it would blank a published value",
        grepl(
          "would blank values that are published now",
          error_message(run_upload_merged(
            dry_run = TRUE,
            enable_upload = TRUE,
            live_storage = merged_folders$storage,
            processed_root = merged_folders$replacement_root
          ))
        ))
}

# ---- Standalone summary ----

if (!exists("TEST_RUN_ALL")) {
  cat(sprintf("\n=== %d passed, %d failed ===\n", PASS, FAIL))
  if (!interactive() && FAIL > 0L) quit(status = 1L)
}
