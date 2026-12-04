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
# replacement) and one row with no tax period, which the replacement holds
# unchanged.

published_table <- function() {
  return(data.table::data.table(
    ein           = c("11-1111111", "11-1111111", "22-2222222", "33-3333333", "44-4444444"),
    tax_period    = c("201012",     "201012",     "201012",     "201012",     NA),
    total_revenue = c("100",        "150",        "7",          "9",          "1"),
    n_employees   = c("40",         NA,           "3",          "8",          "5"),
    old_column    = c("x",          "x",          NA,           "x",          NA)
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
    n_employees   = c(NA,           "3",          NA,           "5"),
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
  check("a return that is absent from the replacement is counted as an absent return",
        identical(lost_count(RETURN_ABSENT_LABEL), 1L))
  check("a value that changed to another value is not a lost value",
        nrow(lost_by_column) == 3L && !"total_revenue" %in% lost_by_column$column)
  check("exactly these three kinds of loss are found, and no other",
        identical(sort(lost_by_column$column), sort(c("n_employees", "old_column", RETURN_ABSENT_LABEL))))
  check("nothing is lost when the replacement equals the published file",
        nrow(count_filled_values_lost(published_table(), published_table())) == 0L)
  check("a blank that is filled is not a lost value",
        {
          lost_the_other_way <- count_filled_values_lost(replacement_table(), published_table())
          # Compared the other way round, the column `new_column` is the one
          # that is gone, on the returns and on the row without a key.
          identical(sort(lost_the_other_way$column), sort(c("new_column", RETURN_ABSENT_LABEL, ROWS_WITHOUT_KEY_LABEL)))
        })
  check("text of length zero counts as blank",
        {
          zero_length_text <- replacement_table()
          zero_length_text[ein == "22-2222222", n_employees := ""]
          lost_with_zero_length <- count_filled_values_lost(published_table(), zero_length_text)
          identical(lost_with_zero_length$values_lost[lost_with_zero_length$column == "n_employees"], 2L)
        })
  check("a replacement with no rows loses every published return",
        {
          lost_from_empty <- count_filled_values_lost(published_table(), replacement_table()[0])
          identical(lost_from_empty$values_lost[lost_from_empty$column == RETURN_ABSENT_LABEL], 3L)
        })
  check("a return whose ein is blanked in the replacement is counted as absent",
        {
          blanked_key <- replacement_table()
          blanked_key[ein == "22-2222222", ein := NA]
          lost_with_blank_key <- count_filled_values_lost(published_table(), blanked_key)
          identical(lost_with_blank_key$values_lost[lost_with_blank_key$column == RETURN_ABSENT_LABEL], 2L)
        })
  lost_rows_without_key <- function(replacement_rows) {
    lost <- count_filled_values_lost(published_table(), replacement_rows)
    return(lost[lost$column == ROWS_WITHOUT_KEY_LABEL, ])
  }

  check("a row without a key that is absent from the replacement is a lost row",
        identical(lost_rows_without_key(replacement_table()[!is.na(tax_period)])$values_lost, 1L))
  check("a row without a key that the replacement holds unchanged is not a loss",
        nrow(lost_by_column) == 3L && nrow(lost_rows_without_key(replacement_table())) == 0L)
  check("a row without a key whose value is blank in the replacement is a lost row",
        {
          blanked_value <- replacement_table()
          blanked_value[is.na(tax_period), n_employees := NA]
          identical(lost_rows_without_key(blanked_value)$values_lost, 1L)
        })
  check("a row without a key replaced by another row without a key is a lost row",
        {
          other_row <- replacement_table()
          other_row[is.na(tax_period), ein := "66-6666666"]
          identical(lost_rows_without_key(other_row)$values_lost, 1L)
        })
  check("a row without a key that had a value in a column the replacement dropped is a lost row",
        {
          with_old_value <- published_table()
          with_old_value[is.na(tax_period), old_column := "x"]
          lost_old_value <- count_filled_values_lost(with_old_value, replacement_table())
          identical(lost_old_value$values_lost[lost_old_value$column == ROWS_WITHOUT_KEY_LABEL], 1L)
        })
  check("two different lost rows without a key give different digests",
        {
          blanked_value <- replacement_table()
          blanked_value[is.na(tax_period), n_employees := NA]
          other_published <- published_table()
          other_published[is.na(tax_period), total_revenue := "2"]
          lost_other <- count_filled_values_lost(other_published, replacement_table())
          lost_rows_without_key(blanked_value)$returns_digest !=
            lost_other$returns_digest[lost_other$column == ROWS_WITHOUT_KEY_LABEL]
        })
  check("of two identical published rows without a key, one kept and one gone is one lost row",
        {
          two_rows <- rbind(published_table(), published_table()[is.na(tax_period)])
          lost_two <- count_filled_values_lost(two_rows, replacement_table())
          identical(lost_two$values_lost[lost_two$column == ROWS_WITHOUT_KEY_LABEL], 1L)
        })
  check("the digest of a lost value is the digest of the returns that lose it",
        lost_by_column$returns_digest[lost_by_column$column == "n_employees"] == digest_of_returns("11-1111111|201012") &&
          lost_by_column$returns_digest[lost_by_column$column == RETURN_ABSENT_LABEL] == digest_of_returns("33-3333333|201012"))
  check("the same count on a different return gives a different digest",
        {
          other_return <- replacement_table()
          other_return[ein == "11-1111111", n_employees := "40"]
          other_return[ein == "22-2222222", n_employees := NA]
          lost_other <- count_filled_values_lost(published_table(), other_return)
          identical(lost_other$values_lost[lost_other$column == "n_employees"], 1L) &&
            lost_other$returns_digest[lost_other$column == "n_employees"] !=
              lost_by_column$returns_digest[lost_by_column$column == "n_employees"]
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
    values_lost = integer(0), returns_digest = character(0),
    published_sha256 = character(0), reason = character(0)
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

# Every loss the small folders produce, written as reviewed rows. One
# count can be changed to test that a different count is not accepted.
all_losses_reviewed <- function(folders, n_employees_count = NULL) {
  losses <- find_filled_values_lost(folders$storage, folders$replacement_root, workers = 1L)

  reviewed <- tibble::tibble(
    live_folder    = folders$storage$uri,
    key            = losses$key,
    column         = losses$column,
    values_lost    = losses$values_lost,
    returns_digest = losses$returns_digest,
    published_sha256 = losses$published_sha256,
    reason         = "Looked at for the test."
  )

  if (!is.null(n_employees_count)) {
    reviewed$values_lost[reviewed$column == "n_employees"] <- n_employees_count
  }

  return(reviewed)
}

# A storage whose downloads always fail, as an expired login would.
failing_download_storage <- function(live_root) {
  storage <- folder_storage(live_root)
  storage$download <- function(key, local_path) stop("download failed: ", key)
  return(storage)
}

cat("\n[find_filled_values_lost: every replacement data file against the live folder]\n")
{
  folders <- make_check_folders()
  expected_losses <- sort(paste(key_2010, c("n_employees", "old_column", RETURN_ABSENT_LABEL)))

  check("the data files are listed and the dictionary is left out",
        identical(list_replacement_data_keys(folders$replacement_root), c(key_2010, key_2011)))
  check("a folder with no data file stops the check",
        grepl("No data file found", error_message(list_replacement_data_keys(tempfile("empty_")))))

  losses <- find_filled_values_lost(folders$storage, folders$replacement_root, workers = 1L)

  check("the losses name the key and the column, and a new file adds none",
        identical(sort(paste(losses$key, losses$column)), expected_losses))
  check("a file that is new in the live folder gives a table with no rows",
        nrow(count_filled_values_lost_for_key(key_2011, folders$storage, folders$replacement_root, tempfile("scratch_"))) == 0L)
  check("the downloaded published file is removed after a comparison that found losses",
        {
          scratch_root <- tempfile("scratch_")
          losses_2010 <- count_filled_values_lost_for_key(key_2010, folders$storage, folders$replacement_root, scratch_root)
          nrow(losses_2010) == 3L && dir.exists(file.path(scratch_root, dirname(key_2010))) &&
            length(list.files(scratch_root, recursive = TRUE)) == 0L
        })
  check("a comparison that finished with a table of losses counts as compared",
        is_compared_result(list(result = losses, error = NULL)))
  check("a comparison that returned something else does not count as compared",
        !is_compared_result(list(result = 1L, error = NULL)) && !is_compared_result(list(result = NULL, error = NULL)))
  check("a comparison that returned a table with other columns does not count as compared",
        !is_compared_result(list(result = data.frame(a = 1), error = NULL)))
  check("a comparison with both a table and an error does not count as compared",
        !is_compared_result(list(result = losses, error = simpleError("late failure"))))
  check("a number left in place of a comparison does not count as compared",
        !is_compared_result(1L))
  check("the digest is the sha256 of the identifiers, sorted, one per line",
        digest_of_returns(c("b", "a", "b")) == digest::digest("a\nb", algo = "sha256", serialize = FALSE) &&
          digest_of_returns("abc") == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  check("a comparison that raised an error does not count as compared",
        !is_compared_result(list(result = NULL, error = simpleError("no ein"))))
  check("what a failed worker leaves behind does not count as compared",
        !is_compared_result(simpleError("worker died")))
  check("a failed comparison is described with its file and its reason",
        describe_failed_comparison(key_2010, list(result = NULL, error = simpleError("no ein"))) ==
          paste0("  ", key_2010, ": no ein"))
  check("a worker that died is described with the error it left",
        describe_failed_comparison(key_2010, simpleError("worker died")) == paste0("  ", key_2010, ": worker died"))
  check("a comparison that returned something else is described as giving no table of losses",
        grepl("did not return a table of losses", describe_failed_comparison(key_2010, list(result = 1L, error = NULL))))
  check("the same losses are found with two files compared at once",
        {
          worker_setting <- Sys.getenv("NCCS_CHECK_WORKERS", unset = NA)
          Sys.unsetenv("NCCS_CHECK_WORKERS")
          losses_two_workers <- find_filled_values_lost(folders$storage, folders$replacement_root, workers = 2L)
          if (!is.na(worker_setting)) Sys.setenv(NCCS_CHECK_WORKERS = worker_setting)
          identical(as.data.frame(losses_two_workers), as.data.frame(losses))
        })

  unreadable_folders <- make_check_folders()
  write_table(unreadable_folders$live_root, key_2010, published_table()[, !"ein"])
  check("a published file that cannot be compared stops the check and is named",
        {
          unreadable_message <- error_message(
            find_filled_values_lost(unreadable_folders$storage, unreadable_folders$replacement_root, workers = 1L)
          )
          grepl("could not be compared", unreadable_message) && grepl(key_2010, unreadable_message, fixed = TRUE)
        })
  check("a published file that cannot be downloaded stops the check and is named",
        {
          download_message <- error_message(
            find_filled_values_lost(failing_download_storage(folders$live_root), folders$replacement_root, workers = 1L)
          )
          grepl("could not be compared", download_message) && grepl(key_2010, download_message, fixed = TRUE)
        })
}

cat("\n[parquet files: each one must hold what its checked CSV file holds]\n")
{
  parquet_key <- function(csv_key) {
    return(sub("\\.csv$", ".parquet", csv_key))
  }

  write_parquet_file <- function(root, key, rows) {
    path <- file.path(root, key)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(rows, path)
    return(invisible(path))
  }

  # The parquet copy is typed, as the pipeline writes it.
  typed_replacement <- function() {
    typed <- replacement_table()
    typed[, total_revenue := as.numeric(total_revenue)]
    typed[, n_employees := as.integer(n_employees)]
    return(typed)
  }

  same_folders <- make_check_folders()
  write_parquet_file(same_folders$replacement_root, parquet_key(key_2010), typed_replacement())
  check("a parquet file that holds what the CSV holds passes",
        identical(
          sort(find_filled_values_lost(same_folders$storage, same_folders$replacement_root, workers = 1L)$column),
          sort(c("n_employees", "old_column", RETURN_ABSENT_LABEL))
        ))

  parquet_stop_message <- function(parquet_rows) {
    folders_for_parquet <- make_check_folders()
    write_parquet_file(folders_for_parquet$replacement_root, parquet_key(key_2010), parquet_rows)
    return(error_message(
      find_filled_values_lost(folders_for_parquet$storage, folders_for_parquet$replacement_root, workers = 1L)
    ))
  }

  check("a parquet file with the columns in another order passes",
        is.na(parquet_stop_message(typed_replacement()[, c(5, 4, 3, 2, 1)])))
  check("a parquet file whose text column is all blank passes when the CSV column is all blank",
        {
          blank_column_folders <- make_check_folders()
          with_blank_column <- replacement_table()[, blank_text := NA_character_]
          write_table(blank_column_folders$replacement_root, key_2010, with_blank_column)
          write_parquet_file(blank_column_folders$replacement_root, parquet_key(key_2010),
                             typed_replacement()[, blank_text := ""])
          nrow(find_filled_values_lost(blank_column_folders$storage, blank_column_folders$replacement_root, workers = 1L)) == 3L
        })
  check("a parquet file where a value moved to another row stops the check, though the counts are equal",
        {
          moved_value <- typed_replacement()
          moved_value[, n_employees := c(3L, NA, NA, 5L)]
          grepl("n_employees", parquet_stop_message(moved_value), fixed = TRUE)
        })
  check("a parquet file with another value in a cell stops the check",
        {
          other_value <- typed_replacement()
          other_value[ein == "22-2222222", total_revenue := 9]
          grepl("total_revenue", parquet_stop_message(other_value), fixed = TRUE)
        })
  check("a parquet file with another ein on a row stops the check",
        {
          other_key <- typed_replacement()
          other_key[ein == "22-2222222", ein := "77-7777777"]
          grepl("differ in: ein", parquet_stop_message(other_key), fixed = TRUE)
        })

  check("a yes/no value in the CSV equals the same yes/no value in the parquet file",
        identical(is_same_value(c("TRUE", "FALSE"), c(TRUE, TRUE)), c(TRUE, FALSE)))
  check("a number written another way in the CSV still equals the parquet number",
        identical(is_same_value(c("0.1", "1.50", "1e+05", "x"), c(0.1, 1.5, 100000, 5)), c(TRUE, TRUE, TRUE, FALSE)))
  check("a whole number must be equal exactly, also when it is large",
        identical(is_same_value(c("1000000000", "1000000000000"), c(1000000001, 1000000000999)), c(FALSE, FALSE)))
  check("a large whole number in a 64-bit column equals the same number written with an exponent",
        identical(is_same_value(c("3e+09", "3000000000"), bit64::as.integer64(c("3000000000", "3000000000"))), c(TRUE, TRUE)))
  check("two whole numbers that differ by one are not equal, however large",
        identical(
          is_same_value(c("100000000000000", "9007199254740993"), bit64::as.integer64(c("100000000000001", "9007199254740992"))),
          c(FALSE, FALSE)
        ))
  check("a large whole number in a decimal-capable column must have the same digits",
        identical(is_same_value(c("100000000000000", "100000000000001"), c(100000000000001, 100000000000001)), c(FALSE, TRUE)))
  check("a whole number does not equal a number with a decimal part close to it",
        identical(is_same_value(c("100000000000000", "2"), c(100000000000000.5, 2.5)), c(FALSE, FALSE)))
  check("a number with a decimal part never equals a whole-number column's value",
        identical(is_same_value(c("2.5", "2.0"), c(2L, 2L)), c(FALSE, TRUE)))
  check("a 64-bit whole number too large for a decimal-capable column equals its own digits only",
        identical(
          is_same_value(c("9007199254740993", "9007199254740993"), bit64::as.integer64(c("9007199254740993", "9007199254740995"))),
          c(TRUE, FALSE)
        ))
  check("a zero written with a minus sign equals zero",
        identical(is_same_value(c("-0", "-0.0"), c(0L, 0L)), c(TRUE, TRUE)))
  check("two very large whole numbers in a decimal-capable column must be exactly equal",
        identical(
          is_same_value(c("10000000000000000", "10000000000000000", "1e+16"), c(10000000000000010, 10000000000000000, 10000000000000000)),
          c(FALSE, TRUE, TRUE)
        ))
  check("two very large whole numbers held as text are equal only as the same text",
        identical(
          is_same_value(c("9007199254740993", "9007199254740993"), c("9007199254740992", "9007199254740993")),
          c(FALSE, TRUE)
        ))
  check("a number with a decimal part equals the parquet number that differs in the last binary place only",
        identical(is_same_value(c("0.3", "0.3"), c(0.1 + 0.2, 0.31)), c(TRUE, FALSE)))
  check("a number with leading zeros in the CSV does not equal a 64-bit whole number",
        identical(is_same_value("03000000000", bit64::as.integer64("3000000000")), FALSE))
  check("a number the parquet file holds as text equals the same number written another way",
        identical(is_same_value(c("1e2", "abc"), c("100", "abd")), c(TRUE, FALSE)))
  check("text with leading zeros does not equal the number without them",
        identical(is_same_value(c("00123", "007"), c(123, 7)), c(FALSE, FALSE)))
  check("a date equals the same date",
        identical(is_same_value(c("2010-12-31", "2010-12-31"), as.Date(c("2010-12-31", "2011-01-01"))), c(TRUE, FALSE)))
  check("a value blank in the parquet column and filled in the CSV column makes the column differ",
        identical(is_same_column("n", data.table::data.table(n = c("1", "2")), data.table::data.table(n = c(1, NA))), FALSE))
  check("the two letters NA in a CSV cell are read as blank",
        {
          na_path <- tempfile(fileext = ".csv")
          writeLines(c("ein,tax_period,name", "11-1111111,201012,NA", "22-2222222,201012,"), na_path)
          identical(is_blank_value(read_rows_as_text(na_path)$name), c(TRUE, TRUE))
        })
  check("a parquet file made the way the pipeline makes it equals its CSV file",
        {
          pipeline_folders <- make_check_folders()
          pipeline_rows <- replacement_table()
          pipeline_rows[, big_amount := c("3000000000", "12", NA, "5e+09")]
          pipeline_rows[, period_end := c("2010-12-31", NA, "2011-06-30", "2010-12-31")]
          csv_path <- write_table(pipeline_folders$replacement_root, key_2010, pipeline_rows)
          arrow::write_parquet(data.table::fread(csv_path), sub("\\.csv$", ".parquet", csv_path))
          nrow(find_filled_values_lost(pipeline_folders$storage, pipeline_folders$replacement_root, workers = 1L)) == 3L
        })

  published_parquet_folders <- make_check_folders()
  published_parquet <- data.table::fread(file.path(published_parquet_folders$live_root, key_2010))
  published_parquet[ein == "22-2222222", old_column := "only in parquet"]
  write_parquet_file(published_parquet_folders$live_root, parquet_key(key_2010), published_parquet)
  check("a published parquet file that holds a value its published CSV file lacks stops the check",
        {
          published_parquet_message <- error_message(
            find_filled_values_lost(published_parquet_folders$storage, published_parquet_folders$replacement_root, workers = 1L)
          )
          grepl("published parquet file", published_parquet_message) && grepl("old_column", published_parquet_message, fixed = TRUE)
        })

  agreeing_folders <- make_check_folders()
  write_parquet_file(agreeing_folders$live_root, parquet_key(key_2010),
                     data.table::fread(file.path(agreeing_folders$live_root, key_2010)))
  check("a published parquet file with no replacement parquet file stops the check",
        {
          no_replacement_parquet_message <- error_message(
            find_filled_values_lost(agreeing_folders$storage, agreeing_folders$replacement_root, workers = 1L)
          )
          grepl("the replacement has none", no_replacement_parquet_message, fixed = TRUE) &&
            grepl(key_2010, no_replacement_parquet_message, fixed = TRUE)
        })
  write_parquet_file(agreeing_folders$replacement_root, parquet_key(key_2010), typed_replacement())
  check("a published parquet file that holds what its published CSV file holds lets the check go on",
        nrow(find_filled_values_lost(agreeing_folders$storage, agreeing_folders$replacement_root, workers = 1L)) == 3L)

  parquet_only_folders <- make_check_folders()
  write_parquet_file(parquet_only_folders$live_root, parquet_key(key_2011), typed_replacement())
  check("a live parquet file with no live CSV file stops the check",
        {
          parquet_only_message <- error_message(
            find_filled_values_lost(parquet_only_folders$storage, parquet_only_folders$replacement_root, workers = 1L)
          )
          grepl("parquet file and no CSV file", parquet_only_message) && grepl(key_2011, parquet_only_message, fixed = TRUE)
        })

  blanked_folders <- make_check_folders()
  blanked_parquet <- typed_replacement()
  blanked_parquet[ein == "22-2222222", total_revenue := NA]
  write_parquet_file(blanked_folders$replacement_root, parquet_key(key_2010), blanked_parquet)
  check("a parquet file with a value blank that the CSV has stops the check, naming the column",
        {
          blanked_message <- error_message(
            find_filled_values_lost(blanked_folders$storage, blanked_folders$replacement_root, workers = 1L)
          )
          grepl("could not be compared", blanked_message) && grepl("total_revenue", blanked_message, fixed = TRUE)
        })

  short_folders <- make_check_folders()
  write_parquet_file(short_folders$replacement_root, parquet_key(key_2010), typed_replacement()[1:2])
  check("a parquet file with fewer rows than the CSV stops the check",
        grepl("rows", error_message(
          find_filled_values_lost(short_folders$storage, short_folders$replacement_root, workers = 1L)
        )))

  other_columns_folders <- make_check_folders()
  write_parquet_file(other_columns_folders$replacement_root, parquet_key(key_2010), typed_replacement()[, !"new_column"])
  check("a parquet file without a column the CSV has stops the check, naming the column",
        grepl("different columns: new_column", error_message(
          find_filled_values_lost(other_columns_folders$storage, other_columns_folders$replacement_root, workers = 1L)
        ), fixed = TRUE))

  new_file_folders <- make_check_folders()
  write_parquet_file(new_file_folders$replacement_root, parquet_key(key_2011), typed_replacement()[1:2])
  check("the parquet file of a new CSV file is compared too",
        grepl(key_2011, error_message(
          find_filled_values_lost(new_file_folders$storage, new_file_folders$replacement_root, workers = 1L)
        ), fixed = TRUE))

  alone_folders <- make_check_folders()
  write_parquet_file(alone_folders$replacement_root, "2009/990combined/core_2009_990combined.parquet", typed_replacement())
  check("a parquet file with no CSV file beside it stops the check",
        grepl("no CSV file beside it", error_message(list_replacement_data_keys(alone_folders$replacement_root))))
}

cat("\n[reviewed losses: only the same returns, with a reason, are accepted]\n")
{
  folders <- make_check_folders()
  losses <- find_filled_values_lost(folders$storage, folders$replacement_root, workers = 1L)

  reviewed <- all_losses_reviewed(folders)

  check("a loss with a reviewed row for the same returns is accepted",
        nrow(find_unreviewed_losses(losses, reviewed, folders$storage$uri)) == 0L)
  check("a reviewed row with a different count does not cover the loss",
        {
          other_count <- all_losses_reviewed(folders, n_employees_count = 2L)
          identical(find_unreviewed_losses(losses, other_count, folders$storage$uri)$column, "n_employees")
        })
  check("a reviewed row for the same count on other returns does not cover the loss",
        {
          other_returns <- reviewed
          other_returns$returns_digest[other_returns$column == "n_employees"] <- strrep("0", 64L)
          identical(find_unreviewed_losses(losses, other_returns, folders$storage$uri)$column, "n_employees")
        })
  check("a reviewed row made against another version of the published file does not cover the loss",
        {
          other_version <- reviewed
          other_version$published_sha256[other_version$column == "n_employees"] <- strrep("0", 64L)
          identical(find_unreviewed_losses(losses, other_version, folders$storage$uri)$column, "n_employees")
        })
  check("each loss carries the sha256 of the published file it was found in",
        identical(losses$published_sha256, rep(sha256_of_file(file.path(folders$live_root, key_2010)), 3L)))
  check("a reviewed row for another live folder does not cover the loss",
        nrow(find_unreviewed_losses(losses, reviewed, "s3://another/folder")) == 3L)

  no_reason <- reviewed
  no_reason$reason[1] <- ""
  check("a reviewed loss with no reason stops the check",
        grepl("needs a reason", error_message(read_reviewed_losses(write_reviewed_losses(folders$reviewed_path, no_reason)))))
  check("a reviewed losses file without the digest column stops the check",
        grepl("has no column: returns_digest",
              error_message(read_reviewed_losses(write_reviewed_losses(folders$reviewed_path, dplyr::select(reviewed, -"returns_digest"))))))
  check("the reviewed losses file in the repository can be read",
        is.integer(read_reviewed_losses(here("data", "lookups", "reviewed_filled_value_losses.csv"))$values_lost))
}

cat("\n[stop_if_filled_values_lost: the check the upload runs]\n")
{
  folders <- make_check_folders()
  stop_message <- error_message(run_check(folders))

  check("the check stops when a value would be blanked, and says nothing was uploaded",
        grepl("would blank or remove what is published now", stop_message) &&
          grepl("Nothing was uploaded", stop_message))
  check("the message counts the losses",
        grepl("in 3 file and column pairs (3 returns)", stop_message, fixed = TRUE))
  check("the message names the file and the column",
        grepl(paste0(key_2010, ", column n_employees: 1 returns"), stop_message, fixed = TRUE))
  check("every loss is written to a table with its digest, also when the check stops",
        {
          losses_written <- data.table::fread(file.path(folders$logs_dir, "filled_values_lost.csv"))
          nrow(losses_written) == 3L && all(nchar(losses_written$returns_digest) == 64L)
        })

  write_reviewed_losses(folders$reviewed_path, all_losses_reviewed(folders))
  check("the check passes when every loss is reviewed, and returns the losses",
        nrow(run_check(folders)) == 3L)

  one_left_folders <- make_check_folders()
  write_reviewed_losses(one_left_folders$reviewed_path, all_losses_reviewed(one_left_folders)[-1, ])
  check("the check stops when one loss is left without a review",
        grepl("in 1 file and column pairs (1 returns)", error_message(run_check(one_left_folders)), fixed = TRUE))

  clean_folders <- make_check_folders()
  write_table(clean_folders$replacement_root, key_2010, published_table())
  check("the check passes when nothing is lost",
        nrow(run_check(clean_folders)) == 0L)
}

cat("\n[the two uploads run the check before they send anything]\n")
{
  # The uploads take the number of workers from the environment. One
  # worker keeps these two tests the same on every machine.
  worker_setting_before <- Sys.getenv("NCCS_CHECK_WORKERS", unset = NA)
  Sys.setenv(NCCS_CHECK_WORKERS = "1")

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
          "would blank or remove what is published now",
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
          "would blank or remove what is published now",
          error_message(run_upload_merged(
            dry_run = TRUE,
            enable_upload = TRUE,
            live_storage = merged_folders$storage,
            processed_root = merged_folders$replacement_root
          ))
        ))

  if (is.na(worker_setting_before)) Sys.unsetenv("NCCS_CHECK_WORKERS") else Sys.setenv(NCCS_CHECK_WORKERS = worker_setting_before)
}

# ---- Standalone summary ----

if (!exists("TEST_RUN_ALL")) {
  cat(sprintf("\n=== %d passed, %d failed ===\n", PASS, FAIL))
  if (!interactive() && FAIL > 0L) quit(status = 1L)
}
