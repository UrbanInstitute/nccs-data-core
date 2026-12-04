# How to check that an upload loses nothing that is published

Run the filled values check before you ask the maintainer for the go-ahead to upload the pre-2012 CORE files or the merged panel. The check compares every file you would upload with the published file of the same name. It stops when a return or a value that is published now would be gone. It changes nothing on S3.

The upload runs the same check by itself and refuses to send anything when the check stops.

What the check does not do:

- It does not cover the upload of the current CORE files (2012 onward).
- It does not look at a value that changed to another value.
- It does not replace the other steps before a release: the copies of the published files, and the counts of changed values for the release note.

In this guide, a "loss" is one of three things:

- A lost value: the published file has a value for a return and column, and your file is blank there. A value that changes to another value is not a lost value.
- An absent return: a return is in the published file and not in your file. The table shows it as `(return absent)`.
- A lost row without a key: the published file has a row with a blank `ein` or `tax_period`, and your file has no row with the same value in every published column. The table shows it as `(rows without ein or tax_period)`.

A cell that holds nothing, or the two letters `NA`, is blank.

## Before you start

- You are in the repository root on the EC2 instance that holds the rebuilt files, on the `main` branch.
- The rebuilt files are in `data/processed_legacy` (pre-2012 CORE) or `data/processed_merged` (merged panel).
- Your AWS login can read `s3://nccsdata`.

## Steps

1. Run the check for the folder you want to upload.

   ```
   Rscript R/14_filled_values_check.R processed_legacy data/processed_legacy
   ```

   For the merged panel, use `processed_merged` and `data/processed_merged`.

   Expected result: the last line starts with `Filled values check passed`. On an `r6i.4xlarge` instance the check takes about 10 minutes for one folder.

2. If the check passed, write to the maintainer, the person who approves every upload to `s3://nccsdata`, and ask for the go-ahead to upload. Put two things in that message: the last line of the check, and a table of rows, returns and filled values in each column, before and after (operating rule 1).

3. If the check stopped, read the message.

   If it says a file "could not be compared", the line under it gives the file and the reason. One reason is a parquet file that does not hold, row by row, what the CSV file beside it holds. Another is a live folder that has the parquet file and not the CSV file. Another is a live folder that has a parquet file where the rebuilt folder has only the CSV file: the upload deletes nothing, so the old parquet file would stay beside the new CSV file. Another is a CSV value written with leading zeros, such as "0100", that the parquet file holds as the number 100. The check treats the zeros as part of the value, because it cannot tell an amount from an identifier such as a ZIP code. Find the cause, rebuild the file, and go back to step 1.

   Otherwise, open the table the message names, `filled_values_lost.csv`. Each row gives a file, a column, the number of returns or rows affected, a code that stands for exactly those returns or rows (`returns_digest`), and a code that stands for the published file compared (`published_sha256`).

4. Find the cause of each row. Compare the published file and your file until the cause explains the whole count, not only a few returns.

5. If the loss is a defect, fix the code, rebuild, and go back to step 1.

6. If the loss is correct, record it. Add one row for each file and column to `data/lookups/reviewed_filled_value_losses.csv`:

   | Column | What to write |
   |---|---|
   | `live_folder` | `s3://nccsdata/processed_legacy/core` or `s3://nccsdata/processed_merged/core` |
   | `key` | The file, as the table shows it, for example `2005/990pf/core_2005_990pf.csv` |
   | `column` | The column that loses values |
   | `values_lost` | The exact number of returns from the table |
   | `returns_digest` | The code from the table, copied whole |
   | `published_sha256` | The second code from the table, copied whole |
   | `reason` | Why the loss is correct, in one sentence |

   Open a pull request with the new rows. After it is merged, go back to step 1.

   Expected result: the check passes and its last line counts the reviewed rows.

## If the check stops again after a rebuild

The check accepts a recorded row only for the same returns or rows, against the same published file. If a rebuild changes what is affected, or someone uploads a new published file, a code changes and the check stops again. Look at the difference before you change the row.
