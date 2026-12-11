# How to publish the list of old and new CORE column names

This page gives the steps to build, test and upload the list. Run them on the EC2 instance that holds the NCCS files and the pre-2012 CORE, from the root of this repository. To understand what the test proves, read `docs/core-column-names-value-check.md`.

## Before you start

- The local pre-2012 CORE in `data/processed_legacy` is the published one. Step 1 stops when it is not.
- The checkout is on the commit you want written into the published record.
- You are logged in to AWS.

## Steps

1. Build the list and run the checks that need no NCCS files.

       Rscript R/15_core_column_names.R data/processed_legacy <output_folder>

   Expected result: the last line says `passed`.

2. Test the list against the NCCS files. This takes about 20 minutes and about 9 GB of memory.

       Rscript R/16_core_column_names_value_check.R data/raw/legacy/core data/processed_legacy <output_folder>

   Expected result: the last line says `passed`.

3. Confirm the output folder is ready, and see what the upload would do. This step reads only.

       Rscript R/17_core_column_names_upload.R check <output_folder> v2026_12

   Expected result: `Ready to upload: TRUE`, `State of v2026_12 on S3: not_published` and `The latest folder needs these files: TRUE`.

4. Get the maintainer's go. Show the number of rows and the filled values of each column of the list (operating rule 1).

5. Upload.

       Rscript R/17_core_column_names_upload.R upload <output_folder> v2026_12

   Expected result: `Files written: 8`. The step reads every file back from S3 and stops when one differs from the local file.

## If the upload stops part way

Run step 5 again with the same version name. The upload writes only what is missing: it finishes the version folder if that folder has no `_manifest.json` yet, and then the `latest` folder.

If the message says a file of the version "is missing or has changed", do not upload. Something changed the version folder after the upload published it. Find out what changed it first.

## If the list changes later

Use a new version name, for example `v2027_01`. The upload refuses to change a version that is already published. The `latest` folder then holds the new version, and the old version stays readable.
