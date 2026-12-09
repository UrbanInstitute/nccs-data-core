# How the list of old and new CORE column names is tested against the data

This page explains what `R/16_core_column_names_value_check.R` proves, what it leaves out, and why. It is for a maintainer who wants to understand the check. To run the check, see the usage lines at the top of the script.

## What the check proves

NCCS plans to publish a list that pairs each old column name with its current name (ADR 0043). One pair looks like this:

    old column TOTREV  ->  current column total_revenue

The check proves one thing. For every pair, the current column in the pre-2012 CORE holds what the old column held in the NCCS files, on every tax return that the check can match one for one.

The check only reads and compares. It changes no file.

## A worked example

    NCCS file of 1998              pre-2012 CORE
    EIN        TAXPER  TOTREV      ein         tax_period  total_revenue
    010000001  199812  (1,200)     01-0000001  199812      -1200

1. The return is the same one on both sides: same EIN, same period end.
2. The list says the pre-2012 step rewrites this value as a number. The script calls that rewrite the "value change". Here `(1,200)` becomes `-1200`. The script calls `-1200` the "expected value".
3. The current column holds `-1200`. The return is compared, and it does not differ.

## Which returns are left out, and why

The pre-2012 CORE keeps one row per return. The check compares a return only when it can be sure which old value that row came from. It leaves out four kinds of return.

| Left out | Why |
|---|---|
| The pre-2012 CORE row came from the NCCS files of another year. | The same return is often in the files of several years. The pre-2012 CORE keeps the copy from the newest year, so the check compares only that year's files with it. |
| The return is in the NCCS files of that year twice. | The files do not say which copy the pre-2012 CORE kept. Comparing the other copy would report a difference that is not real. |
| The return has no usable EIN or period end. | It cannot be matched to a pre-2012 CORE row. |
| The expected value is empty. | The pre-2012 step fills an empty value from an older year's copy of the return (ADR 0057), so the current column may rightly hold a value. |

These returns are still in the NCCS files and in the pre-2012 CORE. The check does not look at them, so its result says nothing about them. The check is a test of the pairs, not an audit of every row.

## Two old columns for one current column

Sometimes the list pairs two old columns with the same current column. `P6UNRELB` and `Q78A` are an example: both hold the answer to "did the organization have unrelated business income?".

The current column has room for one answer per return, so the pre-2012 step picks one. Its rule: read the old columns from left to right, as they sit in the NCCS file, and take the first one that is filled.

The check copies that rule before it compares. Each row below is one return, and `P6UNRELB` is left of `Q78A` in the file.

| Return | `P6UNRELB` | `Q78A` | The pre-2012 step picked | Compared for |
|---|---|---|---|---|
| 1 | `Y` | `N` | `Y`, because `P6UNRELB` is further left | `P6UNRELB` only |
| 2 | (empty) | `N` | `N`, because `P6UNRELB` is empty | `Q78A` only |

Without this, the check would compare return 1's `N` with a current column that holds `Y`, and report a difference that is not real.

The rule picks by position. Nobody has reviewed whether the column further left holds the right value. Backlog row 9p in `nccs-contracts` tracks that review.

## When the check fails

The check fails for a pair in either of two cases.

- On some compared return, the current column does not hold the expected value.
- No return could be compared at all, in any year.

The second case has two known causes.

- The list records the wrong value change. A wrong one usually gives an empty expected value on every return.
- The old column is never the first filled one of its group. Then the pre-2012 CORE does not hold its values at all, and the pair is untrue. The first run on the real files found 8 such old columns. They were removed from the crosswalk in the same pull request (nccs-data-core #28).

## What the check writes

Two files, in the folder that holds the list:

- `core_column_names_value_check.csv`: one row per pair and year, with the number of returns compared and the number that differ.
- `_check_values_core_column_names.json`: whether the check passed, and the sha256 of the list it checked. A later upload step can use this to confirm that the list it is about to publish is the one that passed.
