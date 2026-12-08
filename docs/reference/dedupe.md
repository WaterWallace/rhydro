# Remove long runs of duplicate values from a data frame

Identifies consecutive duplicate values in a column after rounding to a
specified precision, and removes runs that exceed a user-defined number
of allowed duplicates.

## Usage

``` r
dedupe(df, colname, dupenum = 2, precision = 1e-04)
```

## Arguments

- df:

  A data frame.

- colname:

  Character scalar giving the name of the column to inspect for
  duplicates.

- dupenum:

  Integer. Number of consecutive duplicate values to allow before a run
  is removed. Defaults to 2.

- precision:

  Numeric. Precision used when identifying duplicates. Must be a power
  of 10 (e.g. `0.1`, `0.01`, `0.001`, `0.0001`). Values whose
  differences round to zero at this precision are considered duplicates.

## Value

A data frame with runs of duplicate values removed. Temporary columns
used internally (`diff`, `dupe`, and `run`) are not returned.

## Details

Duplicate detection is based on the difference between adjacent values
after rounding to the specified precision. A value is considered a
duplicate when its rounded difference from the previous value is zero.

The data frame is first sorted by its first column before duplicate
detection is performed.

A run of repeated values is determined from the rounded first
difference:

With `dupenum = 2`, the above run contains 3 duplicate observations and
therefore exceeds the allowed duplicate count, so the run is removed.

Duplicate detection occurs after rounding differences to the specified
precision, avoiding issues where small floating-point differences are
treated as unique values.

## Examples

``` r
df <- data.frame(
  datetime = seq.POSIXt(
    as.POSIXct("2020-01-01"),
    by = "hour",
    length.out = 8
  ),
  value = c(1, 1, 1, 1, 2, 3, 3, 4)
)

dedupe(df, "value")
#> Error in arrange(., .data[[1]]): ℹ In argument: `..1 = .data[[1]]`.
#> Caused by error in `.data[[1]]`:
#> ! Must subset the data pronoun with a string, not the number 1.

dedupe(
  df,
  colname = "value",
  dupenum = 1,
  precision = 0.001
)
#> Error in arrange(., .data[[1]]): ℹ In argument: `..1 = .data[[1]]`.
#> Caused by error in `.data[[1]]`:
#> ! Must subset the data pronoun with a string, not the number 1.
```
