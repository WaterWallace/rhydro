#' Remove long runs of duplicate values from a data frame
#'
#' Identifies consecutive duplicate values in a column after rounding to a
#' specified precision, and removes runs that exceed a user-defined number of
#' allowed duplicates.
#'
#' Duplicate detection is based on the difference between adjacent values after
#' rounding to the specified precision. A value is considered a duplicate when
#' its rounded difference from the previous value is zero.
#'
#' The data frame is first sorted by its first column before duplicate detection
#' is performed.
#'
#' @param df A data frame.
#' @param colname Character scalar giving the name of the column to inspect for
#'   duplicates.
#' @param dupenum Integer. Number of consecutive duplicate values to allow
#'   before a run is removed. Defaults to 2.
#' @param precision Numeric. Precision used when identifying duplicates. Must
#'   be a power of 10 (e.g. `0.1`, `0.01`, `0.001`, `0.0001`). Values whose
#'   differences round to zero at this precision are considered duplicates.
#'
#' @details
#' A run of repeated values is determined from the rounded first difference:
#'
#' ```text
#' value:  10 10 10 10
#' diff:   NA  0  0  0
#' ```
#'
#' With `dupenum = 2`, the above run contains 3 duplicate observations and
#' therefore exceeds the allowed duplicate count, so the run is removed.
#'
#' Duplicate detection occurs after rounding differences to the specified
#' precision, avoiding issues where small floating-point differences are treated
#' as unique values.
#'
#' @return
#' A data frame with runs of duplicate values removed. Temporary columns used
#' internally (`diff`, `dupe`, and `run`) are not returned.
#'
#' @examples
#' df <- data.frame(
#'   datetime = seq.POSIXt(
#'     as.POSIXct("2020-01-01"),
#'     by = "hour",
#'     length.out = 8
#'   ),
#'   value = c(1, 1, 1, 1, 2, 3, 3, 4)
#' )
#'
#' dedupe(df, "value")
#'
#' dedupe(
#'   df,
#'   colname = "value",
#'   dupenum = 1,
#'   precision = 0.001
#' )
#'
#' @importFrom dplyr arrange filter select
#' @importFrom data.table rleid rbindlist
#' @export
dedupe <- function(df, colname, dupenum = 2, precision = 0.0001)
{
  datecol <- names(df)[1]
  df <- df %>% arrange(datecol)
  # doco: dupenum is allowed dupes
  stopifnot("colname not found in df" = colname %in% names(df) )
  stopifnot(log10(precision) %% 1 == 0)

  decimals <- ( -log10(precision) ) # how many decimals of precision
  df$diff <- c(NA,diff(df[[colname]])) %>% # calc differences
    round(decimals) # round to the decimals of precision

  df$dupe <- df$diff == 0 # anything with a diff of 0 is a dupe

  # no duplicates found, return df
  if (!any(df$dupe, na.rm = TRUE))  return(df |> dplyr::select(-c(diff, dupe, run)))

  df$run <- data.table::rleid(df$dupe)

  duperuns <- group_split(df %>% dplyr::filter(dupe == TRUE), run)
  dupes <- data.table::rbindlist(duperuns) %>%
              pull(run) %>%
              table %>%
              as.data.frame() %>%
              dplyr::filter(Freq > dupenum)

  df <- df %>%
          dplyr::filter(!(run %in% dupes$.)) %>%
          dplyr::select(-c(diff, dupe, run))

  return(df)
}
