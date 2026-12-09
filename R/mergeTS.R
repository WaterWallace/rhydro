#' Merge Two Time Series Blocks
#'
#' Combines an existing time series block with a new block of data using one of
#' three merge methods: append, replace, or insert. The function assumes that
#' the first column in both data frames contains the time index and that both
#' inputs have the same structure.
#'
#' Before merging, column names from `oldblock` are applied to `newblock`.
#'
#' Merge methods:
#' \describe{
#'   \item{Append}{Add records from `newblock` that occur after the last
#'   timestamp in `oldblock`.}
#'   \item{Replace}{Replace all records in `oldblock` from the start of
#'   `newblock` onwards with the contents of `newblock`.}
#'   \item{Insert}{Insert `newblock` into the middle of `oldblock`, removing
#'   any existing records that overlap the time range of `newblock`.}
#' }
#'
#' @param oldblock Data frame containing the existing time series.
#' The first column must contain time values in ascending order.
#' @param newblock Data frame containing new time series data to merge.
#' The first column must contain time values in ascending order.
#' @param method Character string specifying the merge method. One of
#' `"Append"`, `"Replace"`, or `"Insert"`. Defaults to `"Append"`.
#'
#' @return A data frame containing the merged time series. If `newblock`
#' contains no rows, `oldblock` is returned unchanged.
#'
#' @details
#' This function assumes:
#' \itemize{
#'   \item The first column of each data frame contains datetime or numeric
#'   time values.
#'   \item Both data frames have compatible structures.
#'   \item Input data are sorted in ascending time order.
#' }
#'
#' The current implementation displays a message indicating that the
#' `"Insert"` method may require modification to correctly handle multiple
#' inserted blocks.
#'
#' @examples
#' oldblock <- data.frame(
#'   Time = as.POSIXct(c(
#'     "2024-01-01 00:00:00",
#'     "2024-01-01 01:00:00",
#'     "2024-01-01 02:00:00"
#'   )),
#'   Value = c(1, 2, 3)
#' )
#'
#' newblock <- data.frame(
#'   Time = as.POSIXct(c(
#'     "2024-01-01 02:00:00",
#'     "2024-01-01 03:00:00",
#'     "2024-01-01 04:00:00"
#'   )),
#'   Value = c(4, 5, 6)
#' )
#'
#' head(oldblock)
#' head(newblock)
#'
#' # Append data after the end of the series
#' mergeTS(oldblock, newblock, method = "Append")
#'
#' # Replace data from the start of newblock onwards
#' mergeTS(oldblock, newblock, method = "Replace")
#'
#' @export
mergeTS <- function(oldblock, newblock, method="Append")
{
  message("This needs to be modified so that *Insert* will insert multiple blocks and not just one block.")

  #oldblock <- mergedBlock
  #newblock <- newBlock
  if (nrow(newblock > 0))
  {
    colnames(newblock) <- colnames(oldblock)
    #oldblock <- mergedBlock
    #newblock <- newBlock
    #method <- "Insert"

    # append new data from new bloack
    if (method == "Append")
    {
      newblock <- newblock %>% dplyr:::filter(newblock[,1] > last(oldblock[,1]) )
      mergedblock <- rbind (oldblock, newblock)

    }
    # replace old data with new block
    if (method == "Replace")
    {
      oldblock <- oldblock %>% dplyr:::filter(oldblock[,1] < first(newblock[,1]) )
      mergedblock <- rbind (oldblock, newblock)
    }
    # insert new block in the middle of a block
    if (method == "Insert")
    {

      firstblock <- oldblock %>% dplyr:::filter(oldblock[,1] < first(newblock[,1]) )
      endblock <- oldblock %>% dplyr:::filter(oldblock[,1] > last(newblock[,1]) )
      #mergedblock <- rbind (firstblock[,1:2], newblock[,1:2], endblock[,1:2])
      mergedblock <- rbind (firstblock, newblock, endblock)

    }
    return(mergedblock)
  }
  return (oldblock)


}
