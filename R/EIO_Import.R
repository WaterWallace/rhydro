#' Upload Historical Data to eagle.io
#'
#' Uploads time-series data to an eagle.io parameter using the
#' eagle.io REST API. Data are converted to JSON Time Series (JTS)
#' format and uploaded using an HTTP PUT request.
#'
#' @param APIKEY Character string. A valid eagle.io API key.
#' @param param Character string. The eagle.io parameter ID to upload
#'   historical data to.
#' @param df A data frame containing two columns:
#'   \itemize{
#'     \item \code{Time}: POSIXct timestamps.
#'     \item \code{Value}: Numeric observations.
#'   }
#'   Column names are assigned automatically. Timestamps must be unique
#'   and neither column may contain missing values.
#' @param method Character string. Upload method:
#'   \itemize{
#'     \item \code{"APPEND"} (default): Uses
#'       \code{MERGE_PRESERVE_EXISTING} to merge uploaded observations
#'       while preserving existing values.
#'     \item \code{"OVERWRITE"}: Uses
#'       \code{INSERT_DELETE_EXISTING} to replace existing observations
#'       at matching timestamps.
#'   }
#'
#' @details
#' Input observations are sorted chronologically before uploading.
#' Timestamps are converted to UTC and formatted according to ISO 8601.
#'
#' Data are serialized into eagle.io JSON Time Series (JTS) format,
#' version 1.0, using column index 0.
#'
#' The function checks the HTTP response and raises an error if the
#' request fails. A successful request prints the HTTP status code.
#'
#' @return Invisibly returns an \code{httr} response object containing
#'   the HTTP response from the eagle.io API.
#'
#' @importFrom httr PUT add_headers stop_for_status status_code
#' @importFrom jsonlite toJSON
#'
#' @examples
#' \dontrun{
#' df <- data.frame(
#'   Time = as.POSIXct(
#'     c("2026-01-01 00:00:00", "2026-01-01 01:00:00"),
#'     tz = "UTC"
#'   ),
#'   Value = c(12.5, 13.2)
#' )
#'
#' EIO_Upload(
#'   APIKEY = Sys.getenv("EIOAPIKEY"),
#'   param = param,
#'   df = df,
#'   method = "APPEND"
#' )
#' }
#'
#' @seealso
#' \url{https://api.eagle.io/}
#'
#' @export
EIO_Upload <- function(APIKEY, param, df, method = "APPEND")
{

  names(df) <- c("Time","Value")

  # Validate input
  stopifnot(
    inherits(df$Time, "POSIXct"),
    is.numeric(df$Value),
    nrow(df) > 0,
    !anyNA(df$Time),
    !anyNA(df$Value),
    !anyDuplicated(df$Time)
  )

  # Sort chronologically
  df <- df[order(df$Time), ]

  # Convert dataframe to JTS structure
  records <- lapply(seq_len(nrow(df)), function(i) {
    list(
      ts = format(
        df$Time[i],
        "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC"
      ),
      f = list(
        "0" = list(v = df$Value[i])
      )
    )
  })

  payload <- list(
    docType = "jts",
    version = "1.0",
    data = records
  )

  json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    digits = NA
  )

  # Construct API URL
  URL <- "https://api.eagle.io/api/v1/historic"

  writeMode <- switch(method,
                      "OVERWRITE" = "INSERT_DELETE_EXISTING",
                      "APPEND" = "MERGE_PRESERVE_EXISTING"
  )

  # Upload
  response <- httr::PUT(
    URL,
    query = list(
      params = paste0(param, "(columnIndex:0)"),
      writeMode = writeMode
    ),
    httr::add_headers(
      `X-Api-Key` = APIKEY,
      `Content-Type` = "application/json"
    ),
    body = json,
    encode = "raw"
  )

  # Check response
  httr::stop_for_status(response)

  cat("HTTP status:", httr::status_code(response), "\n")

  return(invisible(response))
}
