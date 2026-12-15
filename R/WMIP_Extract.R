#' Extract time-series data from the Queensland Water Monitoring Information Portal (WMIP)
#'
#' Retrieves time-series observations from the Queensland Water Monitoring
#' Information Portal (WMIP) web service and returns the result as a tibble.
#'
#' The function is a convenience wrapper around the WMIP
#' `get_ts_traces` API endpoint, supporting common hydrologic and water
#' quality variables, including water level, discharge, rainfall,
#' conductivity, temperature, pH, and turbidity. The WMIP API provides
#' both archived and telemetry data, with optional aggregation over
#' configurable reporting intervals. The function returns only values with
#' quality codes less than 150; all other values are replaced with `NA`.
#'
#' The function includes automatic retries with exponential backoff and
#' increasing HTTP timeouts to handle temporary network failures, server
#' errors, and request timeouts.
#'
#' @param WMIPID Character string containing a WMIP site identifier.
#' For example, `"143001C"`.
#'
#' @param START POSIXct time, defaults to 30 days ago.
#'
#' @param param Character string specifying the variable to retrieve.
#' Supported values are:
#' \describe{
#' \item{`"level"`}{Gauge height (stage), variable 100.00.}
#' \item{`"discharge"`}{Rated stream discharge derived from stage
#' (100.00 \eqn{\rightarrow} 140.00), returned in m³/s.}
#' \item{`"preservedQ"`}{Stored discharge values (140.00).}
#' \item{`"rainfall"`}{Rainfall (10.00), mm.}
#' \item{`"temperature"`}{Water temperature (2080.00), °C.}
#' \item{`"conductivity"`}{Electrical conductivity (2010.00), µS/cm.}
#' \item{`"pH"`}{pH (2100.00).}
#' \item{`"turbidity"`}{Turbidity (2030.00), NTU.}
#' }
#' Variable mappings are based on WMIP standard time-series variables.
#'
#' @param datasource Character string specifying the WMIP datasource.
#' Default is `"AT"`.
#' Supported WMIP datasource types include:
#' \describe{
#' \item{`"A"`}{Archive (quality-controlled historical data).}
#' \item{`"TE"`}{Telemetry data.}
#' \item{`"AT"`}{Combined archive and telemetry data.}
#' \item{`"ATQ"`}{Combined archive and telemetry discharge data.}
#' }
#'
#' @param END POSIXct time, defaults to system time.
#'
#' @param type Aggregation method applied to the retrieved data.
#' One of:
#' `"max"`, `"min"`, `"mean"`, `"end"`, `"tot"`, `"cum"`,
#' `"inst"`, or `"point"`.
#'
#' @param interval Aggregation interval. One of:
#' `"year"`, `"month"`, `"day"`, `"hour"`, `"minute"`,
#' or `"second"`.
#'
#' @param report Determines whether timestamps for aggregated values
#' represent the start or end of the reporting interval.
#' Either `"start"` or `"end"`. WMIP reports aggregated values at
#' the start of a period by default.
#'
#' @param httpTimeout Numeric initial HTTP request timeout in seconds.
#' The timeout increases after each failed attempt according to
#' `timeoutFactor`. Default is `30`.
#'
#' @param maxAttempts Integer maximum number of HTTP request attempts,
#' including the initial request. Default is `5`.
#'
#' @param retryDelay Numeric initial delay in seconds before retrying
#' a failed request. Subsequent delays increase exponentially according
#' to `backoffFactor`. Default is `2`.
#'
#' @param backoffFactor Numeric multiplier applied to the retry delay
#' after each failed attempt. Default is `2`, doubling the delay
#' between successive attempts.
#'
#' @param timeoutFactor Numeric multiplier applied to the HTTP timeout
#' for each successive attempt. Default is `1.5`, increasing the
#' timeout by 50 percent per attempt.
#'
#' @return A tibble containing:
#' \describe{
#' \item{site}{WMIP site identifier.}
#' \item{varname}{Human-readable variable name returned by WMIP.}
#' \item{var}{WMIP variable code.}
#' \item{time}{Observation timestamp as `POSIXct`
#' (`Etc/GMT-10`).}
#' \item{value}{Observed or aggregated value.}
#' \item{quality}{WMIP quality code.}
#' }
#'
#' If all retry attempts fail, a non-retryable HTTP error occurs,
#' or the response cannot be parsed, a single-row tibble containing
#' `"error"` in `var` is returned, with missing observation values.
#'
#' @details
#' WMIP site identifiers correspond to monitoring stations published by the
#' Queensland Government. For example, site `"143001C"` represents the
#' Rockhampton Gauge on the Fitzroy River.
#'
#' The function constructs a WMIP `get_ts_traces` request and parses the
#' JSON response into a tidy tabular format. Aggregation behaviour depends
#' on the selected combination of `type`, `interval`, and `report`
#' parameters.
#'
#' \strong{Retry behaviour}
#'
#' HTTP requests are automatically retried when a connection error or
#' timeout occurs, or when the server returns one of the following
#' HTTP status codes:
#' `429`, `500`, `502`, `503`, or `504`.
#'
#' Other non-successful HTTP status codes are not retried.
#'
#' The delay before each retry follows exponential backoff:
#'
#' \deqn{delay_n = retryDelay \times backoffFactor^{n-1}}
#'
#' where \eqn{n} is the number of the failed attempt.
#'
#' The HTTP timeout increases with each attempt:
#'
#' \deqn{timeout_n = httpTimeout \times timeoutFactor^{n-1}}
#'
#' where \eqn{n} is the attempt number, starting at 1.
#'
#' With default settings, the function makes up to five attempts,
#' using HTTP timeouts of 30, 45, 67.5, 101.25, and 151.875 seconds.
#' Delays between attempts are 2, 4, 8, and 16 seconds.
#'
#' A successful HTTP response immediately terminates the retry loop.
#' If all attempts fail, the function returns an error tibble rather
#' than stopping execution.
#'
#' Retry attempts and failures are reported through console messages.
#'
#' JSON parsing and data extraction errors are handled separately and
#' do not trigger additional HTTP requests.
#'
#' @examples
#' \donttest{
#' # Hourly water level data
#' level_data <- WMIP_Extract(
#'   WMIPID = "143001C",
#'   START = as.POSIXct("2025-01-01")
#' )
#'
#' # Hourly discharge (m3/s)
#' discharge_data <- WMIP_Extract(
#'   WMIPID = "143001C",
#'   START = as.POSIXct("2025-01-01"),
#'   param = "discharge"
#' )
#'
#' # Daily rainfall totals
#' rainfall_data <- WMIP_Extract(
#'   WMIPID = "143001C",
#'   START = as.POSIXct("2025-01-01"),
#'   param = "rainfall",
#'   type = "tot",
#'   interval = "day"
#' )
#'
#' # Daily mean water temperature
#' temp_data <- WMIP_Extract(
#'   WMIPID = "143001C",
#'   START = as.POSIXct("2025-01-01"),
#'   param = "temperature",
#'   type = "mean",
#'   interval = "day"
#' )
#'
#' # Custom retry settings
#' level_data <- WMIP_Extract(
#'   WMIPID = "143001C",
#'   httpTimeout = 20,
#'   maxAttempts = 6,
#'   retryDelay = 3,
#'   backoffFactor = 2,
#'   timeoutFactor = 1.5
#' )
#' }
#'
#' @references
#' Queensland Government Water Monitoring Information Portal (WMIP) API
#' Documentation, Version 2.1 (3 October 2025).
#'
#' @export
WMIP_Extract <- function(
    WMIPID,
    START = NULL,
    param = "level",
    datasource = "AT",
    END = NULL,
    type = "mean",
    interval = "hour",
    report = "start",
    httpTimeout = 30,
    maxAttempts = 5,
    retryDelay = 2,
    backoffFactor = 2,
    timeoutFactor = 1.5
) {

  if (is.null(START)) START <- Sys.time() - 30 * 60 * 60 * 24
  if (is.null(END)) END <- Sys.time()

  stopifnot(
    "START and END must be POSIXct" =
      inherits(START, "POSIXct") && inherits(END, "POSIXct")
  )

  START <- format(START, "%Y%m%d%H%M%S", tz = "Australia/Brisbane")
  END <- format(END, "%Y%m%d%H%M%S", tz = "Australia/Brisbane")

  stopifnot(
    "type must be max, min, mean, end, tot, cum, inst, point" =
      type %in% c("max", "min", "mean", "end", "tot", "cum", "inst", "point")
  )

  stopifnot(
    "interval must be year, month, day, hour, minute, second" =
      interval %in% c("year", "month", "day", "hour", "minute", "second")
  )

  stopifnot(
    "report must be start or end" =
      report %in% c("start", "end")
  )

  stopifnot(
    maxAttempts >= 1,
    retryDelay >= 0,
    backoffFactor >= 1,
    timeoutFactor >= 1,
    httpTimeout > 0
  )

  paramstring <- dplyr::case_when(
    param == "level" ~ "varfrom=100.00&varto=100.00",
    param == "discharge" ~ "varfrom=100.00&varto=140.00",
    param == "preservedQ" ~ "varfrom=140.00&varto=140.00",
    param == "rainfall" ~ "varfrom=10.00&varto=10.00",
    param == "temperature" ~ "varfrom=2080.00&varto=2080.00",
    param == "conductivity" ~ "varfrom=2010.00&varto=2010.00",
    param == "pH" ~ "varfrom=2100.00&varto=2100.00",
    param == "turbidity" ~ "varfrom=2030.00&varto=2030.00"
  )

  WMIP_URL <- paste0(
    "https://water-monitoring.information.qld.gov.au/cgi/webservice.pl?",
    "function=get_ts_traces&site_list=", WMIPID,
    "&datasource=", datasource,
    "&", paramstring,
    "&start_time=", START,
    "&end_time=", END,
    "&data_type=", type,
    "&interval=", interval,
    "&report_time=", report,
    "&multiplier=1"
  )

  # Helper function for failed requests
  error_result <- function() {
    tibble::tibble(
      site = WMIPID,
      varname = param,
      var = "error",
      time = as.POSIXct(NA, tz = "Australia/Brisbane"),
      value = NA_real_,
      quality = NA_real_
    )
  }

  # Retry with exponential backoff and increasing timeout
  jsondata <- NULL

  retryStatus <- c(429, 500, 502, 503, 504)

  for (attempt in seq_len(maxAttempts)) {

    currentTimeout <- httpTimeout * timeoutFactor^(attempt - 1)

    jsondata <- tryCatch(
      httr::GET(
        url = WMIP_URL,
        httr::timeout(currentTimeout)
      ),
      error = function(e) {
        message(
          "WMIP request failed (attempt ", attempt,
          "/", maxAttempts, "): ", conditionMessage(e)
        )
        NULL
      }
    )

    # Successful HTTP response
    if (!is.null(jsondata) && jsondata$status_code == 200) {
      break
    }

    # Non-retryable HTTP response
    if (!is.null(jsondata) &&
        !(jsondata$status_code %in% retryStatus)) {

      message("Bad status code: ", jsondata$status_code)
      return(error_result())
    }

    # Retry if attempts remain
    if (attempt < maxAttempts) {

      delay <- retryDelay * backoffFactor^(attempt - 1)

      message(
        "WMIP retry ", attempt + 1, "/", maxAttempts,
        " in ", delay, " seconds",
        " (timeout: ",
        round(httpTimeout * timeoutFactor^attempt, 1),
        " seconds)"
      )

      Sys.sleep(delay)

    } else {

      message(
        "WMIP request failed after ",
        maxAttempts, " attempts."
      )

      return(error_result())
    }
  }

  # Parse JSON response
  jsonout <- tryCatch(
    jsonlite::fromJSON(rawToChar(jsondata$content)),
    error = function(e) {
      message("WMIP JSON parsing failed: ", conditionMessage(e))
      NULL
    }
  )

  if (is.null(jsonout)) {
    return(error_result())
  }

  # Extract data
  WMIPData <- tryCatch({

    tibble::tibble(
      site = WMIPID,
      varname = jsonout$return$traces$varto_details$name,
      var = jsonout$return$traces$varto_details$variable,
      time = as.POSIXct(
        format(
          jsonout$return$traces$trace[[1]]$t,
          scientific = FALSE
        ),
        format = "%Y%m%d%H%M%S",
        tz = "Etc/GMT-10"
      ),
      value = jsonout$return$traces$trace[[1]]$v,
      quality = jsonout$return$traces$trace[[1]]$q
    ) %>%
      dplyr::mutate(
        value = as.numeric(value),
        quality = as.numeric(quality),
        value = ifelse(quality < 150, value, NA_real_)
      )

  }, error = function(e) {

    message("WMIP data extraction failed: ", conditionMessage(e))
    error_result()

  })

  return(WMIPData)
}
