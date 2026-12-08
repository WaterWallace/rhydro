# Extract historic time-series data from eagle.io

Retrieves historic observations from an eagle.io Parameter node using
the eagle.io Historic API and returns the results as a tibble.

## Usage

``` r
EIO_Extract(APIKEY, param, START, END = Sys.time())
```

## Arguments

- APIKEY:

  Character string containing a valid eagle.io API key. The key is
  supplied in the `X-Api-Key` HTTP header for authentication.
  【2-62cc09】

- param:

  Character string containing the eagle.io Parameter node ID. This may
  be either an eagle.io node identifier or a custom identifier supported
  by the Historic API. 【1-7646b6】

- START:

  POSIXct start date/time for data extraction. Converted internally to
  ISO8601 format (`YYYY-MM-DDTHH:MM:SSZ`).

- END:

  POSIXct end date/time for data extraction. Converted internally to
  ISO8601 format (`YYYY-MM-DDTHH:MM:SSZ`). Defaults to the current
  system time.

## Value

A tibble containing:

- ts:

  Timestamp of the observation.

- Value:

  Recorded value.

- Quality:

  eagle.io quality code, where available.

- name:

  Parameter name from eagle.io metadata.

- units:

  Engineering units associated with the parameter.

## Details

The function requests data from the `/historic` endpoint, extracts the
parameter values and quality codes, and converts timestamps to `POSIXct`
objects. Timestamps are requested in UTC and returned in the
`Australia/Brisbane` timezone. The eagle.io Historic API supports
extraction of time-series data over a specified time range using a node
identifier and API key authentication. 【1-7646b6】【2-62cc09】

This function is a wrapper around the eagle.io Historic API endpoint:

`https://api.eagle.io/api/v1/historic/`

Data are requested using:

- `startTime`

- `endTime`

- `qualityExcluded=NONE`

The response metadata is used to populate the `name` and `units` columns
in the returned tibble. Historic API requests require ISO8601 timestamps
and authenticated requests using an API key. 【1-7646b6】【2-62cc09】

## References

eagle.io HTTP API Documentation: https://docs.eagle.io/en/latest/api/
【1-7646b6】【2-62cc09】

## Examples

``` r
# \donttest{
# Extract one day of data from a parameter node
eio_data <- EIO_Extract(
  APIKEY = "your_api_key",
  param = "eio_node",
  START = as.POSIXct(
    "2025-01-01 00:00:00",
    tz = "Australia/Brisbane"
  ),
  END = as.POSIXct(
    "2025-01-02 00:00:00",
    tz = "Australia/Brisbane"
  )
)
#> Warning: Unknown or uninitialised column: `ts`.

head(eio_data)
#> # A tibble: 0 × 3
#> # ℹ 3 variables: Value <lgl>, Quality <lgl>, ts <dttm>

# Extract the last 7 days of data
weekly_data <- EIO_Extract(
  APIKEY = "your_api_key",
  param = "eio_node",
  START = Sys.time() - 7 * 24 * 60 * 60
)
#> Warning: Unknown or uninitialised column: `ts`.
# }
```
