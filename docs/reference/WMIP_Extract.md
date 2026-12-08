# Extract time-series data from the Queensland Water Monitoring Information Portal (WMIP)

Retrieves time-series observations from the Queensland Water Monitoring
Information Portal (WMIP) web service and returns the result as a
tibble.

Retrieves time-series observations from the Queensland Water Monitoring
Information Portal (WMIP) web service and returns the result as a
tibble.

## Usage

``` r
WMIP_Extract(
  WMIPID,
  START = NULL,
  param = "level",
  datasource = "AT",
  END = NULL,
  type = "mean",
  interval = "hour",
  report = "start",
  httpTimeout = 30
)

WMIP_Extract(
  WMIPID,
  START = NULL,
  param = "level",
  datasource = "AT",
  END = NULL,
  type = "mean",
  interval = "hour",
  report = "start",
  httpTimeout = 30
)
```

## Arguments

- WMIPID:

  Character string containing a WMIP site identifier. For example,
  `"143001C"`.

- START:

  Character string specifying the start date/time in WMIP format
  (`YYYYMMDDHHMMSS` or `YYYYMMDD`).

- param:

  Character string specifying the variable to retrieve. Supported values
  are:

  `"level"`

  :   Gauge height (stage), variable 100.00.

  `"discharge"`

  :   Rated stream discharge derived from stage (100.00 \\\rightarrow\\
      140.00), returned in m³/s.

  `"preservedQ"`

  :   Stored discharge values (140.00).

  `"rainfall"`

  :   Rainfall (10.00), mm.

  `"temperature"`

  :   Water temperature (2080.00), °C.

  `"conductivity"`

  :   Electrical conductivity (2010.00), µS/cm.

  `"pH"`

  :   pH (2100.00).

  `"turbidity"`

  :   Turbidity (2030.00), NTU.

  Variable mappings are based on WMIP standard time-series variables.
  【1-ee8cee】

- datasource:

  Character string specifying the WMIP datasource. Default is `"AT"`.
  Supported WMIP datasource types include:

  `"A"`

  :   Archive (quality-controlled historical data).

  `"TE"`

  :   Telemetry data.

  `"AT"`

  :   Combined archive and telemetry data.

  `"ATQ"`

  :   Combined archive and telemetry discharge data.

  【1-ee8cee】

- END:

  Character string specifying the end date/time in WMIP format
  (`YYYYMMDDHHMMSS` or `YYYYMMDD`). Defaults to tomorrow's date.

- type:

  Aggregation method applied to the retrieved data. One of: `"max"`,
  `"min"`, `"mean"`, `"end"`, `"tot"`, `"cum"`, `"inst"`, or `"point"`.

- interval:

  Aggregation interval. One of: `"year"`, `"month"`, `"day"`, `"hour"`,
  `"minute"`, or `"second"`.

- report:

  Determines whether timestamps for aggregated values represent the
  start or end of the reporting interval. Either `"start"` or `"end"`.
  WMIP reports aggregated values at the start of a period by default.
  【1-ee8cee】

- httpTimeout:

  Numeric HTTP request timeout in seconds. Default is `30`.

## Value

A tibble containing:

- site:

  WMIP site identifier.

- varname:

  Human-readable variable name returned by WMIP.

- var:

  WMIP variable code.

- time:

  Observation timestamp as `POSIXct` (`Etc/GMT-10`).

- value:

  Observed or aggregated value.

- quality:

  WMIP quality code.

If the request fails or a non-200 HTTP response is received, a
single-row tibble containing `"error"` in `var` is returned.

A tibble containing:

- site:

  WMIP site identifier.

- varname:

  Human-readable variable name returned by WMIP.

- var:

  WMIP variable code.

- time:

  Observation timestamp as `POSIXct` (`Etc/GMT-10`).

- value:

  Observed or aggregated value.

- quality:

  WMIP quality code.

If the request fails or a non-200 HTTP response is received, a
single-row tibble containing `"error"` in `var` is returned.

## Details

The function is a convenience wrapper around the WMIP `get_ts_traces`
API endpoint, supporting common hydrologic and water quality variables,
including water level, discharge, rainfall, conductivity, temperature,
pH, and turbidity. The WMIP API provides both archived and telemetry
data, with optional aggregation over configurable reporting intervals.
The function returns only values with quality codes less than 150; all
other values are replaced with `NA`. 【1-ee8cee】

WMIP site identifiers correspond to monitoring stations published by the
Queensland Government. For example, site `"143001C"` represents the
Rockhampton Gauge on the Fitzroy River.

The function constructs a WMIP `get_ts_traces` request and parses the
JSON response into a tidy tabular format. Aggregation behaviour depends
on the selected combination of `type`, `interval`, and `report`
parameters. 【1-ee8cee】

The function is a convenience wrapper around the WMIP `get_ts_traces`
API endpoint, supporting common hydrologic and water quality variables,
including water level, discharge, rainfall, conductivity, temperature,
pH, and turbidity. The WMIP API provides both archived and telemetry
data, with optional aggregation over configurable reporting intervals.
The function returns only values with quality codes less than 150; all
other values are replaced with `NA`. 【1-ee8cee】

WMIP site identifiers correspond to monitoring stations published by the
Queensland Government. For example, site `"143001C"` represents the
Rockhampton Gauge on the Fitzroy River.

The function constructs a WMIP `get_ts_traces` request and parses the
JSON response into a tidy tabular format. Aggregation behaviour depends
on the selected combination of `type`, `interval`, and `report`
parameters. 【1-ee8cee】

## References

Queensland Government Water Monitoring Information Portal (WMIP) API
Documentation, Version 2.1 (3 October 2025). 【1-ee8cee】

Queensland Government Water Monitoring Information Portal (WMIP) API
Documentation, Version 2.1 (3 October 2025). 【1-ee8cee】

## Examples

``` r
# \donttest{
# Hourly water level data
level_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101"
)

# Hourly discharge (m3/s)
discharge_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101",
  param = "discharge"
)

# Daily rainfall totals
rainfall_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101",
  param = "rainfall",
  type = "tot",
  interval = "day"
)

# Daily mean water temperature
temp_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101",
  param = "temperature",
  type = "mean",
  interval = "day"
)
# }
# \donttest{
# Hourly water level data
level_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101"
)

# Hourly discharge (m3/s)
discharge_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101",
  param = "discharge"
)

# Daily rainfall totals
rainfall_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101",
  param = "rainfall",
  type = "tot",
  interval = "day"
)

# Daily mean water temperature
temp_data <- WMIP_Extract(
  WMIPID = "143001C",
  START = "20250101",
  param = "temperature",
  type = "mean",
  interval = "day"
)
# }
```
