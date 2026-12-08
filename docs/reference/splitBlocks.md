# Omit or include data between dates

Used for merging datasets, or deleting data during gaps

## Usage

``` r
splitBlocks(blocklist, newdata, typekey = NULL, include = 1)
```

## Arguments

- blocklist:

  output from blockList/GapList

- newdata:

  dataframe, timestamp, and one or more columns of data

- typekey:

  optional, for interpolating boundaries a vector descring the
  interpolation of the respective columns. 0 = linear 1 = maximum
  neighbor NULL = linear for all Where not NULL, must be length of input
  dataframes

- include:

  to either include the 'newdata' or exclude it based on blocklist
  start/end. i.e. when include is 1, the 'newdata' is chunked to only
  dates within the 'blocklist', including interpolated block boundaries
  when include is 0, 'newdata' is chunked to only dates outside the
  blocklist.

## Value

dataframe of the original data within, or outside of blocklist.

## Examples

``` r
library(dplyr)


ts <- ccInterp::StevesCoolRandomTS(smoothed = FALSE, obs = 10000 )
#> [1] 1.14388
#> Error in approx(laggedts$Time, laggedts$TideInteraction, df$Time): need at least two non-NA values to interpolate
plot(ts$Time, ts$Noise)
#> Error in ts$Time: object of type 'closure' is not subsettable
gaps <- rhydro::GapList(ts, minGap = 120)
#> Error in tsdata[-1, 1]: object of type 'closure' is not subsettable

# include between gaps
splitTS <- splitBlocks(gaps, ts, include = 1)
#> Error: object 'gaps' not found
plot(splitTS$Time, splitTS$Noise, col="red")
#> Error: object 'splitTS' not found
#exclude between gaps
splitTS <- splitBlocks(gaps, ts, include = 0)
#> Error: object 'gaps' not found
points(splitTS$Time, splitTS$Noise, col="blue")
#> Error: object 'splitTS' not found

splitTS <- blockList(gaps, ts) %>% # convert gaps to blocks of ts
splitBlocks(ts, include = 1) # inclide blocks only
#> Error in ts[, 1]: object of type 'closure' is not subsettable
plot(splitTS$Time, splitTS$Noise, col="blue")
#> Error: object 'splitTS' not found

splitTS <- blockList(gaps, ts) %>% # convert gaps to blocks of ts
splitBlocks(ts, include = 0)
#> Error in ts[, 1]: object of type 'closure' is not subsettable
points(splitTS$Time, splitTS$Noise, col="red")
#> Error: object 'splitTS' not found
```
