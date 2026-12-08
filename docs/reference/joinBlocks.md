# Join two blocks together depending on specific dates

Used for merging datasets, or deleting data during gaps Length of
original and infill must be the same Typekey also must be the same
length if used

## Usage

``` r
joinBlocks(original, infill, minGap = 120, minBlock = 120, typekey = NULL)
```

## Arguments

- original:

  dataframe, timestamp, and one or more columns of data

- infill:

  dataframe, timestamp, and one or more columns of data

- minGap:

  minimum gap in the original data to infill i.e. replace any gap over
  two hours with infill data

- typekey:

  optional, for interpolating boundaries a vector descring the
  interpolation of the respective columns. 0 = linear 1 = maximum
  neighbor NULL = linear for all Where not NULL, must be length of input
  dataframes

## Value

dataframe of the original data infilled with infill data.

## Examples

``` r
library(dplyr)



ts <- ccInterp::StevesCoolRandomTS(smoothed = FALSE)
#> [1] 1.018918
#> Error in approx(laggedts$Time, laggedts$TideInteraction, df$Time): need at least two non-NA values to interpolate
ts2 <- ccInterp::StevesCoolRandomTS(smoothed = TRUE)
#> [1] 1.330152

# stretch ts2 to fit ts
ts$Time <- as.numeric(ts$Time)
#> Error in ts$Time: object of type 'closure' is not subsettable
ts2$Time <- as.numeric(ts2$Time)

#identify
ts$set <- 1
#> Error in ts$set <- 1: object of type 'closure' is not subsettable
ts2$set <- 2

# offset
ts2$Time <- ts2$Time - (min(ts2$Time) -min(ts$Time))
#> Error in ts$Time: object of type 'closure' is not subsettable

# scale
ts2$Time <- min(ts2$Time) + ( ts2$Time - min(ts2$Time) ) *
 diff(range(ts$Time)) /
 diff(range(ts2$Time))
#> Error in ts$Time: object of type 'closure' is not subsettable

ts$Time <- as.POSIXct(ts$Time, origin = "1970-01-01")
#> Error in ts$Time: object of type 'closure' is not subsettable
ts2$Time <- as.POSIXct(ts2$Time, origin = "1970-01-01")

# infill ts1 with ts2
plot(ts$Time, ts$Signal)
#> Error in ts$Time: object of type 'closure' is not subsettable
joined <- joinBlocks(ts, ts2, minGap = 120)
#> Error in joinBlocks(ts, ts2, minGap = 120): must be equal columns
points(joined$Time, joined$Signal, col="red")
#> Error: object 'joined' not found

# plot which dataset was used
plot(joined$Time, joined$set)
#> Error: object 'joined' not found
```
