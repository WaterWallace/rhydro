# Creates a list of blocks, with a start time, end time and duration

Creates a list of blocks, with a start time, end time and duration

## Usage

``` r
blockList(gaps, ts, minblock = 360)
```

## Arguments

- gaps:

  Dataframe, output from GapList()

- ts:

  Dataframe, with first column POSIXct time

- minblock:

  Numeric, minimum length of a "block" in minutes

## Value

dataframe listing each gap start, end and duration.

## Examples

``` r
# create a df of hourly times

randomMinutes <- rnorm(1000, mean = 60, sd = 30) # create 1000 random intervals
randomMinutes[randomMinutes < 1] <- 1 # set less than 1 minute to 1
randomMinutes <- as.POSIXct("2021-01-01") + cumsum(randomMinutes)*60 # add to a start point

# Gaplist of a single column dataframe
gaps <- GapList(data.frame(randomMinutes), 120) # 180 minutes minimum gap

# build a data frame of times and values
df <- data.frame(Time = randomMinutes,
                data = cumsum(rnorm(1000, mean = 0, sd = 1))   # add a row of random numbers
)


ten <- blockList(gaps, df, minblock = 10) # at least 10 minutes per block
day <- blockList(gaps, df, minblock = 1440) # day long blocks only

head(ten)
#>                 Start                 End       dur
#> 1 2021-01-01 00:47:07 2021-01-01 06:29:39  342.5375
#> 2 2021-01-01 08:49:07 2021-01-03 23:13:23 3744.2608
#> 3 2021-01-04 01:18:08 2021-01-05 00:54:11 1416.0439
#> 4 2021-01-05 02:57:33 2021-01-06 04:45:29 1547.9245
#> 5 2021-01-06 06:49:16 2021-01-06 23:33:56 1004.6588
#> 6 2021-01-07 01:36:32 2021-01-09 10:45:38 3429.0986
head(day)
#>                 Start                 End      dur
#> 1 2021-01-01 08:49:07 2021-01-03 23:13:23 3744.261
#> 2 2021-01-05 02:57:33 2021-01-06 04:45:29 1547.925
#> 3 2021-01-07 01:36:32 2021-01-09 10:45:38 3429.099
#> 4 2021-01-10 00:53:39 2021-01-14 00:00:13 5706.564
#> 5 2021-01-14 02:19:52 2021-01-20 06:51:31 8911.654
#> 6 2021-01-21 23:37:03 2021-01-25 12:31:11 5094.123
```
