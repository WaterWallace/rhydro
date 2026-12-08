# Creates a list of gaps, with a start time, end time and duration

Outputs gaps of a defined gap length

## Usage

``` r
GapList(tsdata, minGap = 60)
```

## Arguments

- tsdata:

  A dataframe, with first column POSIXct time

- minGap:

  Numeric, number of minutes to record a gap

## Value

dataframe listing each gap start, end and duration.

## Examples

``` r

library(dplyr)
# create a df of hourly times

randomMinutes <- rnorm(1000, mean = 60, sd = 30) # create 1000 random intervals
randomMinutes[randomMinutes < 1] <- 1 # set less than 1 minute to 1
 randomMinutes <- as.POSIXct(cumsum(randomMinutes)*60, origin="2021-01-01")

# Gaplist of a single column dataframe
head(GapList(data.frame(randomMinutes), 60)) # 60 minutes minimum gap
#>                 start                 end            gap
#> 1 2021-01-01 10:20:00 2021-01-01 12:03:41 103.67459 mins
#> 2 2021-01-01 12:03:41 2021-01-01 13:37:06  93.42393 mins
#> 3 2021-01-01 13:37:06 2021-01-01 14:51:47  74.67798 mins
#> 4 2021-01-01 14:51:47 2021-01-01 16:13:45  81.97809 mins
#> 5 2021-01-01 16:13:45 2021-01-01 17:38:40  84.91112 mins
#> 6 2021-01-01 18:34:14 2021-01-01 19:48:27  74.20926 mins
head(GapList(data.frame(randomMinutes), 120)) # 120 minutes minimum gap
#>                 start                 end           gap
#> 1 2021-01-02 15:35:10 2021-01-02 17:36:15 121.0837 mins
#> 2 2021-01-03 04:34:03 2021-01-03 06:34:51 120.7864 mins
#> 3 2021-01-04 23:25:20 2021-01-05 01:25:40 120.3441 mins
#> 4 2021-01-05 11:20:38 2021-01-05 13:24:16 123.6373 mins
#> 5 2021-01-06 05:55:54 2021-01-06 08:01:07 125.2083 mins
#> 6 2021-01-06 17:51:18 2021-01-06 20:03:49 132.5241 mins
head(GapList(data.frame(randomMinutes), 180)) # 180 minutes minimum gap
#> [1] start end   gap  
#> <0 rows> (or 0-length row.names)

# build a data frame of times and values
df <- data.frame(Time = randomMinutes,
                data = cumsum(rnorm(1000, mean = 0, sd = 1))   # add a row of random numbers
)

plot(df)

head(GapList(df, 120)) # Gaplist of a multi column dataframe (same result)
#>                 start                 end           gap
#> 1 2021-01-02 15:35:10 2021-01-02 17:36:15 121.0837 mins
#> 2 2021-01-03 04:34:03 2021-01-03 06:34:51 120.7864 mins
#> 3 2021-01-04 23:25:20 2021-01-05 01:25:40 120.3441 mins
#> 4 2021-01-05 11:20:38 2021-01-05 13:24:16 123.6373 mins
#> 5 2021-01-06 05:55:54 2021-01-06 08:01:07 125.2083 mins
#> 6 2021-01-06 17:51:18 2021-01-06 20:03:49 132.5241 mins


```
