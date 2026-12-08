# Processes EMD blocks at at time, and then interpolates between

Uses predefined ceemdan parameters, specifically for estuaries

## Usage

``` r
processEMD(tsdata, tsblocks = 0, method = "ceemdan")
```

## Arguments

- tsdata:

  dataframe, with posixct for time and values, and a defined interval
  i.e. hourly

- tsblocks:

  tsblocks, data.frame(Start = posixct, End=posixct)

- method:

  "emd" or "ceemdan"

## Value

dataframe of filtered/decomposed data

## Examples

``` r
library(ccInterp)
library(ggplot2)

# make some random data
randomMinutes <- rnorm(10000, mean = 60, sd = 100) # create 1000 random intervals
randomMinutes <- randomMinutes[randomMinutes > 30]  # cull short or negative intervals
randomMinutes <- as.POSIXct(cumsum(randomMinutes)*60, origin="2021-01-01")
# build a data frame of times and values
df <- data.frame(Time = randomMinutes,
               # add a row of random numbers
               data = cumsum(rnorm(length(randomMinutes), mean = 0, sd = 10))
)

# change to hourly
hourlydf <- changeInterval(df, Interval = "Hourly", option="inst", offset = 30)

gaps <- GapList(df, 360) # 6 hour gaps
blocks <- blockList(gaps, df)
data <- processEMD(hourlydf, blocks)
#> Filtering: 2021-01-01 10:30:35.929765 to: 2021-01-06 16:31:23.332322
#> Filtering: 2021-01-06 23:41:05.201382 to: 2021-01-25 17:17:11.79825
#> Filtering: 2021-01-25 23:32:59.999271 to: 2021-02-11 00:05:54.029725
#> Filtering: 2021-02-11 06:24:18.729022 to: 2021-05-04 00:58:06.044296
#> Filtering: 2021-05-04 06:59:52.380911 to: 2021-06-04 15:27:00.800423
#> Filtering: 2021-06-04 21:29:19.367741 to: 2021-06-17 05:51:41.58673
#> Filtering: 2021-06-17 11:57:46.966625 to: 2021-08-12 11:06:25.119259
#> Filtering: 2021-08-12 18:16:36.806788 to: 2021-08-23 04:56:43.855482
#> Filtering: 2021-08-23 11:00:13.552142 to: 2021-09-20 15:41:25.836653
#> Filtering: 2021-09-20 21:50:43.864732 to: 2021-11-16 19:44:03.43674
#> Filtering: 2021-11-17 01:52:19.401139 to: 2021-11-27 02:19:47.659374
#> Filtering: 2021-11-27 08:25:48.236269 to: 2021-11-29 12:04:26.184413
#> Filtering: 2021-11-29 18:28:01.181033 to: 2022-01-11 11:21:56.559392
#> Filtering: 2022-01-11 17:56:35.606101 to: 2022-01-25 13:51:10.576632
#> Filtering: 2022-01-25 20:06:05.197047 to: 2022-04-08 07:22:15.866974
#> Filtering: 2022-04-08 13:43:16.551787 to: 2022-04-23 14:20:43.914921
#> Filtering: 2022-04-23 20:47:29.525963 to: 2022-05-14 00:49:43.399471
#> Filtering: 2022-05-14 07:43:51.149189 to: 2022-06-01 09:16:29.483202
plot(df, col="grey")
lines(data$time, data$a)
lines(data$time, data$b, col="blue")
lines(data$time, data$c, col="red")
```
