# Apply ceemdan to a data set

    Applies ceemdan and merges similar period imfs,
    also calculates periods, amplitudes of each imfs

## Usage

``` r
ceemdanFilter(time, data, output = 0, method = "ceemdan", d1 = 16, d2 = 25)
```

## Arguments

- time:

  Vector, POSIXct time, must be even intervals, i.e. hourly

- data:

  Numeric, noisy or cyclical data to be filtered/decomposed

- output:

  0, 1, 2 or 3 0 = Output all below as a list 1 = Output the grouped
  imfs, groupled by d1 and d2 2 = Output period and amplitude of each
  imf 3 = Ouptut each imf

- method:

  "emd" or "ceemdan"

- d1:

  Numeric, hours to filter below

- d2:

  Numeric, hours to filter above

## Value

list or dataframe (depending on "output") either the entire list of all
parameters

## Examples

``` r
library(ccInterp)
#> Loading required package: dplyr
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
#> Loading required package: zoo
#> Warning: package 'zoo' was built under R version 4.5.3
#> 
#> Attaching package: 'zoo'
#> The following objects are masked from 'package:base':
#> 
#>     as.Date, as.Date.numeric
#> Loading required package: pracma
#> Loading required package: schumaker
#> Loading required package: matrixStats
#> 
#> Attaching package: 'matrixStats'
#> The following object is masked from 'package:dplyr':
#> 
#>     count
#> Loading required package: signal
#> Warning: package 'signal' was built under R version 4.5.3
#> 
#> Attaching package: 'signal'
#> The following objects are masked from 'package:pracma':
#> 
#>     conv, ifft, interp1, pchip, polyval, roots
#> The following object is masked from 'package:dplyr':
#> 
#>     filter
#> The following objects are masked from 'package:stats':
#> 
#>     filter, poly
#> Loading required package: lubridate
#> 
#> Attaching package: 'lubridate'
#> The following objects are masked from 'package:base':
#> 
#>     date, intersect, setdiff, union
#> Warning: replacing previous import 'dplyr::count' by 'matrixStats::count' when loading 'ccInterp'
#> Warning: replacing previous import 'pracma::pchip' by 'signal::pchip' when loading 'ccInterp'
#> Warning: replacing previous import 'pracma::polyval' by 'signal::polyval' when loading 'ccInterp'
#> Warning: replacing previous import 'pracma::interp1' by 'signal::interp1' when loading 'ccInterp'
#> Warning: replacing previous import 'pracma::ifft' by 'signal::ifft' when loading 'ccInterp'
#> Warning: replacing previous import 'pracma::conv' by 'signal::conv' when loading 'ccInterp'
#> Warning: replacing previous import 'pracma::roots' by 'signal::roots' when loading 'ccInterp'
#> Warning: replacing previous import 'dplyr::filter' by 'signal::filter' when loading 'ccInterp'
#> Warning: replacing previous import 'dplyr::lag' by 'stats::lag' when loading 'ccInterp'
#> Warning: replacing previous import 'signal::poly' by 'stats::poly' when loading 'ccInterp'
#> Warning: replacing previous import 'signal::filter' by 'stats::filter' when loading 'ccInterp'
library(ggplot2)
library(reshape2)
#library(ggpubr)

# make some random data
randomMinutes <- rnorm(10000, mean = 60, sd = 30) # create 1000 random intervals
randomMinutes[randomMinutes < 1] <- 1 # set less than 1 minute to 1
randomMinutes <- as.POSIXct(cumsum(randomMinutes)*60, origin="2021-01-01")
# build a data frame of times and values
df <- data.frame(Time = randomMinutes,
               data = cumsum(rnorm(10000, mean = 0, sd = 10))   # add a row of random numbers
)
# add some noise
t <- as.numeric(df$Time)/60/60/24 # time in days
inputnoise <- 100 * sin( (12+(25/60)) * 2*pi * t) + # 12 hour frequency, amplitude 2
20 * sin( 2*(12+(25/60)) * 2*pi * t) + # 24 hour frequency, amplitude 1
50 * sin( ( 1/28 ) * 2*pi * t) + # monthly frequency, amplitude 0.2
10 * sin( ( 1/365 ) * 2*pi * t) # yearly frequency, amplitude 0.1
inputdata <- df
inputdata <- cbind(inputdata, inputnoise)
df$data <- df$data + inputnoise

# change to hourly
hourlydf <- changeInterval(df, Interval = "Hourly", option="inst", offset = 30)
# plot raw data
rawPlot <- ggplot(hourlydf, aes(x=Date))+
  geom_line(aes(y = Inst), color = "black")

# filter out above and below 16 to 25 hours
emdFilteredShort <- ceemdanFilter(hourlydf$Date, hourlydf$Inst,  output = 1, d1=16, d2=25)
emdFilteredShortMelt <- melt(emdFilteredShort, id="time")
names(emdFilteredShortMelt)[2] <- "Frequency"
emdFilteredPlotShort <- ggplot(emdFilteredShortMelt, aes(x=time, y=value, colour=Frequency)) +
  geom_line()

# filter out above and below 1000 to 3000 hours
emdFilteredLong <- ceemdanFilter(hourlydf$Date, hourlydf$Inst, output = 1, d1=360, d2=1500)
emdFilteredLongMelt <- melt(emdFilteredLong, id="time")
names(emdFilteredLongMelt)[2] <- "Frequency"
emdFilteredPlotLong <- ggplot(emdFilteredLongMelt, aes(x=time, y=value, colour=Frequency)) +
  geom_line()
RawAndAddedNoise <- ggplot(df, aes(x=Time, y=data)) +
  geom_line(colour="grey") +
  geom_line(data = inputdata, aes(x = Time, y = data),  colour="blue")

# output raw (added noise data), with the 16/25 ceemdan, and 360/1500 ceemdan
#ggarrange(rawPlot, emdFilteredPlotShort, emdFilteredPlotLong, nrow=3, ncol=1)

RawAndDenoised <- ggplot(inputdata, aes(x=Time, y=data)) +
  geom_line(colour="grey") +
  geom_line(data = emdFilteredLong, aes(x = time, y = above1500),  colour="red") +
  geom_line(data = emdFilteredShort, aes(x = time, y = above25),  colour="blue")

# output raw data, with the 1500 hour residual in red and 26 hour residual in blue
RawAndDenoised

# raw (added noise data), with raw input data (blue - no noise added), and ceemdan denoised (red)
rawPlot +
  geom_line(data = inputdata, aes(x = Time, y = data),  colour="blue") +
  geom_line(data = emdFilteredShort, aes(x = time, y = above25),  colour="red")
```
