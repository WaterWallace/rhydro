# Calculate cross sectional area for a a range of periods

Applies a rating table to height data for a time period If the phased
box is set to true, the result is based on a time factor between the
current rating table and the next rating table.

## Usage

``` r
PhasedLoginterp(RatePer, points, stagedf, offsets = NULL, invert = FALSE)
```

## Arguments

- RatePer:

  *dataframe*, with columns *PeriodStart*, *End*, *Phased*, *TableNum*

  - *PeriodStart* Posixct, start time of the rating period"

  - *TableNum* String, the section ID number to be applied for this time

  - *Phased* Boolean, TRUE of FALSE

- points:

  list, of dataframes, including *from*, *to*, *ratingID*, *QC*

  - *from* Numeric, Reference value, i.e. height

  - *to* Numeric, Lookup value, i.e. discharge

  - *ratingID* String, ID of rating curve, i.e. "1", "Interim",
    "Debris1"

  - *QC* Integer, Quality code

- stagedf:

  dataframe, with columns for a *timestamp* and a *height*

  - *timestamp* posixct, Reference value, i.e. height

  - *height* Numeric, Lookup value, i.e. discharge

  - *QC* Integer, Quality code

- offsets:

  *(optional)* dataframe, with columns "PeriodStart", "TableNum",
  "logOffset"

  - *TableNum* String, the section ID of the cross section

  - *logOffset* Numeric, logOffset of this rating table, If zero, offset
    will be calculated

- invert:

  Boolean, if TRUE will invert the rating table so it calculates the
  input from the output

## Value

Vector of log interpolated data as read from the rating table, same
timestep as the input height.

## Details

The input parameters *RatePer*, *offsets*, *points*, are retrieved as a
list from an influx database retrieval script.

## Examples

``` r
#prepared exaple
data(tinana)
out <- PhasedLoginterp(rating$Periods, rating$XS, level, rating$Offsets)
head(out)
#>   level.Value Value QC
#> 1       0.905     0 20
#> 2       0.884     0 20
#> 3       0.906     0 20
#> 4       0.895     0 20
#> 5       0.897     0 20
#> 6       0.893     0 20
plot(level$level.ts, out$Value+0.001, log="y")


#Randomly generated example
library(dplyr)
set.seed(10)
#  random timeseries generator
maxht <- 5
ts <- ccInterp::StevesCoolRandomTS(maxht)
#> [1] 1.630061
ts <- ts %>% dplyr::select(Time, Signal)

tmin <- ts$Time[1]
tmax <- ts$Time[nrow(ts)]

numperiods <- 6
periods <- data.frame(
  PeriodStart = seq(tmin, tmax, length=numperiods),
  TableNum = runif(numperiods, 1, 2*numperiods) %>% round %>% paste,
  Phased =  runif(numperiods, 0,1) %>% round %>% as.logical
)

plot(periods$PeriodStart, periods$TableNum, type = "s")


numTables <- unique(periods$TableNum) %>% length()
ratings <- list()
for(rating in 1:numTables)
{

  hts <- seq ( log(runif(1, 0.01, 0.1) ), log(max(ts$Signal)), length= 10 )
  hts <- exp(hts)

 ratingID <- unique(periods$TableNum)[rating]
 ratings[[ratingID]] <- data.frame(from = round(hts,3),
                                 to = round(hts^(runif(1, 2.5, 3.5)), 3),
                                 ratingID = ratingID,
                                 QC = 10 )
}

offsets <- data.frame(
TableNum = unique(periods$TableNum),
  logOffset = do.call(rbind,
  lapply(ratings,
  function(rating){
   rating <- rating[rating$to > 0,]
   min(rating$from) - 0.02
  })))

#calculate discharge with PhasedLoginterp()
ts <- cbind(ts, PhasedLoginterp(periods, ratings, ts, offsets))

par(mar = c(5, 4, 4, 4) + 0.3)  #  Leave space for z axis
plot(Signal ~ Time, data = ts, type="l", col="darkgreen")
par(new = TRUE)
plot(ts$Time, ts$Value, type = "l", axes = FALSE, bty = "n", xlab = "", ylab = "", col="maroon")
axis(side=4, at = pretty(range(ts$Value)))
mtext("Value", side=4, line=3)

```
