if(1==0)
{
library(dplyr)
WMIP_Extract <- function (WMIPID, START, param = "level", datasource = "AT",
                          END = format(Sys.Date() + 1, "%Y%m%d"),
                          type = "mean", interval = "hour", report = "start", httpTimeout = 30) {

  stopifnot("type must be max, min, mean, end, tot, cum, inst, point" =
              type %in% c( "max", "min", "mean", "end", "tot", "cum", "inst", "point" ) )

  stopifnot("interval must be year, month, day, hour, minute, second" =
              interval %in% c( "year", "month", "day", "hour", "minute", "second" ) )

  stopifnot("report must be start or end" =
              report %in% c( "start", "end") )

  param <- dplyr::case_when(
    param == "level" ~ "varfrom=100.00&varto=100.00",
    param == "discharge" ~ "varfrom=100.00&varto=140.00",
    param == "preservedQ" ~ "varfrom=140.00&varto=140.00",
    param == "rainfall" ~ "varfrom=10.00&varto=10.00",
    param == "temperature" ~ "varfrom=2080.00&varto=2080.00",
    param == "conductivity" ~ "varfrom=2010.00&varto=2010.00",
    param == "pH" ~ "varfrom=2100.00&varto=2100.00",
    param == "turbidity" ~ "varfrom=2030.00&varto=2030.00"
  )

  WMIP_URL <- paste("https://water-monitoring.information.qld.gov.au/cgi/webservice.pl?function=get_ts_traces&site_list=",
                    WMIPID, "&datasource=", datasource, "&",
                    param, "&start_time=", START, "&end_time=",
                    END, "&data_type=",type,"&interval=",interval,
                    "&report_time=",report,"&multiplier=1", sep = "")


  #jsondata$content

  jsondata <- tryCatch(
    {
      httr::GET(url = WMIP_URL, timeout = httpTimeout)
    },
    error = function(e){
      message("Error:")
      print(e)
      return(NULL)
    },
    finally = {

    }
  )



  if ( is.null(jsondata) ) {

    WMIPData <- tibble::tibble("site" = WMIPID,
                               "varname" = param,
                               "var" = "error",
                               "time" = NA,
                               "value" = NA,
                               "quality" = NA,
    )
    return(WMIPData)

  }

  if(jsondata$status_code != 200) {
    message(paste("Bad status code:", jsondata$status_code ) )
    WMIPData <- tibble::tibble("site" = WMIPID,
                               "varname" = param,
                               "var" = "error",
                               "time" = NA,
                               "value" = NA,
                               "quality" = NA,
    )
    return(WMIPData)
  }

  jsonout <- jsonlite::fromJSON(jsondata$content %>% rawToChar)

  WMIPData <- tibble::tibble("site" = WMIPID,
                             "varname" = jsonout$return$traces$varto_details$name,
                             "var" = jsonout$return$traces$varto_details$variable,
                             "time" = jsonout$return$traces$trace[[1]]$t  %>% format(scientific = FALSE) %>% as.POSIXct(format="%Y%m%d%H%M%S", tz="Etc/GMT-10"),
                             "value" = jsonout$return$traces$trace[[1]]$v,
                             "quality" = jsonout$return$traces$trace[[1]]$q,
  )

  WMIPData <- WMIPData %>% mutate(value = as.numeric(value),
                                  quality = as.numeric(quality),
                                  value = ifelse(quality > 150, NA, value)
                                  )


  return(WMIPData)
}

if(1==0)
{
  # orc result =  3.529267
  # orc 3.53 equals rougly 125 cumecs
  # orc modelled discharge equals 274 cumecs

  plot(influxlevel$value_Level)

  library(ccInterp)
  library(rhydro)
  influxlevel <- getTSDB(client, "1240062", var = "Level")
  influxQ <- getTSDB(client, "1240062", var = "Discharge")
  influxQ <- influxQ[[1]]

  influxlevel <- influxlevel[[1]]
  influxlevel$Q <- approx(influxQ$time , influxQ$value_Discharge , influxlevel$time )$y

  plot(influxlevel$value_Level, influxlevel$Q, log="xy")
  abline(v = 3.529, col = "red", lwd = 2, lty = "dashed")
  abline(h = 125, col = "red", lwd = 2, lty = "dashed")

  plot(influxlevel$value_Level, influxlevel$Q, log="xy")
  abline(v = 4.1, col = "blue", lwd = 2, lty = "dashed")
  abline(h = 274, col = "blue", lwd = 2, lty = "dashed")


  influxlevel_hrly <- influxlevel %>% dplyr::select(c(time, value_Level, QC_Level)) %>%
    changeInterval(Interval = "Hourly")
  names(influxlevel_hrly) <- c("time","value","QC")
  #plot(influxlevel_hrly$Date, influxlevel_hrly$FMean)
  ht_data <- influxlevel_hrly
}else if(usemodelled == TRUE){
    Q_data <- read.csv("BM_RC2023_HydroOnly_Oct2026.csv")
    Q_data$Date <- as.Date(Q_data$Date, format = "%d/%m/%Y")

    Q_data_hrly <- spinterpConvert(Q_data$Date %>% as.numeric,
                                   Q_data$X136014A)
    plot(Q_data_hrly)

    f.D <- approxfun(Q_data$Date %>% as.numeric, Q_data$X136014A, method = "constant")

    plot(Q_data$Date %>% as.numeric, Q_data$X136014A, ylim = c(0, 1200), xlim = c(8080,8140) )

    ts <- seq(Q_data$Date[1] %>% as.numeric(), Q_data$Date[length(Q_data$Date)] %>% as.numeric, by = (1 / 24))
    lines(ts, f.D(ts), ylim = c(0, 450))
    lines(Q_data_hrly$Date, Q_data_hrly$Data, col = "red")

    # arbitrarily chose log 2 to make it more like water level instead of discharge
    Q_data_hrly$logData <- log(Q_data_hrly$Data, 2)
    plot(Q_data_hrly$logData)

    names(influxlevel_hrly) <- c("time","value","QC")
    #plot(influxlevel_hrly$Date, influxlevel_hrly$FMean)
    ht_data <- Q_data_hrly %>% dplyr::select(Date, logData)
    names(ht_data) <- c("time","value")

    range(Q_data_hrly$Data)

}else{
  ht_data <- WMIP_Extract("116004C", START = 19000101, param = "level", datasource = "A")
}

ht_data_full <- ht_data
ht_data <- na.omit(ht_data)
ht_data <- ht_data[is.finite(ht_data$value),]
ht_data <- arrange(ht_data, value)

#ht_data %>% plot(value ~ (percentile), data = .)

#ht_data %>% plot(value ~ time, data = ., log = "y")

ht_data <- ht_data %>%
  mutate(index = row_number()) %>%
  mutate(percentile = index / nrow(.) * 100)# %>%
  #filter(value > 0)

#ht_data %>% plot(value ~ (percentile), data = .)


ht_data %>% plot(value ~ percentile, data = .)

# remove "baseflows" from stats
model <- lm(value ~ percentile, data = ht_data)

#View(ht_data)

abline(model)
ht_data$offset <- predict(model, ht_data)
ht_data$sign <- sign(ht_data$value - ht_data$offset)
library(data.table)
htgrouped <- group_split(ht_data, rleid(ht_data$sign))
ht_data <- htgrouped[-1]

ht_data <- rbindlist(ht_data)
ht_data %>% plot(value ~ (percentile), data = ., log="xy")

# lookup function for percentile/value
f.pc <- approxfun(ht_data$percentile, ht_data$value)

dy <- seq(0,100) %>% f.pc() %>% diff
logdy <- log(dy)
f.pc_deriv <- approxfun(seq(1,100), logdy)

plot(seq(1,100), dy, log="y")

plot(seq(1,100), logdy)
min(na.omit(dy))

# percentile of the minimum slope
y1 <- min(logdy[is.finite(logdy)])
x1 <- which(logdy == y1) %>% mean

#exp(y1)

# ht
x2 <- 97
f.pc(x2)
y2 <- f.pc_deriv(x2)

slope <- data.frame(x = c(x1,x2),
           y = c(y1,y2))

points(x1,y1, col="red")
points(x2,y2, col="red")

model <- lm(y ~ x, slope)
#exp(slope$y)

newpoints <- predict(model, data.frame(x=seq(1,100)))
lines(seq(1,100), newpoints)

# predictd "bank full"
newx <- c(97,98,99,100)
newy <- predict(model, data.frame(x=newx))

# plot logged new y values
points(newx, newy, col="red")

# un-log
newy <- exp(newy)

plot(seq(1,100), dy, log="y")
points(newx, newy, col="red")

# recumulate
newy <- cumsum(newy)+f.pc(x2-1)

ht_data %>% plot(value ~ percentile, data = ., log = "y", type = "l")
lines(newx, newy, col="red")

# it's the last one in this sequence of newy
print(newy)

2^newy

}

