if(1==0)
{
library(dplyr)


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

