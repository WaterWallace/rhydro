# Logarithmic interpolation between points

Interpolates a set of points logarithmic ally Either sets its own log
offset based on inputs, or as determined When subtracting a logoffset
from the reference goes negative, NA will be returned for that range
i.e. reference 2,2.5, subtracting logOffset 2.1, results in -0.1, 0.4,
anything in the range of 2-2.5 is NA.

## Usage

``` r
logInterpolate(rating, num, logOffset = 0, base = 10)
```

## Arguments

- rating:

  dataframe, with columns for reference and a lookup value, qc for
  column 3 optional. i.e. a height reference, and a lookup area.

- num:

  Numeric or vector for desired values

- logOffset:

  Numeric to specify the log offset used. Leave as zero to set as the
  maximum value that the result is zero, i.e. one row less than the
  first positive value

## Value

dataframe of either *Value*, or *Value* and *QC*

## Examples

``` r
rating <- data.frame(level = c(2,2.5,4,6,10),
  discharge = c(0.1,10,100,1000,4000))

logInterpolate(rating, 2.4)
#>     value
#> 1 7.74428
logInterpolate(rating, c(2.4, 5.5, 9.5))
#>        value
#> 1    7.74428
#> 2  641.46937
#> 3 3515.39296
# A reference value that evaluates to zero or less when logOffset
# is subtracted will return NaN in that range.
# If numbers should be expected, the rating should be modified
# to at least be greater than the logOffset.
logInterpolate(rating, c(2.4, 5.5, 9.5), logOffset = 2.1)
#>       value
#> 1    0.0000
#> 2  644.4814
#> 3 3517.9863

# i.e. logInterpolate can now interpolate between 2.11 and 2.5m.
rating <- data.frame(level = c(2.11,2.5,4,6,10),
  discharge = c(0.001,10,100,1000,4000))

logInterpolate(rating, c(2.4, 5.5, 9.5), logOffset = 2.1)
#>       value
#> 1    4.8759
#> 2  644.4814
#> 3 3517.9863

plot(rating)
values <- pretty(range(rating$level), n=20)
lines(values,
 logInterpolate(rating,values)$value,
 col="red"
)


# interpolate quality code
rating$qc <- c(10,10,20,20,60)
logInterpolate(rating,c(1.9, 6.1, 9.5))
#>      value qc
#> 1    0.000 10
#> 2 1050.979 60
#> 3 3517.986 60
```
