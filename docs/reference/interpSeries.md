# Interpolates for xy coordinates

To interpolate values (xaxis) at a location (yaxis), in a series of
data.

## Usage

``` r
interpSeries(series, location)
```

## Arguments

- series:

  A dataframe, with x,y coordinates

- location:

  Numeric, location along the line (y-axis) of which to interpolate on
  the x-axis

## Value

dataframe

## Examples

``` r
xs <- data.frame(chain = c(1,2,3,4,5,6,7),
    rl = c(10,9,7,4,8,9,11)
)
# Interpolate the cross section at an RL of 8.5
interpSeries(xs, 8.5)
#>   chain   rl
#> 1  1.00 10.0
#> 2  2.00  9.0
#> 8  2.25  8.5
#> 3  3.00  7.0
#> 4  4.00  4.0
#> 5  5.00  8.0
#> 9  5.50  8.5
#> 6  6.00  9.0
#> 7  7.00 11.0
```
