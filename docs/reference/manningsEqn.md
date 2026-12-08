# Applies Mannings equation across a range of heights

Adds discharge to a discharge summary

## Usage

``` r
manningsEqn(xssummary, slope = 0.0015, n = 0.05)
```

## Arguments

- xssummary:

  datamframe, output from xsSummary()

- slope:

  numeric, flood slope of river

- n:

  numeric, roughness coefficient of river

## Value

dataframe of xs summary with added discharge

## Examples

``` r
xs <- data.frame(chain = c(0,20,30,40,50,60,70),
    rl = c(10,9,7,4,8,9,11)
)
summary <- xsSummary(xs, by = 1)
manningsEqn(summary, n=0.05, s=0.0015)
#>   Stage    Area W.Perim H.Rad         q
#> 2     5   2.917   6.173 0.473   1.37168
#> 3     6  11.667  12.345 0.945   8.70274
#> 4     7  26.250  18.518 1.418  25.66389
#> 5     8  47.500  26.310 1.805  54.54489
#> 6     9  80.000  41.459 1.930  96.05880
#> 7    10 132.500  66.583 1.990 162.37789
#> 8    11 200.000  71.682 2.790 307.02595
```
