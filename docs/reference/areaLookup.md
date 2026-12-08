# Calculate cross sectional area for a a range of heights

Applies calcArea at intervals to produce a lookup table

## Usage

``` r
areaLookup(xs, interval = 0.1, window = c(0, 0))
```

## Arguments

- xs:

  dataframe, with columns "chain" and "rl".

- interval:

  Numeric for the interval between height steps

- window:

  vector with a length of 2 with the minimum and maximum values

## Value

dataframe of height and area

## Examples

``` r
xs <- data.frame(chain = c(1,2,3,4,5,6,7),
    rl = c(10,9,7,4,8,9,11)
)
# default
areaLookup(xs)
# specify window
areaLookup(xs, window = c(7,9))
# 1m interval
areaLookup(xs, interval = 1)
```
