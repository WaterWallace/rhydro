# Calculate Cross sectional area for a particular height

Interpolates, trims cross section, then applies trapz()

## Usage

``` r
calcArea(xscalc, ght)
```

## Arguments

- xscalc:

  dataframe, with columns "chain" and "rl".

- ght:

  Numeric

## Value

value

## Examples

``` r
xs <- data.frame(chain = c(1,2,3,4,5,6,7),
    rl = c(10,9,7,4,8,9,11)
)
calcArea(xs, 1)
#> [1] 0
calcArea(xs, 8)
#> [1] 4.75
calcArea(xs, 11)
#> [1] 18.5
calcArea(xs, 20)
#> [1] 72.5
```
