# Calculate wetted perimeter for a particular height

Calculate wetted perimeter for a particular height

## Usage

``` r
wettedPerim(xs, level)
```

## Arguments

- xs:

  dataframe, with columns "chain" and "rl".

- level:

  Numeric

## Value

value

## Examples

``` r
xs <- data.frame(chain = c(1,2,3,4,5,6,7),
    rl = c(10,9,7,4,8,9,11)
)
wettedPerim(xs, 1)
#> [1] 0
wettedPerim(xs, 8)
#> [1] 8.403417
wettedPerim(xs, 11)
#> [1] 14.58595
wettedPerim(xs, 20)
#> [1] 14.58595
```
