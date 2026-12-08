# Rotate x,y,z coordinates around an axis

Rotate x,y,z coordinates around an axis

## Usage

``` r
xsAlignment(xs, rp = NULL, originRP, alignRP, angle = NULL, origin = NULL)
```

## Arguments

- xs:

  dataframe, columns required x, y, z, rpid (+optional meta) Where
  multiple lines for the same rpid exist i.e. closing a cross section,
  it gets the mean

- rp:

  data.frame, columns required x, y, z, rpid (+optional meta)

- originRP:

  string, name of primary reference point (that new xs is shifted to)

- alignRP:

  string, name of secondary reference point ( that determiens alignment
  angle )

- angle:

  float, override angle

- origin:

  vector, length 3, override origin, 1=x, 2=y, 3=z

## Value

dataframe, rotated

## Examples

``` r
# NOT RUN #
#DRL <- getXSSurvey(client, "1080025", bucket = "tsdata3")
#
data(DRLXS) # example site

head(DRL$RP)
#>                        time _measurement name rpid xsid        y        comment
#> 1 2024-03-12T01:50:00+00:00      1080025 XSDB  RP1   RP 1579.640        Mid Pit
#> 2 2024-03-12T01:50:00+00:00      1080025 XSDB  RP2   RP 1572.641    top hr post
#> 3 2024-03-12T01:50:00+00:00      1080025 XSDB  RP3   RP 1568.754 DSLowerPitPost
#>          x       z
#> 1 0.000000 15.2665
#> 2 1.381000 15.5195
#> 3 2.599682  9.9065
head(DRL$points[[2]])
#>                       _time _measurement name rpid   xsid      y        comment
#> 1 2024-03-12T01:50:00+00:00      1080025 XSDB  RP1 23DRL2 -6.154        Mid Pit
#> 2 2024-03-12T01:50:00+00:00      1080025 XSDB  RP2 23DRL2  0.822    top hr post
#> 3 2024-03-12T01:50:00+00:00      1080025 XSDB  RP3 23DRL2  4.794 DSLowerPitPost
#> 4 2024-03-12T01:50:00+00:00      1080025 XSDB      23DRL2 -6.154        Mid Pit
#> 5 2024-03-12T01:50:00+00:00      1080025 XSDB      23DRL2  1.422               
#> 6 2024-03-12T01:50:00+00:00      1080025 XSDB      23DRL2  2.536               
#>        x      z chainid
#> 1  2.061 -1.540        
#> 2  0.868 -1.300        
#> 3 -0.261 -6.900        
#> 4  2.061 -1.540      10
#> 5  0.830 -2.854     100
#> 6  1.166 -3.694     110

# align DRL points to RP's RP1 and RP2 for a specific cross section
aligned <- xsAlignment(DRL$points[[2]],
                       DRL$RP,
                       originRP = "RP1",
                       alignRP = "RP2")
#> [1] -178.5427

head(aligned)
#>          x        y       z                     _time _measurement name rpid
#> 1 0.000000 1579.640 15.2665 2024-03-12T01:50:00+00:00      1080025 XSDB  RP1
#> 2 1.370030 1572.696 15.5065 2024-03-12T01:50:00+00:00      1080025 XSDB  RP2
#> 3 2.599682 1568.754  9.9065 2024-03-12T01:50:00+00:00      1080025 XSDB  RP3
#> 4 0.000000 1579.640 15.2665 2024-03-12T01:50:00+00:00      1080025 XSDB     
#> 5 1.423277 1572.098 13.9525 2024-03-12T01:50:00+00:00      1080025 XSDB     
#> 6 1.115717 1570.975 13.1125 2024-03-12T01:50:00+00:00      1080025 XSDB     
#>     xsid        comment chainid
#> 1 23DRL2        Mid Pit        
#> 2 23DRL2    top hr post        
#> 3 23DRL2 DSLowerPitPost        
#> 4 23DRL2        Mid Pit      10
#> 5 23DRL2                    100
#> 6 23DRL2                    110

# align all cross sections
aligned <- lapply(DRL$points, xsAlignment,
                  rp = DRL$RP,
                  originRP = "RP1",
                  alignRP = "RP2")
#> [1] -9.094409
#> [1] -178.5427
```
