# List available CCEB tables

Lists the clean tables published by `criteriobrasil`, with a short
description and the CCEB editions available in each table. This function
uses the registry bundled with the package and does not require an
internet connection.

## Usage

``` r
cceb_list_tables()
```

## Value

A tibble with one row per table and columns `table`, `description`, and
`editions`. `editions` is a list-column of integer vectors.

## Examples

``` r
cceb_list_tables()
#> # A tibble: 5 × 3
#>   table        description                                              editions
#>   <chr>        <chr>                                                    <list>  
#> 1 editions     Edition dates, sources, regimes, and methodological not… <int>   
#> 2 points       Points assigned to each questionnaire response           <int>   
#> 3 cutoffs      Point ranges used to assign economic classes             <int>   
#> 4 income       Published mean income estimates by economic class        <int>   
#> 5 distribution Published class shares by geography                      <int>   
```
