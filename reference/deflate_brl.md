# Deflate amounts in reais by the IPCA

Converts amounts in reais from the prices of one period to the prices of
another, using the monthly IPCA index bundled with the package. It does
not require an internet connection.

## Usage

``` r
deflate_brl(x, from, to)
```

## Source

IBGE, SIDRA table 1737, variable 2266 (index, December 1993 = 100):
<https://sidra.ibge.gov.br/tabela/1737>.

## Arguments

- x:

  A numeric vector of amounts in reais.

- from, to:

  The periods of the original and of the target prices. Each is either a
  whole-number year or a `Date`, with length 1 or the length of `x`. A
  year stands for the mean index of its 12 months. A `Date` stands for
  the index of its month, whatever the day.

## Value

An unnamed, unrounded double vector with the length of `x`, equal to
`x * index(to) / index(from)`. Missing values in `x`, `from`, or `to`
return `NA` without a warning, and so do missing codes in `x` declared
by `haven::labelled_spss()`.

## Details

ABEP publishes a reference year for mean income, not a month. This
package anchors published income at the annual average of that year, so
use the `income_ref_year` column as `from`. Do not use the publication
or effective date of the edition, which is one to three years later. Use
a `Date` for amounts that refer to a single month.

The embedded series runs from 1994-07, when the real was introduced, to
2026-11. New months arrive with package releases. A month outside the
series is an error, and so is a year without all 12 months in it, such
as 1994.

## See also

[`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md)
to download the published income.

## Examples

``` r
# From average 2023 prices to December 2024 prices
deflate_brl(c(1000, 2500), from = 2023, to = as.Date("2024-12-01"))
#> [1] 1065.957 2664.893

if (FALSE) { # interactive()
# Published mean income at average 2025 prices
income <- cceb_get("income", edition = 2024)
deflate_brl(income$income_mean, from = income$income_ref_year, to = 2025)
}
```
