# Get a CCEB table

Downloads a clean CCEB table from the package's GitHub release assets.
Repeated requests for the same table in one R session use an in-memory
copy.

## Usage

``` r
cceb_get(table = "distribution", edition = NULL)
```

## Arguments

- table:

  Character scalar. One of `"editions"`, `"points"`, `"cutoffs"`,
  `"income"`, `"distribution"`, or `"all"`. The default is
  `"distribution"`.

- edition:

  `NULL`, a whole-number CCEB edition identifier, or `"all"`. `NULL`
  selects the latest edition available for each requested table.

## Value

A tibble for one table. When `table = "all"`, a named list of five
tibbles in the order returned by
[`cceb_list_tables()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_list_tables.md).

## Details

`edition` identifies a published CCEB edition, not necessarily the year
of the underlying survey or income estimate. Use `table = "editions"` to
inspect effective dates and reference years.

The function returns the released data without renaming, reordering, or
transforming columns. It only filters rows by `edition_id`.

The 2013 and 2014 editions publish fewer classes for income and
distribution than for the cutoffs. Income combines A1 and A2 as A, and
both tables combine D and E as DE.
[`cceb_classify()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_classify.md)
shows how to combine them in a survey.

## Examples

``` r
if (FALSE) { # interactive()
cceb_get()
cceb_get("income", edition = 2024)
cceb_get("points", edition = "all")
}
```
