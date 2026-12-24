# Find the CCEB edition in force on a date

Returns the edition in force on each date, which is the last edition
whose effective date is on or before that date.

## Usage

``` r
cceb_edition_for(date)
```

## Arguments

- date:

  A `Date` vector.

## Value

An unnamed integer vector of edition identifiers, with the same length
and order as `date`. Missing dates return `NA` without a warning.

## Details

The edition in force on a date is not the edition whose income data
describe that year. For example, the 2024 edition publishes income data
for 2023. Use `cceb_get("editions", edition = "all")` to compare
effective dates and reference years.

Not every table covers every edition. The 2015 edition, for example, has
no income table, so `cceb_get("income", edition = 2015)` is an error.
See
[`cceb_list_tables()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_list_tables.md)
for the editions of each table.
[`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md)
takes one edition at a time.

Dates before the first edition return `NA` with a warning of class
`criteriobrasil_date_before_first_edition`. Dates after the last
effective date return the latest edition.

The effective dates of some editions are inferred because the source
does not state them. These editions are returned with a message of class
`criteriobrasil_inferred_effective_date`. For the editions of 2003 and
2008 to 2010, the source gives only the year, and the table uses 1
January.

The effective dates come from the `"editions"` table, which
[`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md)
downloads once per R session.

## See also

[`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md)
to download the tables of an edition.

## Examples

``` r
if (FALSE) { # interactive()
cceb_edition_for(as.Date(c("2024-06-26", "2024-06-27")))

# Income table in force on a given date
cceb_get("income", edition = cceb_edition_for(as.Date("2010-06-15")))
}
```
