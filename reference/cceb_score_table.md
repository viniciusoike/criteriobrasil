# Show the scoring rules of a CCEB edition

Builds presentation tables, in Portuguese, with the points, class
cutoffs, and class distribution published in one edition.

## Usage

``` r
cceb_score_table(edition)
```

## Arguments

- edition:

  A whole-number CCEB edition identifier. Required.

## Value

A `gt_group` with four tables, in this order.

1.  Points of each item by quantity.

2.  Points of each education level of the householder.

3.  Range of points of each class.

4.  Class distribution, in percent, for Brazil and for the nine
    metropolitan regions ("9 RMs"), where the edition publishes them.

## Details

Requires the `gt` package. Use
[`gt::grp_pull()`](https://gt.rstudio.com/reference/grp_pull.html) to
extract one table and
[`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html) to save
the group.

The points add up to the score of a household, and the score decides its
class. Income plays no part in the score. Classes are not comparable
across regimes. The editions of 2003, 2008 to 2014, 2015 to 2024, and
2026 use different items, points, and cutoffs.

The footer of the last table gives the source and the effective date of
the edition, or only the year when the edition is dated 1 January. The
date is marked "data inferida" when the source does not state it.

The tables show label text. For the item and level slugs, use
`cceb_get("points", edition = ...)`.

## See also

[`cceb_classify()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_classify.md)
to apply these rules to a survey, including how it treats missing
values.

## Examples

``` r
if (FALSE) { # interactive()
cceb_score_table(2026)

# Only the class cutoffs
gt::grp_pull(cceb_score_table(2026), 3)
}
```
