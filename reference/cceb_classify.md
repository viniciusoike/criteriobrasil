# Classify the households of a survey

Adds the CCEB score and economic class of each household to a survey.
The unit is the household, so `data` must have one row per household.

## Usage

``` r
cceb_classify(data, mapping, edition)
```

## Arguments

- data:

  A data frame with one row per household and no columns named
  `cceb_score` or `cceb_class`.

- mapping:

  A named character vector that links every item of the edition to a
  different column. Names are item slugs and values are column names in
  `data`, as in `c(bathrooms = "v0211")`.

- edition:

  A whole-number CCEB edition identifier. Required.

## Value

`data` with two more columns.

- `cceb_score`: integer, the sum of the points of all items.

- `cceb_class`: factor whose levels are all the classes of the edition,
  from highest to lowest.

## Details

Points decide the class. Income is not an input, and mapping it is an
error.

`cceb_get("points", edition = ...)` lists the items of an edition in the
column `variable`. The column `block` tells which values each item
takes.

- `count_item`: how many the household has, as non-negative whole
  numbers. Values above 4 earn the points of 4. Recode codes such as 9
  or 99 for "not informed" to `NA` first.

- `binary_item` and `public_service`: `TRUE`/`FALSE` or 1/0. Other
  codings, such as 1 for yes and 2 for no, are errors. Recode them
  first.

- `education`: the slugs in the column `level`, as character or factor.

The same item can change block between editions. For example,
`washing_machine` is a count in 2024 and binary in 2026. A 0/1 column
that only says whether the household has the item is not a count. The
function cannot detect it, and households with two or more would score
too low.

A household with a missing value (`NA`, `NaN`, or a missing code
declared by `haven::labelled_spss()`) in any item gets `NA` in both
columns. The function then gives a warning of class
`criteriobrasil_missing_items` with the number of households and the
items.

Counts of 8 or more are scored as published, with a warning of class
`criteriobrasil_large_counts`, because they are often codes for missing
answers.

A score outside every published cutoff is kept, and its class is `NA`.
The function then gives a warning of class
`criteriobrasil_score_outside_cutoffs`. This happens to score 0 in the
2018 edition, whose lowest class starts at 1 point.

In the 2013 and 2014 editions, the published income has the classes A
and DE, while the cutoffs have A1, A2, D, and E. Combine the classes
before you join the two, or the join drops those households. With
`class <- result$cceb_class`:

    levels(class)[levels(class) %in% c("A1", "A2")] <- "A"
    levels(class)[levels(class) %in% c("D", "E")] <- "DE"

The published distribution of these editions keeps A1 and A2 and
combines only D and E, so skip the first line to join it.

Classes are not comparable across regimes. The editions of 2003, 2008 to
2014, 2015 to 2024, and 2026 use different items, points, and cutoffs.

## See also

[`cceb_score_table()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_score_table.md)
to see the points and cutoffs of an edition, and
[`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md)
to download them.

## Examples

``` r
if (FALSE) { # interactive()
survey <- data.frame(
  household = c("a", "b"),
  n_bathrooms = c(1, 3),
  n_cars = c(0, 2),
  n_fridges = c(1, 1),
  n_computers = c(0, 2),
  has_dishwasher = c(FALSE, TRUE),
  has_washer = c(FALSE, TRUE),
  has_microwave = c(TRUE, TRUE),
  has_piped_water = c(TRUE, TRUE),
  has_domestic_worker = c(FALSE, FALSE),
  education = c("incomplete_high_school", "higher_education_degree")
)

mapping <- c(
  bathrooms = "n_bathrooms",
  automobiles = "n_cars",
  refrigerators = "n_fridges",
  personal_computers = "n_computers",
  dishwasher = "has_dishwasher",
  washing_machine = "has_washer",
  microwave = "has_microwave",
  piped_water = "has_piped_water",
  domestic_service = "has_domestic_worker",
  householder_education = "education"
)

result <- cceb_classify(survey, mapping, edition = 2026)
result[c("household", "cceb_score", "cceb_class")]

# Item slugs and education levels of the edition
cceb_get("points", edition = 2026)
}
```
