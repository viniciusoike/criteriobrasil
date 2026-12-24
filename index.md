# criteriobrasil

`criteriobrasil` provides tidy tables from the Brazilian Economic
Classification Criterion (CCEB, or Critério Brasil), published by ABEP,
and functions to apply them to survey data. The tables cover the scoring
rules, class cutoffs, income estimates, and class distributions of
editions published between 2003 and 2026. Not every table covers every
edition, and
[`cceb_list_tables()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_list_tables.md)
shows which ones each table has.

The package is **experimental**. The function API and column layout may
still change.

## Installation

Install the package from R-universe:

``` r

install.packages(
  "criteriobrasil",
  repos = c("https://viniciusoike.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install it from GitHub:

``` r

remotes::install_github("viniciusoike/criteriobrasil")
```

## Functions

| Function | Use |
|:---|:---|
| [`cceb_list_tables()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_list_tables.md) | List the tables and the editions of each one |
| [`cceb_get()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_get.md) | Download a table |
| [`cceb_edition_for()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_edition_for.md) | Find the edition in force on a date |
| [`cceb_classify()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_classify.md) | Score and classify the households of a survey |
| [`cceb_score_table()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_score_table.md) | Show the points, cutoffs, and class distribution of an edition as `gt` tables (requires `gt` 0.10.0 or later) |
| [`deflate_brl()`](https://viniciusoike.github.io/criteriobrasil/reference/deflate_brl.md) | Deflate amounts in reais by the IPCA |

[`cceb_list_tables()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_list_tables.md)
and
[`deflate_brl()`](https://viniciusoike.github.io/criteriobrasil/reference/deflate_brl.md)
work offline. The other functions download the tables they need once per
R session.

## Examples

### Get a table

The package provides five tables: `editions`, `points`, `cutoffs`,
`income`, and `distribution`.

``` r

library(criteriobrasil)

# Class cutoffs of the 2026 edition
cceb_get("cutoffs", edition = 2026)

# Mean income by class in every edition that publishes it
cceb_get("income", edition = "all")
```

### Classify households

[`cceb_classify()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_classify.md)
takes one row per household and a mapping from the items of the edition
to the columns of the survey.

``` r

survey <- data.frame(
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
result[c("cceb_score", "cceb_class")]
#>   cceb_score cceb_class
#> 1         37         C2
#> 2         80          A
```

The points decide the class, and income plays no part. The items change
between editions, and `cceb_get("points", edition = 2026)` lists those
of 2026.

### Compare income at constant prices

``` r

# Mean income by class in 2023, at average 2025 prices
income <- cceb_get("income", edition = 2024)
deflate_brl(income$income_mean, from = income$income_ref_year, to = 2025)
```

### Choose an edition

The income in an edition refers to an earlier year, so the edition in
force on a date is not the one with that year’s income.

``` r

# Edition in force on 1 October 2023
cceb_edition_for(as.Date("2023-10-01"))
#> [1] 2022
```

The vignette [Which edition should I
use?](https://viniciusoike.github.io/criteriobrasil/articles/which-edition.html)
explains how to choose an edition for a survey or an income figure.

## Data workflow

The source and build workflow in `data-raw/` downloads the ABEP PDFs
without versioning them, records their hashes in a manifest, extracts
each CCEB regime, validates the tables, and prepares the release assets:

1.  download the ABEP PDFs and update `manifest.csv`;
2.  extract each CCEB regime;
3.  validate table integrity and compare every result with a source
    fingerprint;
4.  write the internal table registry and prepare the `.rds` release
    assets.

Each package version downloads the tables from a fixed GitHub release
tag. The package itself contains only the table registry and the monthly
IPCA series that
[`deflate_brl()`](https://viniciusoike.github.io/criteriobrasil/reference/deflate_brl.md)
uses.

Downloaded PDFs are ignored by Git and are never committed to the
package.
