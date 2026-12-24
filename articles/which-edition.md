# Which edition should I use?

The right edition of the Brazilian Economic Classification Criterion
(CCEB) depends on what you want to do.

| To do this | Use this edition |
|:---|:---|
| Classify the households of a survey | The edition in force when the survey was in the field, if the survey asked all its items. Otherwise, the edition whose items the survey asked |
| Compare a sample with a published class distribution | The edition that published the distribution, also to score the sample |
| Find the mean income of the classes in a year | The edition whose `income_ref_year` is that year |
| Compare class shares over time | One edition to score the surveys of all years |

These rules are recommendations of this package, not of ABEP, which
publishes the criterion.

The last rule exists because classes are not comparable across regimes.
A regime is a group of editions with the same items and points. There
are four: 2003, 2008 to 2014, 2015 to 2024, and 2026. The `regime`
column of the `editions` table is coarser and puts 2003 together with
2008 to 2014. Within a regime, every edition gives a household the same
class, with one exception: the 2018 edition leaves a score of 0 without
a class.

A published distribution has its own geography and reference year.
Before you compare your sample with it, match the columns `geo_level`
and `ref_year` of `cceb_get("distribution")`, which can differ within
one edition.

## The edition in force is not the edition with that year’s income

Suppose a survey was in the field on 1 October 2023.
[`cceb_edition_for()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_edition_for.md)
takes a `Date` and returns the edition in force on it.

``` r

library(criteriobrasil)

cceb_edition_for(as.Date("2023-10-01"))
#> [1] 2022
```

Use that edition to classify the households, but not to look up the mean
income of 2023. Editions publish income for an earlier year.

``` r

editions <- cceb_get("editions", edition = "all")
income <- cceb_get("income", edition = "all")

income_years <- unique(income[c("edition_id", "income_ref_year", "concept")])
lookup <- merge(
  editions[c("edition_id", "effective_date")],
  income_years,
  all.x = TRUE
)
knitr::kable(lookup)
```

| edition_id | effective_date | income_ref_year | concept   |
|-----------:|:---------------|----------------:|:----------|
|       2003 | 2003-01-01     |            2000 | family    |
|       2008 | 2008-01-01     |            2005 | family    |
|       2009 | 2009-01-01     |            2006 | family    |
|       2009 | 2009-01-01     |            2007 | family    |
|       2010 | 2010-01-01     |            2008 | family    |
|       2011 | 2011-01-01     |            2009 | family    |
|       2012 | 2012-01-01     |            2010 | family    |
|       2013 | 2013-01-01     |            2011 | family    |
|       2014 | 2014-01-01     |            2012 | family    |
|       2015 | 2015-01-01     |              NA | NA        |
|       2016 | 2016-04-11     |            2014 | household |
|       2018 | 2018-04-16     |            2017 | household |
|       2019 | 2019-06-01     |            2018 | household |
|       2020 | 2020-09-01     |            2019 | household |
|       2021 | 2021-06-01     |            2020 | household |
|       2022 | 2022-06-01     |            2021 | household |
|       2024 | 2024-06-27     |            2023 | household |
|       2026 | 2026-02-05     |            2025 | household |

The 2022 edition carries income of 2021. Income of 2023 is in the 2024
edition, which was not yet in force during the survey.

Some cases need care. The 2009 edition publishes income for two years,
so filter it by `income_ref_year`. The 2015 edition has no income table,
and `cceb_get("income", edition = 2015)` is an error. Some years, such
as 2022, have no published income in any edition. The effective dates of
the 2011 and 2016 editions are inferred, as the column
`effective_date_source` of `editions` shows.

The 2013 and 2014 editions publish income for the classes A and DE, but
their cutoffs give A1, A2, D, and E. Combine the classes of your survey
before you join the two, or the join drops those households. `class`
stands for your `cceb_class` column.

``` r

class <- factor(c("A2", "B1", "E"), levels = c("A1", "A2", "B1", "D", "E"))
levels(class)[levels(class) %in% c("A1", "A2")] <- "A"
levels(class)[levels(class) %in% c("D", "E")] <- "DE"
class
#> [1] A  B1 DE
#> Levels: A B1 DE
```

The distribution of these editions keeps A1 and A2, so combine only D
and E to join it.

## Cutoffs are points, not income

A household earns points for what it has and for the education of the
householder. The sum of the points decides the class.

``` r

cutoffs <- cceb_get("cutoffs", edition = 2026)
knitr::kable(cutoffs[c("class", "points_min", "points_max")])
```

| class | points_min | points_max |
|:------|-----------:|-----------:|
| A     |         73 |        100 |
| B1    |         66 |         72 |
| B2    |         55 |         65 |
| C1    |         46 |         54 |
| C2    |         35 |         45 |
| DE    |          0 |         34 |

The three households below are invented. The columns `income` and
`weight` are there for the next sections, and
[`cceb_classify()`](https://viniciusoike.github.io/criteriobrasil/reference/cceb_classify.md)
does not use them.

``` r

households <- data.frame(
  household = c("a", "b", "c"),
  n_bathrooms = c(1, 2, 1),
  n_cars = c(0, 1, 0),
  n_fridges = c(1, 1, 1),
  n_computers = c(0, 2, 0),
  has_dishwasher = c(FALSE, FALSE, FALSE),
  has_washer = c(FALSE, TRUE, FALSE),
  has_microwave = c(TRUE, TRUE, FALSE),
  has_piped_water = c(TRUE, TRUE, TRUE),
  has_domestic_worker = c(FALSE, FALSE, FALSE),
  education = c(
    "incomplete_high_school",
    "higher_education_degree",
    "elementary_school_diploma"
  ),
  income = c(9000, 5500, 1800),
  weight = c(120, 80, 100)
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

classified <- cceb_classify(households, mapping, edition = 2026)
classified[c("household", "income", "cceb_score", "cceb_class")]
#>   household income cceb_score cceb_class
#> 1         a   9000         37         C2
#> 2         b   5500         67         B1
#> 3         c   1800         29         DE
```

Household `a` has the highest income, but household `b` has the highest
score and the highest class. The mapping must cover every item of the
edition. `cceb_get("points", edition = 2026)` lists them.

## The income table is an output, not an input

The published income is the mean income of each class, estimated after
the households were classified.

``` r

income_2026 <- income[income$edition_id == 2026, ]
knitr::kable(income_2026[c("class", "income_mean", "income_ref_year")])
```

| class | income_mean | income_ref_year |
|:------|------------:|----------------:|
| A     |    28331.26 |            2025 |
| B1    |    13636.18 |            2025 |
| B2    |     7874.72 |            2025 |
| C1    |     4526.88 |            2025 |
| C2    |     2648.30 |            2025 |
| DE    |     1177.55 |            2025 |

Never use these means to classify a household by its income. By the
closest mean, household `a` would be in B2 and household `b` in C1, but
their points put them in C2 and B1. ABEP itself warns that income varies
widely within each class and that the classes overlap. The warning is in
the [PDF of the 2026
edition](https://abep.org/wp-content/uploads/2026/03/CCEB_2026.pdf), and
the `url_pt` column of `editions` links to the others.

Do not average these means with the published class shares to get a
national mean income. From the 2016 edition on, the two tables come from
different surveys.

## The unit is the household

The criterion classifies households, not persons or families. If your
microdata have one row per person, keep only the row of the householder
before you classify, and make sure that it carries the household’s
items. Then use household weights for the class shares.

``` r

prop.table(xtabs(weight ~ cceb_class, data = classified))
#> cceb_class
#>         A        B1        B2        C1        C2        DE 
#> 0.0000000 0.2666667 0.0000000 0.0000000 0.4000000 0.3333333
```

[`xtabs()`](https://rdrr.io/r/stats/xtabs.html) drops households without
a class, such as those with a missing item, so these are shares of the
classified households. Add `addNA = TRUE` to count the others.

The published income changed its unit. In the table of editions above,
`concept` is `family` up to the 2014 edition and `household` from the
2016 edition on.

## Compare income at constant prices

ABEP publishes a reference year for income, and this package treats the
amounts as average prices of that year. Deflate them with
[`deflate_brl()`](https://viniciusoike.github.io/criteriobrasil/reference/deflate_brl.md),
with `income_ref_year` as `from` and the same `to` for every edition.
This example uses average 2025 prices and three editions that report
household income.

``` r

selected <- income[income$edition_id %in% c(2018, 2024, 2026), ]
selected$income_real <- deflate_brl(
  selected$income_mean,
  from = selected$income_ref_year,
  to = 2025
)

real_income <- xtabs(income_real ~ class + income_ref_year, data = selected)
knitr::kable(round(real_income))
```

|     |  2017 |  2023 |  2025 |
|:----|------:|------:|------:|
| A   | 35154 | 29386 | 28331 |
| B1  | 15641 | 13901 | 13636 |
| B2  |  8076 |  7692 |  7875 |
| C1  |  4466 |  4363 |  4527 |
| C2  |  2547 |  2634 |  2648 |
| DE  |  1066 |  1192 |  1178 |

The columns for 2017 and 2023 come from the same regime, so they use the
same items and points. Even so, households change class between those
years, so the mean of a class can fall while no household gets poorer.
The column for 2025 comes from the 2026 regime, which sorts households
into classes by other rules. From 2023 to 2025, the new rules also
change who belongs to each class. Do not read either change as a change
in living standards alone.
