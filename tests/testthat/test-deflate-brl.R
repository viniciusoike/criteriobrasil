# Fixtures --------------------------------------------------------------------

# IPCA index numbers published by IBGE (SIDRA table 1737, variable 2266),
# typed in here so that expected values do not depend on the embedded series.
# 1995 is the first year with all 12 months in reais.
.ibge_index <- list(
  "1995" = c(
    c(1033.74, 1044.28, 1060.47, 1086.24, 1115.24, 1140.44),
    c(1167.35, 1178.91, 1190.58, 1207.37, 1225.12, 1244.23)
  ),
  "2022" = c(
    c(6153.09, 6215.24, 6315.93, 6382.88, 6412.88, 6455.85),
    c(6411.95, 6388.87, 6370.34, 6407.93, 6434.20, 6474.09)
  ),
  "2023" = c(
    c(6508.40, 6563.07, 6609.67, 6649.99, 6665.28, 6659.95),
    c(6667.94, 6683.28, 6700.66, 6716.74, 6735.55, 6773.27)
  )
)
.mean_1995 <- sum(.ibge_index[["1995"]]) / 12
.mean_2022 <- sum(.ibge_index[["2022"]]) / 12
.mean_2023 <- sum(.ibge_index[["2023"]]) / 12

.expect_deflate_error <- function(expr, arg) {
  cnd <- expect_error(
    expr,
    regexp = sprintf("`%s`", arg),
    fixed = TRUE,
    class = "rlang_error"
  )
  expect_identical(rlang::call_name(conditionCall(cnd)), "deflate_brl")

  return(invisible(cnd))
}


# Deflation -------------------------------------------------------------------

test_that("December dates reproduce the annual IPCA published by IBGE", {
  years <- c(2015, 2017, 2019, 2020, 2021, 2022, 2023, 2024)
  published <- c(10.67, 2.95, 4.31, 4.52, 10.06, 5.79, 4.62, 4.83)

  result <- deflate_brl(
    rep(100, length(years)),
    from = as.Date(sprintf("%d-12-01", years - 1)),
    to = as.Date(sprintf("%d-12-01", years))
  )

  expect_equal(round(result, 2), 100 + published)
})

test_that("a year stands for the mean index of its 12 months", {
  expect_equal(deflate_brl(1, from = 1995, to = 2023), .mean_2023 / .mean_1995)
  expect_equal(
    deflate_brl(1, from = 2023L, to = 1995L),
    .mean_1995 / .mean_2023
  )
})

test_that("a Date stands for its month, whatever the day", {
  # July 1994, the first month in reais, to December 2023.
  expected <- 6773.27 / 915.93

  expect_equal(
    deflate_brl(
      c(1, 1),
      from = as.Date(c("1994-07-01", "1994-07-31")),
      to = as.Date(c("2023-12-31", "2023-12-15"))
    ),
    c(expected, expected)
  )
})

test_that("a year and a Date can be combined", {
  # Mean income of class A in the 2026 edition, whose reference year is 2025.
  november <- as.Date("2026-11-01")
  income <- deflate_brl(28331.26, from = 2025, to = november)

  expect_equal(round(income, 2), 30013.43)
  expect_equal(deflate_brl(income, from = november, to = 2025), 28331.26)
})


# Vectors and missing values --------------------------------------------------

test_that("from and to have length 1 or the length of x", {
  x <- c(100, 200, 300)
  years <- c(2023, 1995, 2022)
  means <- c(.mean_2023, .mean_1995, .mean_2022)

  expect_equal(deflate_brl(x, years, 2023), x * .mean_2023 / means)
  expect_equal(deflate_brl(x, 2023, years), x * means / .mean_2023)
  expect_equal(deflate_brl(x, years, rev(years)), x * rev(means) / means)
})

test_that("other lengths are an error instead of being recycled", {
  .expect_deflate_error(deflate_brl(1:4, c(2022, 2023), 2023), "from")
  .expect_deflate_error(deflate_brl(1:4, 2023, c(2022, 2023)), "to")
  .expect_deflate_error(deflate_brl(1, c(2022, 2023), 2023), "from")
  .expect_deflate_error(deflate_brl(1:2, 2023, numeric()), "to")
})

test_that("the result is an unnamed double", {
  result <- deflate_brl(c(a = 1L, b = 2L), c(c = 2022, d = 2023), c(e = 2023))

  expect_type(result, "double")
  expect_null(names(result))
  expect_identical(deflate_brl(numeric(), from = 2022, to = 2023), numeric())
})

test_that("missing values return NA in their position, silently", {
  expect_no_condition(
    mixed <- deflate_brl(
      c(NA, 100, 100, 100),
      from = c(2022, NA, 2022, 2022),
      to = as.Date(c("2023-12-01", "2023-12-01", NA, "2023-12-01"))
    )
  )
  expect_equal(mixed, c(NA, NA, NA, 100 * 6773.27 / .mean_2022))

  expect_no_condition({
    missing_x <- deflate_brl(c(NA, NA), from = 2022, to = 2023)
    missing_from <- deflate_brl(c(1, 2), from = NA, to = 2023)
    missing_to <- deflate_brl(c(1, 2), from = 2022, to = c(NA, NA))
  })
  expect_identical(missing_x, c(NA_real_, NA_real_))
  expect_identical(missing_from, c(NA_real_, NA_real_))
  expect_identical(missing_to, c(NA_real_, NA_real_))
})

test_that("SPSS missing codes return NA, with or without haven loaded", {
  x <- structure(
    c(1000, 999999, 98, 97.5),
    na_values = 999999,
    na_range = c(97, 98),
    class = c("haven_labelled_spss", "haven_labelled", "vctrs_vctr", "double")
  )

  expect_equal(
    deflate_brl(x, from = 2022, to = 2023),
    c(1000 * .mean_2023 / .mean_2022, NA, NA, NA)
  )
  # The attributes mean nothing on a plain number.
  expect_equal(
    deflate_brl(structure(20, na_values = 20), from = 2023, to = 2023),
    20
  )
})

test_that("deflate_brl works on a reference year column in mutate()", {
  testthat::skip_if_not_installed("dplyr")
  income <- tibble::tibble(
    income_ref_year = c(2022L, NA, 1995L),
    mean_income = c(1000, 2000, 3000)
  )

  result <- dplyr::mutate(
    income,
    real = deflate_brl(mean_income, from = income_ref_year, to = 2023)
  )

  expect_equal(
    result$real,
    c(1000 * .mean_2023 / .mean_2022, NA, 3000 * .mean_2023 / .mean_1995)
  )
})


# Periods outside the series --------------------------------------------------

test_that("a year with only some months is an error that suggests a Date", {
  years <- table(format(criteriobrasil:::.cceb_ipca$date, "%Y"))
  # 1994 and, unless the series ends in December, its last year.
  incomplete <- names(years)[years < 12]
  expect_true("1994" %in% incomplete)

  for (year in incomplete) {
    cnd <- .expect_deflate_error(
      deflate_brl(100, from = as.integer(year), to = 2023),
      "from"
    )
    expect_match(conditionMessage(cnd), year, fixed = TRUE)
    expect_match(conditionMessage(cnd), "incomplete", fixed = TRUE)
    expect_match(conditionMessage(cnd), "Date", fixed = TRUE)
  }
})

test_that("periods outside the series are an error that states its range", {
  last <- max(criteriobrasil:::.cceb_ipca$date)
  after_last <- seq(last, by = "month", length.out = 2)[[2L]]
  outside <- list(1993, 2099, as.Date("1994-06-30"), after_last)
  labels <- c("1993", "2099", "1994-06", format(after_last, "%Y-%m"))

  for (i in seq_along(outside)) {
    cnd <- .expect_deflate_error(
      deflate_brl(100, from = 2023, to = outside[[i]]),
      "to"
    )
    expect_match(conditionMessage(cnd), labels[[i]], fixed = TRUE)
    expect_match(conditionMessage(cnd), "1994-07", fixed = TRUE)
    expect_match(conditionMessage(cnd), format(last, "%Y-%m"), fixed = TRUE)
  }
})

test_that("the error names at most five periods, all of them invalid", {
  years <- c(2007, 1980:1986)

  cnd <- .expect_deflate_error(
    deflate_brl(rep(100, 8), from = years, to = 2023),
    "from"
  )

  named <- regmatches(
    conditionMessage(cnd),
    gregexpr("198[0-6]", conditionMessage(cnd))
  )[[1L]]
  expect_length(unique(named), 5L)
  expect_no_match(conditionMessage(cnd), "2007", fixed = TRUE)
})


# Argument validation ---------------------------------------------------------

test_that("x must be numeric", {
  invalid <- list("100", factor("100"), TRUE, as.Date("2023-01-01"))

  for (x in invalid) {
    .expect_deflate_error(deflate_brl(x, from = 2022, to = 2023), "x")
  }
})

test_that("integer64 is rejected, since its bits read as doubles without bit64", {
  int64 <- structure(5e-322, class = "integer64")

  .expect_deflate_error(deflate_brl(int64, from = 2022, to = 2023), "x")
  .expect_deflate_error(deflate_brl(100, from = int64, to = 2023), "from")
})

test_that("from and to must be whole-number years or Dates", {
  invalid <- list(
    "2022",
    factor("2022"),
    as.POSIXct("2022-06-15", tz = "UTC"),
    2022.5,
    Inf
  )

  for (period in invalid) {
    .expect_deflate_error(deflate_brl(100, from = period, to = 2023), "from")
    .expect_deflate_error(deflate_brl(100, from = 2023, to = period), "to")
  }
})


# Embedded series -------------------------------------------------------------

test_that("deflate_brl works offline", {
  testthat::local_mocked_bindings(
    cceb_get = function(...) stop("cceb_get() was called"),
    .cceb_download_file = function(...) stop("a download was attempted"),
    .package = "criteriobrasil"
  )

  expect_equal(deflate_brl(1, 2022, 2023), .mean_2023 / .mean_2022)
})

test_that("the embedded IPCA is a complete monthly series from July 1994", {
  ipca <- criteriobrasil:::.cceb_ipca

  expect_s3_class(ipca, "tbl_df")
  expect_named(ipca, c("date", "index"))
  expect_s3_class(ipca$date, "Date")
  expect_type(ipca$index, "double")
  # The series had 389 months, up to November 2026, when it was first embedded.
  expect_gte(nrow(ipca), 389L)
  expect_equal(
    ipca$date,
    seq(as.Date("1994-07-01"), by = "month", length.out = nrow(ipca))
  )
  expect_true(all(is.finite(ipca$index) & ipca$index > 0))
  expect_equal(ipca$index[c(1L, 389L)], c(915.93, 7734.33))
  # Sum of the 389 values in the IBGE response, so that no month can change.
  expect_equal(sum(ipca$index[1:389]), 1413663.31, tolerance = 1e-9)

  # The table registry shares sysdata.rda with the series.
  expect_identical(
    criteriobrasil:::.cceb_table_registry$table,
    c("editions", "points", "cutoffs", "income", "distribution")
  )
})
