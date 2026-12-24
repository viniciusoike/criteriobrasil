#' Deflate amounts in reais by the IPCA
#'
#' Converts amounts in reais from the prices of one period to the prices of
#' another, using the monthly IPCA index bundled with the package. It does not
#' require an internet connection.
#'
#' @param x A numeric vector of amounts in reais.
#' @param from,to The periods of the original and of the target prices. Each is
#'   either a whole-number year or a `Date`, with length 1 or the length of `x`.
#'   A year stands for the mean index of its 12 months. A `Date` stands for the
#'   index of its month, whatever the day.
#'
#' @return An unnamed, unrounded double vector with the length of `x`, equal to
#'   `x * index(to) / index(from)`. Missing values in `x`, `from`, or `to`
#'   return `NA` without a warning, and so do missing codes in `x` declared by
#'   `haven::labelled_spss()`.
#'
#' @details
#' ABEP publishes a reference year for mean income, not a month. This package
#' anchors published income at the annual average of that year, so use the
#' `income_ref_year` column as `from`. Do not use the publication or effective
#' date of the edition, which is one to three years later. Use a `Date` for
#' amounts that refer to a single month.
#'
#' The embedded series runs from `r format(min(.cceb_ipca$date), "%Y-%m")`, when
#' the real was introduced, to `r format(max(.cceb_ipca$date), "%Y-%m")`. New
#' months arrive with package releases. A month outside the series is an error,
#' and so is a year without all 12 months in it, such as 1994.
#'
#' @source IBGE, SIDRA table 1737, variable 2266 (index, December 1993 = 100):
#'   <https://sidra.ibge.gov.br/tabela/1737>.
#'
#' @seealso [cceb_get()] to download the published income.
#'
#' @examples
#' # From average 2023 prices to December 2024 prices
#' deflate_brl(c(1000, 2500), from = 2023, to = as.Date("2024-12-01"))
#'
#' @examplesIf interactive()
#' # Published mean income at average 2025 prices
#' income <- cceb_get("income", edition = 2024)
#' deflate_brl(income$income_mean, from = income$income_ref_year, to = 2025)
#'
#' @export
deflate_brl <- function(x, from, to) {
  if (!.is_plain_numeric(x) && !.is_missing_logical(x)) {
    cli::cli_abort(
      c(
        "{.arg x} must be a numeric vector.",
        "x" = "You supplied {.obj_type_friendly {x}}."
      )
    )
  }

  index_from <- .ipca_index(from, "from", size = length(x))
  index_to <- .ipca_index(to, "to", size = length(x))

  # Before the conversion, which drops missing codes declared by SPSS.
  missing <- cceb_is_missing(x)
  x <- as.double(unclass(x))
  x[missing] <- NA

  return(x * index_to / index_from)
}


# Internal helpers ------------------------------------------------------------

# A bare `NA` is logical, so an all-NA logical counts as missing values.
.is_missing_logical <- function(x) {
  return(is.logical(x) && all(is.na(x)))
}

# Without bit64 loaded, base R reads the bits of an integer64 as doubles.
.is_plain_numeric <- function(x) {
  return(is.numeric(x) && !inherits(x, "integer64"))
}

# IPCA index of each period: the annual mean for years, the month for Dates.
.ipca_index <- function(period, arg, size, call = rlang::caller_env()) {
  is_date <- inherits(period, "Date")
  is_year <- .is_missing_logical(period)
  if (.is_plain_numeric(period)) {
    is_year <- all(is.finite(period) | is.na(period)) &&
      all(period == floor(period), na.rm = TRUE)
  }

  if (!is_date && !is_year) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must hold whole-number years or be a {.cls Date} vector.",
        "x" = "You supplied {.obj_type_friendly {period}}."
      ),
      call = call
    )
  }

  if (!length(period) %in% c(1L, size)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must have length 1 or the length of {.arg x}.",
        "x" = "{.arg {arg}} has length {length(period)}.",
        "x" = "{.arg x} has length {size}."
      ),
      call = call
    )
  }

  months <- format(.cceb_ipca$date, "%Y-%m")
  years <- substr(months, 1L, 4L)
  annual <- tapply(.cceb_ipca$index, years, mean)[table(years) == 12L]

  label <- if (is_date) format(period, "%Y-%m") else sprintf("%.0f", period)
  position <- match(label, c(months, names(annual)))
  index <- c(.cceb_ipca$index, annual)[position]

  invalid <- unique(label[is.na(position) & !is.na(period)])
  incomplete <- intersect(invalid, years)
  # Messages show at most five periods.
  invalid <- cli::cli_vec(invalid, list("vec-trunc" = 5L))
  incomplete <- cli::cli_vec(incomplete, list("vec-trunc" = 5L))
  span <- "The IPCA series runs from {months[[1L]]} to {max(months)}."

  if (length(incomplete) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} has {length(incomplete)} incomplete year{?s}:
         {incomplete}.",
        "i" = span,
        "i" = "Use a {.cls Date} for a single month of an incomplete year."
      ),
      call = call
    )
  }

  if (length(invalid) > 0L) {
    cli::cli_abort(
      c(
        "{.arg {arg}} has {length(invalid)} period{?s} outside the IPCA series:
         {invalid}.",
        "i" = span
      ),
      call = call
    )
  }

  return(unname(index))
}
