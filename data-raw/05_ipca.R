# Build the embedded monthly IPCA series used by `deflate_brl()`.
#
# Source: IBGE, SIDRA table 1737, variable 2266 (index, December 1993 = 100).
# This script does not need the source PDFs. Run `devtools::document()` after
# it, because the help page states the last month of the series.

# The request does not use `.request_with_retry()`, whose user agent
# identifies the project.
ipca_url <- paste0(
  "https://apisidra.ibge.gov.br/values/t/1737/n1/all/v/2266/p/all/d/v2266%2013",
  "?formato=json"
)

ipca_response <- httr2::request(ipca_url) |>
  httr2::req_timeout(60) |>
  httr2::req_retry(max_tries = 3, retry_on_failure = TRUE) |>
  httr2::req_perform()

# The first row holds the column descriptions.
ipca_raw <- httr2::resp_body_json(ipca_response, simplifyVector = TRUE)[-1L, ]

ipca_label <- "IPCA - Número-índice (base: dezembro de 1993 = 100)"
if (!identical(unique(ipca_raw$D2N), ipca_label)) {
  cli::cli_abort(
    c(
      "SIDRA did not return the expected variable.",
      "i" = "Expected: {ipca_label}.",
      "i" = "Found: {unique(ipca_raw$D2N)}."
    )
  )
}

# The real was introduced in July 1994. Earlier amounts are in other currencies.
ipca_start <- as.Date("1994-07-01")

ipca <- tibble::tibble(
  date = as.Date(paste0(ipca_raw$D3C, "01"), format = "%Y%m%d"),
  index = as.numeric(ipca_raw$V)
) |>
  dplyr::filter(is.na(date) | date >= ipca_start)

ipca_months <- seq(ipca_start, by = "month", length.out = nrow(ipca))
if (nrow(ipca) == 0L || !identical(ipca$date, ipca_months)) {
  cli::cli_abort("The IPCA months are not consecutive from {ipca_start}.")
}

if (!all(is.finite(ipca$index) & ipca$index > 0)) {
  cli::cli_abort("The IPCA series has missing or non-positive values.")
}

# Loading first keeps the table registry that 04_build.R writes to this file.
load("R/sysdata.rda")

# IBGE does not normally revise the index, so a new series only adds months.
# If it does publish a revision, confirm it before removing this check.
if (!identical(head(ipca, nrow(.cceb_ipca)), .cceb_ipca)) {
  cli::cli_abort(
    "The IPCA series is shorter than the embedded one or changes its values."
  )
}

.cceb_ipca <- ipca

usethis::use_data(
  .cceb_table_registry,
  .cceb_ipca,
  internal = TRUE,
  overwrite = TRUE,
  compress = "xz"
)
