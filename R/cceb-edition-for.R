#' Find the CCEB edition in force on a date
#'
#' Returns the edition in force on each date, which is the last edition whose
#' effective date is on or before that date.
#'
#' @param date A `Date` vector.
#'
#' @return An unnamed integer vector of edition identifiers, with the same
#'   length and order as `date`. Missing dates return `NA` without a warning.
#'
#' @details
#' The edition in force on a date is not the edition whose income data describe
#' that year. For example, the 2024 edition publishes income data for 2023. Use
#' `cceb_get("editions", edition = "all")` to compare effective dates and
#' reference years.
#'
#' Not every table covers every edition. The 2015 edition, for example, has no
#' income table, so `cceb_get("income", edition = 2015)` is an error. See
#' [cceb_list_tables()] for the editions of each table. [cceb_get()] takes one
#' edition at a time.
#'
#' Dates before the first edition return `NA` with a warning of class
#' `criteriobrasil_date_before_first_edition`. Dates after the last effective
#' date return the latest edition.
#'
#' The effective dates of some editions are inferred because the source does
#' not state them. These editions are returned with a message of class
#' `criteriobrasil_inferred_effective_date`. For the editions of 2003 and 2008
#' to 2010, the source gives only the year, and the table uses 1 January.
#'
#' The effective dates come from the `"editions"` table, which [cceb_get()]
#' downloads once per R session.
#'
#' @seealso [cceb_get()] to download the tables of an edition.
#'
#' @examplesIf interactive()
#' cceb_edition_for(as.Date(c("2024-06-26", "2024-06-27")))
#'
#' # Income table in force on a given date
#' cceb_get("income", edition = cceb_edition_for(as.Date("2010-06-15")))
#'
#' @export
cceb_edition_for <- function(date) {
  if (!inherits(date, "Date")) {
    cli::cli_abort(
      c(
        "{.arg date} must be a {.cls Date} vector.",
        "x" = "You supplied {.obj_type_friendly {date}}.",
        "i" = "Convert it first, for example {.code as.Date(\"2010-06-15\")}."
      )
    )
  }

  editions <- cceb_get("editions", edition = "all")
  editions <- editions[order(editions$effective_date), ]

  # findInterval() returns 0 for dates before the first edition.
  position <- findInterval(date, editions$effective_date)
  position[position == 0L] <- NA_integer_

  if (any(is.na(position) & !is.na(date))) {
    cli::cli_warn(
      c(
        "Dates before the first CCEB edition return {.code NA}.",
        "i" = "First edition: {editions$edition_id[[1L]]}.",
        "i" = "In force from: {format(editions$effective_date[[1L]])}."
      ),
      class = "criteriobrasil_date_before_first_edition"
    )
  }

  returned <- editions[sort(unique(position)), ]
  # Character, so that cli pluralizes by length instead of by value.
  inferred <- as.character(
    returned$edition_id[returned$effective_date_source == "inferred"]
  )

  if (length(inferred) > 0L) {
    cli::cli_inform(
      "The effective date{?s} of edition{?s} {inferred} {?is/are} inferred.",
      class = "criteriobrasil_inferred_effective_date"
    )
  }

  return(editions$edition_id[position])
}
