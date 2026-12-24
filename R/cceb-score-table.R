#' Show the scoring rules of a CCEB edition
#'
#' Builds presentation tables, in Portuguese, with the points, class cutoffs,
#' and class distribution published in one edition.
#'
#' @param edition A whole-number CCEB edition identifier. Required.
#'
#' @return A `gt_group` with four tables, in this order.
#'   1. Points of each item by quantity.
#'   2. Points of each education level of the householder.
#'   3. Range of points of each class.
#'   4. Class distribution, in percent, for Brazil and for the nine
#'      metropolitan regions ("9 RMs"), where the edition publishes them.
#'
#' @details
#' Requires the `gt` package. Use [gt::grp_pull()] to extract one table and
#' [gt::gtsave()] to save the group.
#'
#' The points add up to the score of a household, and the score decides its
#' class. Income plays no part in the score. Classes are not comparable across
#' regimes. The editions of 2003, 2008 to 2014, 2015 to 2024, and 2026 use
#' different items, points, and cutoffs.
#'
#' The footer of the last table gives the source and the effective date of the
#' edition, or only the year when the edition is dated 1 January. The date is
#' marked "data inferida" when the source does not state it.
#'
#' The tables show label text. For the item and level slugs, use
#' `cceb_get("points", edition = ...)`.
#'
#' @seealso [cceb_classify()] to apply these rules to a survey, including how
#'   it treats missing values.
#'
#' @examplesIf interactive()
#' cceb_score_table(2026)
#'
#' # Only the class cutoffs
#' gt::grp_pull(cceb_score_table(2026), 3)
#'
#' @export
cceb_score_table <- function(edition) {
  edition <- cceb_validate_edition(edition, required = TRUE)
  tables <- c("points", "cutoffs", "distribution", "editions")
  cceb_validate_availability(tables, edition)
  rlang::check_installed(
    "gt",
    reason = "to build the score tables.",
    version = "0.10.0"
  )

  data <- lapply(
    stats::setNames(tables, tables),
    cceb_get_one,
    edition = edition,
    call = rlang::current_env()
  )
  points <- data$points
  is_education <- points$block == "education"
  distribution <- cceb_gt_distribution(data$distribution) |>
    gt::tab_source_note(cceb_source_note(data$editions))

  return(gt::gt_group(
    cceb_gt_items(points[!is_education, ], edition),
    cceb_gt_education(points[is_education, ]),
    cceb_gt_cutoffs(data$cutoffs),
    distribution
  ))
}


# Tables ----------------------------------------------------------------------

# Non-ASCII characters are escaped, as R CMD check requires in package code.

cceb_gt_items <- function(points, edition) {
  headings <- c("0", "1", "2", "3", "4+")
  position <- c(
    "0" = 1L,
    "1" = 2L,
    "2" = 3L,
    "3" = 4L,
    "4_plus" = 5L,
    does_not_have = 1L,
    has = 2L
  )
  groups <- c(
    count_item = "Quantidade",
    binary_item = "Posse (0 = n\u00e3o, 1 = sim)",
    public_service = "Servi\u00e7os p\u00fablicos (0 = n\u00e3o, 1 = sim)"
  )

  items <- points[!duplicated(points$variable), ]
  cells <- matrix(
    NA_integer_,
    nrow = nrow(items),
    ncol = length(headings),
    dimnames = list(NULL, headings)
  )
  row <- match(points$variable, items$variable)
  cells[cbind(row, position[points$level])] <- points$points

  table <- data.frame(
    item = items$label_pt,
    group = groups[items$block],
    cells,
    check.names = FALSE
  )
  title <- paste0("Crit\u00e9rio Brasil ", edition, ": pontos por item")

  return(
    gt::gt(table, rowname_col = "item", groupname_col = "group") |>
      gt::tab_header(title) |>
      gt::sub_missing()
  )
}

cceb_gt_education <- function(points) {
  table <- points[order(points$level_order), c("label_pt", "points")]
  title <- "Pontos por escolaridade do chefe do domic\u00edlio"

  return(
    gt::gt(table) |>
      gt::tab_header(title) |>
      gt::cols_label(label_pt = "Escolaridade", points = "Pontos")
  )
}

cceb_gt_cutoffs <- function(cutoffs) {
  cutoffs <- cutoffs[order(cutoffs$class_order), ]
  table <- data.frame(
    class = cutoffs$class,
    range = paste0(cutoffs$points_min, "\u2013", cutoffs$points_max)
  )

  return(
    gt::gt(table) |>
      gt::tab_header("Faixa de pontos de cada classe") |>
      gt::cols_label(class = "Classe", range = "Pontos") |>
      gt::cols_align("right", columns = "range")
  )
}

cceb_gt_distribution <- function(distribution) {
  total <- distribution$geo_level %in% c("country", "metro_total")
  distribution <- distribution[total, ]

  year <- distribution$ref_year
  year <- ifelse(is.na(year), "", paste0(" (", year, ")"))
  label <- paste0(distribution$geo_name, year)
  labels <- unique(label)
  classes <- unique(distribution$class)

  cells <- matrix(
    NA_real_,
    nrow = length(labels),
    ncol = length(classes),
    dimnames = list(NULL, classes)
  )
  row <- match(label, labels)
  cells[cbind(row, match(distribution$class, classes))] <-
    100 * distribution$share

  # Most editions publish one decimal. A second one appears only where needed.
  decimals <- if (isTRUE(all.equal(cells, round(cells, 1)))) 1 else 2
  table <- data.frame(label = labels, cells, check.names = FALSE)

  return(
    gt::gt(table, rowname_col = "label") |>
      gt::tab_header("Distribui\u00e7\u00e3o das classes (%)") |>
      gt::fmt_number(
        columns = gt::all_of(classes),
        decimals = decimals,
        dec_mark = ",",
        sep_mark = "."
      )
  )
}

cceb_source_note <- function(edition) {
  # The table dates editions on 1 January when the source gives only the year.
  date <- sub("^01/01/", "", format(edition$effective_date, "%d/%m/%Y"))
  inferred <- if (edition$effective_date_source == "inferred") {
    " (data inferida)"
  }

  return(paste0(
    "Fonte: ABEP, Crit\u00e9rio Brasil ",
    edition$edition_id,
    ". Em vigor desde ",
    date,
    inferred,
    "."
  ))
}
