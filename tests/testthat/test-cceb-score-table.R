# Offline release -------------------------------------------------------------

.local_cceb_release <- function(env = parent.frame()) {
  cache <- criteriobrasil:::.cceb_asset_cache
  rm(list = ls(cache, all.names = TRUE), envir = cache)

  testthat::local_mocked_bindings(
    .cceb_download_file = function(url, destination) {
      file.copy(testthat::test_path("fixtures", basename(url)), destination)
    },
    .package = "criteriobrasil",
    .env = env
  )
}

.read_fixture <- function(table, edition) {
  data <- readRDS(test_path("fixtures", paste0("cceb_", table, ".rds")))
  return(data[data$edition_id == edition, ])
}


# Reading a rendered table ----------------------------------------------------

# The tests read the rendered HTML, which is what a user sees, so they hold for
# numeric cells with a gt formatter and for cells formatted beforehand.
.skip_if_no_gt <- function() {
  skip_if_not_installed("gt")
  skip_if_not_installed("xml2")
}

.text <- function(nodes) {
  return(trimws(gsub("[[:space:]\u00a0]+", " ", xml2::xml_text(nodes))))
}

# Returns the column headings, the body rows as text vectors, the row group
# heading above each row, and the footer.
.read_shown <- function(group, which) {
  table <- gt::grp_pull(group, which)
  html <- as.character(gt::as_raw_html(table, inline_css = FALSE))
  html <- xml2::read_html(html, encoding = "UTF-8")

  shown <- list(
    headings = .text(xml2::xml_find_all(
      html,
      "//thead//th[contains(@class, 'gt_col_heading')]"
    )),
    rows = list(),
    groups = character(),
    footer = paste(
      .text(xml2::xml_find_all(html, "//tfoot//td")),
      collapse = " "
    )
  )
  heading <- ""
  for (row in xml2::xml_find_all(html, "//tbody/tr")) {
    group_heading <- xml2::xml_find_all(
      row,
      "./*[contains(@class, 'gt_group_heading')]"
    )
    if (length(group_heading) > 0L) {
      heading <- .text(group_heading)
      next
    }
    shown$rows <- c(
      shown$rows,
      list(.text(xml2::xml_find_all(row, "./th|./td")))
    )
    shown$groups <- c(shown$groups, heading)
  }
  return(shown)
}

# Cells to the right of `label` in the only row that shows it.
.cells_after <- function(shown, label) {
  index <- which(vapply(shown$rows, \(row) label %in% row, logical(1)))
  expect_length(index, 1L)
  if (length(index) != 1L) {
    return(character())
  }
  row <- shown$rows[[index]]
  return(row[-seq_len(match(label, row))])
}


# Contents --------------------------------------------------------------------

.expect_items_shown <- function(shown, points) {
  items <- unique(points[points$block != "education", c("label_pt", "block")])
  expect_length(shown$rows, nrow(items))
  expect_identical(utils::tail(shown$headings, 5), c("0", "1", "2", "3", "4+"))

  for (index in seq_len(nrow(items))) {
    label <- items$label_pt[[index]]
    published <- as.character(points$points[points$label_pt == label])
    cells <- .cells_after(shown, label)
    expect_length(cells, 5L)
    expect_identical(cells[seq_along(published)], published, label = label)

    # Two-level items leave 2, 3 and 4+ without a number.
    rest <- cells[-seq_along(published)]
    expect_false(any(grepl("[0-9]|NA", rest)), label = label)

    group <- shown$groups[vapply(shown$rows, \(row) label %in% row, logical(1))]
    expect_identical(
      grepl("0 = não, 1 = sim", group, fixed = TRUE),
      items$block[[index]] != "count_item",
      label = label
    )
  }
}

.expect_education_shown <- function(shown, points) {
  education <- points[points$block == "education", ]
  expect_length(shown$rows, nrow(education))
  for (index in seq_len(nrow(education))) {
    expect_identical(
      .cells_after(shown, education$label_pt[[index]]),
      as.character(education$points[[index]])
    )
  }
}

.expect_cutoffs_shown <- function(shown, cutoffs) {
  cutoffs <- cutoffs[order(cutoffs$class_order), ]
  ranges <- paste0(cutoffs$points_min, "\u2013", cutoffs$points_max)
  expect_identical(shown$rows, Map(c, cutoffs$class, ranges, USE.NAMES = FALSE))
}

.expect_distribution_shown <- function(shown, distribution) {
  published <- distribution[
    distribution$geo_level %in% c("country", "metro_total"),
  ]
  classes <- unique(published$class)
  expect_identical(utils::tail(shown$headings, length(classes)), classes)

  key <- paste(published$geo_name, published$ref_year)
  expect_length(shown$rows, length(unique(key)))
  labels <- vapply(shown$rows, `[[`, character(1), 1L)
  decimals <- integer()

  for (one in split(published, key)) {
    year <- one$ref_year[[1L]]
    found <- grepl(one$geo_name[[1L]], labels, fixed = TRUE)
    if (is.na(year)) {
      found <- found & !grepl("NA|[0-9]{4}", labels)
    } else {
      found <- found & grepl(year, labels)
    }
    expect_identical(sum(found), 1L)
    if (sum(found) != 1L) {
      next
    }

    cells <- sub(" ?%$", "", shown$rows[[which(found)]][-1L])
    expect_length(cells, length(classes))
    expect_match(cells, "^[0-9]+,[0-9]{1,2}$")
    decimals <- c(decimals, nchar(sub("^.*,", "", cells)))
    # The shown percentage is exactly the published share.
    shares <- as.numeric(sub(",", ".", cells, fixed = TRUE))
    gap <- abs(shares - 100 * one$share[match(classes, one$class)])
    expect_lt(max(gap), 1e-8)
  }

  # Every cell of an edition has the same number of decimals, which is 2 only
  # where a published share needs it.
  expect_length(unique(decimals), 1L)
  edition <- published$edition_id[[1L]]
  if (edition %in% c(2009L, 2026L)) {
    expect_identical(
      unique(decimals),
      c("2009" = 2L, "2026" = 1L)[[
        as.character(edition)
      ]]
    )
  }
}

.expect_footer_shown <- function(shown, edition) {
  row <- .read_fixture("editions", edition)
  # The source gives only the year for several editions, and the release dates
  # them on 1 January. The footer must not present that day as published.
  date <- format(row$effective_date, "%d/%m/%Y")
  date <- sub("^01/01/", "", date)
  expect_match(
    shown$footer,
    paste("Crit\u00e9rio Brasil", edition),
    fixed = TRUE
  )
  expect_match(shown$footer, "ABEP", fixed = TRUE)
  expect_match(shown$footer, paste("Em vigor desde", date), fixed = TRUE)
  expect_identical(
    grepl("data inferida", shown$footer, fixed = TRUE),
    edition %in% c(2011L, 2016L)
  )
}

for (edition in readRDS(test_path(
  "fixtures",
  "cceb_editions.rds"
))$edition_id) {
  test_that(paste("the tables show the release values of edition", edition), {
    .skip_if_no_gt()
    .local_cceb_release()

    group <- cceb_score_table(edition)
    points <- .read_fixture("points", edition)

    expect_s3_class(group, "gt_group")
    .expect_items_shown(.read_shown(group, 1), points)
    .expect_education_shown(.read_shown(group, 2), points)
    .expect_cutoffs_shown(
      .read_shown(group, 3),
      .read_fixture("cutoffs", edition)
    )
    .expect_distribution_shown(
      .read_shown(group, 4),
      .read_fixture("distribution", edition)
    )
    .expect_footer_shown(.read_shown(group, 4), edition)
    # There is no fifth table.
    expect_error(gt::grp_pull(group, 5))
  })
}

test_that("the 2026 tables show the values printed by ABEP", {
  .skip_if_no_gt()
  .local_cceb_release()

  group <- cceb_score_table(2026)

  items <- .read_shown(group, 1)
  expect_identical(
    .cells_after(items, "Banheiros"),
    c("0", "9", "15", "19", "20")
  )
  expect_identical(.cells_after(items, "Água encanada")[1:2], c("0", "10"))
  education <- .read_shown(group, 2)
  expect_identical(.cells_after(education, "Ensino Superior Completo"), "8")
  cutoffs <- .read_shown(group, 3)
  expect_identical(.cells_after(cutoffs, "A"), "73\u2013100")
  expect_identical(.cells_after(cutoffs, "DE"), "0\u201334")
  expect_match(.read_shown(group, 4)$footer, "05/02/2026", fixed = TRUE)
})


# Arguments -------------------------------------------------------------------

test_that("edition must be one published edition", {
  .skip_if_no_gt()
  cache <- criteriobrasil:::.cceb_asset_cache
  rm(list = ls(cache, all.names = TRUE), envir = cache)
  downloads <- 0L
  local_mocked_bindings(
    .cceb_download_file = function(...) {
      downloads <<- downloads + 1L
      stop("no download expected")
    },
    .package = "criteriobrasil"
  )
  invalid <- list(
    NULL,
    "all",
    "2026",
    c(2024, 2026),
    numeric(),
    NA_real_,
    Inf,
    2026.5,
    2017,
    2025
  )

  expect_error(cceb_score_table(), "edition", class = "rlang_error")
  for (edition in invalid) {
    expect_error(
      cceb_score_table(edition),
      "[Ee]dition",
      class = "rlang_error"
    )
  }
  expect_identical(downloads, 0L)
})

test_that("gt is requested when it is not installed", {
  .local_cceb_release()
  local_mocked_bindings(
    check_installed = function(pkg, ...) {
      rlang::abort(paste("needs", pkg), class = "mock_not_installed")
    },
    .package = "rlang"
  )

  expect_error(
    cceb_score_table(2026),
    "needs gt",
    class = "mock_not_installed"
  )
})
