# Fixtures --------------------------------------------------------------------

# Effective dates of the 17 editions in release data-2026-09-11.
.edition_dates <- function() {
  dates <- c(
    "2003" = "2003-01-01",
    "2008" = "2008-01-01",
    "2009" = "2009-01-01",
    "2010" = "2010-01-01",
    "2011" = "2011-01-01",
    "2012" = "2012-01-01",
    "2013" = "2013-01-01",
    "2014" = "2014-01-01",
    "2015" = "2015-01-01",
    "2016" = "2016-04-11",
    "2018" = "2018-04-16",
    "2019" = "2019-06-01",
    "2020" = "2020-09-01",
    "2021" = "2021-06-01",
    "2022" = "2022-06-01",
    "2024" = "2024-06-27",
    "2026" = "2026-02-05"
  )

  return(dates)
}

.editions_fixture <- function() {
  dates <- .edition_dates()
  registry <- criteriobrasil:::.cceb_table_registry
  columns <- registry$columns[[which(registry$table == "editions")]]

  editions <- rep(list(rep(NA_character_, length(dates))), length(columns))
  names(editions) <- columns
  editions$edition_id <- as.integer(names(dates))
  editions$effective_date <- as.Date(unname(dates))
  editions$effective_date_source <- ifelse(
    editions$edition_id %in% c(2011L, 2016L),
    "inferred",
    "stated"
  )

  return(tibble::as_tibble(editions))
}

# Serves `editions` in place of the release asset, starting from an empty
# session cache. Returns a function that lists the assets downloaded so far.
.mock_editions_release <- function(
  editions = .editions_fixture(),
  env = parent.frame()
) {
  cache <- criteriobrasil:::.cceb_asset_cache
  rm(list = ls(cache, all.names = TRUE), envir = cache)
  downloads <- character()

  testthat::local_mocked_bindings(
    .cceb_download_file = function(url, destination) {
      downloads <<- c(downloads, basename(url))
      saveRDS(editions, destination, version = 2L)
    },
    .package = "criteriobrasil",
    .env = env
  )

  return(function() downloads)
}

# Collects every warning and message, so tests can count them.
.capture_conditions <- function(expr) {
  warnings <- list()
  messages <- list()

  value <- withCallingHandlers(
    expr,
    warning = function(cnd) {
      warnings <<- c(warnings, list(cnd))
      invokeRestart("muffleWarning")
    },
    message = function(cnd) {
      messages <<- c(messages, list(cnd))
      invokeRestart("muffleMessage")
    }
  )

  return(list(value = value, warnings = warnings, messages = messages))
}

# Counts mentions of an edition label, ignoring years inside ISO dates.
.count_edition <- function(cnd, edition) {
  pattern <- sprintf("\\b%d\\b(?!-)", edition)
  matches <- gregexpr(pattern, conditionMessage(cnd), perl = TRUE)[[1L]]

  return(sum(matches > 0L))
}


# Lookup ----------------------------------------------------------------------

test_that("cceb_edition_for returns one unnamed integer per date, in order", {
  .mock_editions_release()
  dates <- as.Date(c(
    "2024-07-01",
    "2009-03-10",
    "2024-07-01",
    "2019-12-31"
  ))
  names(dates) <- c("first", "second", "third", "fourth")

  expect_identical(cceb_edition_for(dates), c(2024L, 2009L, 2024L, 2019L))
  expect_identical(cceb_edition_for(as.Date("2010-06-15")), 2010L)
})

test_that("an edition is in force from its effective date onwards", {
  .mock_editions_release()
  effective <- as.Date(unname(.edition_dates()))
  editions <- as.integer(names(.edition_dates()))

  on_date <- .capture_conditions(cceb_edition_for(effective))
  day_before <- .capture_conditions(cceb_edition_for(effective[-1L] - 1))

  expect_identical(on_date$value, editions)
  expect_identical(day_before$value, editions[-length(editions)])
  expect_identical(
    cceb_edition_for(as.Date(c("2024-06-27", "2024-06-26"))),
    c(2024L, 2022L)
  )
})

test_that("the edition label can differ from the calendar year of the date", {
  .mock_editions_release()
  dates <- as.Date(c("2016-04-10", "2017-06-15", "2026-01-10", "2010-06-15"))

  result <- .capture_conditions(cceb_edition_for(dates))

  expect_identical(result$value, c(2015L, 2016L, 2024L, 2010L))
})

test_that("dates after the last effective date return the latest edition", {
  .mock_editions_release()

  expect_identical(
    cceb_edition_for(as.Date(c("2026-02-06", "2099-12-31"))),
    c(2026L, 2026L)
  )
})


# Dates without an edition ----------------------------------------------------

test_that("dates before the first edition return NA with one warning", {
  .mock_editions_release()
  dates <- as.Date(c("2002-12-31", "2003-01-01", "1990-05-20", "2024-07-01"))

  result <- .capture_conditions(cceb_edition_for(dates))

  expect_identical(result$value, c(NA, 2003L, NA, 2024L))
  expect_length(result$warnings, 1L)
  expect_length(result$messages, 0L)
  warning <- result$warnings[[1L]]
  expect_s3_class(warning, "criteriobrasil_date_before_first_edition")
  expect_gte(.count_edition(warning, 2003L), 1L)
  expect_match(conditionMessage(warning), "2003-01-01", fixed = TRUE)
})

test_that("missing dates return NA silently", {
  .mock_editions_release()

  expect_no_condition(
    mixed <- cceb_edition_for(as.Date(c(NA, "2024-07-01", NA)))
  )
  expect_no_condition(all_missing <- cceb_edition_for(as.Date(NA)))

  expect_identical(mixed, c(NA, 2024L, NA))
  expect_identical(all_missing, NA_integer_)
})

test_that("a zero-length Date returns integer(0) silently", {
  .mock_editions_release()

  expect_no_condition(result <- cceb_edition_for(as.Date(character())))

  expect_identical(result, integer(0))
})


# Inferred effective dates ----------------------------------------------------

test_that("editions with inferred dates are returned with one message", {
  .mock_editions_release()
  dates <- as.Date(c(
    "2016-05-01",
    "2011-03-01",
    "2024-07-01",
    "2011-08-01",
    "2017-06-15"
  ))

  result <- .capture_conditions(cceb_edition_for(dates))

  expect_identical(result$value, c(2016L, 2011L, 2024L, 2011L, 2016L))
  expect_length(result$messages, 1L)
  expect_length(result$warnings, 0L)
  message <- result$messages[[1L]]
  expect_s3_class(message, "criteriobrasil_inferred_effective_date")
  expect_identical(.count_edition(message, 2011L), 1L)
  expect_identical(.count_edition(message, 2016L), 1L)
  expect_identical(.count_edition(message, 2024L), 0L)
})

test_that("the message names only the inferred editions that were returned", {
  .mock_editions_release()

  result <- .capture_conditions(cceb_edition_for(as.Date("2011-03-01")))

  expect_length(result$messages, 1L)
  expect_identical(.count_edition(result$messages[[1L]], 2011L), 1L)
  expect_identical(.count_edition(result$messages[[1L]], 2016L), 0L)
})

test_that("stated editions are returned silently", {
  .mock_editions_release()
  # The days on either side of the periods covered by 2011 and 2016.
  dates <- as.Date(c("2010-12-31", "2012-01-01", "2016-04-10", "2018-04-16"))

  expect_no_condition(result <- cceb_edition_for(dates))

  expect_identical(result, c(2010L, 2012L, 2015L, 2018L))
})

test_that("one call can report both early dates and inferred editions", {
  .mock_editions_release()
  dates <- as.Date(c("2016-05-01", NA, "1999-01-01"))

  result <- .capture_conditions(cceb_edition_for(dates))

  expect_identical(result$value, c(2016L, NA, NA))
  expect_length(result$warnings, 1L)
  expect_length(result$messages, 1L)
})


# Argument validation ---------------------------------------------------------

test_that("cceb_edition_for rejects anything but a Date before downloading", {
  downloads <- .mock_editions_release()
  invalid <- list(
    character = "2010-06-15",
    numeric = 2010,
    integer = 2010L,
    POSIXct = as.POSIXct("2010-06-15", tz = "UTC"),
    null = NULL,
    logical = NA
  )

  for (type in names(invalid)) {
    cnd <- expect_error(
      cceb_edition_for(invalid[[type]]),
      regexp = "as.Date(\"2010-06-15\")",
      fixed = TRUE,
      class = "rlang_error",
      label = paste("cceb_edition_for() with input of type", type)
    )
    expect_identical(rlang::call_name(conditionCall(cnd)), "cceb_edition_for")
  }

  expect_identical(downloads(), character())
})


# Asset access ----------------------------------------------------------------

test_that("the result does not depend on the row order of the asset", {
  editions <- .editions_fixture()
  dates <- as.Date(c("2002-12-31", "2010-06-15", "2017-06-15", "2026-02-05"))
  expected <- c(NA, 2010L, 2016L, 2026L)
  # Reversed, then odd rows before even rows.
  row_orders <- list(17:1, c(seq(1, 17, by = 2), seq(2, 16, by = 2)))

  for (rows in row_orders) {
    .mock_editions_release(editions[rows, ])
    result <- .capture_conditions(cceb_edition_for(dates))

    expect_identical(result$value, expected)
    expect_match(
      conditionMessage(result$warnings[[1L]]),
      "2003-01-01",
      fixed = TRUE
    )
  }
})

test_that("effective dates and their sources come from the released table", {
  editions <- .editions_fixture()
  is_2024 <- editions$edition_id == 2024L
  editions$effective_date[is_2024] <- as.Date("2024-07-15")
  editions$effective_date_source[is_2024] <- "inferred"
  .mock_editions_release(editions)

  result <- .capture_conditions(
    cceb_edition_for(as.Date(c("2024-07-14", "2024-07-15")))
  )

  expect_identical(result$value, c(2022L, 2024L))
  expect_length(result$messages, 1L)
  expect_identical(.count_edition(result$messages[[1L]], 2024L), 1L)
})

test_that("cceb_edition_for downloads the editions table once per session", {
  downloads <- .mock_editions_release()

  cceb_edition_for(as.Date("2024-07-01"))
  cceb_edition_for(as.Date("2010-06-15"))
  cceb_get("editions", edition = "all")

  expect_identical(downloads(), "cceb_editions.rds")
})

test_that("cceb_edition_for propagates download errors", {
  .mock_editions_release()
  testthat::local_mocked_bindings(
    .cceb_download_file = function(...) stop("network unavailable"),
    .package = "criteriobrasil"
  )

  expect_error(
    cceb_edition_for(as.Date("2024-07-01")),
    regexp = "Could not download CCEB table",
    class = "rlang_error"
  )
})
