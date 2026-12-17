make_json_resp_tr <- function(obj, status = 200L) {
  list(
    status_code = as.integer(status),
    content = charToRaw(jsonlite::toJSON(obj, auto_unbox = TRUE))
  )
}

# --- pure helpers ------------------------------------------------------------

test_that("gbcbd_resample aggregates by period start with each agg", {
  d <- as.Date(c("2024-01-02", "2024-01-31", "2024-02-15", "2024-04-01"))
  v <- c(1, 2, 3, 4)

  res <- gbcbd_resample(d, v, "monthly", "last")
  expect_equal(res$ref_date, as.Date(c("2024-01-01", "2024-02-01", "2024-04-01")))
  expect_equal(res$value, c(2, 3, 4))

  expect_equal(gbcbd_resample(d, v, "monthly", "mean")$value, c(1.5, 3, 4))
  expect_equal(gbcbd_resample(d, v, "quarterly", "sum")$value, c(6, 4))
  expect_equal(gbcbd_resample(d, v, "quarterly", "sum")$ref_date,
               as.Date(c("2024-01-01", "2024-04-01")))
  expect_equal(gbcbd_resample(d, v, "annual", "last")$ref_date, as.Date("2024-01-01"))

  comp <- gbcbd_resample(d[1:2], c(1, 1), "monthly", "compound")$value
  expect_equal(comp, (1.01 * 1.01 - 1) * 100)
})

test_that("gbcbd_resample drops NA values and handles empty input", {
  d <- as.Date(c("2024-01-02", "2024-01-31"))
  expect_equal(gbcbd_resample(d, c(1, NA), "monthly", "last")$value, 1)
  empty <- gbcbd_resample(as.Date(character()), numeric(), "monthly", "last")
  expect_equal(length(empty$value), 0L)
})

test_that("gbcbd_apply_transform computes diff, pct_change and index100", {
  d <- as.Date(c("2024-01-01", "2024-02-01", "2024-03-01"))
  v <- c(100, 110, 99)

  res <- gbcbd_apply_transform(d, v, "diff")
  expect_equal(res$ref_date, d[2:3])
  expect_equal(res$value, c(10, -11))

  expect_equal(gbcbd_apply_transform(d, v, "pct_change")$value, c(10, -10))
  expect_equal(gbcbd_apply_transform(d, v, "index100")$value, c(100, 110, 99))
})

test_that("acc12m compounds the last 12 monthly rates", {
  d <- seq(as.Date("2023-01-01"), by = "month", length.out = 13)
  v <- rep(1, 13)
  res <- gbcbd_apply_transform(d, v, "acc12m")
  expect_equal(res$ref_date, d[12:13])
  expect_equal(res$value, rep((1.01^12 - 1) * 100, 2))
})

test_that("yoy matches the observation nearest to one year earlier", {
  d <- seq(as.Date("2023-01-01"), by = "month", length.out = 14)
  v <- seq(100, by = 1, length.out = 14)
  res <- gbcbd_apply_transform(d, v, "yoy")
  expect_equal(res$ref_date, d[13:14])
  expect_equal(res$value, c((112 / 100 - 1) * 100, (113 / 101 - 1) * 100))

  # daily data with gaps: the prior-year match may be a few days off
  d2 <- as.Date(c("2023-03-03", "2024-03-01"))
  expect_equal(gbcbd_apply_transform(d2, c(10, 11), "yoy")$value, 10)

  # no observation near one year earlier: undefined, so dropped
  d3 <- as.Date(c("2023-01-01", "2024-06-01"))
  expect_equal(length(gbcbd_apply_transform(d3, c(1, 2), "yoy")$value), 0L)
})

test_that("gbcbd_check_transform_args rejects bad values", {
  expect_error(gbcbd_check_transform_args("weekly", "last", NULL), "resample")
  expect_error(gbcbd_check_transform_args(NULL, "median", NULL), "agg")
  expect_error(gbcbd_check_transform_args(NULL, "last", "log"), "transform")
  expect_error(gbcbd_get_series(432, transform = "log"), "transform")
  expect_silent(gbcbd_check_transform_args(NULL, "last", NULL))
})

# --- through gbcbd_get_series (mocked HTTP) ----------------------------------

test_that("gbcbd_get_series applies resample then transform in long and wide", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      make_json_resp_tr(list(
        value = data.frame(
          CodigoSerie = 11L,
          Data = c("2024-01-02", "2024-01-03", "2024-02-01", "2024-02-02"),
          Valor = c(1, 1, 2, 2)
        )
      ))
    }
  )

  df <- gbcbd_get_series(c(Selic = 11),
                         first_date = "2024-01-01", last_date = "2024-02-28",
                         resample = "monthly", agg = "compound",
                         use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(names(df), c("ref_date", "value", "id_num", "series_name"))
  expect_equal(df$ref_date, as.Date(c("2024-01-01", "2024-02-01")))
  expect_equal(df$value, c((1.01^2 - 1) * 100, (1.02^2 - 1) * 100))

  df_w <- gbcbd_get_series(c(Selic = 11),
                           first_date = "2024-01-01", last_date = "2024-02-28",
                           resample = "monthly", agg = "last", transform = "diff",
                           format_data = "wide",
                           use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(names(df_w), c("ref_date", "Selic"))
  expect_equal(df_w$ref_date, as.Date("2024-02-01"))
  expect_equal(df_w$Selic, 1)
})

# --- last_n never reads a cached reply ---------------------------------------

test_that("last_n bypasses the cache so new observations show up", {
  calls <- 0L
  cache_dir <- file.path(tempdir(), "gbcbd_test_last_n_cache")
  on.exit(gbcbd_clear_cache(cache_dir, be_quiet = TRUE), add = TRUE)

  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      calls <<- calls + 1L
      make_json_resp_tr(list(
        value = data.frame(CodigoSerie = 432L,
                           Data = sprintf("2025-01-%02d", 10L + calls),
                           Valor = 13)
      ))
    }
  )

  df1 <- gbcbd_get_series(432, last_n = 1, use_memoise = TRUE,
                          cache_path = cache_dir, be_quiet = TRUE)
  df2 <- gbcbd_get_series(432, last_n = 1, use_memoise = TRUE,
                          cache_path = cache_dir, be_quiet = TRUE)
  expect_equal(calls, 2L)
  expect_equal(df2$ref_date, as.Date("2025-01-12"))
  expect_false(identical(df1$ref_date, df2$ref_date))
})

# --- period series (TR/TBF): DataFim -----------------------------------------

tr_mock <- function() {
  function(url, timeout = 30) {
    make_json_resp_tr(list(
      value = data.frame(
        CodigoSerie = 226L,
        Data = c("2026-06-30", "2026-07-01", "2026-07-01", "2026-07-02"),
        DataFim = c("2026-07-30", "2026-07-31", "2026-08-01", "2026-08-02"),
        Valor = c(0.1711, 0.1711, 0.1729, 0.1710)
      )
    ))
  }
}

test_that("long format keeps every TR period with ref_date_end", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = tr_mock()
  )

  df <- gbcbd_get_series(c(TR = 226), first_date = "2026-06-30",
                         last_date = "2026-07-02",
                         use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(nrow(df), 4L)
  expect_true("ref_date_end" %in% names(df))
  jul1 <- df[df$ref_date == as.Date("2026-07-01"), ]
  expect_equal(sort(jul1$value), c(0.1711, 0.1729))
  expect_equal(sort(jul1$ref_date_end), as.Date(c("2026-07-31", "2026-08-01")))
})

test_that("equal values on different periods are not merged", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      make_json_resp_tr(list(value = data.frame(
        CodigoSerie = 226L, Data = c("2026-10-01", "2026-10-01"),
        DataFim = c("2026-10-31", "2026-11-01"), Valor = c(0.1616, 0.1616)
      )))
    }
  )
  df <- gbcbd_get_series(226, first_date = "2026-10-01", last_date = "2026-10-01",
                         use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(nrow(df), 2L)
})

test_that("wide format keeps the period that ends last, with a warning", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = tr_mock()
  )

  expect_warning(
    df <- gbcbd_get_series(c(TR = 226), first_date = "2026-06-30",
                           last_date = "2026-07-02", format_data = "wide",
                           use_memoise = FALSE, be_quiet = FALSE),
    "extra period"
  )
  expect_equal(names(df), c("ref_date", "TR"))
  expect_equal(nrow(df), 3L)
  expect_equal(df$TR[df$ref_date == as.Date("2026-07-01")], 0.1729)
})

test_that("series without DataFim keep the old four columns", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      make_json_resp_tr(list(value = data.frame(
        CodigoSerie = 432L, Data = "2026-07-01", DataFim = NA, Valor = 15
      )))
    }
  )
  df <- gbcbd_get_series(432, first_date = "2026-07-01", last_date = "2026-07-01",
                         use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(names(df), c("ref_date", "value", "id_num", "series_name"))
})
