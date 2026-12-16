#' Validates resample/agg/transform arguments of gbcbd_get_series
#'
#' @noRd
gbcbd_check_transform_args <- function(resample, agg, transform) {
  check_choice <- function(x, arg_name, choices, allow_null) {
    if (is.null(x) && allow_null) return(invisible(NULL))
    if (!is.character(x) || length(x) != 1 || is.na(x) || !(x %in% choices)) {
      null_txt <- if (allow_null) ' (or NULL)' else ''
      stop(paste0("Argument ", arg_name, " should be one of: ",
                  paste0("'", choices, "'", collapse = ', '), null_txt, '.'),
           call. = FALSE)
    }
    invisible(NULL)
  }

  check_choice(resample, 'resample', c('monthly', 'quarterly', 'annual'), TRUE)
  check_choice(agg, 'agg', c('last', 'mean', 'sum', 'compound'), FALSE)
  check_choice(transform, 'transform',
               c('diff', 'pct_change', 'yoy', 'acc12m', 'index100'), TRUE)
  invisible(NULL)
}

#' Returns the first day of the period that holds each date
#'
#' @noRd
gbcbd_period_start <- function(dates, resample) {
  lt <- as.POSIXlt(dates)
  year <- lt$year + 1900L
  month <- lt$mon + 1L

  if (resample == 'monthly') {
    start_month <- month
  } else if (resample == 'quarterly') {
    start_month <- ((month - 1L) %/% 3L) * 3L + 1L
  } else {
    start_month <- rep(1L, length(month))
  }

  as.Date(sprintf('%04d-%02d-01', year, start_month))
}

#' Aggregates (ref_date, value) into monthly, quarterly or annual periods
#'
#' Dates are the first day of each period. NA values are dropped first.
#'
#' @noRd
gbcbd_resample <- function(ref_date, value, resample, agg) {
  keep <- !is.na(value) & !is.na(ref_date)
  ref_date <- ref_date[keep]
  value <- value[keep]

  if (length(value) == 0L) {
    return(list(ref_date = as.Date(character()), value = numeric()))
  }

  ord <- order(ref_date)
  ref_date <- ref_date[ord]
  value <- value[ord]

  period <- gbcbd_period_start(ref_date, resample)
  agg_fun <- switch(
    agg,
    last = function(x) x[length(x)],
    mean = mean,
    sum = sum,
    compound = function(x) (prod(1 + x / 100) - 1) * 100
  )

  groups <- split(value, period)
  list(ref_date = as.Date(names(groups)),
       value = unname(vapply(groups, agg_fun, numeric(1))))
}

#' Finds, for each observation, the observation closest to one year earlier
#'
#' Returns an integer index per observation (NA when no earlier observation is
#' within \code{tolerance_days} of the same date one year before).
#'
#' @noRd
gbcbd_prior_year_index <- function(ref_date, tolerance_days = 15) {
  lt <- as.POSIXlt(ref_date)
  lt$year <- lt$year - 1L
  target <- as.Date(lt)

  n <- length(ref_date)
  idx <- rep(NA_integer_, n)
  lower <- findInterval(as.numeric(target), as.numeric(ref_date))

  for (i in seq_len(n)) {
    cand <- c(lower[i], lower[i] + 1L)
    cand <- cand[cand >= 1L & cand < i]
    if (length(cand) == 0L) next
    dist <- abs(as.numeric(ref_date[cand] - target[i]))
    best <- which.min(dist)
    if (dist[best] <= tolerance_days) idx[i] <- cand[best]
  }

  idx
}

#' Applies a derived transformation to (ref_date, value)
#'
#' Observations with NA values are dropped first. The output keeps only the
#' dates where the transformation is defined.
#'
#' @noRd
gbcbd_apply_transform <- function(ref_date, value, transform) {
  keep <- !is.na(value) & !is.na(ref_date)
  ref_date <- ref_date[keep]
  value <- value[keep]

  ord <- order(ref_date)
  ref_date <- ref_date[ord]
  value <- value[ord]

  n <- length(value)
  out_value <- rep(NA_real_, n)

  if (n > 0L) {
    if (transform == 'diff') {
      if (n > 1L) out_value[-1] <- diff(value)
    } else if (transform == 'pct_change') {
      if (n > 1L) {
        prev <- value[-n]
        out_value[-1] <- ifelse(prev != 0, (value[-1] / prev - 1) * 100, NA_real_)
      }
    } else if (transform == 'yoy') {
      prior <- gbcbd_prior_year_index(ref_date)
      ok <- !is.na(prior)
      prior_value <- value[prior[ok]]
      out_value[ok] <- ifelse(prior_value != 0,
                              (value[ok] / prior_value - 1) * 100,
                              NA_real_)
    } else if (transform == 'acc12m') {
      if (n >= 12L) {
        growth <- 1 + value / 100
        for (i in 12L:n) {
          out_value[i] <- (prod(growth[(i - 11L):i]) - 1) * 100
        }
      }
    } else if (transform == 'index100') {
      if (value[1] != 0) out_value <- value / value[1] * 100
    }
  }

  defined <- !is.na(out_value)
  list(ref_date = ref_date[defined], value = out_value[defined])
}

#' Applies resample and transform to one long-format series
#'
#' @noRd
gbcbd_transform_long <- function(df, resample, agg, transform) {
  ref_date <- df$ref_date
  value <- df$value

  if (!is.null(resample)) {
    res <- gbcbd_resample(ref_date, value, resample, agg)
    ref_date <- res$ref_date
    value <- res$value
  }

  if (!is.null(transform)) {
    res <- gbcbd_apply_transform(ref_date, value, transform)
    ref_date <- res$ref_date
    value <- res$value
  }

  dplyr::tibble(
    ref_date = as.Date(ref_date),
    value = as.numeric(value),
    id_num = rep(df$id_num[1], length(value)),
    series_name = rep(df$series_name[1], length(value))
  )
}
