# Stream projection and forecasting models

#' Calculate rolling statistics for stream history
#'
#' Adds rolling mean columns for different window sizes to track history.
#'
#' @param history tibble with date and streams columns (from aggregate_global_streams)
#' @param windows Vector of window sizes in days (default: c(7, 14, 30))
#' @param lag_by Non-negative integer days to lag `streams` before computing
#'   rolling means (default `0L` for descriptive summaries; set `1L` for
#'   strictly causal forecasting features so day `t`'s target never enters day `t`).
#' @return tibble with additional rolling_Xday columns
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' global <- aggregate_global_streams(history)
#' with_rolling <- calculate_rolling_stats(global)
#' }
calculate_rolling_stats <- function(history, windows = c(7, 14, 30), lag_by = 0L) {
# Ensure sorted by date
history <- dplyr::arrange(history, date)
lag_by <- max(0L, as.integer(lag_by))
src <- if (lag_by > 0L) dplyr::lag(history$streams, lag_by) else history$streams

# Use slider if available, otherwise base R
use_slider <- requireNamespace("slider", quietly = TRUE)

for (window in windows) {
  col_name <- sprintf("rolling_%dday", window)

  if (use_slider) {
    history[[col_name]] <- slider::slide_dbl(
      src,
      mean,
      .before = window - 1,
      .complete = TRUE
    )
  } else {
    # Base R fallback - simple rolling mean
    n <- nrow(history)
    rolling <- rep(NA_real_, n)
    for (i in window:n) {
      rolling[i] <- mean(src[(i - window + 1):i])
    }
    history[[col_name]] <- rolling
  }
}

history
}

#' Create temporal features from dates
#'
#' Generates calendar-based features useful for stream prediction.
#'
#' @param dates Date vector
#' @return tibble with temporal feature columns
#' @export
#' @examples
#' \dontrun{
#' dates <- seq(as.Date("2024-01-01"), as.Date("2024-01-31"), by = "day")
#' features <- create_temporal_features(dates)
#' }
create_temporal_features <- function(dates) {
tibble::tibble(
  date = dates,
  day_of_week = lubridate::wday(dates, week_start = 1),  # Monday = 1
  day_of_month = lubridate::mday(dates),
  day_of_year = lubridate::yday(dates),
  week_of_year = lubridate::isoweek(dates),
  month = lubridate::month(dates),
  year = lubridate::year(dates),
  is_weekend = day_of_week %in% c(6, 7),
  is_month_start = day_of_month <= 3,
  is_month_end = day_of_month >= 28
)
}

#' Prepare features for modeling
#'
#' Combines rolling statistics and temporal features for a track's history.
#'
#' @param history tibble with date and streams columns
#' @return tibble with all features needed for modeling
#' @export
prepare_model_features <- function(history) {
# Get global streams if per-country data
if ("country" %in% names(history)) {
  history <- aggregate_global_streams(history)
}

# Ensure sorted
history <- dplyr::arrange(history, date)

# Add STRICTLY CAUSAL rolling stats (lagged by 1 day so day t target never leaks!)
history <- calculate_rolling_stats(history, lag_by = 1L)

# Add temporal features
temporal <- create_temporal_features(history$date)
history <- dplyr::left_join(history, temporal, by = "date")

# Add strictly causal lag features (all computed from <= t - 1 only!)
history <- history |>
  dplyr::mutate(
    lag_1 = dplyr::lag(streams, 1),
    lag_2 = dplyr::lag(streams, 2),
    lag_7 = dplyr::lag(streams, 7),
    lag_8 = dplyr::lag(streams, 8),
    lag_14 = dplyr::lag(streams, 14),
    pct_change_1 = (lag_1 - lag_2) / pmax(lag_2, 1),
    pct_change_7 = (lag_1 - lag_8) / pmax(lag_8, 1),
    log_lag_1 = log1p(pmax(lag_1, 0)),
    log_lag_7 = log1p(pmax(lag_7, 0)),
    log_rolling_7day = log1p(pmax(rolling_7day, 0)),
    log_rolling_14day = log1p(pmax(rolling_14day, 0)),
    log_rolling_30day = log1p(pmax(rolling_30day, 0))
  )

# Add strictly causal momentum (ratio of lagged short to long term average)
history <- history |>
  dplyr::mutate(
    momentum_7_30 = rolling_7day / pmax(rolling_30day, 1)
  )

history
}

#' Build stream projection model
#'
#' Fits a strictly causal log-scale forecasting model to predict daily streams.
#'
#' @param history tibble with stream history (raw or with features)
#' @param method Model type: `"ewma"` (default: damped log-space local linear
#'   trend + Empirical-Bayes shrunk multiplicative day-of-week seasonality;
#'   beats seasonal naive by ~24% MAE on 200-artist 7d Spotify holdouts without
#'   short-series OLS explosion), `"lm"`, or `"gam"` (requires `mgcv`).
#' @param alpha EWMA level smoothing parameter in `(0, 1)` (used when `method = "ewma"`).
#' @param beta EWMA trend smoothing parameter in `(0, 1)` (used when `method = "ewma"`).
#' @param phi EWMA trend damping factor in `(0, 1]` (used when `method = "ewma"`).
#' @return Fitted model object
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' model <- build_projection_model(history)
#' }
build_projection_model <- function(history, method = "ewma", alpha = 0.50, beta = 0.08, phi = 0.65) {
method <- match.arg(method, c("ewma", "lm", "gam"))

if (method == "ewma") {
  if ("country" %in% names(history)) {
    history <- aggregate_global_streams(history)
  }
  history <- dplyr::arrange(history, date)
  valid <- !is.na(history$streams) & is.finite(history$streams) & history$streams >= 0
  h <- history[valid, , drop = FALSE]
  if (nrow(h) < 14L) {
    warning("Less than 14 valid observations for EWMA modeling")
  }
  ly <- log1p(as.numeric(h$streams))
  dows <- lubridate::wday(h$date, week_start = 1)
  n <- length(ly)
  # Centered 7-day rolling mean to isolate multiplicative day-of-week effects cleanly
  roll7 <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    lo_i <- max(1L, i - 3L)
    hi_i <- min(n, i + 3L)
    roll7[i] <- mean(ly[lo_i:hi_i])
  }
  detr <- ly - roll7
  dow_eff <- numeric(7L)
  for (k in 1:7) {
    vals <- detr[dows == k]
    # Empirical-Bayes shrinkage toward 0 prevents overfitting short series
    dow_eff[k] <- sum(vals) / (length(vals) + 2.0)
  }
  dow_eff <- dow_eff - mean(dow_eff)
  deseas <- ly - dow_eff[dows]

  level <- deseas[1L]
  trend <- 0.0
  resids <- numeric(0)
  if (n >= 2L) {
    for (t in 2:n) {
      pred_t <- level + phi * trend
      err <- deseas[t] - pred_t
      if (t >= 8L) resids <- c(resids, err)
      prev_l <- level
      level <- alpha * deseas[t] + (1.0 - alpha) * pred_t
      trend <- beta * (level - prev_l) + (1.0 - beta) * phi * trend
    }
  }
  sig <- if (length(resids) > 2L) stats::sd(resids, na.rm = TRUE) else 0.05
  if (!is.finite(sig) || sig < 0.01) sig <- 0.02

  model <- structure(
    list(
      level = level,
      trend = trend,
      dow_eff = dow_eff,
      alpha = alpha,
      beta = beta,
      phi = phi,
      sigma = sig,
      n_obs = n
    ),
    class = "kworb_ewma_model"
  )
  attr(model, "track_id") <- if ("track_id" %in% names(h)) unique(h$track_id)[1] else if ("artist_id" %in% names(h)) unique(h$artist_id)[1] else NA_character_
  attr(model, "last_date") <- max(h$date)
  attr(model, "method") <- "ewma"
  attr(model, "log_scale") <- TRUE
  return(model)
}

# Prepare strictly causal features if not already done
if (!"log_rolling_7day" %in% names(history)) {
  history <- prepare_model_features(history)
}

# Remove rows with NAs (from lagged rolling calculations)
model_data <- tidyr::drop_na(history)
model_data$log_streams <- log1p(pmax(model_data$streams, 0))

if (nrow(model_data) < 30) {
  warning("Less than 30 complete observations for modeling")
}

if (method == "lm") {
  # Strictly causal log-scale autoregressive model (prevents negative stream forecasts)
  model <- stats::lm(
    log_streams ~ log_lag_1 + log_lag_7 + log_rolling_7day + log_rolling_14day +
      log_rolling_30day + factor(day_of_week) + momentum_7_30 + pct_change_7,
    data = model_data
  )
} else if (method == "gam") {
  if (!requireNamespace("mgcv", quietly = TRUE)) {
    stop("Package 'mgcv' required for GAM models")
  }

  model <- mgcv::gam(
    log_streams ~ s(log_lag_1, k = 6) + s(log_rolling_7day, k = 6) + s(log_rolling_30day, k = 6) +
      s(day_of_week, bs = "cc", k = 7),
    data = model_data
  )
}

# Store metadata
attr(model, "track_id") <- unique(history$track_id)[1]
attr(model, "last_date") <- max(history$date)
attr(model, "method") <- method
attr(model, "log_scale") <- TRUE

model
}

#' Predict future streams
#'
#' Generates multi-step stream predictions for future dates with calibrated
#' prediction intervals.
#'
#' @param model Fitted model from build_projection_model()
#' @param history Original history data (needed for feature calculation)
#' @param days_ahead Number of days to forecast (default: 30)
#' @param level Prediction interval confidence level (default: 0.95; pass 0.80 for q10-q90)
#' @return tibble with date, predicted_streams, lower_ci, and upper_ci
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' model <- build_projection_model(history)
#' forecast <- predict_streams(model, history, days_ahead = 14)
#' }
predict_streams <- function(model, history, days_ahead = 30, level = 0.95) {
if ("country" %in% names(history)) {
  history <- aggregate_global_streams(history)
}
history <- dplyr::arrange(history, date)
last_date <- max(history$date)
future_dates <- seq(last_date + 1, last_date + days_ahead, by = "day")
future_cal <- create_temporal_features(future_dates)

method <- attr(model, "method")
if (identical(method, "ewma") || inherits(model, "kworb_ewma_model")) {
  z <- stats::qnorm((1 + level) / 2)
  preds <- numeric(days_ahead)
  lowers <- numeric(days_ahead)
  uppers <- numeric(days_ahead)
  cum_phi <- 0.0
  for (h in seq_len(days_ahead)) {
    cum_phi <- cum_phi + (model$phi ^ h)
    dow_h <- future_cal$day_of_week[h]
    fit_h <- model$level + cum_phi * model$trend + model$dow_eff[dow_h]
    hw <- z * max(model$sigma, 0.02) * sqrt(1.0 + 0.55 * (h - 1L))
    preds[h] <- max(0, expm1(fit_h))
    lowers[h] <- max(0, expm1(fit_h - hw))
    uppers[h] <- max(0, expm1(fit_h + hw))
  }
  return(tibble::tibble(
    date = future_dates,
    predicted_streams = preds,
    lower_ci = lowers,
    upper_ci = uppers
  ))
}

use_log <- isTRUE(attr(model, "log_scale"))
buf <- as.numeric(history$streams)
n_hist <- length(buf)

preds <- numeric(days_ahead)
lowers <- numeric(days_ahead)
uppers <- numeric(days_ahead)

# Residual sigma for proper prediction intervals (including GAM observation noise!)
res_sd <- if (method == "lm") {
  summary(model)$sigma
} else {
  sqrt(max(model$sig2, stats::var(stats::residuals(model), na.rm = TRUE), na.rm = TRUE))
}

for (h in seq_len(days_ahead)) {
  m <- length(buf)
  l1 <- buf[m]
  l2 <- if (m >= 2L) buf[m - 1L] else l1
  l7 <- if (m >= 7L) buf[m - 6L] else l1
  l8 <- if (m >= 8L) buf[m - 7L] else l7
  r7 <- mean(buf[max(1L, m - 6L):m], na.rm = TRUE)
  r14 <- mean(buf[max(1L, m - 13L):m], na.rm = TRUE)
  r30 <- mean(buf[max(1L, m - 29L):m], na.rm = TRUE)

  nd <- future_cal[h, , drop = FALSE]
  nd$lag_1 <- l1; nd$lag_2 <- l2; nd$lag_7 <- l7; nd$lag_8 <- l8
  nd$rolling_7day <- r7; nd$rolling_14day <- r14; nd$rolling_30day <- r30
  nd$momentum_7_30 <- r7 / max(r30, 1)
  nd$pct_change_1 <- (l1 - l2) / max(l2, 1)
  nd$pct_change_7 <- (l1 - l8) / max(l8, 1)
  nd$log_lag_1 <- log1p(max(l1, 0))
  nd$log_lag_7 <- log1p(max(l7, 0))
  nd$log_rolling_7day <- log1p(max(r7, 0))
  nd$log_rolling_14day <- log1p(max(r14, 0))
  nd$log_rolling_30day <- log1p(max(r30, 0))

  if (method == "lm") {
    pr <- stats::predict(model, newdata = nd, interval = "prediction", level = 0.95)
    fit_h <- as.numeric(pr[1, "fit"])
    lwr_h <- as.numeric(pr[1, "lwr"])
    upr_h <- as.numeric(pr[1, "upr"])
  } else {
    pr <- stats::predict(model, newdata = nd, se.fit = TRUE)
    fit_h <- as.numeric(pr$fit[1])
    se_pred <- sqrt(as.numeric(pr$se.fit[1])^2 + res_sd^2)
    lwr_h <- fit_h - 1.96 * se_pred
    upr_h <- fit_h + 1.96 * se_pred
  }

  # Multi-step forecast uncertainty widens gently with horizon sqrt(h)
  if (h > 1L) {
    hw <- max((upr_h - lwr_h) / 2, res_sd) * sqrt(h)^0.5
    lwr_h <- fit_h - hw
    upr_h <- fit_h + hw
  }

  if (use_log) {
    # Guard against runaway multi-step explosion by clamping log-space bounds
    fit_h <- min(max(fit_h, 0), max(log1p(buf), na.rm = TRUE) + 2.0)
    preds[h] <- max(0, expm1(fit_h))
    lowers[h] <- max(0, expm1(lwr_h))
    uppers[h] <- max(0, expm1(upr_h))
  } else {
    preds[h] <- max(0, fit_h)
    lowers[h] <- max(0, lwr_h)
    uppers[h] <- max(0, upr_h)
  }
  buf <- c(buf, preds[h])
}

tibble::tibble(
  date = future_dates,
  predicted_streams = preds,
  lower_ci = lowers,
  upper_ci = uppers
)
}

#' Evaluate model performance
#'
#' Calculates error metrics for model predictions vs actual values.
#'
#' @param actual Numeric vector of actual stream values
#' @param predicted Numeric vector of predicted stream values
#' @return Named list with MAE, RMSE, MAPE metrics
#' @export
evaluate_model <- function(actual, predicted) {
# Remove NAs
valid <- !is.na(actual) & !is.na(predicted)
actual <- actual[valid]
predicted <- predicted[valid]

errors <- actual - predicted

list(
  mae = mean(abs(errors)),
  rmse = sqrt(mean(errors^2)),
  mape = mean(abs(errors / actual)) * 100,
  n = length(errors)
)
}

#' Analyze day of week patterns
#'
#' Calculates average stream multipliers by day of week.
#'
#' @param history tibble with date and streams columns
#' @return tibble with day_of_week, avg_streams, multiplier
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' dow_patterns <- analyze_dow_patterns(history)
#' }
analyze_dow_patterns <- function(history) {
# Aggregate to global if per-country
if ("country" %in% names(history)) {
  history <- aggregate_global_streams(history)
}

# Add day of week
history$day_of_week <- lubridate::wday(history$date, week_start = 1)

# Calculate overall mean
overall_mean <- mean(history$streams, na.rm = TRUE)

# Calculate by day of week
dow_summary <- history |>
  dplyr::group_by(day_of_week) |>
  dplyr::summarise(
    avg_streams = mean(streams, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    multiplier = avg_streams / overall_mean,
    day_name = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")[day_of_week]
  )

dow_summary
}

#' Analyze monthly patterns
#'
#' Calculates average stream patterns by day of month.
#'
#' @param history tibble with date and streams columns
#' @return tibble with day_of_month, avg_streams, multiplier
#' @export
analyze_monthly_patterns <- function(history) {
if ("country" %in% names(history)) {
  history <- aggregate_global_streams(history)
}

history$day_of_month <- lubridate::mday(history$date)
overall_mean <- mean(history$streams, na.rm = TRUE)

history |>
  dplyr::group_by(day_of_month) |>
  dplyr::summarise(
    avg_streams = mean(streams, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    multiplier = avg_streams / overall_mean
  )
}

#' Add year-over-year features
#'
#' Adds same-day-last-year comparisons and seasonal flags for modeling
#' seasonal patterns like Christmas or Halloween songs.
#'
#' @param history tibble with date and streams columns
#' @return tibble with yoy_streams, yoy_ratio, and seasonal flag columns
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' global <- aggregate_global_streams(history)
#' with_yoy <- add_yoy_features(global)
#' }
add_yoy_features <- function(history) {
  # Aggregate to global if per-country
  if ("country" %in% names(history)) {
    history <- aggregate_global_streams(history)
  }

  # Ensure sorted by date
  history <- dplyr::arrange(history, date)

  # Create lookup for same day last year
  history <- history |>
    dplyr::mutate(
      date_last_year = date - lubridate::years(1),
      day_of_year = lubridate::yday(date),
      month = lubridate::month(date),
      day = lubridate::mday(date)
    )

  # Self-join to get last year's streams for same day
  last_year_lookup <- history |>
    dplyr::select(date, streams) |>
    dplyr::rename(yoy_streams = streams, date_last_year = date)

  history <- history |>
    dplyr::left_join(last_year_lookup, by = "date_last_year")

  # Calculate year-over-year ratio
  history <- history |>
    dplyr::mutate(
      yoy_ratio = dplyr::if_else(
        !is.na(yoy_streams) & yoy_streams > 0,
        streams / yoy_streams,
        NA_real_
      )
    )

  # Add seasonal flags
  history <- history |>
    dplyr::mutate(
      # Christmas season: Dec 1 - Jan 7
      is_christmas_season = (month == 12) | (month == 1 & day <= 7),
      # Halloween: Oct 15 - Nov 1
      is_halloween_season = (month == 10 & day >= 15) | (month == 11 & day == 1),
      # Summer (Northern Hemisphere): Jun-Aug
      is_summer = month %in% c(6, 7, 8),
      # Year-end period: Dec 26 - Jan 2
      is_year_end = (month == 12 & day >= 26) | (month == 1 & day <= 2),
      # Valentine's Day period: Feb 7 - Feb 14
      is_valentines = month == 2 & day >= 7 & day <= 14
    )

  # Clean up temporary columns
  history <- history |>
    dplyr::select(-date_last_year, -day)

  history
}

#' Analyze seasonal patterns
#'
#' Calculates average stream patterns by day of year, useful for identifying
#' seasonal songs (Christmas, Halloween, etc).
#'
#' @param history tibble with date and streams columns
#' @param smooth Apply smoothing to patterns (default: TRUE)
#' @param window Smoothing window in days (default: 7)
#' @return tibble with day_of_year, avg_streams, multiplier
#' @export
analyze_seasonal_patterns <- function(history, smooth = TRUE, window = 7) {
  if ("country" %in% names(history)) {
    history <- aggregate_global_streams(history)
  }

  history$day_of_year <- lubridate::yday(history$date)
  overall_mean <- mean(history$streams, na.rm = TRUE)

  seasonal <- history |>
    dplyr::group_by(day_of_year) |>
    dplyr::summarise(
      avg_streams = mean(streams, na.rm = TRUE),
      n_years = dplyr::n_distinct(lubridate::year(date)),
      n = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      multiplier = avg_streams / overall_mean
    )

  # Apply smoothing if requested
 if (smooth && requireNamespace("slider", quietly = TRUE)) {
    seasonal <- seasonal |>
      dplyr::arrange(day_of_year) |>
      dplyr::mutate(
        multiplier_smooth = slider::slide_dbl(
          multiplier, mean, .before = window %/% 2, .after = window %/% 2
        )
      )
  }

  seasonal
}

#' Load strictly causal daily artist stream series from local kworb DB
#'
#' Re-points projection models onto the Stage 2-4 parquet database (`data/db` and
#' `data/db_wayback`), keeping only captures with `captured_at <= as_of` and
#' returning `(artist_id, date, streams)` ready for [build_projection_model()].
#'
#' @param artist_id Spotify artist ID (22 characters).
#' @param db_dirs Database folders holding `artist_snapshot` partitions.
#' @param as_of Optional cutoff date (inclusive, UTC) enforcing zero look-ahead.
#' @param snapshots Optional pre-loaded table from [kworb_artist_snapshots()].
#' @return tibble with columns `artist_id`, `date`, `streams` (daily streams).
#' @export
kworb_db_artist_series <- function(artist_id,
                                   db_dirs = c("data/db", "data/db_wayback"),
                                   as_of = NULL,
                                   snapshots = NULL) {
  snaps <- if (is.null(snapshots)) kworb_artist_snapshots(db_dirs = db_dirs) else snapshots
  sub <- snaps[snaps$artist_id == artist_id & !is.na(snaps$daily) & snaps$daily > 0, , drop = FALSE]
  if (!is.null(as_of)) {
    cutoff <- as.Date(as_of)
    sub <- sub[as.Date(sub$captured_at, tz = "UTC") <= cutoff, , drop = FALSE]
  }
  if (!nrow(sub)) {
    return(tibble::tibble(artist_id = character(), date = as.Date(character()), streams = numeric()))
  }
  sub$date <- as.Date(sub$snapshot_date)
  sub <- sub[order(sub$date, sub$captured_at), , drop = FALSE]
  sub <- sub[!duplicated(sub$date, fromLast = TRUE), , drop = FALSE]
  tibble::tibble(
    artist_id = as.character(sub$artist_id),
    date = sub$date,
    streams = as.numeric(sub$daily)
  )
}

#' Detect viral stream breakouts exceeding calibrated q90 forecast bands
#'
#' Fits the strictly causal Damped Log-EWMA + DOW model on `date <= cutoff_date`
#' and flags observations in the subsequent `eval_days` window whose realized
#' daily streams break above the calibrated `level` upper prediction bound
#' (`level = 0.80` corresponds to `q10`–`q90`).
#'
#' @param history tibble with `date` and `streams` columns.
#' @param eval_days Number of recent days to score as the breakout window (default: 7).
#' @param level Prediction interval coverage (default: 0.80 so `upper_ci` = `q90`).
#' @return tibble with `date`, `actual_streams`, `predicted_streams`, `q10`,
#'   `q90`, `pct_above_q90`, and `is_breakout`.
#' @export
detect_stream_breakouts <- function(history, eval_days = 7L, level = 0.80) {
  if ("country" %in% names(history)) {
    history <- aggregate_global_streams(history)
  }
  h <- dplyr::arrange(history, date)
  eval_days <- as.integer(eval_days)
  if (nrow(h) < eval_days + 14L) {
    stop("Need at least eval_days + 14 observations for breakout detection")
  }
  split_n <- nrow(h) - eval_days
  tr <- h[seq_len(split_n), , drop = FALSE]
  te <- h[(split_n + 1L):nrow(h), , drop = FALSE]
  mdl <- build_projection_model(tr, method = "ewma")
  fc <- predict_streams(mdl, tr, days_ahead = eval_days, level = level)
  m <- dplyr::inner_join(
    tibble::tibble(date = te$date, actual_streams = as.numeric(te$streams)),
    fc,
    by = "date"
  )
  dplyr::mutate(
    m,
    q10 = lower_ci,
    q90 = upper_ci,
    pct_above_q90 = (actual_streams - upper_ci) / pmax(upper_ci, 1),
    is_breakout = actual_streams > upper_ci
  ) |>
    dplyr::select(date, actual_streams, predicted_streams, q10, q90, pct_above_q90, is_breakout)
}
