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
#' Fits a strictly causal log-scale autoregressive linear or GAM model to
#' predict daily streams using lagged (`<= t-1`) rolling windows and calendar
#' effects.
#'
#' @param history tibble with stream history (raw or with features)
#' @param method Model type: "lm" (default), or "gam" (requires mgcv)
#' @return Fitted model object
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' model <- build_projection_model(history)
#' }
build_projection_model <- function(history, method = "lm") {
method <- match.arg(method, c("lm", "gam"))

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
#' Generates recursive day-by-day stream predictions for future dates, updating
#' lagged rolling averages and momentum dynamically at each horizon step.
#'
#' @param model Fitted model from build_projection_model()
#' @param history Original history data (needed for feature calculation)
#' @param days_ahead Number of days to forecast (default: 30)
#' @return tibble with date, predicted_streams, and confidence intervals
#' @export
#' @examples
#' \dontrun{
#' history <- load_track_history("53iuhJlwXhSER5J2IYYv1W")
#' model <- build_projection_model(history)
#' forecast <- predict_streams(model, history, days_ahead = 14)
#' }
predict_streams <- function(model, history, days_ahead = 30) {
if ("country" %in% names(history)) {
  history <- aggregate_global_streams(history)
}
history <- dplyr::arrange(history, date)
last_date <- max(history$date)
future_dates <- seq(last_date + 1, last_date + days_ahead, by = "day")
future_cal <- create_temporal_features(future_dates)

method <- attr(model, "method")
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
