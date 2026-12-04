test_that("prepare_model_features is strictly causal (day t streams never leak into day t features)", {
  set.seed(1)
  n <- 60
  h <- tibble::tibble(
    track_id = "t1",
    date = seq.Date(as.Date("2025-01-01"), by = "day", length.out = n),
    streams = round(1e6 * exp(-0.01 * seq_len(n)) + rnorm(n, 0, 2e4))
  )
  f1 <- prepare_model_features(h)
  h_mut <- h
  h_mut$streams[n] <- 999999999
  f2 <- prepare_model_features(h_mut)

  for (col in c("rolling_7day", "rolling_14day", "rolling_30day", "lag_1", "lag_7", "pct_change_1", "pct_change_7", "momentum_7_30")) {
    expect_equal(f1[[col]][n], f2[[col]][n], info = paste("Leak detected in", col))
  }
})

test_that("build_projection_model and predict_streams forecast recursively with widening intervals", {
  set.seed(7)
  n <- 90
  d <- seq.Date(as.Date("2025-01-01"), by = "day", length.out = n)
  dow_eff <- c(1.0, 0.98, 0.97, 0.99, 1.08, 1.05, 0.95)[lubridate::wday(d, week_start = 1)]
  h <- tibble::tibble(
    track_id = "t1",
    date = d,
    streams = round(2e6 * exp(-0.008 * seq_len(n)) * dow_eff * exp(rnorm(n, 0, 0.03)))
  )
  m <- build_projection_model(h, method = "lm")
  fc <- predict_streams(m, h, days_ahead = 14)

  expect_equal(nrow(fc), 14L)
  expect_true(all(fc$predicted_streams > 0))
  expect_true(all(fc$lower_ci <= fc$predicted_streams))
  expect_true(all(fc$upper_ci >= fc$predicted_streams))
  # Recursive rollout should not be identically constant across days
  expect_gt(stats::sd(fc$predicted_streams), 0)
  # Horizon-widening interval at day 14 should be wider than day 1 (in log terms)
  expect_gt(log(fc$upper_ci[14] / pmax(fc$lower_ci[14], 1)), log(fc$upper_ci[1] / pmax(fc$lower_ci[1], 1)))
})
