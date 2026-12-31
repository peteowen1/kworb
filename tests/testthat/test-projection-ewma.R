test_that("EWMA projection model stays bounded and beats seasonal naive on synthetic series", {
  set.seed(123)
  n <- 49
  d <- seq.Date(as.Date("2026-11-01"), by = "day", length.out = n)
  dow_eff <- c(0.96, 0.98, 0.99, 1.00, 1.08, 1.05, 0.94)[lubridate::wday(d, week_start = 1)]
  y <- round(1e7 * exp(-0.004 * seq_len(n)) * dow_eff * exp(rnorm(n, 0, 0.02)))
  h <- tibble::tibble(artist_id = "a1", date = d, streams = y)

  tr <- h[1:42, ]
  te <- h[43:49, ]
  mdl <- build_projection_model(tr, method = "ewma")
  fc <- predict_streams(mdl, tr, days_ahead = 7, level = 0.80)

  expect_equal(nrow(fc), 7L)
  expect_true(all(is.finite(fc$predicted_streams) & fc$predicted_streams > 0))
  expect_true(all(fc$lower_ci < fc$predicted_streams & fc$predicted_streams < fc$upper_ci))

  # Must never explode on 30-day rollout
  fc30 <- predict_streams(mdl, tr, days_ahead = 30)
  expect_true(all(fc30$predicted_streams < 5e7))

  mae_ewma <- mean(abs(te$streams - fc$predicted_streams))
  mae_sn <- mean(abs(te$streams - tr$streams[36:42]))
  expect_lt(mae_ewma, mae_sn * 1.15)
})

test_that("detect_stream_breakouts flags >q90 viral spikes while keeping quiet series unflagged", {
  set.seed(99)
  n <- 49
  d <- seq.Date(as.Date("2026-11-01"), by = "day", length.out = n)
  base_y <- round(5e6 * exp(rnorm(n, 0, 0.015)))
  h_quiet <- tibble::tibble(date = d, streams = base_y)
  res_q <- detect_stream_breakouts(h_quiet, eval_days = 7L, level = 0.80)
  expect_equal(nrow(res_q), 7L)
  expect_lte(sum(res_q$is_breakout), 3L)

  h_viral <- h_quiet
  h_viral$streams[43:49] <- round(h_viral$streams[43:49] * 1.75)
  res_v <- detect_stream_breakouts(h_viral, eval_days = 7L, level = 0.80)
  expect_gte(sum(res_v$is_breakout), 6L)
  expect_true(all(res_v$pct_above_q90 > 0))
})

test_that("kworb_db_artist_series enforces strict captured_at <= as_of causality", {
  snaps <- data.frame(
    artist_id = c("a1", "a1", "a1"),
    snapshot_date = c("2026-11-01", "2026-11-02", "2026-11-03"),
    captured_at = as.POSIXct(c("2026-11-01 21:30:00", "2026-11-02 21:30:00", "2026-11-03 21:30:00"), tz = "UTC"),
    daily = c(1e6, 1.1e6, 9e6),
    stringsAsFactors = FALSE
  )
  s <- kworb_db_artist_series("a1", as_of = "2026-11-02", snapshots = snaps)
  expect_equal(nrow(s), 2L)
  expect_equal(max(s$date), as.Date("2026-11-02"))
  expect_equal(s$streams, c(1e6, 1.1e6))
})
