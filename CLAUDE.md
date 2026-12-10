# CLAUDE.md — kworb

R package for scraping and analyzing Spotify streaming data from [kworb.net](https://kworb.net). Daily/weekly chart scraping, per-track history with per-country breakdowns, and stream-projection models. Sister package to [`spotify/`](../spotify/) (Spotify Charts) — kworb tends to have richer per-track time-series, spotify has cleaner regional snapshots.

## Development Commands

```r
devtools::load_all()    # Iterative dev
devtools::document()    # Regenerate NAMESPACE + man/ (never edit NAMESPACE manually)
devtools::test()        # Run tests
devtools::check()       # Full R CMD check
```

## Pipeline

The live pipeline is the kworb database below (capture-raw.yml -> parse_raw.R -> publish_db.R). The old per-request scrape path
(`scrape_chart()`, `save_*` / `upload_release_data()`, `daily-scrape.yml`) was deleted 18 Nov 2026 (plan Stage 4 / review item W12).
What is left of the old package is the projection side, kept for the Stage 5 re-point at `kworb_asof()`:

```
scrape_track_history(track_id)   -> per-country daily stream history (one live request; polite_read_html)
  -> aggregate_global_streams()  -> roll per-country up to global daily series
  -> create_temporal_features()  -> DOW / seasonal / monthly + rolling stats
  -> build_projection_model()    -> forecast future streams
  -> predict_streams()           -> apply
```

23 exports across 9 R files.

## The kworb database (docs/plans/kworb-db.md) — the current path

The old scrape pipeline was mostly broken (plan section 1.1); it has been replaced stage by stage:

```
capture-raw.yml (daily 21:30 UTC, on master)
  inst/scripts/capture_raw.R   → raw pages saved exactly as received → mediadata release kworb-raw-YYYY-MM (one tar + manifest a run)
  inst/scripts/parse_raw.R     → parse_raw_file() per page → checks PER CAPTURE (bad captures → <db>/_quarantine.csv, the run
                                 fails only if the newest day's capture is bad; track pages: more than 5 bad on the newest day) → <db>/<table>/month=<capture month>/part.parquet
  inst/scripts/publish_db.R    → mediadata release kworb-db: <table>__YYYY-MM.parquet (sizes verified)
inst/scripts/backfill_tracks.R  → one-off B6 (backfill-tracks.yml, dispatch only): track pages of every track on the global daily
                                 chart since KWORB_SINCE (from the chart_totals `days` difference) → one tar into kworb-raw-YYYY-MM
inst/scripts/backfill_wayback.R → Wayback copies (one a day) of artists / global daily / weekly / daily totals → data/raw_wayback/
                                 (<slug>__wb<archive ts>.html.gz + manifest.csv); parsed to data/db_wayback, published as
                                 <table>__wayback__YYYY-MM.parquet (publish_db.R prefix 'wayback__') so the daily job never touches them
```

- Tables: `chart_entry` (daily top-200, 77 countries), `chart_totals` (global daily Totals), `artist_snapshot` (artists.html,
  no page date: dated by capture), `track_chart` (track pages: one row per track x chart x date, collapsed over the month's
  captures with `first_captured_at` / `last_captured_at`, `n_obs` and first / last values; as-of uses `first_captured_at` and the
  `*_first` values) and `track_page_summary` (each track page capture's Total and Peak rows, every capture kept).
  `artist_totals` and `artist_song_snapshot` (artist `_songs` pages, kworb#16: each watchlist artist once a week by
  `kworb_weekday_of()`; exact all-time streams for an artist's top 500 tracks; `song_table_truncated` when it has more).
- **Track pages:** the daily table is the last 31 ROWS (days the track charted anywhere), not the last 31 days, so it can reach
  back a year. Weekly dates are Sundays to 22 Mar 2015, Thursdays after. Weekly charts of 22 Mar - 30 Jul 2015 run past 200.
  The Global weekly Total is not the sum of the weekly rows (154 of 200 pages, 11 Nov): stored as the page states it.
- Every row has both clocks: the day the numbers describe (`chart_date` / `snapshot_date`) and
  `captured_at` (for Wayback: when the archive captured it). An as-of query must use `captured_at <= date`.
- **Two eras on the artists page, never mix:** `era = "chart"` (to Mar 2023: streams while on the charts, exact integers) and
  `era = "all"` (from Apr 2023: every stream, millions to 0.1). `layout` names the page layout the row came from.
- Cut-off archive copies are parsed up to the cut and flagged `page_truncated`; frozen markets (Cyprus, Malta, Russia) `chart_frozen`.
- **`inst/scripts/*.R` must call unexported functions as `kworb:::name`.** Locally they run under `devtools::load_all()`, where a
  bare internal name works; the capture-raw workflow runs them on the installed package, where it does not (10 Nov 2026: a bare
  `kworb_parser_version()` failed the CI rebuild on 834 of 834 files; fixed in kworb#13). Test a script from outside the repo root.
- `kworb_db_summary(db_dir)` lists tables x months x rows. Local folders: `data/raw`, `data/raw_wayback`, `data/db`, `data/db_wayback`
  (all under `data/`, gitignored).

## Module Map

| File | Purpose |
|------|---------|
| `scrape_track.R` | `scrape_track_history()`, `scrape_all_tracks()`, `get_track_metadata()`, `debug_track_page()` (live single requests, kept for the projection demo in `data-raw/`), plus `aggregate_global_streams()` |
| `projection_models.R` | `calculate_rolling_stats()`, `create_temporal_features()`, `add_yoy_features()`, `analyze_dow_patterns()`, `analyze_monthly_patterns()`, `analyze_seasonal_patterns()`, `build_projection_model()`, `predict_streams()` (recursive day-by-day rollout; models are fitted on a log scale, `attr(model, "log_scale")`), `evaluate_model()`, `prepare_model_features()` |
| `fetch_raw.R` | `fetch_raw()`, `fetch_raw_pages()`, `parse_index_country_codes()`: one request, body saved untouched, manifest row, STOP on 429/403 (Stage 1) |
| `parse_raw.R` | `parse_raw_file()` and the page parsers (every layout back to 2016), `assert_coverage()` (Stage 2-3) |
| `db.R` | `kworb_db_summary()` |
| `asof.R` | `kworb_artist_snapshots()` (load `artist_snapshot` from `data/db` + `data/db_wayback`), `kworb_asof()` (plan 3.4: an artist's total or window streams as of a day, strict on `captured_at`; method exact / last_before / interpolated / not_listed / missing; cut-off copies never read as "not listed") |
| `utils.R` + `globals.R` + `zzz.R` | Helpers (the string helpers are now used only by `scrape_track.R`) + NSE globals + onLoad |

## Data Persistence

The database lives as parquet under `data/` and in the `mediadata` GitHub releases (`kworb-raw-YYYY-MM`, `kworb-db`); see the database section. The old `peteowen1/kworb` `data` release (999 assets, Dec 2025 to Nov 2026 chart files) is still up until plan Stage 5 re-imports it. Prefer parquet/CSV over RDS.

## Key Conventions

- **`pos_change` is character** — kworb encodes chart movement as `"NEW"`, `"+5"`, `"-2"`, `"="`. Don't try to coerce to numeric without handling those tokens.
- **`days` is cumulative chart tenure**, not streams. `streams_daily` / `streams_7day` / `streams_total` are the streaming columns.
- **Rolling stats**: default windows are `c(7, 14, 30)` days. `calculate_rolling_stats()` requires the input sorted by date; it sorts defensively but the caller should still pass sorted data.
- **`aggregate_global_streams()` collapses per-country → global daily** before projection. Always feed the aggregated series into `build_projection_model()`, not raw per-country.

## Analysis Pattern (projection demo, data-raw/stream_projections.R)

```r
devtools::load_all()
history  <- scrape_track_history("53iuhJlwXhSER5J2IYYv1W")  # one live request, per-country daily
global   <- aggregate_global_streams(history)
features <- create_temporal_features(global$date) # see the script for the full chain
```

Plan Stage 5 re-points this at `kworb_asof()`.

## Data Locations

- Local: `data/raw`, `data/raw_wayback`, `data/db`, `data/db_wayback` (gitignored). Releases: `mediadata` (private).

