# CLAUDE.md — kworb

R package for scraping and analyzing Spotify streaming data from [kworb.net](https://kworb.net) (daily/weekly charts, per-track country histories, stream projections; sister to archived `../spotify/`). Standard `devtools::test()` / `devtools::check()` workflow; `NAMESPACE` via roxygen2.

## Live pipeline (`docs/plans/kworb-db.md`)

Old per-request scrape path (`scrape_chart()`, `daily-scrape.yml`) was removed 2026-11-18; only the projection helpers (`scrape_track_history()` -> `aggregate_global_streams()` -> `create_temporal_features()` -> `build_projection_model()` -> `predict_streams()`) remain pending Stage 5 re-point at `kworb_asof()`.

- **Daily DB (`capture-raw.yml`, 21:30 UTC on `master`):** `inst/scripts/capture_raw.R` (raw HTML -> `mediadata` release `kworb-raw-YYYY-MM`) -> `parse_raw.R` (per-capture validation, bad captures -> `_quarantine.csv`) -> `publish_db.R` (`mediadata` release `kworb-db`, `<table>__YYYY-MM.parquet`). Backfills: `backfill_tracks.R` (`backfill-tracks.yml`) and `backfill_wayback.R` (`wayback__` prefix).
- **Tables:** `chart_entry` (77 countries), `chart_totals`, `artist_snapshot`, `track_chart` (`first_captured_at`/`last_captured_at`, `*_first` for as-of), `track_page_summary`, `artist_totals`, `artist_song_snapshot` (`song_table_truncated` >500 tracks). Inspect locally with `kworb_db_summary(db_dir)`. Local `data/{raw,raw_wayback,db,db_wayback}` are gitignored; prefer parquet/CSV over RDS. Legacy `peteowen1/kworb` `data` release stays up until Stage 5 re-import.

## Critical gotchas & conventions

- **`inst/scripts/*.R` MUST call unexported functions as `kworb:::name`:** CI runs against the installed package, not `devtools::load_all()` (bare internal calls broke CI on 834/834 files, kworb#13). Test scripts from outside repo root.
- **Two clocks on every row:** `chart_date`/`snapshot_date` vs `captured_at`. As-of queries MUST filter `captured_at <= date`.
- **Two artist-page eras — never mix:** `era = "chart"` (to Mar 2023, exact integers while charting) vs `era = "all"` (from Apr 2023, total streams in millions to 0.1). Watch `page_truncated` and `chart_frozen` (Cyprus/Malta/Russia).
- **Track pages:** daily table is last 31 *charting* rows (can span a year); weekly dates shifted Sun -> Thu after 2015-03-22; Global weekly Total != sum of rows (store as stated).
- **`pos_change` is character** (`"NEW"`, `"+5"`, `"-2"`, `"="`); never coerce blindly to numeric.
- **`days` is cumulative chart tenure**, not streams (`streams_daily`/`streams_7day`/`streams_total`).
- **Projections:** `calculate_rolling_stats()` expects date-sorted input (`c(7, 14, 30)`); always pass `aggregate_global_streams()` (not raw per-country) to `build_projection_model()`.
