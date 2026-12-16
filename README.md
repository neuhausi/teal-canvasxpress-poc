# CanvasXpress × teal — proof of concept

Interactive **CanvasXpress** clinical displays — Kaplan–Meier and subgroup
forest — inside a `teal` module, for pharmaverse/teal discussion
[#1757](https://github.com/pharmaverse/teal/discussions/1757).

Lluís's point on the thread was the right one: to render CanvasXpress objects in
teal you add a **rendering path in `teal.widgets`** rather than new modules. This
POC shows both halves of that, small enough to drop into a `teal.widgets` PR.

## The two seams

| File | Role | teal target |
|------|------|-------------|
| [`R/cx_widget.R`](R/cx_widget.R) | `cx_plot_output()` / `cx_plot_srv()` — a module-scoped render/output pair wrapping `canvasXpress::canvasXpressOutput()` / `renderCanvasXpress()`, shaped like `teal.widgets::plot_with_settings`. | **`teal.widgets`**: the missing render support for the `canvasXpress`/`htmlwidget` class. |
| [`R/cx_km.R`](R/cx_km.R) | `cx_km()` — ADaM **ADTTE** (`AVAL`/`CNSR`/`ARM`) → CanvasXpress KM htmlwidget with risk table, log-rank p, 95% CI and median markers. | **`teal.modules.clinical`**: the interactive render for `tm_g_km` (same analysis, final render swapped, opt-in). |
| [`R/cx_forest.R`](R/cx_forest.R) | `cx_forest()` — a subgroup table (`Subgroup`/`Estimate`/`Lower`/`Upper`, optional `Variable`/`N`) → CanvasXpress forest plot: per-subgroup point + 95% CI error bars, a null-effect reference line, subgroups ordered by analysis variable. | **`teal.modules.clinical`**: the interactive render for `tm_g_forest_tte` / `tm_g_forest_rsp` (same subgroup statistics, final render swapped, opt-in). |

The CanvasXpress R package is a standard htmlwidget, so `cx_plot_srv()` is the
same shape teal.widgets already uses for its plot outputs — nothing exotic.

## Run it

**Standalone (no teal needed — only `shiny` + `canvasXpress` + `survival`):**
```r
R -e 'shiny::runApp("app.R", port = 8765, launch.browser = FALSE)'
# open http://127.0.0.1:8765  — two tabs:
#   • Kaplan-Meier: change the Arm filter; the KM, risk table and log-rank p
#     update, hovering the curves shows values.
#   • Forest (subgroups): per-subgroup hazard ratios (Cox PH) with 95% CIs and
#     a reference line at HR = 1; hover any point for the estimate.
```

**Inside teal** ([`app_teal.R`](app_teal.R)) — the real integration, needs teal +
ADaM data:
```r
install.packages(c("teal", "teal.data", "teal.widgets"))
install.packages("random.cdisc.data",
                 repos = c("https://pharmaverse.r-universe.dev", getOption("repos")))
R -e 'shiny::runApp("app_teal.R")'
```
`app_teal.R` builds a `teal_data(ADSL, ADTTE)` app with minimal `tm_cx_km` and
`tm_cx_forest` modules. The server bindings (`cx_plot_srv("km", km_r)` /
`cx_plot_srv("forest", forest_r)`) are **identical** to the standalone app —
only the data source changes (teal's reactive vs. a local frame), which is the
whole point: the widget layer is teal-agnostic.

## Verified

- `cx_km()` returns a `canvasXpress`/`htmlwidget` for both arms and a single
  filtered arm (checked with `survival::lung` reshaped to ADTTE: 165/228 events,
  Arm A/Arm B).
- `cx_forest()` returns a `canvasXpress`/`htmlwidget` from a subgroup table,
  serializes to self-contained HTML carrying the forest config, and **renders**
  (points + 95% CI error bars + HR = 1 reference line, subgroups ordered by
  analysis variable) — verified in-browser via the standalone app.
- The KM widget serializes to a self-contained HTML carrying the `KaplanMeier`
  config (risk table + log-rank p).
- `canvasXpress 1.70.3`, R 4.5. The teal app (`app_teal.R`) is written against
  the current teal API but not executed here (teal not installed in this
  sandbox).

## Mapping to a teal.widgets PR

1. Promote `cx_widget.R` into `teal.widgets` (e.g. `cx_plot_with_settings_ui/_srv`,
   following `plot_with_settings`) so any module can render a CanvasXpress object.
2. In `teal.modules.clinical`, add an opt-in `plot_engine = c("grob","canvasxpress")`
   (or similar) to `tm_g_km` that routes the existing KM analysis through
   `cx_km()` for the interactive render, and the same switch on
   `tm_g_forest_tte` / `tm_g_forest_rsp` routing the subgroup table through
   `cx_forest()`. Both reuse the one `teal.widgets` render path from step 1.

Contact: Isaac Neuhaus — CanvasXpress (<https://www.canvasxpress.org>), GPL-3 R package.
