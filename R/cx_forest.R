# ---------------------------------------------------------------------------
# Subgroup analysis -> interactive CanvasXpress forest plot bridge.
#
# The second clinical display Lluís named in pharmaverse/teal#1757. It takes a
# subgroup-analysis table in the shape teal.modules.clinical::tm_g_forest_tte /
# tm_g_forest_rsp already compute -- one row per subgroup, each with a point
# estimate (hazard ratio for TTE, odds ratio for response) and a confidence
# interval -- and returns a CanvasXpress forest plot: a horizontal point/CI
# display with a reference line at the null value and subgroups grouped by the
# analysis variable.
#
# CanvasXpress has no dedicated "Forest" graphType; a forest plot is a
# one-dimensional horizontal graph (point estimate per subgroup) with per-point
# `error` decorations for the CI and a `line` decoration at the null value.
# Only the final render swaps to the interactive widget -- the subgroup
# analysis itself is untouched, so the swap stays opt-in.
# ---------------------------------------------------------------------------

#' Interactive forest plot from a subgroup-analysis data frame
#'
#' @param data `data.frame` one row per subgroup.
#' @param subgroup `character` column with the subgroup label (e.g. "<65",
#'   "Female"). Used as the sample (row) label.
#' @param estimate `character` column with the point estimate (hazard ratio for
#'   TTE, odds ratio for response).
#' @param lower,upper `character` columns with the confidence-interval bounds.
#' @param group `character` optional column naming the analysis variable each
#'   subgroup belongs to (e.g. "Age", "Sex"); used to segregate the rows into
#'   blocks, mirroring the forest-plot panels in `tm_g_forest_*`. `NULL` for a
#'   flat list.
#' @param n `character` optional column with the subgroup sample size, shown in
#'   the hover and row annotation.
#' @param ref `numeric` the null-effect reference line (1 for a ratio such as
#'   HR/OR, 0 for a difference). Default 1.
#' @param log_scale `logical` plot the estimate axis on a log scale, the
#'   convention for ratio estimates. Default `TRUE`.
#' @param title cosmetic title.
#' @param estimate_label x-axis title (e.g. "Hazard Ratio (95% CI)").
#' @return a `canvasXpress`/`htmlwidget` object.
#' @export
cx_forest <- function(data,
                      subgroup = "Subgroup",
                      estimate = "Estimate",
                      lower = "Lower",
                      upper = "Upper",
                      group = NULL,
                      n = NULL,
                      ref = 1,
                      log_scale = TRUE,
                      title = "Subgroup Analysis",
                      estimate_label = "Hazard Ratio (95% CI)") {
  stopifnot(is.data.frame(data))
  required <- c(subgroup, estimate, lower, upper)
  if (!is.null(group)) required <- c(required, group)
  if (!is.null(n)) required <- c(required, n)
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols)) {
    stop("cx_forest(): missing column(s): ", paste(missing_cols, collapse = ", "))
  }

  keep <- stats::complete.cases(data[[subgroup]], data[[estimate]],
                                data[[lower]], data[[upper]])
  data <- data[keep, , drop = FALSE]
  n_rows <- nrow(data)
  if (n_rows == 0L) stop("cx_forest(): no complete rows to plot.")

  # Keep subgroups of the same analysis variable adjacent (the conventional
  # forest ordering: all Age rows together, then Sex, ...), preserving the
  # within-group row order. A stable sort on the first-seen group position.
  if (!is.null(group)) {
    grp <- as.character(data[[group]])
    first_seen <- match(grp, unique(grp))
    data <- data[order(first_seen, seq_len(n_rows)), , drop = FALSE]
  }

  labels <- as.character(data[[subgroup]])
  est <- as.numeric(data[[estimate]])
  lo  <- as.numeric(data[[lower]])
  hi  <- as.numeric(data[[upper]])

  # One-dimensional graph: a single variable (the estimate) across subgroups
  # (samples). Rows/subjects are the forest's rows, so subgroups are the samples.
  est_matrix <- matrix(
    est,
    nrow = 1,
    dimnames = list(estimate_label, labels)
  )

  # Per-subgroup sample annotation: analysis variable (carried for the hover /
  # row grouping), N, and the CI bounds (so the hover can show them).
  smp_annotation <- data.frame(row.names = labels, stringsAsFactors = FALSE)
  if (!is.null(group)) smp_annotation[["Variable"]] <- as.character(data[[group]])
  if (!is.null(n))     smp_annotation[["N"]] <- as.numeric(data[[n]])
  smp_annotation[["Lower"]] <- lo
  smp_annotation[["Upper"]] <- hi

  # CI as explicit per-point error-bar decorations (asymmetric, from lo/hi),
  # plus the null-effect reference line.
  # Each error decoration is keyed by its sample (subgroup) and carries the
  # CI bounds as `min`/`max` -- the field names the engine's
  # drawErrorDecorationsNoScatter() reads (canvasXpress.marker.js).
  error_decorations <- lapply(seq_len(n_rows), function(i) {
    list(sample = labels[i], value = est[i], min = lo[i], max = hi[i])
  })
  decorations <- list(
    error = error_decorations,
    line  = list(list(value = ref, color = "rgba(120,120,120,0.9)",
                      width = 1, type = "dashed",
                      label = paste0("Ref = ", ref), align = "right"))
  )

  cfg <- list(
    graphType = "Dotplot",
    graphOrientation = "horizontal",
    decorations = decorations,
    xAxisTitle = estimate_label,
    smpTitle = "Subgroup",
    title = title,
    showLegend = FALSE,
    objectColorTransparency = 1,
    dotplotType = "stacked"
  )
  if (isTRUE(log_scale)) {
    cfg[["setMinX"]] <- min(c(lo, ref), na.rm = TRUE)
    cfg[["logScaleX"]] <- 10
  }

  args <- c(
    list(
      data = est_matrix,
      smpAnnot = smp_annotation
    ),
    cfg
  )
  do.call(canvasXpress::canvasXpress, args)
}
