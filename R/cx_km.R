# ---------------------------------------------------------------------------
# ADaM (ADTTE) -> interactive CanvasXpress Kaplan-Meier bridge.
#
# This is the clinical-display half: it takes a time-to-event analysis dataset
# in the usual ADaM shape (one row per subject, AVAL = analysis value / time,
# CNSR = censor flag, plus a treatment-arm column) and returns a CanvasXpress
# Kaplan-Meier htmlwidget with risk table, log-rank p-value, 95% CI bands and
# median-survival markers.
#
# It mirrors what teal.modules.clinical::tm_g_km already computes; only the
# final render swaps to the interactive widget, so the analysis stays identical
# and the swap is opt-in.
# ---------------------------------------------------------------------------

#' Interactive Kaplan-Meier from an ADTTE-style data frame
#'
#' @param data `data.frame` one row per subject.
#' @param time `character` column with the event/censor time (ADaM `AVAL`).
#' @param cnsr `character` censor-flag column (ADaM `CNSR`: 1 = censored,
#'   0 = event). Mapped to the CanvasXpress status coding (censored = 1,
#'   event = 2).
#' @param arm  `character` treatment-arm column used to split the curves.
#' @param title,time_unit cosmetic labels.
#' @param risk_table,pvalue,ci,median logical display toggles.
#' @return a `canvasXpress`/`htmlwidget` object.
#' @export
cx_km <- function(data,
                  time = "AVAL",
                  cnsr = "CNSR",
                  arm = "ARM",
                  title = "Overall Survival",
                  time_unit = "Days",
                  risk_table = TRUE,
                  pvalue = TRUE,
                  ci = TRUE,
                  median = TRUE) {
  stopifnot(is.data.frame(data))
  missing_cols <- setdiff(c(time, cnsr, arm), names(data))
  if (length(missing_cols)) {
    stop("cx_km(): missing column(s): ", paste(missing_cols, collapse = ", "))
  }

  keep <- stats::complete.cases(data[[time]], data[[cnsr]], data[[arm]])
  data <- data[keep, , drop = FALSE]
  n <- nrow(data)
  if (n == 0L) stop("cx_km(): no complete rows to plot.")

  # CanvasXpress KM wants subjects as variables (rows) and time/status as the
  # two samples (columns); the arm is a per-subject (variable) annotation.
  subject_ids <- paste0("S", seq_len(n))
  status <- ifelse(data[[cnsr]] == 1, 1, 2)  # 1 = censored, 2 = event

  km_matrix <- matrix(
    c(as.numeric(data[[time]]), status),
    ncol = 2,
    dimnames = list(subject_ids, c("time", "status"))
  )
  var_annotation <- data.frame(
    Arm = as.character(data[[arm]]),
    row.names = subject_ids,
    stringsAsFactors = FALSE
  )

  canvasXpress::canvasXpress(
    data = km_matrix,
    varAnnot = var_annotation,
    graphType = "KaplanMeier",
    xAxis = list("time"),
    yAxis = list("status"),
    colorBy = "Arm",
    kmRiskTable = risk_table,
    kmPvalue = pvalue,
    showKMConfidenceIntervals = ci,
    showKMMedianSurvivalTime = median,
    xAxisTitle = paste0("Time (", time_unit, ")"),
    yAxisTitle = "Survival probability",
    title = title
  )
}
