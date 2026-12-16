# ---------------------------------------------------------------------------
# teal-wired version of the POC (the actual integration target).
#
# This is what a teal.modules.clinical / teal.widgets PR would look like from
# the app author's side: a teal module whose encoding (dataset, arm variable,
# time/censor variables) comes from teal's standard data-extract UI, and whose
# output is the interactive CanvasXpress KM via the cx_plot_output/_srv pair.
#
# Requires: teal, teal.data, teal.widgets, random.cdisc.data (not installed in
# the POC sandbox). Install with:
#   install.packages(c("teal","teal.data","teal.widgets"))
#   # random.cdisc.data from the pharmaverse r-universe:
#   install.packages("random.cdisc.data",
#                    repos = c("https://pharmaverse.r-universe.dev", getOption("repos")))
#
# Run:  R -e 'shiny::runApp("app_teal.R")'
# ---------------------------------------------------------------------------

library(teal)
library(canvasXpress)

source("R/cx_widget.R")
source("R/cx_km.R")
source("R/cx_forest.R")

# Real ADaM: ADSL (subject level) + ADTTE (time-to-event).
adsl  <- random.cdisc.data::cadsl
adtte <- random.cdisc.data::cadtte

data <- teal.data::teal_data(ADSL = adsl, ADTTE = adtte)
teal.data::join_keys(data) <- teal.data::default_cdisc_join_keys[c("ADSL", "ADTTE")]

# --- A minimal custom teal module wrapping cx_km() -------------------------
# A production version would use teal.transform::data_extract_spec() so the user
# picks PARAMCD / arm / time variables in the UI; hard-wired here for brevity.
tm_cx_km <- function(label = "Interactive KM (CanvasXpress)") {
  teal::module(
    label = label,
    ui = function(id) {
      ns <- shiny::NS(id)
      shiny::tagList(
        shiny::selectInput(ns("arm"), "Treatment arm",
                           c("All arms", "A: Drug X", "B: Placebo", "C: Combination")),
        cx_plot_output(ns("km"), height = "560px")  # the teal.widgets render path
      )
    },
    server = function(id, data) {
      shiny::moduleServer(id, function(input, output, session) {
        km_r <- shiny::reactive({
          df <- data()[["ADTTE"]]
          df <- df[df$PARAMCD == "OS", , drop = FALSE]      # overall survival
          if (input$arm != "All arms") df <- df[df$ARM == input$arm, , drop = FALSE]
          # ADTTE: AVAL = time, CNSR = censor flag, ARM = arm
          cx_km(df, time = "AVAL", cnsr = "CNSR", arm = "ARM",
                title = "Overall Survival", time_unit = "Days")
        })
        cx_plot_srv("km", km_r)  # <- identical binding to the standalone app
      })
    },
    datanames = c("ADSL", "ADTTE")
  )
}

# --- A minimal custom teal module wrapping cx_forest() ---------------------
# Computes a per-subgroup hazard ratio (Cox PH, reference arm vs the rest) over
# a few ADSL subgroup variables, exactly the table tm_g_forest_tte produces,
# and renders it through the same CanvasXpress render path. A production version
# would reuse tern's tabulate_survival_subgroups() for the statistics.
tm_cx_forest <- function(label = "Interactive Forest (CanvasXpress)",
                         subgroups = c("SEX", "AGEGR1", "RACE")) {
  teal::module(
    label = label,
    ui = function(id) cx_plot_output(shiny::NS(id)("forest"), height = "560px"),
    server = function(id, data) {
      shiny::moduleServer(id, function(input, output, session) {
        forest_r <- shiny::reactive({
          df <- data()[["ADTTE"]]
          df <- df[df$PARAMCD == "OS", , drop = FALSE]
          df$ARMBIN <- ifelse(df$ARM == df$ARM[1], 0, 1)   # reference arm vs rest
          hr_row <- function(sub, label, variable) {
            fit <- survival::coxph(
              survival::Surv(AVAL, CNSR == 0) ~ ARMBIN, data = sub
            )
            ci <- summary(fit)$conf.int
            data.frame(Subgroup = label, Variable = variable, N = nrow(sub),
                       Estimate = ci[1, "exp(coef)"],
                       Lower = ci[1, "lower .95"], Upper = ci[1, "upper .95"],
                       stringsAsFactors = FALSE)
          }
          rows <- list(hr_row(df, "All", "Overall"))
          for (v in subgroups[subgroups %in% names(df)]) {
            for (lvl in unique(df[[v]])) {
              sub <- df[df[[v]] == lvl, , drop = FALSE]
              rows <- c(rows, list(try(hr_row(sub, as.character(lvl), v),
                                       silent = TRUE)))
            }
          }
          rows <- rows[vapply(rows, is.data.frame, logical(1))]
          cx_forest(do.call(rbind, rows), group = "Variable", n = "N",
                    title = "Overall Survival — Subgroup Analysis",
                    estimate_label = "Hazard Ratio (95% CI)")
        })
        cx_plot_srv("forest", forest_r)  # <- same binding as KM
      })
    },
    datanames = c("ADSL", "ADTTE")
  )
}

app <- teal::init(
  data    = data,
  modules = teal::modules(tm_cx_km(), tm_cx_forest())
)

shinyApp(app$ui, app$server)
