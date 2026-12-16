# ---------------------------------------------------------------------------
# Standalone, teal-free POC: a shiny app that renders two interactive
# CanvasXpress clinical displays — a Kaplan-Meier and a subgroup forest plot —
# from an ADTTE-shaped dataset, using the same render/output pair
# (R/cx_widget.R) and ADaM bridges (R/cx_km.R, R/cx_forest.R) that the
# teal.widgets / teal.modules.clinical integration would use.
#
# Runs with only `shiny` + `canvasXpress` (+ `survival`) installed:
#     R -e 'shiny::runApp("app.R", port = 8765)'
# Open http://127.0.0.1:8765. The KM tab's Arm filter rebuilds the curve, risk
# table and log-rank p; the Forest tab shows per-subgroup hazard ratios with
# 95% CIs and a reference line (hover any point/curve for values).
#
# The teal-wired version of the same modules is in app_teal.R.
# ---------------------------------------------------------------------------

library(shiny)
library(canvasXpress)

source("R/cx_widget.R")
source("R/cx_km.R")
source("R/cx_forest.R")

# --- ADTTE-shaped demo data (one row per subject) --------------------------
# survival::lung stands in for an ADaM ADTTE: AVAL = time, CNSR = censor flag,
# ARM = treatment arm. Swap in random.cdisc.data::radtte() for real ADaM.
.lung <- survival::lung[!is.na(survival::lung$time), ]
# ARM is assigned independently of sex/age so every subgroup spans both arms
# (a sex-derived arm would make the per-sex Cox fit non-estimable).
adtte <- data.frame(
  USUBJID = paste0("SUBJ-", seq_len(nrow(.lung))),
  AVAL    = .lung$time,
  CNSR    = ifelse(.lung$status == 1, 1, 0),  # lung 1=censored/2=dead -> CNSR 1/0
  ARM     = ifelse(seq_len(nrow(.lung)) %% 2 == 0, "A", "B"),
  AGEGR   = ifelse(.lung$age < 65, "<65", ">=65"),
  SEX     = ifelse(.lung$sex == 1, "Male", "Female"),
  stringsAsFactors = FALSE
)

# --- Real per-subgroup hazard ratios (Cox PH, Arm A vs Arm B) --------------
# Mirrors what tm_g_forest_tte computes: one HR + 95% CI per subgroup level.
.hr_row <- function(df, label, variable) {
  df$ARMBIN <- ifelse(df$ARM == "B", 1, 0)
  fit <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ ARMBIN, data = df)
  ci <- summary(fit)$conf.int
  data.frame(Subgroup = label, Variable = variable, N = nrow(df),
             Estimate = ci[1, "exp(coef)"],
             Lower = ci[1, "lower .95"], Upper = ci[1, "upper .95"],
             stringsAsFactors = FALSE)
}
forest_tbl <- do.call(rbind, list(
  .hr_row(adtte, "All", "Overall"),
  .hr_row(adtte[adtte$AGEGR == "<65", ], "<65", "Age"),
  .hr_row(adtte[adtte$AGEGR == ">=65", ], ">=65", "Age"),
  .hr_row(adtte[adtte$SEX == "Female", ], "Female", "Sex"),
  .hr_row(adtte[adtte$SEX == "Male", ], "Male", "Sex")
))

ui <- fluidPage(
  titlePanel("CanvasXpress clinical displays — teal module POC"),
  tabsetPanel(
    tabPanel(
      "Kaplan-Meier",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          selectInput("arm", "Treatment arm", c("All arms", "A", "B")),
          helpText("Interactive KM with risk table, 95% CI and log-rank p. ",
                   "The same render/output pair plugs into teal.widgets.")
        ),
        mainPanel(width = 9, cx_plot_output("km", height = "560px"))
      )
    ),
    tabPanel(
      "Forest (subgroups)",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          helpText("Per-subgroup hazard ratios (Cox PH, Arm B vs Arm A) with ",
                   "95% CIs and a reference line at HR = 1. Same ",
                   "cx_plot_output/_srv render path as the KM.")
        ),
        mainPanel(width = 9, cx_plot_output("forest", height = "560px"))
      )
    )
  )
)

server <- function(input, output, session) {
  km_r <- reactive({
    d <- adtte
    if (input$arm != "All arms") d <- d[d$ARM == input$arm, , drop = FALSE]
    cx_km(d, time = "AVAL", cnsr = "CNSR", arm = "ARM",
          title = "Overall Survival", time_unit = "Days")
  })
  cx_plot_srv("km", km_r)

  forest_r <- reactive({
    cx_forest(forest_tbl, subgroup = "Subgroup", estimate = "Estimate",
              lower = "Lower", upper = "Upper", group = "Variable", n = "N",
              title = "Overall Survival — Subgroup Analysis",
              estimate_label = "Hazard Ratio (95% CI)")
  })
  cx_plot_srv("forest", forest_r)
}

shinyApp(ui, server)
