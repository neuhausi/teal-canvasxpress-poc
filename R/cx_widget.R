# ---------------------------------------------------------------------------
# teal.widgets-style render/output pair for a CanvasXpress htmlwidget.
#
# This is the piece Lluís flagged in pharmaverse/teal#1757: teal.widgets needs
# a rendering path for the canvasXpress object class. CanvasXpress already ships
# the standard htmlwidget shiny bindings (canvasXpress::canvasXpressOutput /
# canvasXpress::renderCanvasXpress); this wraps them into a module-scoped
# output + server pair, mirroring the shape of teal.widgets::plot_with_settings
# (a *_ui() that places the output and a *_srv() that binds a reactive).
#
# In a real teal.widgets PR these become e.g. white_small_well() + a
# `cx_plot_with_settings_ui()/_srv()`; kept minimal here so the POC runs
# standalone (only shiny + canvasXpress required).
# ---------------------------------------------------------------------------

#' CanvasXpress output placeholder for a teal/shiny module
#'
#' @param id   `character` module id (namespaced internally).
#' @param height,width widget dimensions passed to `canvasXpressOutput()`.
#' @return a shiny UI tag.
#' @export
cx_plot_output <- function(id, height = "520px", width = "100%") {
  ns <- shiny::NS(id)
  shiny::tagList(
    canvasXpress::canvasXpressOutput(ns("cx"), height = height, width = width)
  )
}

#' Server that binds a reactive CanvasXpress widget to a `cx_plot_output()`
#'
#' @param id   `character` module id (must match `cx_plot_output()`).
#' @param cx_r `reactive` returning a `canvasXpress`/`htmlwidget` object
#'   (e.g. from [cx_km()]).
#' @return the module server (invisibly); registers `output$cx`.
#' @export
cx_plot_srv <- function(id, cx_r) {
  stopifnot(shiny::is.reactive(cx_r))
  shiny::moduleServer(id, function(input, output, session) {
    output$cx <- canvasXpress::renderCanvasXpress({
      cx_r()
    })
  })
}
