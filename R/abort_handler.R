# ============================================================================
# OncoDash R — Analysis Abort Handler
# ============================================================================

#' Register abort/reset handlers for a module
register_analysis_controls <- function(input, session, reset_fn = NULL) {
  cancel_flag <- reactiveVal(FALSE)

  observeEvent(input$abort_analysis, {
    cancel_flag(TRUE)
    showNotification("Analysis aborted.", type = "warning", duration = 3)
    session$sendCustomMessage("oncodash_abort", list())
  })

  observeEvent(input$reset_module, {
    cancel_flag(FALSE)
    if (!is.null(reset_fn)) reset_fn()
  })

  list(
    cancelled = cancel_flag,
    reset_cancel = function() cancel_flag(FALSE),
    with_abort = function(expr) {
      if (isTRUE(cancel_flag())) {
        validate(need(FALSE, "Analysis was aborted."))
      }
      expr
    }
  )
}
