# ============================================================================
# Module: SPSS-Style Data Editor (Variable View & Data View)
# ============================================================================

dataEditorUI <- function(id) {
  ns <- NS(id)
  help_text <- paste(
    "Data View: Arrow keys move focus. Enter, F2, double-click, or typing edits a cell; Backspace clears to NA.",
    "In editor: Enter/Shift+Enter commits & moves down/up; Tab/Shift+Tab moves right/left; Esc cancels.",
    "Value-labelled cells open a filterable list (Up/Down, Enter/Tab to pick). Click row numbers to select rows. Dates use YYYY-MM-DD.",
    "Variable View: Select a row for actions or double-click a cell to edit. Type: Numeric, String, or Date. Values: e.g. 1=Male; 2=Female. Missing: e.g. 9, 99 or 90 thru 99 (+1 discrete value)."
  )
  tagList(
    tags$script(src = "editor.js"),
    fluidRow(
      class = "editor-box-row",
      box(
        title = tags$div(
          class = "editor-header-bar",
          tags$span(
            class = "editor-header-title",
            "Data Editor",
            tags$span(
              class = "editor-help-icon",
              title = help_text,
              `aria-label` = "Data Editor help",
              icon("question-circle")
            )
          ),
          tags$div(
            class = "editor-header-controls",
            conditionalPanel(
              condition = "!input.editor_tabs || input.editor_tabs == 'Data View'",
              ns = ns,
              tags$div(
                class = "editor-tab-actions",
                tags$div(
                  class = "editor-check-wrap",
                  checkboxInput(ns("show_labels"), "Value labels", value = FALSE)
                ),
                actionButton(ns("add_row"), "Add Row", icon = icon("plus"),
                             class = "btn-primary btn-sm"),
                actionButton(ns("delete_rows"), "Delete Rows", icon = icon("trash"),
                             class = "btn-danger btn-sm"),
                tags$div(
                  class = "editor-sort-group",
                  tags$div(
                    class = "editor-sort-wrap",
                    selectInput(ns("sort_col"), label = NULL, choices = character(0), width = "115px")
                  ),
                  actionButton(ns("sort_asc"), "Asc", icon = icon("sort-amount-up"),
                               class = "btn-default btn-sm"),
                  actionButton(ns("sort_desc"), "Desc", icon = icon("sort-amount-down"),
                               class = "btn-default btn-sm")
                )
              )
            ),
            conditionalPanel(
              condition = "input.editor_tabs == 'Variable View'",
              ns = ns,
              tags$div(
                class = "editor-tab-actions",
                actionButton(ns("add_var"), "Add", icon = icon("plus"),
                             class = "btn-primary btn-sm"),
                actionButton(ns("dup_var"), "Duplicate", icon = icon("copy"),
                             class = "btn-default btn-sm"),
                actionButton(ns("del_var"), "Delete", icon = icon("trash"),
                             class = "btn-danger btn-sm"),
                actionButton(ns("move_up"), "Move Up", icon = icon("arrow-up"),
                             class = "btn-default btn-sm"),
                actionButton(ns("move_down"), "Move Down", icon = icon("arrow-down"),
                             class = "btn-default btn-sm")
              )
            ),
            tags$div(
              class = "editor-common-actions",
              actionButton(ns("undo_btn"), "Undo", icon = icon("undo"),
                           class = "btn-default btn-sm"),
              downloadButton(
                ns("dl_sav"), "Save .sav",
                class = "btn-primary btn-sm",
                title = "Note: SPSS measure level (Nominal/Ordinal/Scale) is not saved."
              ),
              downloadButton(ns("dl_csv"), "CSV", class = "btn-info btn-sm"),
              uiOutput(ns("dl_xlsx_ui"), inline = TRUE)
            )
          )
        ),
        status = "primary", solidHeader = TRUE, width = 12,
        tabsetPanel(
          id = ns("editor_tabs"),
          tabPanel(
            title = "Data View",
            value = "Data View",
            icon = icon("table"),
            withSpinner(DT::DTOutput(ns("data_view_tbl")), type = 6, color = "#7c3aed")
          ),
          tabPanel(
            title = "Variable View",
            value = "Variable View",
            icon = icon("sliders-h"),
            withSpinner(DT::DTOutput(ns("var_view_tbl")), type = 6, color = "#7c3aed")
          )
        )
      )
    )
  )
}

dataEditorServer <- function(id, data_store, undo_stack = NULL,
                             current_theme = reactive("light")) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    if (is.null(undo_stack)) {
      undo_stack <- reactiveVal(list())
    }

    data_proxy <- DT::dataTableProxy("data_view_tbl", session = session)
    var_proxy <- DT::dataTableProxy("var_view_tbl", session = session)

    # Track schema rebuild triggers separately from data_store() so cell/row
    # edits use DT::replaceData() and never rebuild the 100k-row DataTable.
    data_rebuild <- reactiveVal(0L)
    var_rebuild <- reactiveVal(0L)
    rendered_schema <- NULL
    var_mounted <- FALSE

    data_schema <- function(df, show_labels = isTRUE(isolate(input$show_labels))) {
      if (is.null(df)) return(NULL)
      vapply(df, function(x) {
        if (inherits(x, "Date") || inherits(x, "POSIXt")) return("date")
        if (is.factor(x)) return("character")
        lbl <- attr(x, "labels")
        if (isTRUE(show_labels) && !is.null(lbl) && length(lbl) > 0L) return("character")
        t <- typeof(x)
        if (t %in% c("integer", "double")) "numeric" else t
      }, character(1L))
    }

    pending_type_change <- reactiveVal(NULL)
    pending_del_var <- reactiveVal(NULL)
    pending_del_rows <- reactiveVal(NULL)

    commit_change <- function(old_df, new_df) {
      undo_stack(push_undo_state(undo_stack(), old_df, max_depth = 10L))
      data_store(new_df)
    }

    refresh_data_proxy <- function(df) {
      if (is.null(df) || ncol(df) == 0L) return(invisible(NULL))
      DT::replaceData(
        data_proxy,
        editor_display_data(df, show_labels = isTRUE(input$show_labels)),
        resetPaging = FALSE,
        clearSelection = "none",
        rownames = TRUE
      )
    }

    refresh_var_proxy <- function(df) {
      if (is.null(df)) return(invisible(NULL))
      DT::replaceData(
        var_proxy,
        variable_table(df),
        resetPaging = FALSE,
        clearSelection = "none",
        rownames = TRUE
      )
    }

    # Synchronize tables and sort picker whenever data_store() changes
    observeEvent(data_store(), {
      df <- data_store()
      new_cols <- if (is.null(df)) NULL else names(df)
      new_schema <- data_schema(df)
      schema_changed <- !identical(new_schema, rendered_schema)

      if (schema_changed) {
        rendered_schema <<- new_schema
        data_rebuild(data_rebuild() + 1L)

        cur_sort <- isolate(input$sort_col)
        cols_choices <- if (is.null(new_cols)) character(0) else new_cols
        sel_sort <- if (!is.null(cur_sort) && cur_sort %in% cols_choices) {
          cur_sort
        } else if (length(cols_choices) > 0L) {
          cols_choices[1L]
        } else {
          character(0)
        }
        updateSelectInput(session, "sort_col", choices = cols_choices, selected = sel_sort)
      } else if (!is.null(df) && ncol(df) > 0L) {
        refresh_data_proxy(df)
      }

      has_df <- !is.null(df)
      if (!identical(has_df, var_mounted)) {
        var_mounted <<- has_df
        var_rebuild(var_rebuild() + 1L)
      } else if (has_df) {
        refresh_var_proxy(df)
      }
    }, ignoreNULL = FALSE)

    # Codes offered by the Data View combobox, keyed by column position
    observeEvent(data_store(), {
      df <- data_store()
      labelled <- lapply(seq_along(df), function(j) {
        lbl <- attr(df[[j]], "labels")
        if (is.null(lbl) || length(lbl) == 0L) return(NULL)
        unname(Map(function(v, n) list(value = v, name = n),
                   as.character(unname(lbl)), names(lbl)))
      })
      names(labelled) <- as.character(seq_along(labelled))
      session$sendCustomMessage("celestialValueLabels", list(
        id = ns("data_view_tbl"), input = ns("cell_commit"),
        columns = Filter(Negate(is.null), labelled)
      ))
    }, ignoreNULL = FALSE)

    observeEvent(input$cell_commit, {
      pick <- input$cell_commit
      df <- data_store()
      req(df, pick)

      row_i <- as.integer(pick$row)
      col_j <- as.integer(pick$col)
      val <- pick$value
      if (is.null(val) || (is.character(val) && length(val) == 1L && !nzchar(val))) {
        val <- NA
      }

      if (is.na(row_i) || is.na(col_j) || col_j < 1L || col_j > ncol(df)) {
        refresh_data_proxy(df)
        return()
      }

      tryCatch({
        new_df <- set_cell(
          df,
          row = row_i,
          col = col_j,
          value = val,
          match_label = isTRUE(input$show_labels) && !isTRUE(pick$is_code)
        )
        if (identical(df, new_df)) {
          refresh_data_proxy(df)
        } else {
          commit_change(df, new_df)
        }
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
        refresh_data_proxy(df)
      })
    })

    # Toggling value labels changes displayed column types -> rebuild table & filters
    observeEvent(input$show_labels, {
      df <- data_store()
      if (!is.null(df) && ncol(df) > 0L) {
        rendered_schema <<- data_schema(df, show_labels = isTRUE(input$show_labels))
        data_rebuild(data_rebuild() + 1L)
      }
    }, ignoreInit = TRUE)

    # Ensure active sub-tab always shows latest state on switch
    observeEvent(input$editor_tabs, {
      df <- data_store()
      if (is.null(df)) return()
      if (identical(input$editor_tabs, "Data View") && ncol(df) > 0L) {
        refresh_data_proxy(df)
      } else if (identical(input$editor_tabs, "Variable View")) {
        refresh_var_proxy(df)
      }
    }, ignoreInit = TRUE)

    # ---------------------------
    # Undo Button State & Action
    # ---------------------------
    observe({
      n <- length(undo_stack())
      shinyjs::toggleState("undo_btn", condition = n > 0L)
      updateActionButton(
        session, "undo_btn",
        label = if (n > 0L) sprintf("Undo (%d)", n) else "Undo"
      )
    })

    observeEvent(input$undo_btn, {
      st <- undo_stack()
      if (length(st) == 0L) {
        showNotification("Nothing to undo.", type = "warning", duration = 3)
        return()
      }
      prev_df <- st[[length(st)]]
      undo_stack(st[-length(st)])
      data_store(prev_df)
      showNotification("Undid last change.", type = "message", duration = 3)
    })

    # ---------------------------
    # Data View Table & Edits
    # ---------------------------
    output$data_view_tbl <- DT::renderDT({
      data_rebuild()
      df <- isolate(data_store())
      validate(
        need(!is.null(df), "Upload a dataset in Import & Preview to begin editing."),
        need(ncol(df) > 0L, "No variables in dataset. Add a variable in Variable View.")
      )
      disp <- editor_display_data(df, show_labels = isTRUE(isolate(input$show_labels)))
      DT::datatable(
        disp,
        rownames = TRUE,
        escape = TRUE,
        extensions = "KeyTable",
        filter = "top",
        selection = "multiple",
        options = list(
          keys = TRUE,
          pageLength = 25,
          lengthMenu = c(10, 25, 50, 100),
          scrollX = TRUE,
          ordering = FALSE,
          dom = "rtilp",
          columnDefs = list(list(className = "dt-nowrap", targets = "_all"))
        ),
        class = "compact stripe hover cell-border"
      )
    }, server = TRUE)

    # Add Row
    observeEvent(input$add_row, {
      df <- data_store()
      if (is.null(df)) {
        showNotification("Upload a dataset first.", type = "warning", duration = 4)
        return()
      }
      tryCatch({
        new_df <- add_row(df, n = 1L)
        commit_change(df, new_df)
        showNotification(sprintf("Added row %d.", nrow(new_df)), type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    })

    # Delete Selected Rows (with confirmation)
    observeEvent(input$delete_rows, {
      df <- data_store()
      if (is.null(df)) {
        showNotification("Upload a dataset first.", type = "warning", duration = 4)
        return()
      }
      sel <- input$data_view_tbl_rows_selected
      if (is.null(sel) || length(sel) == 0L) {
        showNotification("Select one or more rows to delete.", type = "warning", duration = 4)
        return()
      }
      sel <- sort(unique(as.integer(sel)))
      pending_del_rows(sel)
      showModal(modalDialog(
        title = "Confirm Row Deletion",
        tags$p(sprintf("Delete %d selected row(s)?", length(sel))),
        tags$p(class = "text-muted", "You can undo this action with the Undo button."),
        easyClose = FALSE,
        footer = tagList(
          actionButton(ns("cancel_del_rows"), "Cancel", class = "btn-default"),
          actionButton(ns("confirm_del_rows"), "Delete", class = "btn-danger",
                       icon = icon("trash"))
        )
      ))
    })

    observeEvent(input$cancel_del_rows, {
      pending_del_rows(NULL)
      removeModal()
    })

    observeEvent(input$confirm_del_rows, {
      rows <- pending_del_rows()
      pending_del_rows(NULL)
      removeModal()
      df <- data_store()
      if (is.null(df) || is.null(rows) || length(rows) == 0L) return()
      tryCatch({
        new_df <- delete_rows(df, rows)
        commit_change(df, new_df)
        DT::selectRows(data_proxy, NULL)
        showNotification(sprintf("Deleted %d row(s).", length(rows)),
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    })

    # Sort Rows Asc / Desc
    run_sort <- function(decreasing) {
      df <- data_store()
      if (is.null(df) || ncol(df) == 0L) {
        showNotification("No dataset loaded to sort.", type = "warning", duration = 4)
        return()
      }
      col <- input$sort_col
      if (is.null(col) || !nzchar(col) || !(col %in% names(df))) {
        showNotification("Select a column to sort by.", type = "warning", duration = 4)
        return()
      }
      tryCatch({
        new_df <- sort_rows(df, col = col, decreasing = decreasing)
        commit_change(df, new_df)
        dir_txt <- if (isTRUE(decreasing)) "descending" else "ascending"
        showNotification(paste0("Sorted by '", col, "' (", dir_txt, ")."),
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    }

    observeEvent(input$sort_asc, { run_sort(FALSE) })
    observeEvent(input$sort_desc, { run_sort(TRUE) })

    # ---------------------------
    # Variable View Table & Edits
    # ---------------------------
    output$var_view_tbl <- DT::renderDT({
      var_rebuild()
      df <- isolate(data_store())
      validate(
        need(!is.null(df), "Upload a dataset in Import & Preview to view and edit variables.")
      )
      vt <- variable_table(df)
      DT::datatable(
        vt,
        rownames = TRUE,
        escape = TRUE,
        selection = "single",
        editable = list(target = "cell", disable = list(columns = 0)),
        options = list(
          pageLength = 25,
          lengthMenu = c(10, 25, 50, 100),
          scrollX = TRUE,
          ordering = FALSE,
          dom = "lfrtip"
        ),
        class = "compact stripe hover cell-border"
      )
    }, server = TRUE)

    observeEvent(input$var_view_tbl_cell_edit, {
      info <- input$var_view_tbl_cell_edit
      df <- data_store()
      req(df, info)

      row_i <- as.integer(info$row)
      col_j <- as.integer(info$col)
      val <- info$value
      fields <- c("Name", "Type", "Label", "Values", "Missing", "Decimals")

      if (is.na(row_i) || row_i < 1L || row_i > ncol(df) ||
          is.na(col_j) || col_j < 1L || col_j > length(fields)) {
        refresh_var_proxy(df)
        return()
      }

      var_name <- names(df)[row_i]
      field <- fields[col_j]

      if (identical(field, "Type")) {
        prev <- tryCatch(
          preview_type_change(df, var_name, val),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error", duration = 6)
            refresh_var_proxy(df)
            NULL
          }
        )
        if (is.null(prev)) return()
        if (!isTRUE(prev$changed)) {
          refresh_var_proxy(df)
          return()
        }

        # Revert cell visually until user confirms
        refresh_var_proxy(df)
        pending_type_change(prev)

        loss_msg <- if (prev$n_lost > 0L) {
          tags$p(
            class = "text-danger",
            icon("exclamation-triangle"), " ",
            tags$strong(sprintf(
              "%s of %s non-missing value(s) cannot be converted and will become NA.",
              format(prev$n_lost, big.mark = ","),
              format(prev$n_non_missing, big.mark = ",")
            ))
          )
        } else {
          tags$p(
            class = "text-success",
            icon("check-circle"), " ",
            "0 values will be lost during this type conversion."
          )
        }

        showModal(modalDialog(
          title = "Confirm Variable Type Change",
          tags$p(
            "Convert variable ", tags$strong(prev$name),
            " from ", tags$code(prev$old_type),
            " to ", tags$code(prev$new_type), "?"
          ),
          loss_msg,
          if (identical(prev$new_type, "Date")) {
            tags$p(class = "text-muted",
                   "Value labels and user-missing definitions will be cleared for Date variables.")
          },
          easyClose = FALSE,
          footer = tagList(
            actionButton(ns("cancel_type_change"), "Cancel", class = "btn-default"),
            actionButton(
              ns("confirm_type_change"), "Apply Type Change",
              class = if (prev$n_lost > 0L) "btn-warning" else "btn-primary",
              icon = icon("exchange-alt")
            )
          )
        ))
        return()
      }

      tryCatch({
        new_df <- set_variable(df, var_name, field, val)
        commit_change(df, new_df)
        showNotification(paste0("Updated ", field, " for '", var_name, "'."),
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
        refresh_var_proxy(df)
      })
    })

    observeEvent(input$cancel_type_change, {
      pending_type_change(NULL)
      removeModal()
      df <- data_store()
      if (!is.null(df)) refresh_var_proxy(df)
    })

    observeEvent(input$confirm_type_change, {
      pt <- pending_type_change()
      pending_type_change(NULL)
      removeModal()
      df <- data_store()
      if (is.null(df) || is.null(pt)) return()
      tryCatch({
        new_df <- set_variable(df, pt$name, "Type", pt$new_type)
        commit_change(df, new_df)
        showNotification(
          paste0("Converted '", pt$name, "' to ", pt$new_type, "."),
          type = "message", duration = 4
        )
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
        refresh_var_proxy(df)
      })
    })

    # ---------------------------
    # Variable View Buttons
    # ---------------------------

    # Add Variable
    observeEvent(input$add_var, {
      df <- data_store()
      if (is.null(df)) {
        showNotification("Upload a dataset first.", type = "warning", duration = 4)
        return()
      }
      suggested <- .next_unique_spss_name(names(df), prefix = "var")
      showModal(modalDialog(
        title = "Add Variable",
        textInput(ns("new_var_name"), "Variable Name (SPSS-valid):", value = suggested),
        selectInput(ns("new_var_type"), "Type:", choices = c("Numeric", "String", "Date")),
        textInput(ns("new_var_label"), "Label (optional):", value = ""),
        easyClose = TRUE,
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_add_var"), "Add Variable", class = "btn-primary",
                       icon = icon("plus"))
        )
      ))
    })

    observeEvent(input$confirm_add_var, {
      df <- data_store()
      req(df)
      tryCatch({
        new_df <- add_variable(
          df,
          name = input$new_var_name,
          type = input$new_var_type,
          label = input$new_var_label
        )
        commit_change(df, new_df)
        removeModal()
        showNotification(paste0("Added variable '", names(new_df)[ncol(new_df)], "'."),
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    })

    # Duplicate Variable
    observeEvent(input$dup_var, {
      df <- data_store()
      if (is.null(df) || ncol(df) == 0L) {
        showNotification("No variables available to duplicate.", type = "warning", duration = 4)
        return()
      }
      sel <- input$var_view_tbl_rows_selected
      if (is.null(sel) || length(sel) != 1L || sel < 1L || sel > ncol(df)) {
        showNotification("Select a variable row to duplicate.", type = "warning", duration = 4)
        return()
      }
      var_name <- names(df)[sel]
      tryCatch({
        new_df <- duplicate_variable(df, var_name)
        commit_change(df, new_df)
        showNotification(paste0("Duplicated '", var_name, "' as '", names(new_df)[sel + 1L], "'."),
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    })

    # Delete Variable (with confirmation)
    observeEvent(input$del_var, {
      df <- data_store()
      if (is.null(df) || ncol(df) == 0L) {
        showNotification("No variables available to delete.", type = "warning", duration = 4)
        return()
      }
      sel <- input$var_view_tbl_rows_selected
      if (is.null(sel) || length(sel) != 1L || sel < 1L || sel > ncol(df)) {
        showNotification("Select a variable row to delete.", type = "warning", duration = 4)
        return()
      }
      var_name <- names(df)[sel]
      pending_del_var(var_name)
      showModal(modalDialog(
        title = "Confirm Variable Deletion",
        tags$p("Delete variable ", tags$strong(var_name), " and all of its values and metadata?"),
        tags$p(class = "text-muted", "You can undo this action with the Undo button."),
        easyClose = FALSE,
        footer = tagList(
          actionButton(ns("cancel_del_var"), "Cancel", class = "btn-default"),
          actionButton(ns("confirm_del_var"), "Delete", class = "btn-danger",
                       icon = icon("trash"))
        )
      ))
    })

    observeEvent(input$cancel_del_var, {
      pending_del_var(NULL)
      removeModal()
    })

    observeEvent(input$confirm_del_var, {
      var_name <- pending_del_var()
      pending_del_var(NULL)
      removeModal()
      df <- data_store()
      if (is.null(df) || is.null(var_name) || !(var_name %in% names(df))) return()
      tryCatch({
        new_df <- delete_variable(df, var_name)
        commit_change(df, new_df)
        DT::selectRows(var_proxy, NULL)
        showNotification(paste0("Deleted variable '", var_name, "'."),
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    })

    # Move Up / Move Down
    move_selected_var <- function(direction) {
      df <- data_store()
      if (is.null(df) || ncol(df) == 0L) {
        showNotification("No variables available to reorder.", type = "warning", duration = 4)
        return()
      }
      sel <- input$var_view_tbl_rows_selected
      if (is.null(sel) || length(sel) != 1L || sel < 1L || sel > ncol(df)) {
        showNotification("Select a variable row to move.", type = "warning", duration = 4)
        return()
      }
      if ((identical(direction, "up") && sel <= 1L) ||
          (identical(direction, "down") && sel >= ncol(df))) {
        return()
      }
      var_name <- names(df)[sel]
      new_idx <- if (identical(direction, "up")) sel - 1L else sel + 1L
      tryCatch({
        new_df <- move_variable(df, var_name, direction = direction)
        commit_change(df, new_df)
        DT::selectRows(var_proxy, new_idx)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 6)
      })
    }

    observeEvent(input$move_up, { move_selected_var("up") })
    observeEvent(input$move_down, { move_selected_var("down") })

    # ---------------------------
    # Downloads (.sav, .csv, optional .xlsx)
    # ---------------------------
    output$dl_xlsx_ui <- renderUI({
      if (!is.null(session$userData$pkg_version)) {
        session$userData$pkg_version()
      }
      if (!pkg_available("writexl")) return(NULL)
      downloadButton(ns("dl_xlsx"), "Excel", class = "btn-success btn-sm")
    })

    output$dl_sav <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".sav"),
      content = function(file) {
        df <- data_store()
        req(df)
        tryCatch({
          write_spss(df, file)
          showNotification("Downloaded SPSS (.sav) file.", type = "message", duration = 4)
        }, error = function(e) {
          showNotification(paste("Failed to write .sav:", conditionMessage(e)),
                           type = "error", duration = 8)
          stop(e)
        })
      }
    )

    output$dl_csv <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        df <- data_store()
        req(df)
        write.csv(as_analysis(df), file, row.names = FALSE)
        showNotification("Downloaded CSV file.", type = "message", duration = 4)
      }
    )

    output$dl_xlsx <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        df <- data_store()
        req(df)
        if (!pkg_available("writexl")) {
          showNotification("Package 'writexl' is not installed.", type = "error", duration = 6)
          stop("Package 'writexl' is not installed.", call. = FALSE)
        }
        writexl::write_xlsx(as_analysis(df), file)
        showNotification("Downloaded Excel (.xlsx) file.", type = "message", duration = 4)
      }
    )
  })
}
