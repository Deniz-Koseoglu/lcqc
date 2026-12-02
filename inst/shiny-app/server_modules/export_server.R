export_server <- function(id, sync, export_button_input, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    current_expath <- reactiveVal(normalizePath("~")) # Initialize reactive value for export path (home folder, never the app folder)
    restoring_path <- reactiveVal(FALSE)   # Flag to prevent overwriting during restore

    # Handle directory selection for export path
    volumes <- c(Home = normalizePath("~"), lcqc_get_volumes())
    shinyDirChoose(input, "browse_export_path", roots = volumes, session = session)

    observeEvent(input$browse_export_path, {
      path <- parseDirPath(volumes, input$browse_export_path)
      # Ensure path is not 0-length (i.e., user canceled)
      if (!is.null(path) && length(path) > 0) {
        current_expath(path) # Update reactive value
        updateTextInput(session, "export_path", value = path)
      }
    })

    # Save manually typed export path to the reactive value
    # Only save if we're not in the middle of restoring the saved path
    observeEvent(input$export_path, {
      if (restoring_path()) return()  # Skip if we're restoring
      typed_path <- input$export_path
      if (!is.null(typed_path) && nzchar(typed_path) && typed_path != current_expath()) {
        current_expath(typed_path)
      }
    }, ignoreInit = TRUE)

    # Reset export path to the home folder
    observeEvent(input$reset_export_path, {
      wd <- normalizePath("~")
      current_expath(wd)
      updateTextInput(session, "export_path", value = wd)
    }, ignoreInit = TRUE)

    # Disable Reset button when current path is already the home folder
    observe({
      # Normalize paths for comparison (handles trailing slashes, etc.)
      current_path <- normalizePath(current_expath(), winslash = "/", mustWork = FALSE)
      working_dir <- normalizePath("~", winslash = "/", mustWork = FALSE)
      is_at_wd <- identical(current_path, working_dir)
      shinyjs::toggleState("reset_export_path", condition = !is_at_wd)
    })

    # Observe the export button click from the main app to show the modal
    observeEvent(export_button_input(), { # Use the passed reactive input
      # Set flag before showing modal to prevent the default value from overwriting saved path
      restoring_path(TRUE)
      showModal(export_modal_ui("export", i18n)) # Pass namespaced ID for modal content
      # Restore the saved export path after modal is shown
      # Use a small delay to ensure the modal UI elements exist
      shinyjs::delay(150, {
        updateTextInput(session, "export_path", value = current_expath())
        # Update Reset button state after path is restored
        shinyjs::delay(50, {
          current_path <- normalizePath(current_expath(), winslash = "/", mustWork = FALSE)
          working_dir <- normalizePath("~", winslash = "/", mustWork = FALSE)
          is_at_wd <- identical(current_path, working_dir)
          shinyjs::toggleState("reset_export_path", condition = !is_at_wd)
        })
        # Clear the flag after a bit more time to allow the update to complete
        shinyjs::delay(100, {
          restoring_path(FALSE)
        })
      })
    })

    # Reactive expression to determine which data types are available
    available_data <- reactive({
      list(
        pks = !is.null(sync$peak_detection$outputs),
        int = !is.null(sync$integration$outputs),
        icf = !is.null(sync$deconvolution$outputs),
        asym = !is.null(sync$symmetry$outputs),
        tp = !is.null(sync$metrics$tplate_outputs),
        rf = !is.null(sync$metrics$retf_outputs),
        sf = !is.null(sync$metrics$sepf_outputs),
        res = !is.null(sync$metrics$res_outputs),
        cperf = !is.null(sync$metrics$addmets_outputs)
      )
    })

    # Select All / Deselect All button handlers
    # These use JavaScript to check/uncheck the checkboxes since we're using
    # custom HTML checkboxes rather than checkboxGroupInput
    observeEvent(input$select_all_export, {
      data_status <- available_data()
      # Only select checkboxes that are available (not disabled)
      available_keys <- names(data_status)[unlist(data_status)]
      # Build JS array string manually
      js_array <- paste0("[", paste0('"', available_keys, '"', collapse = ","), "]")
      shinyjs::runjs(sprintf(
        "(function(){
          var checkboxes = document.querySelectorAll('input[name=\"%s\"]');
          var availableKeys = %s;
          checkboxes.forEach(function(cb) {
            if (availableKeys.indexOf(cb.value) !== -1) {
              cb.checked = true;
            }
          });
          // Trigger Shiny input update
          Shiny.setInputValue('%s', availableKeys, {priority: 'event'});
        })();",
        ns("export_data_selection"),
        js_array,
        ns("export_data_selection")
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$deselect_all_export, {
      shinyjs::runjs(sprintf(
        "(function(){
          var checkboxes = document.querySelectorAll('input[name=\"%s\"]');
          checkboxes.forEach(function(cb) {
            cb.checked = false;
          });
          // Trigger Shiny input update with empty array
          Shiny.setInputValue('%s', [], {priority: 'event'});
        })();",
        ns("export_data_selection"),
        ns("export_data_selection")
      ))
    }, ignoreInit = TRUE)

    # Render the dynamic checkbox group
    output$export_data_selection_ui <- renderUI({
      data_status <- available_data()

      # Map display names to the internal keys used in available_data()
      all_choices_map <- list(
      "Peak Detection" = "pks",
        "Integration" = "int",
        "Iterative Curve Fitting" = "icf",
        "Peak Symmetry" = "asym",
        "Theoretical Plates" = "tp",
        "Resolution" = "res",
        "Retention Factors" = "rf",
        "Separation Factors" = "sf",
        "Additional Performance Metrics" = "cperf"
      )

      # Create checkboxes with JavaScript to disable unavailable ones
      checkbox_html <- lapply(names(all_choices_map), function(display_name) {
        key <- all_choices_map[[display_name]] # Get the internal key
        is_available <- data_status[[key]] # Check availability using the internal key

        # Create individual checkbox
        tags$div(
          class = "checkbox",
          tags$label(
            style = if (!is_available) "color: #999; opacity: 0.6;" else "",
            tags$input(
              type = "checkbox",
              name = ns("export_data_selection"),
              # Use the internal key as the value for the input,
              # as this is what's checked in input$export_data_selection later
              value = key,
              disabled = if (!is_available) NA else NULL,
              style = "margin-right: 5px;"
            ),
            i18n$t(display_name), # Display the user-friendly name
            if (!is_available) tags$span(i18n$t(" (not available)"), style = "font-style: italic; color: #999;") else NULL
          )
        )
      })

      tags$div(
        id = ns("export_data_selection"),
        class = "form-group shiny-input-checkboxgroup",
        checkbox_html
      )
    })




    # Observe the confirm export button in the modal
    observeEvent(input$confirm_export, {
      # Debugging: Add a print statement to confirm button click is registered
      print(i18n$t("Export button inside modal clicked!"))

      if (is.null(input$export_data_selection) || length(input$export_data_selection) == 0) {
        showNotification(i18n$t("Please select at least one data type to export."), type = "warning", duration = 5)
        return() # Stop execution if no data type is selected
      }

      selected_data_keys <- input$export_data_selection
      export_list <- list()

      # Map selected keys to sync reactive values
      if ("pks" %in% selected_data_keys) export_list$pks <- sync$peak_detection$outputs
      if ("int" %in% selected_data_keys) export_list$int <- sync$integration$outputs
      if ("icf" %in% selected_data_keys) export_list$icf <- sync$deconvolution$outputs
      if ("asym" %in% selected_data_keys) export_list$asym <- sync$symmetry$outputs
      if ("tp" %in% selected_data_keys) export_list$tp <- sync$metrics$tplate_outputs
      if ("rf" %in% selected_data_keys) export_list$rf <- sync$metrics$retf_outputs
      if ("sf" %in% selected_data_keys) export_list$sf <- sync$metrics$sepf_outputs
      if ("res" %in% selected_data_keys) export_list$res <- sync$metrics$res_outputs
      if ("cperf" %in% selected_data_keys) export_list$cperf <- sync$metrics$addmets_outputs

      if (length(export_list) == 0) {
        showNotification(i18n$t("No valid data selected for export."), type = "warning", duration = 5)
        return()
      }

      # Use the dynamically selected path
      export_path_final <- current_expath()
      # Ensure path is valid and accessible
      if (is.null(export_path_final) || export_path_final == "" || !dir.exists(export_path_final)) {
        showNotification(i18n$t("Please select a valid export directory."), type = "error", duration = NULL)
        return()
      }


      removeModal() # Dismiss modal before starting long operation

      withProgress(message = i18n$t("Exporting Data"), value = 0, {
        incProgress(0.1, detail = i18n$t("Preparing data..."))

        tryCatch(
          {
            export_list_filtered <- export_list[!sapply(export_list, is.null)]

            if (length(export_list_filtered) == 0) {
              # This case should ideally be caught by the earlier check, but good to have.
              showNotification(i18n$t("No valid data for selected types to export."), type = "warning", duration = 5)
              return()
            }

            incProgress(0.5, detail = i18n$t("Running export function..."))


            chrom_export(
              input_list = export_list_filtered,
              expath = export_path_final, # Use the actual path for export
              plot_format = input$plot_format
            )

            incProgress(1, detail = i18n$t("Export complete."))
            showNotification(paste0(i18n$t("Data exported successfully to "), export_path_final), type = "message", duration = 5)
          },
          error = function(e) {
            showNotification(paste(i18n$t("Export failed:"), e$message), type = "error", duration = NULL)
            # Print full error to console for debugging
            print(paste(i18n$t("Export Error:"), e$message))
          }
        )
      })
    })
  })
}
