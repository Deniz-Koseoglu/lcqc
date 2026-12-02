# server_modules/tab6_deconvolution_server.R
library(shinyjs)
source(system.file("shiny-app", "intro", "tab6_intro.R", package = "lcqc"))

deconvolution_server <- function(id, sync, config, i18n) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns

      #Reactive version of i18n
      i18n_r <- reactive({i18n})

      # Text shown when a step stops with an error: lcqc's plain-language
      # messages (class 'lcqc_detect_error') are shown on their own,
      # translated; any other error after the translated 'prefix'.
      error_text <- function(e, prefix) {
        tr <- function(x) suppressWarnings(i18n_r()$t(x))
        if (inherits(e, c("lcqc_detect_error", "lcqc_damaged_file"))) tr(conditionMessage(e)) else paste(tr(prefix), conditionMessage(e))
      }

      #Help buttons render (consolidated)
      observe_helpers(withMathJax = TRUE)
      register_help_buttons(output, i18n_r, list(tab6_HELP = "tab6_help_en"))

      #For table translation
      tablang <- reactive({
        list(
          sDecimal = i18n$t("."),
          sInfoThousands = i18n$t(","),
          sProcessing = i18n$t("Processing..."),
          sSearch = i18n$t("Search:"),
          sLengthMenu = i18n$t("Show _MENU_ entries"),
          sInfo = i18n$t("Showing _START_ to _END_ of _TOTAL_ entries"),
          sInfoEmpty = i18n$t("Showing 0 to 0 of 0 entries"),
          sInfoFiltered = i18n$t("(filtered from _MAX_ total entries)"),
          sInfoPostFix = "",
          sLoadingRecords = i18n$t("Loading..."),
          sZeroRecords = i18n$t("No matching records found"),
          sEmptyTable = i18n$t("No data available in table"),
          oPaginate = list(
            sFirst = i18n$t("First"), sPrevious = i18n$t("Previous"),
            sNext = i18n$t("Next"), sLast = i18n$t("Last")
          ),
          oAria = list(
            sSortAscending = i18n$t(": activate to sort column ascending"),
            sSortDescending = i18n$t(": activate to sort column descending")
          ))
      })

      # ---------------------------------------------------------------
      # Critical Width range check (only meaningful when auto checkbox
      # is OFF — conditionalPanel hides the input otherwise). Max bound
      # is reactive on the chromatogram length from the most recent
      # peak detection output.
      # ---------------------------------------------------------------
      crit_w_dec_max <- function() {
        outs <- sync$peak_detection$outputs
        if (is.null(outs) || is.null(outs$results$Chromatogram)) return(NA_real_)
        floor(nrow(outs$results$Chromatogram) / 5)
      }
      is_manual_width_decon_valid <- register_range_check(
        input, output, session,
        input_id = "manual_width_decon",
        min_val = 1, max_val = crit_w_dec_max,
        i18n_r = i18n_r,
        label_text = function() i18n_r()$t("Critical Width"),
        allow_na = FALSE
      )

      deconvolution_inputs_valid <- reactive({
        if (isTRUE(input$auto_crit_width_decon)) TRUE else is_manual_width_decon_valid()
      })

      # Check if there are peaks to deconvolve:
      # If modres is FALSE (don't model baseline-resolved peaks) AND all
      # remaining peaks (after exclusion) are baseline-resolved, there's
      # nothing to deconvolve.
      has_peaks_to_deconvolve <- reactive({
        pe <- sync$peak_detection$outputs$results$Peak_Extents
        if (is.null(pe) || nrow(pe) == 0) return(TRUE)  # Let other validation handle missing data

        # Filter out excluded peaks
        excl <- sync$peak_detection$excluded_peaks
        if (!is.null(excl) && length(excl) > 0) {
          pe <- pe[!pe$peak %in% excl, ]
        }
        if (nrow(pe) == 0) return(TRUE)  # No peaks left

        # If modres is TRUE, we can deconvolve all peaks
        if (isTRUE(input$deconvolution_modres)) return(TRUE)

        # If modres is FALSE, check if there are any non-baseline-resolved peaks
        if ("ptype" %in% colnames(pe)) {
          n_non_baseline <- sum(pe$ptype != "B", na.rm = TRUE)
          return(n_non_baseline > 0)
        }

        TRUE  # If no ptype column, assume there are peaks to deconvolve
      })

      # Visually toggle both Apply Deconvolution buttons (Basic + Advanced)
      # in sync with the range check and peaks availability.
      observe({
        range_ok <- isTRUE(deconvolution_inputs_valid())
        peaks_ok <- isTRUE(has_peaks_to_deconvolve())

        if (range_ok && peaks_ok) {
          shinyjs::enable(id = "apply_deconvolution_basic_wrapper")
          shinyjs::enable(id = "apply_deconvolution_advanced_wrapper")
        } else {
          shinyjs::disable(id = "apply_deconvolution_basic_wrapper")
          shinyjs::disable(id = "apply_deconvolution_advanced_wrapper")
        }
      })

      # Show info message when Apply is disabled due to all peaks being baseline-resolved
      output$deconvolution_no_peaks_info <- renderUI({
        if (!isTRUE(has_peaks_to_deconvolve())) {
          div(
            class = "alert alert-info",
            style = "margin-top: 10px; padding: 8px;",
            icon("info-circle"),
            " ",
            i18n_r()$t("All remaining peaks are baseline-resolved. Enable 'Model baseline-resolved peaks' to proceed.")
          )
        }
      })

      #Update Dropdown lists
      deconv_choices <- reactive({
        setNames(c("all", "gs", "emg", "egh", "etg"),
                 i18n_r()$t(c("All Available",
                              "Simple Gaussian",
                              "Exponentially-Modified Gaussian (EMG)",
                              "Exponential-Gaussian Hybrid (EGH)",
                              "Empirically-Transformed Gaussian (ETG)")))
      })

      output$deconvolution_method_ui <- renderUI({
        current <- isolate(input$deconvolution_method)
        sel <- if (!is.null(current)) current else config$dconv$method$selected
        selectInput(ns("deconvolution_method"),
                    label = label_tooltip_help(
                      i18n_r()$t("Deconvolution Method"),
                      i18n_r()$t("Peak shape model for deconvolution"),
                      i18n_r()$t("Select one or more deconvolution methods. 'All Available' is recommended to automatically pick the best-performing model."),
                      i18n_r()$t("Deconvolution Method")),
                    choices = deconv_choices(), selected = sel, multiple = TRUE)
      })


      doptmet_choices <- reactive({
        setNames(c("all", "Nelder-Mead", "BFGS", "L-BFGS-B", "SANN"),
                 i18n_r()$t(c("All Available",
                              "Nelder-Mead",
                              "Broyden-Fletcher-Goldfarb-Shanno (BFGS)",
                              "Box-Constrained BFGS",
                              "Simulated Annealing")))
      })

      output$deconvolution_optmet_ui <- renderUI({
        current <- isolate(input$deconvolution_optmet)
        sel <- if (!is.null(current)) current else config$dconv$optmet$selected
        selectizeInput(ns("deconvolution_optmet"),
                       label = label_tooltip_help(
                         i18n_r()$t("Optimization Method"),
                         i18n_r()$t("Algorithm for curve fitting"),
                         i18n_r()$t("Choose the optimization method(s) used for iterative curve fitting during deconvolution."),
                         i18n_r()$t("Optimization Method")),
                       choices = doptmet_choices(),
                       selected = sel,
                       multiple = TRUE
        )
      })

      # --- Inputs converted to server-rendered for i18n support ---

      output$auto_crit_width_decon_ui <- renderUI({
        current <- isolate(input$auto_crit_width_decon)
        val <- if (!is.null(current)) current else config$dconv$manual_crit_d$value
        checkboxInput(ns("auto_crit_width_decon"),
                      label = label_with_tooltip(
                        i18n_r()$t("Determine critical width automatically"),
                        i18n_r()$t("Use the smallest inflection-point width of the detected peaks as the critical width of the FastChrom baselines; untick to enter it manually.")
                      ),
                      value = val)
      })

      output$manual_width_decon_ui <- renderUI({
        current <- isolate(input$manual_width_decon)
        val <- if (!is.null(current)) current else config$dconv$crit_w$value
        range_badge_input(
          ns = ns,
          input_id = "manual_width_decon",
          label_text = i18n_r()$t("Critical Width"),
          value = val,
          min_val = 1,
          max_val = crit_w_dec_max(),
          step = 1,
          tooltip = i18n_r()$t("Manual critical width used for deconvolution. Must be within the valid range.")
        )
      })

      output$deconvolution_modres_ui <- renderUI({
        current <- isolate(input$deconvolution_modres)
        val <- if (!is.null(current)) current else config$dconv$modres$value
        checkboxInput(ns("deconvolution_modres"),
                      label = label_with_tooltip(
                        i18n_r()$t("Model baseline-resolved peaks"),
                        i18n_r()$t("Include baseline-resolved peaks in deconvolution. When disabled, only overlapping peaks are modelled.")
                      ),
                      value = val)
      })

      # (the values are the two EMG forms of the deconvolution, EMG1 and EMG2;
      # see the help. Earlier the choices 'exact'/'approx' reached no model.)
      output$deconvolution_reprs_emg_ui <- renderUI({
        current <- isolate(input$deconvolution_reprs_emg)
        sel <- if (!is.null(current)) current else config$dconv$reprs_emg$value
        if (identical(sel, "exact")) sel <- "emg1"
        if (identical(sel, "approx")) sel <- "emg2"
        selectInput(ns("deconvolution_reprs_emg"),
                    label = label_tooltip_help(
                      i18n_r()$t("EMG Representation"),
                      i18n_r()$t("Mathematical representation for EMG model"),
                      i18n_r()$t("Select the mathematical representation used for the Exponentially-Modified Gaussian (EMG) peak model."),
                      i18n_r()$t("EMG Representation")),
                    choices = c("EMG1" = "emg1", "EMG2" = "emg2"),
                    selected = sel)
      })

      #Prevent Lazy-Loading (needed for saved settings to load correctly)
      outputOptions(output, "tab6_HELP", suspendWhenHidden = FALSE)
      outputOptions(output, "deconvolution_method_ui", suspendWhenHidden = FALSE)
      outputOptions(output, "deconvolution_optmet_ui", suspendWhenHidden = FALSE)
      outputOptions(output, "auto_crit_width_decon_ui", suspendWhenHidden = FALSE)
      outputOptions(output, "manual_width_decon_ui", suspendWhenHidden = FALSE)
      outputOptions(output, "deconvolution_modres_ui", suspendWhenHidden = FALSE)
      outputOptions(output, "deconvolution_reprs_emg_ui", suspendWhenHidden = FALSE)

      # ------------------------------------------------------------
      # Output-area gating: see tab4 server for the rationale.
      # ------------------------------------------------------------
      output$tab6_ready <- reactive({
        isTRUE(sync$deconvolution$completed)
      })
      outputOptions(output, "tab6_ready", suspendWhenHidden = FALSE)

      observe({
        # See tab4 server for the rationale on the dual approach.
        disabled <- !isTRUE(sync$deconvolution$completed)
        if (disabled) {
          shinyjs::addCssClass(id = "deconvolution_output_display",
                               class = "lcqc-output-disabled",
                               asis = FALSE)
        } else {
          shinyjs::removeCssClass(id = "deconvolution_output_display",
                                  class = "lcqc-output-disabled",
                                  asis = FALSE)
        }
        session$sendCustomMessage("lcqc_toggle_tabset_disabled", list(
          id = ns("deconvolution_output_display"),
          disabled = disabled
        ))
      })

      # Plain message for a deconvolution that stopped with an unexpected
      # error ('peaks' = the peak IDs of the peak group being fitted, if known).
      decon_failed_text <- function(e, peaks = integer(0)) {
        if (inherits(e, c("lcqc_detect_error", "lcqc_damaged_file"))) return(error_text(e, "Error during deconvolution:"))
        if (length(peaks) > 0) {
          sprintf(i18n_r()$t("Deconvolution failed for the peak group with peaks %s. Try other models or optimization methods, set the critical width manually, or exclude some of these peaks with Manual Peak Filtering in the Peak Detection tab."),
                  paste(peaks, collapse = ", "))
        } else {
          i18n_r()$t("Deconvolution could not be completed. Try other models or optimization methods, set the critical width manually, or exclude problem peaks with Manual Peak Filtering in the Peak Detection tab.")
        }
      }

      # The deconvolution runs in a separate R process (callr), so the app stays
      # responsive: a dialog shows the progress of the fits and a Cancel button
      # stops the process. The package is loaded in that process the same way
      # as here (installed, or from the source folder under devtools::load_all).
      start_icf_job <- function(args) {
        pkg_path <- getNamespaceInfo("lcqc", "path")
        from_source <- file.exists(file.path(pkg_path, "R", "chrom_icf.R"))
        callr::r_bg(function(args, pkg_path, from_source) {
          if (from_source) pkgload::load_all(pkg_path, quiet = TRUE) else suppressPackageStartupMessages(library(lcqc))
          withCallingHandlers(do.call(lcqc::chrom_icf, args), warning = function(w) invokeRestart("muffleWarning"))
        }, args = list(args = args, pkg_path = pkg_path, from_source = from_source),
        libpath = .libPaths(), stdout = "|", stderr = "|", supervise = TRUE)
      }

      # Number of model fits chrom_icf() will run (one per peak group, model
      # and optimizer); chrom_icf() prints one 'Optimizing curve fitting' line
      # at the start of each fit, which is how the progress is followed.
      count_icf_fits <- function(data, method, optmet, modres) {
        pe <- data$results$Peak_Extents
        if (is.null(pe) || !"group" %in% colnames(pe)) return(0)
        sizes <- table(pe$group)
        ngrp <- sum(sizes >= 2 & sizes <= 5) + if (isTRUE(modres)) sum(sizes == 1) else 0
        nmod <- if (any(method %in% "all")) 4 else length(setdiff(method, "all"))
        nopt <- if (any(optmet %in% "all")) 4 else length(setdiff(optmet, "all"))
        ngrp * nmod * nopt
      }

      decon_job <- reactiveVal(NULL)       # the running job (an environment), or NULL
      decon_progress <- reactiveVal(NULL)  # list(done =, total =) for the dialog

      output$decon_progress_ui <- renderUI({
        p <- decon_progress()
        req(p)
        pct <- if (p$total > 0) round(100 * min(p$done, p$total) / p$total) else 0
        tagList(
          tags$div(class = "progress", style = "margin-bottom: 8px;",
                   tags$div(class = "progress-bar progress-bar-striped active", role = "progressbar",
                            style = paste0("width: ", max(pct, 3), "%;"))),
          tags$p(if (p$total > 0) sprintf(i18n_r()$t("Model fit %d of %d"), min(max(p$done, 1), p$total), p$total)
                 else i18n_r()$t("Performing deconvolution"))
        )
      })

      show_decon_dialog <- function() {
        showModal(modalDialog(
          title = i18n_r()$t("Applying Deconvolution"),
          uiOutput(ns("decon_progress_ui")),
          footer = actionButton(ns("cancel_deconvolution"), i18n_r()$t("Cancel"), icon = icon("stop"), class = "btn-danger"),
          easyClose = FALSE, size = "s"
        ))
      }

      # Results of a finished job: the peak IDs are mapped back to the
      # original ones when peaks were excluded
      finish_decon_job <- function(job) {
        res <- tryCatch(job$proc$get_result(), error = function(e) e)
        if (inherits(res, "error")) {
          err <- if (inherits(res$parent, "error")) res$parent else res
          grp_line <- utils::tail(grep("peak group [0-9]+", strsplit(job$log, "\n", fixed = TRUE)[[1]], value = TRUE), 1)
          grp <- if (length(grp_line)) suppressWarnings(as.numeric(sub(".*peak group ([0-9]+).*", "\\1", grp_line))) else NA
          pe <- job$data$results$Peak_Extents
          pks <- if (!is.na(grp) && !is.null(pe) && "group" %in% colnames(pe)) pe$peak[pe$group == grp] else integer(0)
          if (length(pks) > 0 && !is.null(job$original_peak_ids)) pks <- job$original_peak_ids[pks]
          showNotification(decon_failed_text(err, pks), type = "error", duration = NULL)
          return(NULL)
        }
        if (!is.null(job$original_peak_ids)) {
          if (!is.null(res$integ_res) && "peak" %in% colnames(res$integ_res)) {
            peak_indices <- res$integ_res$peak
            if (all(peak_indices >= 1 & peak_indices <= length(job$original_peak_ids))) {
              res$integ_res$peak <- job$original_peak_ids[peak_indices]
            }
          }
          res$original_peak_ids <- job$original_peak_ids
        }
        showNotification(i18n_r()$t("Deconvolution completed successfully."), type = "message")
        res
      }

      # Follows the running job: progress from its output, results when it ends
      observe({
        job <- decon_job()
        req(job)
        invalidateLater(500)
        out <- tryCatch(job$proc$read_output(), error = function(e) "")
        if (nzchar(out)) job$log <- paste0(job$log, out)
        decon_progress(list(done = lengths(regmatches(job$log, gregexpr("Optimizing curve fitting", job$log, fixed = TRUE))),
                            total = job$total))
        if (!job$proc$is_alive()) {
          rest <- tryCatch(job$proc$read_all_output(), error = function(e) "")
          job$log <- paste0(job$log, rest)
          decon_job(NULL)
          removeModal()
          result <- tryCatch(finish_decon_job(job), error = function(e) {
            showNotification(decon_failed_text(e), type = "error", duration = NULL)
            NULL
          })
          sync$deconvolution$outputs <- result
          sync$deconvolution$completed <- !is.null(result)
        }
      })

      observeEvent(input$cancel_deconvolution, {
        job <- decon_job()
        if (is.null(job)) return()
        try(job$proc$kill(), silent = TRUE)
        decon_job(NULL)
        removeModal()
        showNotification(i18n_r()$t("Deconvolution was cancelled."), type = "warning")
      })

      # A job still running when the window closes is stopped
      session$onSessionEnded(function() {
        job <- isolate(decon_job())
        if (!is.null(job)) try(job$proc$kill(), silent = TRUE)
      })

      # Function for styling progress messages
      incProgress_styling <- function(stage) {
        stage
      }

      # New peak detection results (or none, e.g. after another file was
      # loaded): the deconvolution of the earlier peaks no longer applies.
      # The outputs below are drawn from sync$deconvolution$outputs.
      observeEvent(sync$peak_detection$outputs, {
        sync$deconvolution$outputs <- NULL
        sync$deconvolution$completed <- FALSE
      }, ignoreNULL = FALSE, ignoreInit = TRUE)

      # Manual Peak Filtering changed (another set of excluded peaks): the
      # deconvolution was made for other peaks, so it no longer applies.
      .last_excl_set <- integer(0)
      observeEvent(sync$peak_detection$excluded_peaks, {
        new_set <- sort(unique(as.integer(sync$peak_detection$excluded_peaks)))
        if (identical(new_set, .last_excl_set)) return()
        .last_excl_set <<- new_set
        sync$deconvolution$outputs <- NULL
        sync$deconvolution$completed <- FALSE
      }, ignoreNULL = FALSE)

      # Apply Deconvolution: starts the background job (see start_icf_job). An
      # error never ends the session; it is shown as a notification and the tab
      # is left without results.
      observeEvent(input$apply_deconvolution, {
        if (!is.null(decon_job())) return()   # one job at a time
        tryCatch(apply_deconvolution_now(), error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          removeModal()
          showNotification(decon_failed_text(e), type = "error", duration = NULL)
          sync$deconvolution$outputs <- NULL
          sync$deconvolution$completed <- FALSE
        })
      })

      # Prepares the data and starts the deconvolution for the Apply button
      apply_deconvolution_now <- function() {
        # Defensive guard. The wrapper-div disable above should prevent
        # the click, but a savvy user could re-enable in DevTools or
        # fire programmatically. Refuse outright if validity fails.
        if (!isTRUE(deconvolution_inputs_valid())) {
          showNotification(
            i18n_r()$t("Cannot apply deconvolution: one or more parameters are out of range."),
            type = "error", duration = 5
          )
          return(invisible(NULL))
        }

        input_data_for_deconvolution <- sync$peak_detection$outputs
        if (is.null(input_data_for_deconvolution)) {
          showNotification(i18n_r()$t("No integration data available. Please perform integration first."), type = "warning")
          return(invisible(NULL))
        }

        # Filter out excluded peaks from peak detection outputs
        excl_peaks <- sync$peak_detection$excluded_peaks
        original_peak_ids <- NULL
        if (!is.null(excl_peaks) && length(excl_peaks) > 0) {
          if (!is.null(input_data_for_deconvolution$results$Peak_Extents)) {
            pe <- input_data_for_deconvolution$results$Peak_Extents
            # Filter to only include non-excluded peaks
            input_data_for_deconvolution$results$Peak_Extents <- pe[!pe$peak %in% excl_peaks, ]
            # Store original peak IDs for mapping back after deconvolution
            original_peak_ids <- input_data_for_deconvolution$results$Peak_Extents$peak

            # Also filter and re-index the Peaks list if it exists
            if (!is.null(input_data_for_deconvolution$results$Peaks)) {
              peaks_list <- input_data_for_deconvolution$results$Peaks
              # Keep only peaks that were not excluded (names like "peak_1", "peak_3", etc.)
              kept_peak_names <- paste0("peak_", original_peak_ids)
              filtered_peaks <- peaks_list[names(peaks_list) %in% kept_peak_names]
              # Rename to sequential peak IDs (peak_1, peak_2, peak_3, ...)
              if (length(filtered_peaks) > 0) {
                names(filtered_peaks) <- paste0("peak_", seq_along(filtered_peaks))
              }
              input_data_for_deconvolution$results$Peaks <- filtered_peaks
            }

            # Re-index peaks to be sequential (required for chrom_icf)
            if (nrow(input_data_for_deconvolution$results$Peak_Extents) > 0) {
              input_data_for_deconvolution$results$Peak_Extents$peak <- seq_len(nrow(input_data_for_deconvolution$results$Peak_Extents))
            }

            # Also re-index the group column to be sequential (in case entire groups were removed),
            # and split a fused group where excluded peaks sat between kept peaks: the kept peaks
            # on either side no longer share a boundary, so they cannot stay in one group
            if ("group" %in% colnames(input_data_for_deconvolution$results$Peak_Extents) && length(original_peak_ids) > 0) {
              old_groups <- pe$group[!pe$peak %in% excl_peaks]
              input_data_for_deconvolution$results$Peak_Extents$group <- cumsum(c(TRUE, diff(old_groups) != 0 | diff(original_peak_ids) != 1))
            }
          }
        }

        method <- input$deconvolution_method
        crit_w <- if (isTRUE(input$auto_crit_width_decon)) "auto" else as.numeric(input$manual_width_decon)
        modres <- input$deconvolution_modres
        optmet <- input$deconvolution_optmet
        # EMG representation: 'emg1' or 'emg2' (settings saved by earlier
        # versions of the app may hold 'exact' / 'approx')
        reprs_emg <- input$deconvolution_reprs_emg
        if (identical(reprs_emg, "exact")) reprs_emg <- "emg1"
        if (identical(reprs_emg, "approx")) reprs_emg <- "emg2"
        if (is.null(reprs_emg) || !reprs_emg %in% c("emg1", "emg2")) reprs_emg <- "emg1"

        args <- list(input = input_data_for_deconvolution, method = method, crit_w = crit_w, optmet = optmet,
                     reprs = c(emg = reprs_emg), modres = modres, plotset = "make")
        job <- new.env()
        job$data <- input_data_for_deconvolution
        job$original_peak_ids <- original_peak_ids
        job$total <- count_icf_fits(input_data_for_deconvolution, method, optmet, modres)
        job$log <- ""
        decon_progress(list(done = 0, total = job$total))
        show_decon_dialog()
        job$proc <- start_icf_job(args)
        decon_job(job)
        invisible(NULL)
      }

      output$deconvolution_plot1 <- renderPlotly({
        req(sync$deconvolution$outputs) # Require outputs from deconvolution
        results <- sync$deconvolution$outputs
        # Check if 'modplot' exists and contains at least one plot
        if ("modplot" %in% names(results) && length(results$modplot) > 0) {
          plot_object <- results$modplot[[1]] # Take the first plot
          if (inherits(plot_object, "ggplot")) {
            # Remove x-axis trimming to show full chromatogram
            # The original plot may use coord_cartesian(xlim=...) to trim to peak regions
            plot_object <- plot_object + coord_cartesian(xlim = NULL, ylim = NULL)

            p <- ggplotly(plot_object)

            # Translation mapping for deconvolution model types
            legend_translations <- list(
              "none" = i18n_r()$t("None"),
              "gs" = i18n_r()$t("Simple Gaussian"),
              "emg" = i18n_r()$t("Exponentially-Modified Gaussian (EMG)"),
              "egh" = i18n_r()$t("Exponential-Gaussian Hybrid (EGH)"),
              "etg" = i18n_r()$t("Empirically-Transformed Gaussian (ETG)")
            )

            # Clean and translate trace names
            for (i in seq_along(p$x$data)) {
              if (!is.null(p$x$data[[i]]$name)) {
                # Transform "(model,1)" to "model"
                cleaned_name <- sub("^\\(\"?([^\",]+)\"?,\\s*\\d+\\)$", "\\1", p$x$data[[i]]$name)
                cleaned_name <- gsub("\"", "", cleaned_name)

                # Apply translation if available
                if (cleaned_name %in% names(legend_translations)) {
                  p$x$data[[i]]$name <- legend_translations[[cleaned_name]]
                } else {
                  p$x$data[[i]]$name <- cleaned_name
                }
              }
            }

            p %>%
              layout(
                title = list(text = i18n_r()$t("Modeled Peak Groups")),
                xaxis = list(title = i18n_r()$t("Time (min)")),
                yaxis = list(title = i18n_r()$t("Signal (pre-processed)")),
                legend = list(
                  x = 1,
                  y = 1,
                  xanchor = "right",
                  yanchor = "top",
                  title = list(text = "")
                )
              )
          } else {
            print(i18n_r()$t("Warning: Expected ggplot object for plot 1, but 'modplot' element is not a ggplot object."))
            NULL # Return NULL if no valid plot object
          }
        } else {
          # If 'modplot' not found or empty, return NULL.
          NULL
        }
      })


      output$deconvolution_plot2 <- renderPlotly({
        req(sync$deconvolution$outputs) # Require outputs from deconvolution
        results <- sync$deconvolution$outputs

        # Check if 'modplot' exists and contains at least two plots
        if ("modplot" %in% names(results) && length(results$modplot) > 1) {
          plot_object <- results$modplot[[2]] # Take the second plot
          if (inherits(plot_object, "ggplot")) {
            # Remove x-axis trimming to show full chromatogram
            # The original plot may use coord_cartesian(xlim=...) to trim to peak regions
            plot_object <- plot_object + coord_cartesian(xlim = NULL, ylim = NULL)

            p <- ggplotly(plot_object)

            # Update peak ID labels in text traces to use original peak IDs
            original_ids <- results$original_peak_ids
            if (!is.null(original_ids)) {
              for (i in seq_along(p$x$data)) {
                trace <- p$x$data[[i]]
                # Text traces from geom_text have mode "text"
                if (!is.null(trace$mode) && grepl("text", trace$mode)) {
                  # Update the text labels if they exist and match the count
                  if (!is.null(trace$text) && length(trace$text) == length(original_ids)) {
                    p$x$data[[i]]$text <- as.character(original_ids)
                  }
                }
              }
            }

            for (i in seq_along(p$x$data)) {
              if (!is.null(p$x$data[[i]]$name)) {
                # Transform "(model,1)" to "model"
                cleaned_name <- sub("^\\(\"?([^\",]+)\"?,\\s*\\d+\\)$", "\\1", p$x$data[[i]]$name)
                # Remove any lingering quotes, if present
                p$x$data[[i]]$name <- gsub("\"", "", cleaned_name)
              }
            }
            p %>%
                layout(title = list(text = i18n_r()$t("Individual Modeled Peaks")),
                       xaxis = list(title = i18n_r()$t("Time (min)")),
                       yaxis = list(title = i18n_r()$t("Signal (pre-processed)")),
                    legend = list(
                        x = 0, # X position (0: left, 1: right)
                        y = 1, # Y position (0: bottom, 1: top)
                        xanchor = "right", # X-axis reference (right edge of legend aligns with x=1)
                        yanchor = "top" # Y-axis reference (top edge of legend aligns with y=1)
                    )
                )
          } else {
            print(i18n_r()$t("Warning: Expected ggplot object for plot 2, but 'modplot' element is not a ggplot object."))
            NULL # Return NULL if no valid plot object
          }
        } else {
          # If 'modplot' doesn't have a second plot, return NULL.
          NULL
        }
      })


      # Render the deconvolution results table.
      #Create column names
      deconv_prettynames <- reactive({c(
        i18n_r()$t("Group ID"),
        i18n_r()$t("Peak ID"),
        i18n_r()$t("Retention Time (Start)"),
        i18n_r()$t("Retention Time (Apex)"),
        i18n_r()$t("Accurate Retention Time (Apex)"),
        i18n_r()$t("Retention Time (End)"),
        i18n_r()$t("Model Type"),
        i18n_r()$t("RMSE (Error)"),
        i18n_r()$t("Peak Area")
      )
      })

      #Render table
      output$deconvolution_results_table <- DT::renderDataTable({
        req(sync$deconvolution$outputs) # Require outputs from deconvolution

        results <- sync$deconvolution$outputs

        # Check if the results object contains the 'integ_res' element (most likely where deconvolution stores results)
        if ("result" %in% names(results)) { # Assuming chrom_icf stores main results in 'result'
          DT::datatable(results$result, extensions = "Buttons",
                        options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                       buttons = list(
                                         list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                                              action = copy_button_no_popup(
                                                copy_label = i18n_r()$t("Copy"),
                                                copied_label = i18n_r()$t("Copied!")
                                              )),
                                         list(extend = "csv", filename = generate_filename_with_timestamp("deconvolution")),
                                         list(extend = "excel", filename = generate_filename_with_timestamp("deconvolution")),
                                         list(extend = "pdf", filename = generate_filename_with_timestamp("deconvolution"))
                                       )), rownames = FALSE,
                        ) # Use 'result' element
        } else if ("integ_res" %in% names(results)) {

          # Copy data and convert model type column to uppercase
          table_data <- results$integ_res
          # Find the model column (could be "model", "model_type", etc.)
          model_col <- intersect(c("model", "model_type", "Model", "Model_Type"), names(table_data))
          if (length(model_col) > 0) {
            table_data[[model_col[1]]] <- toupper(table_data[[model_col[1]]])
          }

          dt <- DT::datatable(table_data, extensions = "Buttons", colnames = deconv_prettynames(),
                              options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                             buttons = list(
                                               list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                                                    action = copy_button_no_popup(
                                                      copy_label = i18n_r()$t("Copy"),
                                                      copied_label = i18n_r()$t("Copied!")
                                                    )),
                                               list(extend = "csv", filename = generate_filename_with_timestamp("deconvolution")),
                                               list(extend = "excel", filename = generate_filename_with_timestamp("deconvolution")),
                                               list(extend = "pdf", filename = generate_filename_with_timestamp("deconvolution"))
                                             )),
                              rownames = FALSE) # Added scrollX for wide tables
           dt %>%  formatRound(columns = c("start_rt", "apex_rt", "acc_apex_rt", "end_rt", "pa", "model_rmse"), digits = 3)
        } else {
          print(i18n_r()$t("Warning: Main results table element ('result' or 'integ_res') not found in deconvolution results."))
          DT::datatable(
            data.frame("Info" = i18n_r()$t("Main deconvolution results table not found in output.")),
            rownames = FALSE,
            options = list(dom = "t", pagin = FALSE, searching = FALSE, language = tablang()) # Simple table message
          )
        }
      })

      # Render the summary information text.
      output$deconvolution_information_text <- renderUI({
        req(sync$deconvolution$outputs) # Require outputs from deconvolution

        results <- sync$deconvolution$outputs

        # Check if the results object contains the 'information' element
        if ("information" %in% names(results)) {

          # Get selected deconvolution method names (NAMES, not values)
          selected_icf_names <- get_selected_names(input$deconvolution_method, deconv_choices())

          html_content <- translate_info(
            results$information,
            i18n_r(),
            methods = list(icf = selected_icf_names)
          )

          # Add excluded peaks statement if any are excluded
          excl <- sync$peak_detection$excluded_peaks
          excluded_statement <- ""
          if (!is.null(excl) && length(excl) > 0) {
            pe <- sync$peak_detection$outputs$results$Peak_Extents
            n_total <- if (!is.null(pe)) nrow(pe) else 0
            n_excl <- length(excl)
            excluded_statement <- sprintf(
              "<p style='color: #856404; background: #fff3cd; padding: 8px; border-radius: 4px; margin-top: 10px;'><strong>%s:</strong> %s</p>",
              i18n_r()$t("Manual Peak Filtering"),
              sprintf(i18n_r()$t("%d of %d peaks were excluded prior to deconvolution (Peak IDs: %s)."),
                      n_excl, n_total, paste(excl, collapse = ", "))
            )
          }

          HTML(paste0("<h4>", i18n_r()$t("Deconvolution Summary Information"), "</h4><hr>", html_content, excluded_statement))
        } else {
          HTML(paste0("<p>", i18n_r()$t("Deconvolution completed, but no detailed summary information was provided in the results."), "</p>"))
        }
      })

      #SELECT INPUT CONTEXTUAL "ALL" OPTION REMOVER(S)
      observe({
        if(!any(input$deconvolution_method %in% "all") & length(input$deconvolution_method) >= 1) {
          observe({
            if("all" %in% input$deconvolution_method) updateSelectizeInput(session, "deconvolution_method", selected = "all")
          })
        }
      })

      observe({
        if("all" %in% input$deconvolution_method & length(input$deconvolution_method) == 1) {
          observe({
            if(length(input$deconvolution_method) > 1) updateSelectizeInput(session, "deconvolution_method",
                                                                            selected = input$deconvolution_method[!input$deconvolution_method %in% "all"])
          })
        }
      })

      observe({
        if(!any(input$deconvolution_optmet %in% "all") & length(input$deconvolution_optmet) >= 1) {
          observe({
            if("all" %in% input$deconvolution_optmet) updateSelectizeInput(session, "deconvolution_optmet", selected = "all")
          })
        }
      })

      observe({
        if("all" %in% input$deconvolution_optmet & length(input$deconvolution_optmet) == 1) {
          observe({
            if(length(input$deconvolution_optmet) > 1) updateSelectizeInput(session, "deconvolution_optmet",
                                                                            selected = input$deconvolution_optmet[!input$deconvolution_optmet %in% "all"])
          })
        }
      })

      # Display the selected deconvolution method in the Advanced tab
      output$selected_deconvolution_method_display <- renderText({
        deconvnms <- deconv_choices()
        paste0(names(deconvnms)[deconvnms %in% input$deconvolution_method], collapse = ", ")
      })

      #Prevent Lazy-Loading (needed for saved settings to load correctly)
      outputOptions(output, "selected_deconvolution_method_display", suspendWhenHidden = FALSE)

}
  )
}
