# server_modules/tab9_report_server.R
library(shinyjs)
source(system.file("shiny-app", "utils", "helper.R", package = "lcqc"))
source(system.file("shiny-app", "intro", "tab9_intro.R", package = "lcqc"))

# TRUE when the results that the k or Rs metric of the report needs exist
# ('metrics' is sync$metrics): k comes with the retention factors, Rs is the
# half-height (USP/EP/JP) resolution, column res_W50_1 of the resolution (a
# resolution calculated only with other widths gives none)
report_metric_has_results <- function(m, metrics) {
  if (m == "K") return(!is.null(metrics$retf_outputs))
  "res_W50_1" %in% colnames(metrics$res_outputs$results)
}

report_server <- function(id, sync, config, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #Reactive version of i18n
    i18n_r <- reactive({i18n})

    #Help buttons render (consolidated)
    observe_helpers(withMathJax = TRUE)
    register_help_buttons(output, i18n_r, list(tab9_HELP = "tab9_help_en"))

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

    #Render UI elements
    #Custom Logo upload
    # (The output container has the id clogo_div, which the guided tour
    # points at; the div inside has none. Containers of server-rendered
    # inputs are named '<input id>_ui': an output and an input must not
    # share an HTML id.)
    output$clogo_div <- renderUI({
      div(
        fileInput(ns("clogo"), i18n_r()$t("Upload Custom Logo"), accept = c(".jpg", ".jpeg", ".png"),
                  ,buttonLabel = i18n_r()$t("Browse"), placeholder = i18n_r()$t("No file selected"))
      )
    })

    output$peak_indices_ui <- renderUI({
      # The peak indices input is read-only - users must use Visual Select
      # to choose peaks. This prevents fragile manual entry and ensures
      # excluded peaks are properly accounted for.
      current <- isolate(input$peak_indices)
      val <- if (!is.null(current)) current else NULL
      tagList(
        tags$label(
          class = "control-label",
          style = "display: flex; align-items: center; justify-content: space-between; gap: 8px;",
          tags$span(i18n$t("Enter Peak Indices"),
                    input_help(i18n_r()$t("Use the Visual Select button to choose specific peaks to include in the report. The selection will automatically exclude any manually filtered peaks."),
                               title = i18n_r()$t("Enter Peak Indices"))),
          tags$span(
            style = "margin-left: auto;",
            uiOutput(ns("peak_indices_badge"), inline = TRUE)
          )
        ),
        textInput(
          ns("peak_indices"),
          label = NULL,
          value = val,
          placeholder = i18n_r()$t("Use Visual Select to choose peaks")
        ),
        # Disable the text input - Visual Select only
        tags$script(HTML(sprintf("
          $(document).ready(function() {
            $('#%s').prop('readonly', true).css('background-color', '#f8f9fa');
          });
        ", ns("peak_indices"))))
      )
    })

    # ---------------------------------------------------------------
    # RANGE CHECKS + CONTEXTUAL ENABLE/DISABLE for this tab.
    # Mirrors the patterns introduced in Performance Metrics (tab 8).
    # ---------------------------------------------------------------
    # Total peak count (ALL detected peaks, ignoring exclusions).
    # Used for parsing peak indices since users enter original peak IDs.
    n_total_peaks <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NA_real_)
      nrow(outs$results$Peak_Extents)
    }

    # Available peak count (excluding filtered peaks).
    # Used for badge display to show how many peaks can still be selected.
    n_peaks <- function() {
      # Prefer integration output since it has filtered peaks
      integ <- sync$integration$outputs
      if (!is.null(integ) && !is.null(integ$integ_res)) {
        return(nrow(integ$integ_res))
      }
      # Fallback to peak detection, excluding filtered peaks
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NA_real_)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0) {
        return(nrow(outs$results$Peak_Extents) - length(excl))
      }
      nrow(outs$results$Peak_Extents)
    }

    # Get the set of excluded peak IDs
    excluded_peaks <- function() {
      excl <- sync$peak_detection$excluded_peaks
      if (is.null(excl)) integer(0) else excl
    }

    # Task 35 — "Enter Peak Indices" validation.
    # parse_peak_indices() uses n_total_peaks() so users can enter original
    # peak IDs. We then filter out excluded peaks. Returns TRUE if valid
    # (and at least one non-excluded peak), FALSE if parse fails, NA if
    # no input or no peaks detected.
    is_peak_indices_valid <- reactive({
      np_total <- n_total_peaks()
      txt <- input$peak_indices
      # Empty input is treated as "not yet specified" — neither valid
      # nor a hard error. The downstream Generate Report path will
      # require the user to provide indices anyway.
      if (is.null(txt) || !nzchar(trimws(txt %||% ""))) return(NA)
      # No peaks detected yet — cannot validate. Treat as NA so the
      # badge shows the neutral "—" state, and the Generate Report
      # button stays gated by the n_peaks > 0 condition further down.
      if (is.na(np_total) || np_total < 1) return(NA)
      out <- tryCatch(parse_peak_indices(txt, np_total), error = function(e) NULL)
      if (is.null(out)) return(FALSE)
      # Filter out excluded peaks and check if any remain
      if (identical(out, "all")) {
        excl <- excluded_peaks()
        return(np_total - length(excl) > 0)
      }
      excl <- excluded_peaks()
      valid_ids <- out[!out %in% excl]
      length(valid_ids) > 0
    })

    # Local %||% to avoid the rlang dependency.
    `%||%` <- function(a, b) if (is.null(a)) b else a

    # Badge renderer for the peak-indices field.
    # Format: "1–N (X left)" where N = total detected peaks and
    # X = peaks still available to add to the selection.
    # When peaks are excluded, shows "X peaks left" instead.
    # Before peak detection: neutral "—". When the parsed selection
    # is "all": X = 0 (everything used). When the input is empty:
    # X = N. When parse fails: badge red, X falls back to N.
    output$peak_indices_badge <- renderUI({
      np <- n_peaks()  # This already accounts for excluded peaks
      v  <- is_peak_indices_valid()
      # Explicit dependency on input to ensure re-render on changes
      txt <- input$peak_indices

      # Check if there are excluded peaks
      excl <- sync$peak_detection$excluded_peaks
      has_excluded <- !is.null(excl) && length(excl) > 0

      if (is.na(np) || np < 1) {
        label <- "—"
        left <- NA_integer_
      } else {
        used <- tryCatch({
          out <- expected_peak_count()
          if (is.na(out)) 0L else as.integer(out)
        }, error = function(e) 0L)
        left <- max(0L, as.integer(np) - used)

        if (has_excluded) {
          # Simplified format when peaks are excluded: "X peaks left"
          label <- sprintf("%d %s", left, i18n_r()$t("peaks left"))
        } else {
          # Original format when no exclusions: "1-N (X left)"
          label <- sprintf("1\u2013%d (%d %s)", as.integer(np), left,
                           i18n_r()$t("left"))
        }
      }
      # Color: green when valid and peaks left, red when invalid or 0 peaks left, grey when not ready
      bg <- if (is.na(v) || is.na(left)) {
        "#999"  # Grey - not ready
      } else if (isFALSE(v) || left == 0L) {
        "#d9534f"  # Red - invalid or no peaks left
      } else {
        "#5cb85c"  # Green - valid with peaks left
      }
      np_total <- n_total_peaks()
      tooltip_str <- if (is.na(np) || is.na(np_total)) {
        i18n_r()$t("Detect peaks first to enable peak selection.")
      } else if (has_excluded) {
        sprintf("%s %d %s",
                i18n_r()$t("Some peaks are excluded."),
                as.integer(np),
                i18n_r()$t("peaks available for selection."))
      } else {
        paste0(
          sprintf("%s 1\u2013%d. ", i18n_r()$t("Valid range:"), as.integer(np_total)),
          i18n_r()$t("Number in parentheses shows how many peaks are still available.")
        )
      }
      tags$span(
        label,
        title = tooltip_str,
        style = paste0(
          "display: inline-block; padding: 2px 8px; border-radius: 10px; ",
          "background: ", bg, "; color: white; font-weight: bold; ",
          "font-size: 11px; font-family: monospace; cursor: help;"
        )
      )
    })

    # Task 34 — Peak Names / Peak Concentrations completion trackers.
    # Expected count comes from parsing the Peak Indices field (with
    # the helper). Provided count comes from splitting the field's
    # comma-separated content and counting non-empty trimmed tokens.
    # The badge shows "provided/expected" with red-background when
    # incomplete and green-background when satisfied. Neutral grey
    # before peak detection.
    expected_peak_count <- reactive({
      np_total <- n_total_peaks()
      np_avail <- n_peaks()
      txt <- input$peak_indices
      if (is.na(np_total) || np_total < 1) return(NA_integer_)
      if (is.null(txt) || !nzchar(trimws(txt %||% ""))) return(NA_integer_)
      # Parse using total peaks so original IDs work
      out <- tryCatch(parse_peak_indices(txt, np_total), error = function(e) NULL)
      if (is.null(out)) return(NA_integer_)
      # "all" → all available (non-excluded) peaks
      if (identical(out, "all")) return(as.integer(np_avail))
      # Filter out excluded peaks and return count
      excl <- excluded_peaks()
      valid_ids <- out[!out %in% excl]
      as.integer(length(valid_ids))
    })

    count_tokens <- function(txt) {
      if (is.null(txt) || !nzchar(trimws(txt %||% ""))) return(0L)
      parts <- strsplit(txt, ",", fixed = TRUE)[[1]]
      parts <- trimws(parts)
      sum(nzchar(parts))
    }

    # Peak names box -> one name per peak. Names are separated by semicolons,
    # because chemical names often contain commas ("1,2-Dichlorobenzene");
    # a box without any semicolon is split at its commas (names typed as in
    # earlier versions), unless only one peak is selected (n = 1). Empty
    # entries are kept, also at the end ("Uracil;Toluene;"): such a peak is
    # labelled "Peak n" in the report. When the number of peaks n is known,
    # empty entries at the end beyond n are dropped (a separator typed after
    # the last name: "Uracil;Toluene;" for 2 peaks; for one peak, also commas:
    # "Uracil,"). NULL when the box is empty.
    split_peak_names <- function(txt, n = NA) {
      if (is.null(txt) || !nzchar(trimws(txt))) return(NULL)
      if (!grepl(";", txt, fixed = TRUE) && identical(as.integer(n), 1L)) return(trimws(sub("[,[:space:]]+$", "", txt)))
      sep <- if (grepl(";", txt, fixed = TRUE)) ";" else ","
      parts <- strsplit(paste0(txt, sep, "x"), sep, fixed = TRUE)[[1]]
      out <- trimws(parts[-length(parts)])
      if (length(n) == 1 && !is.na(n)) {
        while (length(out) > n && !nzchar(out[length(out)])) out <- out[-length(out)]
      }
      out
    }

    render_tracker_badge <- function(provided, expected, suffix = "", tooltip_str = "") {
      if (is.na(expected)) {
        return(tags$span(
          "—",
          title = tooltip_str,
          style = paste0(
            "display: inline-block; padding: 2px 8px; border-radius: 10px; ",
            "background: #999; color: white; font-weight: bold; ",
            "font-size: 11px; font-family: monospace; cursor: help;"
          )
        ))
      }
      complete <- provided == expected
      bg <- if (complete) "#5cb85c" else "#d9534f"
      label <- if (nzchar(suffix)) {
        sprintf("%d/%d %s", as.integer(provided), as.integer(expected), suffix)
      } else {
        sprintf("%d/%d", as.integer(provided), as.integer(expected))
      }
      tags$span(
        label,
        title = tooltip_str,
        style = paste0(
          "display: inline-block; padding: 2px 8px; border-radius: 10px; ",
          "background: ", bg, "; color: white; font-weight: bold; ",
          "font-size: 11px; font-family: monospace; cursor: help;"
        )
      )
    }

    output$pnms_tracker_badge <- renderUI({
      exp <- expected_peak_count()
      tip <- if (is.na(exp)) {
        i18n_r()$t("Detect peaks and set Peak Indices to enable tracking.")
      } else {
        sprintf(i18n_r()$t(
          "Provide a name for each of the %d selected peaks, separated by semicolons (;). Badge shows provided / expected count."),
          as.integer(exp))
      }
      render_tracker_badge(sum(nzchar(split_peak_names(input$pnms, exp))), exp,
                           suffix = i18n_r()$t("names entered"),
                           tooltip_str = tip)
    })
    output$pconcs_tracker_badge <- renderUI({
      exp <- expected_peak_count()
      tip <- if (is.na(exp)) {
        i18n_r()$t("Detect peaks and set Peak Indices to enable tracking.")
      } else {
        sprintf(i18n_r()$t(
          "Provide a comma-separated concentration for each of the %d selected peaks. Badge shows provided / expected count."),
          as.integer(exp))
      }
      render_tracker_badge(count_tokens(input$pconcs), exp,
                           suffix = i18n_r()$t("concentrations entered"),
                           tooltip_str = tip)
    })

    # Task 36 — Report Font Size range check (8..36).
    is_fontsize_valid <- register_range_check(
      input, output, session,
      input_id = "fontsize",
      min_val = 8, max_val = 36,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Report Font Size")
    )

    # Task 38 — contextually disable each Specification textInput
    # when its paired Metric checkbox is unchecked, AND stash/restore
    # the spec value so it's preserved across toggles.
    #
    # Two-part fix for the initial-load issue:
    #   (a) The UI helper spec_input() in tab9_report_ui.R renders
    #       the spec field empty + with the disabled attribute in
    #       the initial HTML, so the field is correctly greyed-out
    #       on tab open regardless of any observer-fire timing.
    #   (b) The spec_stash reactiveValues is pre-populated with the
    #       config-default values at server start, so when the user
    #       first ticks a previously-FALSE checkbox the original
    #       value is restored (rather than the empty value the UI
    #       had rendered).
    spec_stash <- reactiveValues(
      metric_USP = config$rpr$spec_USP,
      metric_TAN  = config$rpr$spec_TAN,
      metric_AH  = config$rpr$spec_AH,
      metric_S5  = config$rpr$spec_S5,
      metric_EMG = config$rpr$spec_EMG,
      metric_As  = config$rpr$spec_As,
      metric_Tf  = config$rpr$spec_Tf,
      metric_SN  = config$rpr$spec_SN,
      metric_NM  = config$rpr$spec_NM,
      metric_RRT = config$rpr$spec_RRT,
      metric_K   = config$rpr$spec_K %||% "",
      metric_RS  = config$rpr$spec_RS %||% "",
      metric_MOM = config$rpr$spec_MOM %||% "",
      metric_NC_USP = config$rpr$spec_NC_USP %||% "",
      metric_NC_MOM = config$rpr$spec_NC_MOM %||% ""
    )
    # Loading a settings file or the defaults (update_rpr_inputs() in
    # settings_server.R) replaces the stash with the loaded specifications,
    # so that a value typed earlier in the session is not restored over them.
    # 'vals': named by metric (USP, EP, ...).
    lcqc_state_rv("report.spec_stash", spec_stash)  # kept by a saved analysis (utils/session_state.R)
    session$userData$rpr_set_spec_stash <- function(vals) {
      for (m in names(vals)) {
        v <- as.character(unlist(vals[[m]]))
        spec_stash[[paste0("metric_", m)]] <- if (length(v) && !is.na(v[1])) v[1] else ""
      }
    }

    local({
      pairs <- list(
        c(metric = "metric_USP", spec = "spec_USP"),
        c(metric = "metric_TAN",  spec = "spec_TAN"),
        c(metric = "metric_AH",  spec = "spec_AH"),
        c(metric = "metric_S5",  spec = "spec_S5"),
        c(metric = "metric_EMG", spec = "spec_EMG"),
        c(metric = "metric_As",  spec = "spec_As"),
        c(metric = "metric_Tf",  spec = "spec_Tf"),
        c(metric = "metric_SN",  spec = "spec_SN"),
        c(metric = "metric_NM",  spec = "spec_NM"),
        c(metric = "metric_RRT", spec = "spec_RRT"),
        c(metric = "metric_K",   spec = "spec_K"),
        c(metric = "metric_RS",  spec = "spec_RS"),
        c(metric = "metric_MOM", spec = "spec_MOM"),
        c(metric = "metric_NC_USP", spec = "spec_NC_USP"),
        c(metric = "metric_NC_MOM", spec = "spec_NC_MOM")
      )
      for (p in pairs) {
        local({
          mid <- p[["metric"]]
          sid <- p[["spec"]]
          observeEvent(input[[mid]], {
            cur_val <- input[[sid]]
            if (is.null(cur_val)) cur_val <- ""
            if (isTRUE(input[[mid]])) {
              # Checkbox checked: enable, clear our inline style,
              # then restore the stashed value (which is pre-
              # populated with the config default at module start,
              # so the first-ever tick of a default-FALSE checkbox
              # restores the original config value).
              shinyjs::enable(sid)
              shinyjs::runjs(sprintf(
                "(function(){var el=document.getElementById('%s');if(el){el.disabled=false;el.classList.remove('shinyjs-disabled');el.style.backgroundColor='';el.style.pointerEvents='';el.style.opacity='';el.style.cursor='';}})();",
                session$ns(sid)
              ))
              # (only into an empty field: a value that arrives with the
              # tick, e.g. from a loaded settings file, is kept)
              stashed <- spec_stash[[mid]]
              if (!is.null(stashed) && nzchar(stashed) && !nzchar(cur_val)) {
                updateTextInput(session, sid, value = stashed)
              }
            } else {
              # Checkbox unchecked: stash, clear, apply all 4
              # disable mechanisms via runjs so the runtime state
              # matches the UI's initial-load state.
              if (nzchar(cur_val)) {
                spec_stash[[mid]] <- cur_val
              }
              updateTextInput(session, sid, value = "")
              shinyjs::disable(sid)
              shinyjs::runjs(sprintf(
                "(function(){var el=document.getElementById('%s');if(el){el.disabled=true;el.classList.add('shinyjs-disabled');el.style.backgroundColor='#e9ecef';el.style.pointerEvents='none';el.style.opacity='0.65';el.style.cursor='not-allowed';}})();",
                session$ns(sid)
              ))
            }
          }, ignoreInit = FALSE)
        })
      }
    })

    # The results table of the report has room for at most report_max_mets
    # metrics (lcqc's .rpt_max_mets, from the page width at the default font
    # size): a box ticked beyond that is unticked again with a message (the
    # boxes ticked before are kept), and the count is shown under the metrics.
    report_max_mets <- tryCatch(lcqc:::.rpt_max_mets, error = function(e) 7L)
    # (in the order of the columns of the results table)
    report_all_mets <- c("USP", "TAN", "AH", "S5", "EMG", "MOM", "NC_USP", "NC_MOM", "As", "Tf", "SN", "NM", "RRT", "K", "RS")
    ticked_before <- character(0)
    observe({
      ticked <- report_all_mets[vapply(report_all_mets, function(m) isTRUE(input[[paste0("metric_", m)]]), logical(1))]
      if (length(ticked) > report_max_mets) {
        keep <- c(intersect(ticked, ticked_before), setdiff(ticked, ticked_before))[seq_len(report_max_mets)]
        dropped <- setdiff(ticked, keep)
        for (m in dropped) updateCheckboxInput(session, paste0("metric_", m), value = FALSE)
        # (several boxes ticked at once come from a settings or analysis file
        # saved before the limit: say which were unticked)
        msg <- if (length(setdiff(ticked, ticked_before)) > 1) {
          sprintf(i18n_r()$t("The loaded settings tick more metrics than the results table of the report holds (at most %d). Unticked: %s."),
                  report_max_mets, paste(dropped, collapse = ", "))
        } else sprintf(i18n_r()$t("At most %d metrics fit in the results table of the report. Untick another metric first."), report_max_mets)
        showNotification(msg, type = "warning", duration = 10)
        ticked <- keep
      }
      ticked_before <<- ticked
    })
    output$metric_limit_ui <- renderUI({
      n <- sum(vapply(report_all_mets, function(m) isTRUE(input[[paste0("metric_", m)]]), logical(1)))
      tags$p(class = if (n >= report_max_mets) "text-warning" else "text-muted", style = "font-size: 12px; margin: 0 0 6px 0;",
             sprintf(i18n_r()$t("%d of at most %d metrics ticked (the room of the results table of the report)."), min(n, report_max_mets), report_max_mets))
    })

    # Aggregate validity → Generate Report button.
    # The button is enabled only when:
    #   - peak detection has run (n_peaks ≥ 1)
    #   - Peak Indices field parses successfully
    #   - Report Font Size is in range
    report_inputs_valid <- reactive({
      np <- n_peaks()
      if (is.na(np) || np < 1) return(FALSE)
      isTRUE(is_peak_indices_valid()) && isTRUE(is_fontsize_valid())
    })
    observe({
      shinyjs::toggleState("generate_report",
                           condition = isTRUE(report_inputs_valid()))
    })

    #Output directory selection
    output$browse_expath_div <- renderUI({div(
      style = "display: flex; gap: 8px; align-items: center;",
      shinyDirButton(
        ns("browse_expath"), i18n_r()$t("Browse"),
        title = i18n_r()$t("Select export directory"),
        icon = icon("folder-open")
      ),
      actionButton(
        ns("reset_expath"),
        i18n_r()$t("Reset"),
        class = "btn-default",
        icon = icon("rotate-left"),
        title = i18n_r()$t("Reset to home folder")
      )
    )})

    #Update dropdown lists
    chart_names <- reactive({
      if(sync$deconvolution$completed) {
        setNames(c("Peak Integration", "Peak Deconvolution"),
                 i18n_r()$t(c("Peak Integration", "Peak Deconvolution")))
      }  else setNames("Peak Integration", i18n_r()$t("Peak Integration"))
    })

    output$which_chart_ui <- renderUI({
      current <- isolate(input$which_chart)
      sel <- if (!is.null(current)) current else config$rpr$which_chart
      selectInput(ns("which_chart"),
                  label = label_tooltip_help(
                    i18n_r()$t("Chart Selection"),
                    i18n_r()$t("Select the chromatogram chart type for the report"),
                    i18n_r()$t("Select which type of chromatogram chart to include in the report."),
                    i18n_r()$t("Chart Selection")),
                  choices = chart_names(), selected = sel)
    })

    # --- Server-rendered inputs for i18n support ---

    # Helper: tracker_input for server-side rendering
    # (Mirrors the UI helper, but uses i18n_r()$t() for dynamic translation)
    tracker_input_server <- function(sid, label_text, value, placeholder, help_text = NULL) {
      label_children <- list(label_text)
      if (!is.null(help_text)) label_children <- c(label_children, list(input_help(help_text, title = label_text)))
      tagList(
        tags$label(
          class = "control-label",
          style = "display: flex; align-items: center; justify-content: space-between; gap: 8px;",
          do.call(tags$span, label_children),
          tags$span(
            style = "margin-left: auto;",
            uiOutput(ns(paste0(sid, "_tracker_badge")), inline = TRUE)
          )
        ),
        textInput(ns(sid), label = NULL, value = value, placeholder = placeholder)
      )
    }

    # Helper: metric_checkbox for server-side rendering
    # (Mirrors the UI helper, but uses i18n_r()$t() for dynamic translation)
    metric_checkbox_server <- function(cid, label_text, value, tooltip_text) {
      cb <- checkboxInput(ns(cid), label_text, value = value)
      `%||%` <- function(a, b) if (is.null(a)) b else a
      cb$attribs$style <- paste(cb$attribs$style %||% "", "margin: 0;")
      cb$children <- lapply(cb$children, function(outer) {
        if (inherits(outer, "shiny.tag") && identical(outer$attribs$class, "checkbox")) {
          outer$attribs$style <- paste(outer$attribs$style %||% "", "margin: 0;")
          outer$children <- lapply(outer$children, function(node) {
            if (inherits(node, "shiny.tag") && identical(node$name, "label")) {
              node$attribs$`data-has-tooltip` <- "true"
              initial_text <- tryCatch({
                flatten <- function(n) {
                  if (inherits(n, "shiny.tag")) paste(unlist(lapply(n$children, flatten)), collapse = "")
                  else if (is.list(n)) paste(unlist(lapply(n, flatten)), collapse = "")
                  else as.character(n)
                }
                tt <- if (inherits(tooltip_text, "shiny.tag")) flatten(tooltip_text) else as.character(tooltip_text)
                tt <- trimws(tt)
                if (length(tt) != 1 || !nzchar(tt)) "" else tt
              }, error = function(e) "")
              node$attribs$title <- initial_text
              node$attribs$style <- paste(node$attribs$style %||% "", "cursor: help; margin: 0; display: flex; align-items: center; gap: 4px;")
              tooltip_node <- tags$span(
                class = "lcqc-tooltip-source",
                style = "display: none;",
                tooltip_text
              )
              node$children <- c(node$children, list(tooltip_node))
            }
            node
          })
        }
        outer
      })
      cb
    }

    output$pnms_ui <- renderUI({
      current <- isolate(input$pnms)
      val <- if (!is.null(current)) current else config$rpr$pnms
      tracker_input_server("pnms", i18n_r()$t("Enter Peak Names"),
        value = val,
        placeholder = "Naphthalene; 1,2-Dichlorobenzene; Caffeine",
        help_text = i18n_r()$t("Names of the peaks to display in the report, separated by semicolons (;), in the order of the peak indices selected above. Commas may be used instead when no name contains a comma. A peak whose name is left empty (e.g. 'Uracil;;Anisole') is shown as 'Peak' and its number."))
    })

    output$pconcs_ui <- renderUI({
      current <- isolate(input$pconcs)
      val <- if (!is.null(current)) current else config$rpr$pcons
      tracker_input_server("pconcs", i18n_r()$t("Enter Peak Concentrations"),
        value = val,
        placeholder = "250,500,200,400",
        help_text = i18n_r()$t("Comma-separated concentrations corresponding to the selected peaks. Order must match the peak indices selected above."))
    })

    output$tpars_unitc_ui <- renderUI({
      current <- isolate(input$tpars_unitc)
      val <- if (!is.null(current)) current else config$rpr$tpars_unitc
      textInput(ns("tpars_unitc"),
        label = label_tooltip_help(
          i18n_r()$t("Concentration units"),
          i18n_r()$t("Units for peak concentrations (e.g. ppm, µg/mL)"),
          i18n_r()$t("Concentration units to display next to each value in the report (e.g. ppm, ug/mL, %)."),
          i18n_r()$t("Concentration units")),
        value = val, placeholder = "ppm")
    })

    output$metric_header_row_tplate_ui <- renderUI({
      div(
        style = "display: flex; align-items: center; gap: 10px; margin-bottom: 4px;",
        div(style = "width: 60px; flex-shrink: 0;", tags$strong(i18n_r()$t("Metric"))),
        div(style = "flex: 1;", tags$strong(i18n_r()$t("Specification")))
      )
    })

    output$metric_header_row_asym_ui <- renderUI({
      div(
        style = "display: flex; align-items: center; gap: 10px; margin-bottom: 4px;",
        div(style = "width: 60px; flex-shrink: 0;", tags$strong(i18n_r()$t("Metric"))),
        div(style = "flex: 1;", tags$strong(i18n_r()$t("Specification")))
      )
    })

    output$metric_header_row_other_ui <- renderUI({
      div(
        style = "display: flex; align-items: center; gap: 10px; margin-bottom: 4px;",
        div(style = "width: 60px; flex-shrink: 0;", tags$strong(i18n_r()$t("Metric"))),
        div(style = "flex: 1;", tags$strong(i18n_r()$t("Specification")))
      )
    })

    output$metric_SN_ui <- renderUI({
      current <- isolate(input$metric_SN)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_SN)
      metric_checkbox_server("metric_SN", "S/N", val,
        i18n_r()$t("S/N — signal-to-noise ratio of USP <621> and Ph. Eur. 2.2.46: S/N = 2H/h, with H the peak height and h the peak-to-peak noise. h is measured on the blank injection over the noise window (Peak Detection), or on the sample outside the peaks when no blank injection was given."))
    })

    output$metric_NM_ui <- renderUI({
      current <- isolate(input$metric_NM)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_NM)
      metric_checkbox_server("metric_NM", "N/m", val,
        i18n_r()$t("N/m (USP) — plates per metre: N/m = N / L = 1000 / HETP, from the USP half-height plate number and the column length L (in mm) of the Theoretical Plates in Performance Metrics."))
    })

    output$metric_RRT_ui <- renderUI({
      current <- isolate(input$metric_RRT)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_RRT)
      metric_checkbox_server("metric_RRT", "RRT", val,
        i18n_r()$t("RRT — unadjusted relative retention of USP <621> and Ph. Eur. 2.2.46: rG = tR / tRst, the retention time of the peak divided by that of the reference peak. Choose the reference peak in Performance Metrics (Retention Factor) and calculate the retention factors."))
    })

    output$metric_K_ui <- renderUI({
      current <- isolate(input$metric_K)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_K)
      metric_checkbox_server("metric_K", HTML("<i>k</i>"), val,
        i18n_r()$t("k — retention factor: k = (tR − t0) / t0, from the retention factors calculated in Performance Metrics (Retention Factor), with the dead time t0 set there."))
    })

    output$metric_RS_ui <- renderUI({
      current <- isolate(input$metric_RS)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_RS)
      metric_checkbox_server("metric_RS", HTML("<i>R<sub>s</sub></i>"), val,
        i18n_r()$t("Rs — resolution to the previous peak, harmonized USP <621>, Ph. Eur. 2.2.46 and JP: Rs = 1.18 × (tR2 − tR1) / (W½,1 + W½,2), from the resolution calculated in Performance Metrics (Resolution) with the half-height width (USP/EP/JP) for that pair of peaks. The first peak has none."))
    })

    # The reference peak of the relative retention: that of the retention
    # factors calculated in Performance Metrics (NULL when they were
    # calculated without one, or not at all)
    rrt_ref <- reactive({
      r <- sync$metrics$retf_outputs
      if (is.list(r) && length(r$ref) == 1 && !is.na(r$ref) && "rG" %in% colnames(r$results)) r$ref else NULL
    })
    rrt_missing_msg <- function() i18n_r()$t("The RRT needs a reference peak: choose a Reference Peak in Performance Metrics (Retention Factor) and click Calculate.")
    output$rrt_note_ui <- renderUI({
      if (!isTRUE(input$metric_RRT)) return(NULL)
      txt <- if (is.null(rrt_ref())) rrt_missing_msg() else
        sprintf(i18n_r()$t("Reference peak of the RRT: peak %s (set in Performance Metrics)."), rrt_ref())
      tags$p(class = if (is.null(rrt_ref())) "text-warning" else "text-muted",
             style = "font-size: 12px; margin: 2px 0 6px 0;", txt)
    })

    output$metric_USP_ui <- renderUI({
      current <- isolate(input$metric_USP)
      # (on by default, also when the settings hold no value for it)
      val <- if (!is.null(current)) current else !isFALSE(config$rpr$metric_USP)
      metric_checkbox_server("metric_USP", "USP", val,
        i18n_r()$t("USP — plate number of the harmonized USP <621>, Ph. Eur. 2.2.46 and JP (the same as EP). N = 5.54 × (tR / W½)², using the peak width at half height."))
    })

    output$metric_TAN_ui <- renderUI({
      current <- isolate(input$metric_TAN)
      val <- if (!is.null(current)) current else config$rpr$metric_TAN
      metric_checkbox_server("metric_TAN", i18n_r()$t("Tangent"), val,
        i18n_r()$t("Tangent — plate number of the USP before 2022. N = 16 × (tR / Wtan)², using the tangent width Wtan: the distance between the points where the tangents at the inflection points meet the baseline."))
    })

    output$metric_AH_ui <- renderUI({
      current <- isolate(input$metric_AH)
      val <- if (!is.null(current)) current else config$rpr$metric_AH
      metric_checkbox_server("metric_AH", "AH", val,
        i18n_r()$t("AH — Area-Height plate count. N = 2π × (tR × H / A)², using the peak height H and the peak area A."))
    })

    output$metric_S5_ui <- renderUI({
      current <- isolate(input$metric_S5)
      val <- if (!is.null(current)) current else config$rpr$metric_S5
      metric_checkbox_server("metric_S5", "S5", val,
        i18n_r()$t("S5 — 5-sigma plate count. N = 25 × (tR / W4.4)², using the 5σ peak width measured at 4.4% of peak height."))
    })

    output$metric_EMG_ui <- renderUI({
      current <- isolate(input$metric_EMG)
      val <- if (!is.null(current)) current else config$rpr$metric_EMG
      metric_checkbox_server("metric_EMG", "EMG", val,
        i18n_r()$t("EMG — Plate count from the Exponentially Modified Gaussian model (Foley-Dorsey)."))
    })

    # The plate number from statistical moments and the plate numbers corrected for the instrument (LCQC 1.5.0): they
    # are calculated in Performance Metrics (Theoretical Plates) only when asked for there (the MOM method; the
    # instrument's extra-column values)
    output$metric_MOM_ui <- renderUI({
      current <- isolate(input$metric_MOM)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_MOM)
      metric_checkbox_server("metric_MOM", "MOM", val,
        i18n_r()$t("MOM — plate number from the statistical moments of the peak: N = M1² / M2, with no assumption about the peak shape, so a tailing peak gets its true, lower plate number. Tick Statistical Moments (MOM) among the methods of Theoretical Plates in Performance Metrics."))
    })
    output$metric_NC_USP_ui <- renderUI({
      current <- isolate(input$metric_NC_USP)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_NC_USP)
      metric_checkbox_server("metric_NC_USP", HTML("<i>N</i><sub>c</sub> (USP)"), val,
        i18n_r()$t("Nc (USP) — the USP plate number corrected for the instrument's own band broadening: the plate number of the column alone. Needs the instrument's extra-column variance (and the flow rate) in Performance Metrics (Theoretical Plates)."))
    })
    output$metric_NC_MOM_ui <- renderUI({
      current <- isolate(input$metric_NC_MOM)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$metric_NC_MOM)
      metric_checkbox_server("metric_NC_MOM", HTML("<i>N</i><sub>c</sub> (MOM)"), val,
        i18n_r()$t("Nc (MOM) — the plate number from statistical moments corrected for the instrument's own band broadening: the most exact plate number of the column alone. Needs Statistical Moments (MOM) and the instrument's extra-column variance (and the flow rate) in Performance Metrics (Theoretical Plates)."))
    })
    # A ticked one that was not calculated is named under the boxes (the report leaves it out)
    new_plate_missing <- reactive({
      tp <- sync$metrics$tplate_outputs
      cols <- if (is.list(tp) && is.data.frame(tp$results)) colnames(tp$results) else character(0)
      need <- c(MOM = "N_MOM", NC_USP = "Nc_USP", NC_MOM = "Nc_MOM")
      names(need)[vapply(names(need), function(m) isTRUE(input[[paste0("metric_", m)]]) && !(need[[m]] %in% cols), logical(1))]
    })
    new_plate_msg <- function(miss) {
      lab <- c(MOM = "MOM", NC_USP = "Nc (USP)", NC_MOM = "Nc (MOM)")
      sprintf(i18n_r()$t("Not calculated for these results, so left out of the report: %s. Calculate it in Performance Metrics (Theoretical Plates): MOM needs the Statistical Moments (MOM) method, Nc the instrument's extra-column variance and the flow rate."),
              paste(lab[miss], collapse = ", "))
    }
    output$new_plate_note_ui <- renderUI({
      miss <- new_plate_missing()
      if (!length(miss) || is.null(sync$metrics$tplate_outputs)) return(NULL)
      tags$p(class = "text-warning", style = "font-size: 12px; margin: 2px 0 6px 0;", new_plate_msg(miss))
    })

    output$metric_As_ui <- renderUI({
      current <- isolate(input$metric_As)
      val <- if (!is.null(current)) current else config$rpr$metric_As
      metric_checkbox_server("metric_As", HTML("<i>A<sub>s</sub></i> (10%)"), val,
        i18n_r()$t("As (10%) — asymmetry factor at 10% of peak height: b / a. Often quoted on column test certificates."))
    })

    output$metric_Tf_ui <- renderUI({
      current <- isolate(input$metric_Tf)
      val <- if (!is.null(current)) current else config$rpr$metric_Tf
      metric_checkbox_server("metric_Tf", HTML("<i>T<sub>f</sub></i> (5%)"), val,
        i18n_r()$t("Tf (5%) — symmetry (tailing) factor of USP <621> and Ph. Eur. 2.2.46: (a + b) / 2a, at 5% of peak height. Default pharmacopoeia limits: 0.8 – 1.8."))
    })

    output$add_tpa_ui <- renderUI({
      current <- isolate(input$add_tpa)
      val <- if (!is.null(current)) current else config$rpr$add_tpa
      checkboxInput(ns("add_tpa"),
        label_with_tooltip(i18n_r()$t("Include TPA Plots"), i18n_r()$t("Include Total Peak Analysis (TPA) plots in the generated report.")),
        value = val)
    })

    output$add_addmets_ui <- renderUI({
      current <- isolate(input$add_addmets)
      val <- if (!is.null(current)) current else config$rpr$add_addmets
      checkboxInput(ns("add_addmets"),
        label_with_tooltip(i18n_r()$t("Add Additional Performance Metrics "), i18n_r()$t("Include column-specific metrics (linear velocity, packing porosity, flow resistance, permeability, etc.) in the report.")),
        value = val)
    })

    # The gradient peak capacity (LCQC 1.5.0), calculated in Performance Metrics (Theoretical Plates) when a gradient
    # time is entered there
    output$add_pcap_ui <- renderUI({
      current <- isolate(input$add_pcap)
      val <- if (!is.null(current)) current else isTRUE(config$rpr$add_pcap)
      checkboxInput(ns("add_pcap"),
        label_with_tooltip(i18n_r()$t("Add Gradient Peak Capacity"), i18n_r()$t("Include the gradient peak capacity with the column-specific metrics of the report. It is calculated in Performance Metrics (Theoretical Plates) when a gradient time is entered there.")),
        value = val)
    })
    pcap_missing_msg <- function() i18n_r()$t("The gradient peak capacity was not calculated, so it is left out of the report: enter the Gradient Time in Performance Metrics (Theoretical Plates) and click Calculate.")
    output$pcap_note_ui <- renderUI({
      tp <- sync$metrics$tplate_outputs
      if (!isTRUE(input$add_pcap) || is.null(tp) || is.data.frame(tp$pcap)) return(NULL)
      tags$p(class = "text-warning", style = "font-size: 12px; margin: 2px 0 6px 0;", pcap_missing_msg())
    })

    output$asprat_ui <- renderUI({
      current <- isolate(input$asprat)
      val <- if (!is.null(current)) current else config$rpr$asprat
      sliderInput(ns("asprat"),
        label = label_tooltip_help(
          i18n_r()$t("Chromatogram Aspect Ratio"),
          i18n_r()$t("Height/width ratio of the chromatogram plot"),
          i18n_r()$t("Aspect ratio (height/width) of the chromatogram plot in the report. Lower values give a wider, shorter plot."),
          i18n_r()$t("Chromatogram Aspect Ratio")),
        min = 0.1, max = 1.0, value = val, step = 0.05)
    })

    output$asprat_tpa_ui <- renderUI({
      current <- isolate(input$asprat_tpa)
      val <- if (!is.null(current)) current else config$rpr$asprat_tpa
      sliderInput(ns("asprat_tpa"),
        label = label_tooltip_help(
          i18n_r()$t("TPA Plot Aspect Ratio"),
          i18n_r()$t("Height/width ratio of TPA plots"),
          i18n_r()$t("Aspect ratio (height/width) of each TPA plot in the report. Lower values give a wider, shorter plot."),
          i18n_r()$t("TPA Plot Aspect Ratio")),
        min = 0.1, max = 1.0, value = val, step = 0.05)
    })

    output$fontsize_ui <- renderUI({
      current <- isolate(input$fontsize)
      val <- if (!is.null(current)) current else config$rpr$fontsize
      range_badge_input(
        ns = ns, input_id = "fontsize",
        label_text = i18n_r()$t("Report Font Size"),
        value = val,
        min_val = 8, max_val = 36, step = 1,
        tooltip = i18n_r()$t("Report Font Size — point size of body text in the generated report. Valid range: 8-36 pt."),
        help = input_help(i18n_r()$t("Point size of body text in the generated report. Valid range: 8-36 pt."), title = i18n_r()$t("Report Font Size")))
    })

    output$expath_ui <- renderUI({
      current <- isolate(input$expath)
      val <- if (!is.null(current)) current else config$rpr$expath
      textInput(ns("expath"),
        label = label_tooltip_help(
          i18n_r()$t("Export Directory"),
          i18n_r()$t("Folder for saving the PDF report"),
          i18n_r()$t("Directory where the PDF report will be written. Use the Browse button to pick interactively, or paste a path manually."),
          i18n_r()$t("Export Directory")),
        value = val)
    })

    # Example text (placeholder) of the Operator box, in the language of the app;
    # the report boxes start empty, so nothing is printed that was not entered
    observe({
      updateTextAreaInput(session, "tpars_oper", placeholder = i18n_r()$t("Name and surname"))
    })

    # ("Peak Deconvolution" is offered once a deconvolution is done: which_chart_ui
    # follows chart_names(), whose values stay English in every language)

    #Add real-time conditional panel for TPA plot aspect ratio
    #Start hidden if checkbox is FALSE
    observe({
      if (isFALSE(input$add_tpa)) {
        shinyjs::hide("asprat_tpa_div")
      }
    })

    #Show/hide via ShinyJS
    observeEvent(input$add_tpa, {
      if (isTRUE(input$add_tpa)) {
        shinyjs::show("asprat_tpa_div")
      } else shinyjs::hide("asprat_tpa_div")
    }, ignoreInit = FALSE)

    #Change value dynamically
    observe({
      req(config$rpr$asprat_tpa)
      updateSliderInput(
        session,
        ns("asprat_tpa"),
        value = config$rpr$asprat_tpa
      )
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab9_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "clogo_div", suspendWhenHidden = FALSE)
    outputOptions(output, "peak_indices_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "browse_expath_div", suspendWhenHidden = FALSE)
    outputOptions(output, "which_chart_ui", suspendWhenHidden = FALSE)
    # Server-rendered inputs for i18n support
    outputOptions(output, "pnms_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pconcs_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tpars_unitc_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_header_row_tplate_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_header_row_asym_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_USP_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_TAN_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_AH_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_S5_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_EMG_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_As_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_Tf_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_header_row_other_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_SN_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_NM_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_RRT_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_K_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_RS_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_MOM_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_NC_USP_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_NC_MOM_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "add_pcap_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pcap_note_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "new_plate_note_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metric_limit_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "add_tpa_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "add_addmets_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "asprat_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "asprat_tpa_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "fontsize_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "expath_ui", suspendWhenHidden = FALSE)

    #Continue processing
    volumes <- lcqc_roots()

    shinyDirChoose(input, "browse_expath", roots = volumes, session = session)

    observeEvent(input$browse_expath, {
      path <- parseDirPath(volumes, input$browse_expath) # flat character path
      updateTextInput(session, "expath", value = path)
    })

    # Reset export directory to the home folder
    observeEvent(input$reset_expath, {
      updateTextInput(session, "expath", value = as.vector(lcqc_home()))
    })



    # Reactive for selected peaks (indices) - using helper.R parse_peak_indices
    # Users enter ORIGINAL peak IDs, so we parse against TOTAL peaks, then filter out excluded.

    selected_peak_indices <- reactive({
      req(sync$integration$outputs) # Need integrated data to get peak indices

      # Available (non-excluded) peak IDs from integration
      available_peaks <- sync$integration$outputs$integ_res[["peak"]]

      # Total peak count for parsing (users enter original IDs)
      np_total <- n_total_peaks()
      if (is.na(np_total) || np_total < 1) {
        return(available_peaks)  # Fallback to available peaks
      }

      # Excluded peaks for filtering
      excl <- excluded_peaks()

      # Parse comma-separated numeric input for manual selection, handling ranges and "all"
      indices_str <- input$peak_indices
      if (nzchar(indices_str)) {
        # Handle "all" case - return all available (non-excluded) peaks
        if (tolower(trimws(indices_str)) == "all") {
          return(available_peaks)
        }

        manual_indices <- tryCatch(
          {
            # Use helper.R parse_peak_indices function with TOTAL peak count
            parsed_indices <- parse_peak_indices(indices_str, np_total, tr = function(x) i18n_r()$t(x))
            if (length(parsed_indices) == 0 && nzchar(indices_str)) {
              stop(i18n_r()$t("Invalid format for peak indices. Please use comma-separated numbers or ranges (e.g., '1,3:5,8') or 'all'."))
            }
            parsed_indices
          },
          error = function(e) {
            showNotification(paste(i18n_r()$t("Error parsing peak indices:"), e$message), type = "error")
            NULL
          }
        )

        if (!is.null(manual_indices) && length(manual_indices) > 0) {
          # Filter out excluded peaks
          valid_indices <- manual_indices[!manual_indices %in% excl]

          # Warn about excluded peaks that were in the selection
          excluded_from_selection <- manual_indices[manual_indices %in% excl]
          if (length(excluded_from_selection) > 0) {
            showNotification(
              paste(
                i18n_r()$t("Note: Some selected peaks are excluded:"),
                paste(excluded_from_selection, collapse = ", "),
                i18n_r()$t(". They will be omitted from the report.")
              ),
              type = "warning"
            )
          }

          # Also validate that remaining indices exist in available peaks
          final_indices <- valid_indices[valid_indices %in% available_peaks]
          if (length(final_indices) != length(valid_indices)) {
            invalid_indices <- valid_indices[!valid_indices %in% available_peaks]
            showNotification(
              paste(
                i18n_r()$t("Warning: Invalid peak indices entered:"), paste(invalid_indices, collapse = ", "),
                i18n_r()$t(". Only valid indices will be used.")
              ),
              type = "warning"
            )
          }
          final_indices
        } else {
          NULL # Return NULL if parsing failed or resulted in empty vector
        }
      } else {
        available_peaks # Return all available peaks if input is empty
      }
    })

    # Reactive for peak names
    # (semicolon-separated, empty names kept; see split_peak_names)
    selected_peak_names <- reactive({
      split_peak_names(input$pnms)
    })

    # Reactive for peak concentrations
    selected_peak_concs <- reactive({
      pconcs_str <- input$pconcs
      if (nzchar(pconcs_str)) {
        # Use base R scan for robust parsing of delimited numbers
        concs_vec <- tryCatch(
          {
            scan(text = pconcs_str, what = numeric(), sep = ",", quiet = TRUE, na.strings = "")
          },
          error = function(e) {
            showNotification(i18n_r()$t("Error parsing peak concentrations. Please use comma-separated numbers."), type = "error")
            NULL
          }
        )
        concs_vec
      } else {
        NULL # Return NULL if input is empty
      }
    })



    # Reactive for selected theoretical plate and asymmetry metrics (`mets`)
    selected_metrics <- reactive({
      # (one flag per metric, FALSE for a box not drawn yet, so the flags stay in step with the names)
      report_all_mets[vapply(report_all_mets, function(m) isTRUE(input[[paste0("metric_", m)]]), logical(1))]
    })

    # Reactive for metrics specifications (`spec`)
    metrics_spec <- reactive({
      mets <- selected_metrics()
      specs <- list() # Initialize an empty list for specifications

      # Populate the list with specifications for selected metrics
      # Only include if the metric is selected and the specification text input is not empty
      # (the report language is the language of the app: its numbers are
      # read in its number format)
      rpt_lang <- sub("^.*_", "", i18n_r()$t("HPLC_QC_REPORT_1_en"))
      if (!rpt_lang %in% c("en", "ru", "tr")) rpt_lang <- "en"
      process_metric_input <- function(input_value, m) {
        # One value, or one value per peak separated by semicolons or by
        # commas that are not between digits; a comma between digits is a
        # thousands separator or a decimal comma (">10,000", "<=1,5",
        # "0,8-1,2"), unless the text then gives one limit while splitting at
        # those commas gives several of one kind ("5000,6000", "2-10,3-12").
        # An empty slot is a peak without a limit. See .rpt_split_spec in
        # R/report_pdf.R. The values are kept as character for 'spec'.
        n_peaks <- length(selected_peak_indices()) # Get the number of selected peaks
        res <- lcqc:::.rpt_split_spec(input_value, n_peaks, lang = rpt_lang, m = m)
        if (is.null(res$limits) && res$count > 0) {
          # Mismatch, return NULL and show a warning
          showNotification(
            paste0(
              i18n_r()$t("Warning: Number of specifications ("), res$count,
              i18n_r()$t(") for this metric does not match the number of selected peaks ("), n_peaks,
              i18n_r()$t("). Please provide one value or one value per peak.")
            ),
            type = "warning",
            duration = 5
          )
        }
        res$limits
      }

      if ("USP" %in% mets) specs$USP <- process_metric_input(input$spec_USP, "USP")
      if ("TAN" %in% mets) specs$TAN <- process_metric_input(input$spec_TAN, "TAN")
      if ("AH" %in% mets) specs$AH <- process_metric_input(input$spec_AH, "AH")
      if ("S5" %in% mets) specs$S5 <- process_metric_input(input$spec_S5, "S5")
      if ("EMG" %in% mets) specs$EMG <- process_metric_input(input$spec_EMG, "EMG")
      for (m in intersect(c("MOM", "NC_USP", "NC_MOM"), mets)) specs[[m]] <- process_metric_input(input[[paste0("spec_", m)]], m)
      if ("As" %in% mets) specs$As <- process_metric_input(input$spec_As, "As")
      if ("Tf" %in% mets) specs$Tf <- process_metric_input(input$spec_Tf, "Tf")
      if ("SN" %in% mets) specs$SN <- process_metric_input(input$spec_SN, "SN")
      if ("NM" %in% mets) specs$NM <- process_metric_input(input$spec_NM, "NM")
      if ("RRT" %in% mets) specs$RRT <- process_metric_input(input$spec_RRT, "RRT")
      if ("K" %in% mets) specs$K <- process_metric_input(input$spec_K, "K")
      if ("RS" %in% mets) specs$RS <- process_metric_input(input$spec_RS, "RS")

      if (length(specs) == 0) {
        return(NULL)
      } # Return NULL if no specs are provided for selected metrics
      specs
    })


    # Reactive for text parameters (`tpars`)
    text_parameters <- reactive({
      tpars_list <- list()

      # Populate the list, only including non-empty values
      if (!is.na(input$tpars_dnum) && nzchar(as.character(input$tpars_dnum))) tpars_list$dnum <- input$tpars_dnum
      if (!is.na(input$tpars_oper) && nzchar(as.character(input$tpars_oper))) tpars_list$oper <- input$tpars_oper
      if (!is.na(input$tpars_sn) && nzchar(as.character(input$tpars_sn))) tpars_list$sn <- input$tpars_sn
      if (!is.na(input$tpars_pn) && nzchar(as.character(input$tpars_pn))) tpars_list$pn <- input$tpars_pn
      if (!is.na(input$tpars_desc) && nzchar(as.character(input$tpars_desc))) tpars_list$desc <- input$tpars_desc
      if (!is.na(input$tpars_bn) && nzchar(as.character(input$tpars_bn))) tpars_list$bn <- input$tpars_bn
      if (!is.na(input$tpars_mp) && nzchar(as.character(input$tpars_mp))) tpars_list$mp <- input$tpars_mp
      if (!is.na(input$tpars_sp) && nzchar(as.character(input$tpars_sp))) tpars_list$sp <- input$tpars_sp
      if (!is.na(input$tpars_bp) && nzchar(as.character(input$tpars_bp))) tpars_list$bp <- paste(input$tpars_bp, i18n_r()$t("bar")) # Add unit
      if (!is.na(input$tpars_flow) && nzchar(as.character(input$tpars_flow))) tpars_list$flow <- paste(input$tpars_flow, i18n_r()$t("mL/min")) # Add unit
      if (!is.na(input$tpars_temp) && nzchar(as.character(input$tpars_temp))) tpars_list$temp <- paste(input$tpars_temp, i18n_r()$t("°C")) # Add unit
      if (!is.na(input$tpars_inj) && nzchar(as.character(input$tpars_inj))) tpars_list$inj <- paste(input$tpars_inj, i18n_r()$t("µL")) # Add unit
      if (!is.na(input$tpars_unitc) && nzchar(as.character(input$tpars_unitc))) tpars_list$unitc <- input$tpars_unitc
      # (optional: printed in the method block only when given)
      if (isTRUE(nzchar(trimws(input$tpars_detect %||% "")))) tpars_list$detect <- input$tpars_detect
      if (isTRUE(nzchar(trimws(input$tpars_instr %||% "")))) tpars_list$instr <- input$tpars_instr

      # tpars_list$unitc <- "ppm" # Example if static
      tpars_list$tform <- "default" # Always use default timestamp format

      if (length(tpars_list) == 0) {
        return(NULL)
      } # Return NULL if no text parameters are provided
      tpars_list
    })

    # Reactive for additional column metrics (`exmets`)
    selected_additional_metrics <- reactive({
      # (the metrics of Additional Performance Metrics only when they were calculated; the gradient peak capacity comes
      # with the theoretical plates; NULL: none)
      out <- NULL
      if (!is.null(sync$metrics$addmets_outputs) && isTRUE(input$add_addmets)) {
        out <- c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability")
      }
      if (isTRUE(input$add_pcap)) out <- c(out, "Peak Capacity")
      out
    })

    # Reactive for asymmetry and TPA (`sym`)
    asym_data <- reactive({ sync$symmetry$outputs})


    # --- Report Generation Logic ---

    observeEvent(input$generate_report, {
      showNotification(i18n_r()$t("Calculation start"), type = "warning", duration = 10)

      chrom_plot <- if(identical(input$which_chart, "Peak Deconvolution")) sync$deconvolution$outputs$modplot$Modeled_Peaks else sync$integration$outputs$plot
      # Reset coordinate limits to show the full chromatogram (not zoomed to selected peaks)
      if (!is.null(chrom_plot)) {
        chrom_plot <- chrom_plot + ggplot2::coord_cartesian(xlim = NULL, ylim = NULL)
      }
      if (is.null(chrom_plot)) {
        # (the deconvolution chart needs the results of the Peak Deconvolution tab)
        if (identical(input$which_chart, "Peak Deconvolution")) {
          msg <- if (is.null(sync$deconvolution$outputs)) {
            i18n_r()$t("Deconvolution results are missing. Please carry out peak deconvolution first, or choose the Peak Integration chart.")
          } else {
            i18n_r()$t("The deconvolution chart is not available for these results. Please choose the Peak Integration chart.")
          }
          showNotification(msg, type = "error", duration = 15)
          return()
        }
        showNotification(i18n_r()$t("Integration data is missing. Please carry out integration first!"), type = "error", duration = 15)
        message(i18n_r()$t("DEBUG: ERROR - The chromatogram plotting data (chrom_plot) is NULL."))
        return()
      }

      tpl_data <- sync$metrics$tplate_outputs
      if (is.null(tpl_data) || length(tpl_data) == 0) {
        showNotification(i18n_r()$t("Theoretical plate data is missing."), type = "error", duration = 15)
        message("DEBUG: ERROR - Theoretical plate data (tpl_data) is NULL.")
        return()
      }


      if (is.null(chrom_plot) || is.null(tpl_data)) {
        showNotification(i18n_r()$t("Missing required analytical results (theoretical plates or chromatogram plot)."), type = "error")
        return()
      }

      current_expath <- trimws(input$expath %||% "")
      if (!nzchar(current_expath)) {
        showNotification(i18n_r()$t("Please specify an export directory."), type = "error")
        return()
      }
      # A folder typed without a drive letter ("My reports") is taken from the
      # home folder: the app runs in the program folder, where a report would be
      # deleted by the next update or uninstall. The full path is shown in the box.
      if (!grepl("^([A-Za-z]:|[/\\\\~])", current_expath)) {
        current_expath <- file.path(as.vector(lcqc_home("/")), current_expath)
      }
      current_expath <- normalizePath(current_expath, winslash = "/", mustWork = FALSE)
      if (!identical(current_expath, input$expath)) updateTextInput(session, "expath", value = current_expath)

      # Check if export directory exists and is writable
      if (!dir.exists(current_expath)) {
        tryCatch(
          {
            dir.create(current_expath, recursive = TRUE)
          },
          error = function(e) {
            showNotification(paste(i18n_r()$t("Error creating export directory:"), e$message), type = "error")
            return()
          }
        )
      }

      if (file.access(current_expath, 2) != 0) { # 2 = write permission
        showNotification(i18n_r()$t("Export directory is not writable. Please choose a different location."), type = "error")
        return()
      }

      # --- Prepare Arguments for lcqc_render ---
      # (the y axis of the chromatogram names the detector unit when the file
      # gives it, e.g. "Signal (mAU)"; the TPA plots are normalised)
      sig_unit <- sync$infile$metadata$signal_unit
      sig_lab <- if (length(sig_unit) == 1 && !is.na(sig_unit) && nzchar(trimws(sig_unit))) paste0(i18n_r()$t("Signal"), " (", trimws(sig_unit), ")") else i18n_r()$t("Signal")
      render_args <- list(
        tpl = tpl_data,
        cplot = chrom_plot,
        pnms = if (is.null(selected_peak_names())) NA else selected_peak_names(),
        tpars = text_parameters(), # Use the reactive value
        spec = metrics_spec(), # Use the reactive value
        clogo = if (is.null(input$clogo)) NA else input$clogo$datapath, # Handle uploaded logo
        sym = asym_data(),
        ext = if (input$add_addmets && !is.null(sync$metrics$addmets_outputs)) {
          sync$metrics$addmets_outputs
        } else {
          NA # Pass NA if not available or unchecked
        },
        mets = selected_metrics(), # Use the reactive value
        exmets = selected_additional_metrics(), # Use the reactive value
        add_tpa = input$add_tpa,
        expath = current_expath, # Use the validated path
        asprat = input$asprat,
        asprat_tpa = input$asprat_tpa,
        which_pks = selected_peak_indices(), # Use the reactive value
        unit_c = "ppm",
        tform = "default",
        addpars = list(replabel = i18n_r()$t("HPLC_QC_REPORT_1_en"),
                       nametag = "Peak",
                       chrom_labs = c(title = "", x = i18n_r()$t("Time (min)"), y = sig_lab),
                       tpa_labs = c(resid = i18n_r()$t("Absolute Residual Sum"),
                                    front = i18n_r()$t("Fronting"),
                                    tail = i18n_r()$t("Tailing"),
                                    peak = i18n_r()$t("Baseline-Adjusted Peak"),
                                    abs_resid = i18n_r()$t("Absolute Residuals"),
                                    gauss = i18n_r()$t("Gaussian Model"),
                                    x = i18n_r()$t("Time (min)"),
                                    y = i18n_r()$t("Signal")))
      )

      # ---- S/N, plates per metre and relative retention ---------------------------
      # (the RRT needs the retention factors calculated with a reference peak:
      # without one it is left out, with a message saying where to choose it)
      if ("RRT" %in% render_args$mets && is.null(rrt_ref())) {
        showNotification(rrt_missing_msg(), type = "warning", duration = 15)
        render_args$mets <- setdiff(render_args$mets, "RRT")
        render_args$spec$RRT <- NULL
        if (!length(render_args$spec)) render_args$spec <- NULL
      }
      if ("SN" %in% render_args$mets) render_args$det <- sync$peak_detection$outputs
      if (any(c("K", "RRT") %in% render_args$mets)) render_args$rrt <- sync$metrics$retf_outputs
      if ("RS" %in% render_args$mets) render_args$rs <- sync$metrics$res_outputs
      # (the plate number from moments and the corrected plate numbers, and the peak capacity, when ticked but not
      # calculated: left out, with a message saying how to calculate them)
      miss <- isolate(new_plate_missing())
      if (length(miss)) {
        showNotification(new_plate_msg(miss), type = "warning", duration = 15)
        render_args$mets <- setdiff(render_args$mets, miss)
        if (!is.null(render_args$spec)) render_args$spec[miss] <- NULL
        if (!length(render_args$spec)) render_args$spec <- NULL
      }
      if ("Peak Capacity" %in% render_args$exmets && !is.data.frame(tpl_data$pcap)) {
        showNotification(pcap_missing_msg(), type = "warning", duration = 15)
        render_args$exmets <- setdiff(render_args$exmets, "Peak Capacity")
        if (!length(render_args$exmets)) render_args$exmets <- NULL
      }
      # (more metrics than the table has room for, e.g. from a settings file:
      # none is dropped silently)
      if (length(render_args$mets) > report_max_mets) {
        showNotification(sprintf(i18n_r()$t("At most %d metrics fit in the results table of the report. Untick another metric first."), report_max_mets),
                         type = "error", duration = 15)
        return()
      }

      # ---- Validate peak selection ------------------------------------------------
      if (is.null(render_args$which_pks) || length(render_args$which_pks) == 0) {
        showNotification(
          i18n_r()$t("No valid peaks selected for the report. Please check your peak indices and ensure peaks are not all excluded."),
          type = "error"
        )
        return()
      }

      # ---- Add peak names / concentrations ---------------------------------------
      n_peaks <- length(render_args$which_pks)
      pnames <- split_peak_names(input$pnms, n_peaks)
      pconcs <- selected_peak_concs()
      # (a comma typed after the last concentration adds no peak)
      while (length(pconcs) > n_peaks && is.na(pconcs[length(pconcs)])) pconcs <- pconcs[-length(pconcs)]

      ## ---- names -----------------------------------------------------------------
      if (!is.null(pnames) && length(pnames) != n_peaks) {
        showNotification(
          paste0(
            i18n_r()$t("Warning: Number of peak names ("), length(pnames),
            i18n_r()$t(") does not match the number of selected peaks ("), n_peaks,
            i18n_r()$t("). Peak names will be ignored."), " ",
            i18n_r()$t("Separate the names with semicolons (;) when a name contains a comma.")
          ),
          type = "warning"
        )
        pnames <- NULL
        render_args$pnms <- NA   # the names are left out, as the notice says
      }

      if (!is.null(pnames)) {
        render_args$pnms <- pnames
        render_args$add_pnums <- input$add_pnums
      } else {
        render_args$add_pnums <- FALSE
      }

      ## ---- concentrations --------------------------------------------------------
      if (!is.null(pconcs) && length(pconcs) != n_peaks) {
        showNotification(
          paste0(
            i18n_r()$t("Warning: Number of peak concentrations ("), length(pconcs),
            i18n_r()$t(") does not match the number of selected peaks ("), n_peaks,
            i18n_r()$t("). Peak concentrations will be ignored.")
          ),
          type = "warning"
        )
        pconcs <- NULL
      }

      if (!is.null(pconcs)) {
        render_args$pconcs <- pconcs
      }

      render_args$fontsize <- input$fontsize

      # --- Call lcqc_render ---
      output$render_log <- renderUI({
        HTML(paste0("<p>", i18n_r()$t("Generating report..."), "</p>")) # Initial message
      })

      withProgress(message = i18n_r()$t("Generating Performance Report"), value = 0, {
        incProgress(0.1, detail = i18n_r()$t("Preparing data for render..."))

        tryCatch(
          {
            # Dynamically construct the call expression to avoid passing NULLs explicitly
            # when the corresponding inputs are unchecked or empty.
            # Build the arguments list carefully, excluding NULL values where NA is required by lcqc_render.
            final_render_args <- list(
              tpl = render_args$tpl,
              cplot = render_args$cplot,
              tpars = render_args$tpars
            )

            # Add optional arguments only if they are not NULL/NA as required by lcqc_render
            if (!is.null(render_args$spec)) final_render_args$spec <- render_args$spec
            if (!is.na(render_args$clogo)) final_render_args$clogo <- render_args$clogo
            # lcqc_render expects NA, not NULL, for sym and ext if not used
            final_render_args$sym <- if (is.null(render_args$sym)) NA else render_args$sym
            final_render_args$ext <- if (is.null(render_args$ext)) NA else render_args$ext
            final_render_args$mets <- render_args$mets
            if (!is.null(render_args$exmets)) final_render_args$exmets <- render_args$exmets
            final_render_args$add_tpa <- render_args$add_tpa
            final_render_args$expath <- render_args$expath
            final_render_args$asprat <- render_args$asprat
            final_render_args$asprat_tpa <- render_args$asprat_tpa
            final_render_args$which_pks <- render_args$which_pks
            final_render_args$addpars <- render_args$addpars #ADDITIONAL TEXT PARAMETERS (FOR TRANSLATION)
            # Add extmets translations for Column-Specific Metrics (as list for YAML serialization)
            final_render_args$addpars$extmets_labels <- list(
              `Linear Velocity` = i18n_r()$t("Linear Velocity"),
              `Packing Porosity` = i18n_r()$t("Packing Porosity"),
              `Flow Resistance` = i18n_r()$t("Flow Resistance"),
              `Permeability` = i18n_r()$t("Permeability"),
              `Specific Permeability` = i18n_r()$t("Specific Permeability"),
              `Peak Capacity` = i18n_r()$t("Peak Capacity")
            )

            if (!is.null(render_args$pnms)) {
              final_render_args$pnms <- render_args$pnms
              final_render_args$add_pnums <- render_args$add_pnums
            }
            if (!is.null(render_args$pconcs)) {
              final_render_args$pconcs <- render_args$pconcs
            }


            final_render_args$fontsize <- render_args$fontsize
            if (!is.null(render_args$det)) final_render_args$det <- render_args$det
            if (!is.null(render_args$rrt)) final_render_args$rrt <- render_args$rrt
            if (!is.null(render_args$rs)) final_render_args$rs <- render_args$rs
            # Database (Phase 2): an analysis opened from the database is named in
            # the footer, and marked when it was changed since (utils/db_link.R)
            footer_fun <- session$userData$lcqc_db_footer_note
            footer_note <- if (is.function(footer_fun)) tryCatch(footer_fun(), error = function(e) NULL)
            if (!is.null(footer_note) && length(footer_note) && nzchar(footer_note[1])) final_render_args$footer_note <- footer_note[1]

            incProgress(0.4, detail = i18n_r()$t("Rendering..."))

            # Use do.call to call lcqc_render with the list of arguments
            report_file_path <- withCallingHandlers(
              do.call(lcqc::lcqc_render, final_render_args),
              lcqc_report_no_tpa = function(w) {
                showNotification(i18n_r()$t("No Total Peak Analysis (TPA) plots are available for the selected peaks, so the report was made without them. Run the Total Peak Analysis in the Peak Symmetry tab first."),
                                 type = "warning", duration = 15)
                invokeRestart("muffleWarning")
              },
              lcqc_report_bad_logo = function(w) {
                showNotification(i18n_r()$t("The logo file could not be read (it may be damaged or not a real PNG/JPG picture), so the report was made without a logo."),
                                 type = "warning", duration = 15)
                invokeRestart("muffleWarning")
              })

            incProgress(0.8, detail = "Finalizing...")
            Sys.sleep(1) # Simulate finalization time

            # (the full path of the report, so that it can be found)
            report_file_path <- normalizePath(report_file_path, winslash = "/", mustWork = FALSE)
            # (the last report is offered as an attachment by the Save to database dialog)
            report_hook <- session$userData$lcqc_db_report_made
            if (is.function(report_hook)) tryCatch(report_hook(report_file_path), error = function(e) NULL)
            output$render_log <- renderUI({
              HTML(paste0("<p>", i18n_r()$t("Report successfully generated at: "), htmltools::htmlEscape(report_file_path), "</p>"))
            })
            showNotification(paste0(i18n_r()$t("Report generated successfully in "), current_expath), type = "message")
          },
          error = function(e) {
            # (no ticked metric has results: a plain message instead of the technical one)
            msg <- if (inherits(e, "lcqc_report_no_metrics")) {
              i18n_r()$t("None of the ticked metrics has results for the selected peaks. Tick a metric that was calculated in the Performance Metrics (plate numbers) or Peak Symmetry tab, or calculate it there first.")
            } else if (inherits(e, "lcqc_report_too_many_metrics")) {
              sprintf(i18n_r()$t("At most %d metrics fit in the results table of the report. Untick another metric first."), report_max_mets)
            } else conditionMessage(e)
            output$render_log <- renderUI({
              HTML(paste0("<p style='color:red;'>", i18n_r()$t("Error generating report: "), htmltools::htmlEscape(msg), "</p>"))
            })
            showNotification(paste0(i18n_r()$t("Report generation failed: "), msg), type = "error", duration = NULL)
          }
        )
      })
    })

# --- Visual Select Peaks Modal Logic ---

    # Modal Observer (3-column layout, inspired by Tab 7)
    # TRUE when the concentrations box could not be read at the last Visual
    # Select; Apply then keeps that text unless concentrations are entered in
    # the picker, so the user can correct it (kept here, not in the observer,
    # because the Apply handlers of every picker opened so far all run).
    pconcs_unread <- FALSE
    observeEvent(input$visual_select_peaks, {
      req(sync$peak_detection$outputs$results$Peak_Extents)
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- if (is.null(peak_data)) 0 else nrow(peak_data)

      # Parse current selections from the main-page inputs.
      current_indices <- tryCatch(parse_peak_indices(input$peak_indices, max_peaks),
                                   error = function(e) integer(0))
      current_names <- split_peak_names(input$pnms, if (is.numeric(current_indices)) length(current_indices) else NA) %||% character(0)
      # (text that is not comma-separated numbers, e.g. "250 ppm" or "0,5; 0,25",
      # gives a message and no concentrations; the app stays connected)
      pconcs_unread <<- FALSE
      current_concs <- if (isTRUE(nzchar(input$pconcs))) {
        tryCatch(scan(text = input$pconcs, what = numeric(), sep = ",", quiet = TRUE, na.strings = ""),
                 error = function(e) {
                   showNotification(i18n_r()$t("Error parsing peak concentrations. Please use comma-separated numbers."), type = "error")
                   pconcs_unread <<- TRUE
                   numeric(0)
                 })
      } else numeric(0)

      # Get excluded peak row indices
      excluded_rows <- integer(0)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0 && !is.null(peak_data)) {
        excluded_rows <- which(peak_data$peak %in% excl)
      }

      peak_picker_modal(
        session = session, input = input, output = output,
        i18n_r = i18n_r, tablang = tablang,
        ns = ns,
        title = i18n_r()$t("Visual Peak Selection with Names & Concentrations"),
        peak_data = peak_data,
        chromatogram_data = sync$peak_detection$outputs$results$Chromatogram,
        mode = "report",
        current = list(selection = current_indices,
                       names = current_names,
                       concs = current_concs),
        excluded_rows = excluded_rows,
        # Pull the concentration unit from the main-page input so the
        # modal can show it as a suffix on each row's conc field.
        conc_unit = input$tpars_unitc,
        on_apply = function(selection, names, concs) {
          # Always update the peak indices.
          updateTextInput(session, "peak_indices",
                          value = paste(selection, collapse = ","))
          # Always rewrite both boxes, so that names and concentrations of an
          # earlier selection are never left on the newly selected peaks
          # (empty when none was given). Names are separated by semicolons,
          # as they may contain commas; an empty entry keeps its place.
          # (Unreadable concentration text is kept, see pconcs_unread.)
          updateTextInput(session, "pnms",
                          value = if (any(nzchar(names))) paste(names, collapse = "; ") else "")
          if (!(pconcs_unread && all(is.na(concs))))
            updateTextInput(session, "pconcs",
                            value = if (any(!is.na(concs))) paste(ifelse(is.na(concs), "", concs), collapse = ",") else "")
          showNotification(
            i18n_r()$t("Peak selection with names and concentrations applied successfully"),
            type = "message"
          )
        },
        picker_id_suffix = "report"
      )
    })

    # Disable Visual Select button if no peaks detected
    observe({
      has_peaks <- !is.null(sync$peak_detection$outputs$results$Peak_Extents) &&
        nrow(sync$peak_detection$outputs$results$Peak_Extents) > 0

      if(has_peaks) {
        shinyjs::enable("visual_select_peaks")
      } else {
        shinyjs::disable("visual_select_peaks")
      }
    })

    # After Apply in the peak editor of tab 4 (design/peak_editor_spec.md 5.5) the peaks are renumbered
    # (session$userData$lcqc_pe_renumber: list(seq, map, excluded)): the selected peaks keep their names and concentrations under
    # their new numbers, position by position; a peak that is gone (or now excluded) is taken out with its name and concentration,
    # with a notice. High priority: before the boxes are drawn again. (Not reactive: pe_renum$seq = the last Apply carried over,
    # pe_renum$excl = the exclusions of that Apply, which the observer of the excluded peaks below then leaves alone once.)
    pe_renum <- new.env(parent = emptyenv())
    observeEvent(sync$peak_detection$outputs, {
      if (lcqc_restoring() || is.null(sync$peak_detection$outputs)) return()
      rn <- session$userData$lcqc_pe_renumber
      if (!is.list(rn) || is.null(rn$map) || identical(rn$seq, pe_renum$seq)) return()
      pe_renum$seq <- rn$seq
      pe_renum$excl <- sort(unique(as.integer(rn$excluded)))
      ex0 <- if (is.null(rn$excluded_before)) isolate(excluded_peaks()) else rn$excluded_before
      t9_pe_remap(as.integer(rn$map), pe_renum$excl, sort(unique(as.integer(ex0))))
    }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 100)
    t9_pe_remap <- function(map, excl, excl_before = integer(0)) {
      tr <- function(x) as.character(i18n_r()$t(x))
      sel <- isolate(input$peak_indices)
      if (is.null(sel) || !nzchar(trimws(sel)) || identical(tolower(trimws(sel)), "all")) return(invisible(t9_pe_remap_all(map, excl, excl_before)))
      r <- lcqc_pe_remap_list(sel, map, excl, keep_order = FALSE)
      if (is.null(r)) return(invisible(NULL))
      n_old <- length(r$keep)
      updateTextInput(session, "peak_indices", value = r$text)
      if (all(r$keep)) return(invisible(r))
      # (names and concentrations by position, as Visual Select writes them; a list of another length is left as it is)
      nms <- split_peak_names(isolate(input$pnms), n_old)
      if (length(nms) == n_old) {
        updateTextInput(session, "pnms", value = if (any(nzchar(nms[r$keep]))) paste(nms[r$keep], collapse = "; ") else "")
      }
      pc <- isolate(input$pconcs)
      if (isTRUE(nzchar(pc))) {
        cc <- tryCatch(scan(text = pc, what = character(), sep = ",", quiet = TRUE, strip.white = TRUE), error = function(e) NULL)
        if (length(cc) == n_old) updateTextInput(session, "pconcs", value = if (any(nzchar(cc[r$keep]))) paste(cc[r$keep], collapse = ",") else "")
      }
      if (length(r$gone)) {
        showNotification(sprintf(tr("Peaks deleted or merged by the manual peak edits were taken out of the report selection, with their names and concentrations: %s."),
                                 paste(r$gone, collapse = ", ")), type = "warning", duration = 15)
      }
      invisible(r)
    }
    # The selection "all" (or empty: all the same) stays as it is, but its names and concentrations name the peaks left after the
    # exclusions in their order, so they are carried over peak by peak: each peak keeps its name and concentration under its new
    # number, a peak that is gone loses them (notice), a peak the edits added gets empty ones (notice). Names or concentrations of
    # another number than the peaks are left as they are (the report says so). 'excl_before': the exclusions before Apply.
    t9_pe_remap_all <- function(map, excl, excl_before = integer(0)) {
      tr <- function(x) as.character(i18n_r()$t(x))
      nm_txt <- isolate(input$pnms); pc <- isolate(input$pconcs)
      has_nm <- isTRUE(nzchar(trimws(nm_txt %||% ""))); has_pc <- isTRUE(nzchar(trimws(pc %||% "")))
      if (!has_nm && !has_pc) return(NULL)
      n_new <- NROW(isolate(sync$peak_detection$outputs)$results$Peak_Extents)
      old <- setdiff(seq_along(map), excl_before)          # the peaks the names were for, in order
      new <- setdiff(seq_len(n_new), excl)                  # the peaks "all" stands for now
      pos <- match(new, map[old])                           # the old position of each of them (NA: added by the edits)
      if (identical(pos, seq_along(old))) return(NULL)      # the same peaks in the same order
      done <- FALSE
      if (has_nm) {
        nms <- split_peak_names(nm_txt, length(old))
        if (length(nms) == length(old)) {
          nn <- ifelse(is.na(pos), "", nms[pos])
          updateTextInput(session, "pnms", value = if (any(nzchar(nn))) paste(nn, collapse = "; ") else "")
          done <- TRUE
        }
      }
      if (has_pc) {
        cc <- tryCatch(scan(text = pc, what = character(), sep = ",", quiet = TRUE, strip.white = TRUE), error = function(e) NULL)
        if (length(cc) == length(old)) {
          nc <- ifelse(is.na(pos), "", cc[pos])
          updateTextInput(session, "pconcs", value = if (any(nzchar(nc))) paste(nc, collapse = ",") else "")
          done <- TRUE
        }
      }
      if (!done) return(NULL)
      gone <- old[is.na(map[old])]
      added <- new[is.na(pos)]
      if (length(gone)) {
        showNotification(sprintf(tr("Peaks deleted or merged by the manual peak edits were taken out of the report selection, with their names and concentrations: %s."),
                                 paste(gone, collapse = ", ")), type = "warning", duration = 15)
      }
      if (length(added)) {
        showNotification(sprintf(tr("New peaks made by the manual peak edits (added or split off) have no name or concentration in the report yet: %s."),
                                 paste(added, collapse = ", ")), type = "warning", duration = 15)
      }
      invisible(list(pos = pos, gone = gone, added = added))
    }

    # Update the selection when excluded peaks change, removing any now-excluded peaks
    observeEvent(sync$peak_detection$excluded_peaks, {
      if (lcqc_restoring()) return()  # an analysis being opened brings its own results
      # (the exclusions renumbered by Apply in the peak editor: the selection was carried over with them, see t9_pe_remap())
      pe_excl <- pe_renum$excl
      pe_renum$excl <- NULL
      if (!is.null(pe_excl) && identical(sort(unique(as.integer(sync$peak_detection$excluded_peaks))), pe_excl)) return()
      req(sync$peak_detection$outputs)
      cur <- input$peak_indices
      if (is.null(cur) || !nzchar(cur)) return()

      # Parse current selection
      pe <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- if (is.null(pe)) 0 else nrow(pe)
      current_ids <- tryCatch(
        parse_peak_indices(cur, max_peaks),
        error = function(e) integer(0)
      )
      if (identical(current_ids, "all")) {
        current_ids <- seq_len(max_peaks)
      }

      # Filter out excluded peaks from current selection
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0 && length(current_ids) > 0) {
        new_ids <- current_ids[!current_ids %in% excl]
        if (length(new_ids) != length(current_ids)) {
          updateTextInput(session, "peak_indices",
                          value = paste(new_ids, collapse = ","))
        }
      }
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # Disable report output checkboxes if respective results are not available
    # (the flag of the metric, or 'all', AND the results themselves: 'is_all'
    # is shared by the plate numbers and the column metrics, and results are
    # cleared when another chromatogram is loaded)
    # (the column-specific metrics share one checkbox: it is enabled whenever
    # column-metric results exist, whichever of them were calculated)
    observe({
      if (is.null(sync$metrics$addmets_outputs)) shinyjs::disable("add_addmets") else shinyjs::enable("add_addmets")
    })
    # (S/N, plates per metre and RRT come with the plate numbers' results:
    # the S/N from the peak detection, N/m from the USP plate number, the
    # RRT from the retention factors; see the notes under the metrics)
    # (k comes with the retention factors, Rs with the resolution of
    # Performance Metrics)
    observe({
      for (m in c("K", "RS")) {
        no_results <- !report_metric_has_results(m, sync$metrics)
        if (no_results) {
          shinyjs::disable(paste0("metric_", m)); shinyjs::disable(paste0("spec_", m))
        } else {
          shinyjs::enable(paste0("metric_", m))
          if (isTRUE(input[[paste0("metric_", m)]])) shinyjs::enable(paste0("spec_", m))
        }
      }
    })
    observe({
      no_results <- is.null(sync$metrics$tplate_outputs)
      for (m in c("SN", "NM", "RRT")) {
        if (no_results) {
          shinyjs::disable(paste0("metric_", m)); shinyjs::disable(paste0("spec_", m))
        } else {
          shinyjs::enable(paste0("metric_", m))
          if (isTRUE(input[[paste0("metric_", m)]])) shinyjs::enable(paste0("spec_", m))
        }
      }
    })
    observe({
      metlst <- c(metrics = "USP", metrics = "TAN", metrics = "AH", metrics = "S5", metrics = "EMG",
                  symmetry = "As", symmetry = "Tf", symmetry = "tpa")

      for(curind in seq_along(metlst)) {
        curname <- names(metlst)[curind]
        curmet <- metlst[curind]
        catcond <- any(c("linvel", "porosity", "flowres", "pabil", "spabil", "tpa") %in% curmet)
        curcat <- if(catcond) "add" else c("metric", "spec")
        cond1 <- is.null(sync[[curname]][[paste0("is_",curmet)]])
        cond2 <- is.null(sync[[curname]][["is_all"]])
        res_field <- if (curname == "symmetry") "outputs" else if (catcond) "addmets_outputs" else "tplate_outputs"
        no_results <- is.null(sync[[curname]][[res_field]])
        fin_suffix <- if(catcond & curmet != "tpa") "addmets" else curmet
        if((cond1 & cond2) || no_results) {
          shinyjs::disable(paste0(curcat[1],"_",fin_suffix))
          if(!catcond) shinyjs::disable(paste0(curcat[2],"_",fin_suffix))
        } else {
          shinyjs::enable(paste0(curcat[1],"_",fin_suffix))
          if(!catcond) shinyjs::enable(paste0(curcat[2],"_",fin_suffix))
        }
      }
    })

    # ---- Phase 3 (design/phase3_certificates_spec.md 6.2, 6.5): an armed method version's specifications and the
    # certificate preview. Only with the database code of the app (utils/db_link.R, utils/db_method.R: db_arm_*);
    # without it nothing is shown. The PDF report is unchanged (no specification, edit or certificate marks are added).
    arm_link <- function() {
      if (!exists("db_link_init", mode = "function")) return(NULL)
      tryCatch(db_link_init(session$rootScope()), error = function(e) NULL)
    }
    arm_tr <- function(x) as.character(i18n_r()$t(x))
    arm_lang <- function() if (exists("db_lang", mode = "function")) db_lang(session) else "en"
    arm_metric_labels <- c(USP = "USP", TAN = "TAN", AH = "AH", S5 = "S5", EMG = "EMG", As = "As", Tf = "Tf", SN = "S/N",
                           NM = "N/m", RRT = "RRT", K = "k", RS = "Rs")
    # The specification texts of the armed version, listed above the fields. A version with named peaks also fills them
    # into the fields (the arming, db_arm_fill() in utils/db_method.R, with its tracking: a text changed by hand is kept
    # and listed on the chip): the named method match leaves them out (db_arm_spec_fill_safe()). A version without
    # named peaks compares them as LCQC 1.3.0 did, so they are only listed.
    arm_spec_texts <- reactive({
      l <- arm_link()
      a <- if (!is.null(l)) l$armed
      if (is.null(a) || !exists("db_arm_spec_texts", mode = "function")) return(NULL)
      list(armed = a, texts = db_arm_spec_texts(a, arm_lang()),
           fill = isTRUE(a$named) && exists("db_arm_spec_fill_safe", mode = "function") && isTRUE(db_arm_spec_fill_safe()))
    })
    output$arm_spec_note <- renderUI({
      x <- arm_spec_texts()
      if (is.null(x) || !length(x$texts)) return(NULL)
      tags$div(class = "lcqc-arm-spec-note", `data-filled` = if (isTRUE(x$fill)) "1" else "0",
               style = "margin: 4px 0 8px 0; padding: 4px 8px; background: #eef7ee; border: 1px solid #b7dfb9; border-radius: 4px; font-size: 12px;",
               icon("circle-info"), " ",
               sprintf(arm_tr(if (isTRUE(x$fill)) "Specification texts filled from method %s:" else "Specifications from method %s:"),
                       x$armed$label),
               tags$ul(style = "margin: 2px 0 0 0; padding-left: 18px;",
                       lapply(names(x$texts), function(m) tags$li(tags$b(arm_metric_labels[[m]] %||% m), ": ", x$texts[[m]]))))
    })

    # Preview certificate: shown when the linked column's version has named peaks, specifications and a template
    arm_preview_ok <- reactive({
      if (is.null(arm_link()) || !exists("db_arm_preview_ok", mode = "function")) return(FALSE)
      isTRUE(db_arm_preview_ok(session$rootScope()))
    })
    output$arm_preview_ui <- renderUI({
      if (!isTRUE(arm_preview_ok())) return(NULL)
      div(style = "margin-top: 8px;",
          actionButton(ns("arm_cert_preview"), i18n_r()$t("Preview certificate"), icon = icon("certificate"),
                       class = "btn-default", style = "width: 100%;",
                       title = i18n_r()$t("The certificate this analysis would get once saved: watermarked, not numbered. Nothing is saved.")))
    })
    arm_preview_file <- reactiveVal(NULL)
    observeEvent(input$arm_cert_preview, {
      if (!exists("db_arm_cert_preview", mode = "function")) return()
      f <- tryCatch(db_arm_cert_preview(session$rootScope()), error = function(e) NULL)
      if (is.null(f) || !file.exists(f)) return()
      arm_preview_file(as.character(f))
      session$userData$lcqc_arm_preview_file <- as.character(f)   # (tests)
      showModal(modalDialog(
        title = i18n_r()$t("Preview certificate"),
        tags$p(i18n_r()$t("The certificate this analysis would get once saved: watermarked, not numbered. Nothing is saved.")),
        footer = tagList(modalButton(i18n_r()$t("Close")),
                         downloadButton(ns("arm_cert_preview_dl"), i18n_r()$t("Download"), class = "btn-primary")),
        easyClose = TRUE))
    })
    output$arm_cert_preview_dl <- downloadHandler(
      filename = function() "certificate_preview.pdf",
      content = function(file) file.copy(arm_preview_file(), file, overwrite = TRUE))

    # ---- Phase 6 (design/phase6_trending_exports_testmixes_spec.md 3.4): Save chromatogram as ANDI (.cdf), the open
    # chromatogram with the final peak table (utils/db_lims_export.R; no database needed)
    if (exists("db_lims_tab9_server", mode = "function")) db_lims_tab9_server(input, output, session, sync, tr = arm_tr)

}) # Close moduleServer
} # Close report_output_server
