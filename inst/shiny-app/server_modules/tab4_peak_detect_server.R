# server_modules/tab4_peak_detect_server.R
library(shinyjs)
source(system.file("shiny-app", "utils", "helper.R", package = "lcqc"))
source(system.file("shiny-app", "intro", "tab4_intro.R", package = "lcqc"))
source(system.file("shiny-app", "utils", "peak_editor.R", package = "lcqc"))

# Ranges (c(min, max)) of the quantities the four peak filters test, over the
# peaks of a chrom_detect() result 'outs': S/N ratio, height, inflection-point
# width and area (columns sn_ratio, pk_ht, inf_wd and top_pa: heights and
# areas above the baseline of the peak's group, not from zero). The table
# values are measured again on the final peak boundaries, so after a
# clean-up they can differ a little from the values the filters tested; a
# value that could not be measured (NA) never removes a peak and is left out
# of the range.
peak_filter_ranges <- function(outs) {
  na2 <- c(NA_real_, NA_real_)
  empty <- list(sn = na2, ht = na2, wd = na2, pa = na2)
  pe <- outs$results$Peak_Extents
  if (is.null(pe) || nrow(pe) == 0) return(empty)
  safe_range <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[is.finite(x)]
    if (length(x) == 0) na2 else range(x)
  }
  col_range <- function(cn) if (cn %in% colnames(pe)) safe_range(pe[[cn]]) else na2
  list(sn = col_range("sn_ratio"), ht = col_range("pk_ht"), wd = col_range("inf_wd"), pa = col_range("top_pa"))
}

# The Peak Extents table for display: the filter quantities (width, area,
# height, S/N) rounded to 2 decimals, with a dash for a value that could not
# be measured (DataTables still sorts these columns as numbers).
peak_extents_display <- function(pe) {
  for (cn in intersect(c("inf_wd", "top_pa", "pk_ht", "sn_ratio"), colnames(pe))) {
    x <- suppressWarnings(as.numeric(pe[[cn]]))
    pe[[cn]] <- ifelse(is.finite(x), formatC(x, format = "f", digits = if (cn == "inf_wd") 0 else 2, big.mark = ","), "-")
  }
  pe
}

# The z-score settings (zscore_pars of chrom_detect()) from the lag (in % of the
# data points), threshold and influence boxes: 3 x 3 runs around the lag and the
# threshold. Blank boxes take the app's defaults (lag 1 %, threshold 3, influence 0).
detect_zscore_pars <- function(lag = 1, thres = 3, sens = 0) {
  num <- function(v, def) { v <- suppressWarnings(as.numeric(v)); if (length(v) != 1 || !is.finite(v)) def else v }
  lag <- num(lag, 1) / 100; thres <- num(thres, 3)
  list(seq(lag * 0.8, lag * 1.2, length.out = 3), seq(thres * 0.8, thres * 1.2, length.out = 3),
       c(0.02, 0.005), num(sens, 0))
}

# The detection settings that depend on the detection mode (arguments of
# chrom_detect()). Manual mode: the settings of the Basic and Advanced tabs.
# Target mode (a target number of peaks): the app's default detection settings
# (config$pdet, as a new session starts them), no peak filters (the target
# takes their place), and the target number of peaks with its ranking measure;
# detection is repeated with higher sensitivity when it finds fewer candidate
# peaks than the target. 'input': the module's inputs (or a list of them);
# 'config': the app's default settings.
detect_mode_params <- function(input, config) {
  pd <- config$pdet
  zs_def <- pd$amp_thres_pars$zscore
  if (identical(input$pdet_mode, "target")) {
    amp <- as.character(unlist(pd$amp_thres_method$selected))
    if (!length(amp)) amp <- "zscore"
    return(list(
      amp_thres = amp,
      ampfrac = if (any(c("quant", "diff") %in% amp)) as.numeric(pd$ampfrac$value %||% 5) else 0.05,
      sens = as.numeric(c(pd$sens_fd$value %||% 2, pd$sens_sd$value %||% 1,
                          if ("zscore" %in% amp) pd$sens_amp$value %||% 3 else 3)),
      det_bunch = !isFALSE(pd$det_bunch$value),
      der_thres = c(pd$der_thres_method1$selected %||% "ncore", pd$der_thres_method2$selected %||% "iqr"),
      zscore_pars = detect_zscore_pars(zs_def$lag$value, zs_def$thres$value, zs_def$sens$value),
      rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
      rej_logic = c(pd$rej_logic$pre$selected %||% "OR", pd$rej_logic$post$selected %||% "OR"),
      npeaks = suppressWarnings(as.integer(input$target_npeaks)),
      npeaks_by = if (identical(input$target_by, "height")) "height" else "area",
      tp_escalate = TRUE))
  }

  manual_amp <- isTRUE(input$use_manual_amp_thres)
  # Determine amp_thres based on user selection
  amp_thres_param <- if (manual_amp) as.numeric(input$manual_amp_thres) else input$amp_thres_method

  # ampfrac parameter for chrom_detect (only applicable if not using manual amp_thres and method includes quant or diff)
  ampfrac_param <- 0.05 # Default value
  if (!manual_amp) {
    if (!is.null(input$ampfrac_advanced) && (("quant" %in% input$amp_thres_method) || ("diff" %in% input$amp_thres_method))) {
      ampfrac_param <- as.numeric(input$ampfrac_advanced) # It's already a percentage
    } else if ("quant" %in% input$amp_thres_method) {
      ampfrac_param <- as.numeric(input$amp_thres_pars_quant) # It's already a percentage
    } else if ("diff" %in% input$amp_thres_method) {
      ampfrac_param <- as.numeric(input$amp_thres_pars_diff) # It's already a percentage
    }
  }

  # zscore_pars for chrom_detect: the z-score peak regions are computed in
  # every mode (they also delimit the derivative noise), always on the same
  # small grid of 3 x 3 runs: around the z-score boxes when 'Z-scores' is the
  # threshold method, else around the app's defaults. (A large grid used to
  # make long GC runs take many minutes with a manual threshold.)
  zscore_pars_param <- if (!manual_amp && "zscore" %in% input$amp_thres_method) {
    detect_zscore_pars(input$amp_thres_pars_zscore_lag, input$amp_thres_pars_zscore_thres, input$amp_thres_pars_zscore_sens)
  } else {
    detect_zscore_pars(zs_def$lag$value, zs_def$thres$value, zs_def$sens$value)
  }

  # A filter box left blank or at 0 is 'Not filtered' (NA), as its
  # placeholder and help say. (A blank Peak Width used to be sent as 'auto',
  # which removed real peaks, e.g. a main peak whose inflection width could
  # not be measured.)
  rej_param <- detect_rej_param(wd = input$rej_wd, pa = input$rej_pa, sn = input$rej_sn, ht = input$rej_ht)

  list(amp_thres = amp_thres_param,
       ampfrac = ampfrac_param,
       sens = c(input$sens_fd, input$sens_sd, if (!manual_amp && "zscore" %in% input$amp_thres_method) input$sens_amp else 3),
       det_bunch = input$det_bunch,
       der_thres = c(input$der_thres_method1, input$der_thres_method2),
       zscore_pars = zscore_pars_param,
       rej = rej_param,
       rej_logic = c(input$rej_logic_pre, input$rej_logic_post),
       npeaks = NA)
}

# Notices after a detection with a target number of peaks ('npeaks'), from its
# information text 'info' and the number of peaks kept: fewer peaks than the
# target (also after detection was repeated with higher sensitivity), and a
# kept and a removed candidate of similar size. 'tr' translates.
target_run_warnings <- function(info, n_kept, npeaks, tr = function(x) x) {
  if (is.null(info) || !length(npeaks) || is.na(npeaks)) return(character(0))
  info <- paste(info, collapse = "\n")
  has <- function(rx) grepl(rx, info, perl = TRUE)
  out <- character(0)
  if (isTRUE(n_kept < npeaks) && has("(^|\n)Target peaks: the detection found only ")) {
    out <- c(out, sprintf(tr("Target number of peaks: only %s peaks were found, fewer than the target of %s, even with detection repeated at higher sensitivity. All of them were kept; check the peak table and the peak detection information."),
                          n_kept, npeaks))
  } else if (has("(^|\n)Target peaks: only ")) {
    out <- c(out, sprintf(tr("Target number of peaks: only %s peaks were found, fewer than the target of %s. All of them were kept; check the peak table and the peak detection information."),
                          n_kept, npeaks))
  }
  if (has("(^|\n)Target peaks: the smallest kept peak [^\n]* are of similar size")) {
    out <- c(out, tr("Target number of peaks: the smallest kept peak and the largest removed candidate are of similar size. Check the result in the peak detection information, or use Manual Peak Filtering."))
  }
  out
}

# The candidate peaks of a detection with a target number of peaks
# (results$Target_Peaks$candidates): table headers, the words for their status
# and for the reasons a candidate was not ranked (translation keys), and the
# row colours by status
target_candidate_headers <- c(cand = "Candidate", rt = "RT (min)", ptype = "Peak type", own_area = "Ranking area",
                              own_height = "Ranking height", own_sn = "Ranking S/N", score_pct = "Score (% of the largest)",
                              rank = "Rank", status = "Status", reason = "Reason", merged_into = "Merged into peak")
target_status_words <- c(kept = "Kept", merged = "Merged", baseline = "Returned to the baseline", not_eligible = "Not ranked",
                         filtered = "Removed before ranking", no_bounds = "No start or end")
target_reason_words <- c("below S/N floor", "< 5 points", "no own area")
target_status_colours <- c(kept = "#d4edda", merged = "#fff3cd", baseline = "#e9ecef", not_eligible = "#f8f9fa",
                           filtered = "#f8d7da", no_bounds = "#f8d7da")

# The candidate table for display: status and reason in words ('tr'
# translates), a dash for an empty candidate number, type, rank or peak. The
# measured values stay numbers (NA where none could be measured), rounded in
# the table itself (target_candidate_digits), so that the table sorts them as
# numbers in every language (DataTables reads a formatted number with the
# decimal mark of the language, ',' in Russian and Turkish). The columns keep
# their names (the headers: target_candidate_headers).
target_candidate_digits <- c(rt = 3, own_area = 2, own_height = 2, own_sn = 1, score_pct = 1)
target_candidates_display <- function(cand, tr = function(x) x) {
  cols <- intersect(names(target_candidate_headers), colnames(cand))
  d <- as.data.frame(cand, stringsAsFactors = FALSE)[, cols, drop = FALSE]
  for (cn in intersect(names(target_candidate_digits), cols)) {
    x <- suppressWarnings(as.numeric(d[[cn]]))
    d[[cn]] <- ifelse(is.finite(x), x, NA_real_)
  }
  word <- function(x, keys) vapply(as.character(x), function(v) {
    if (is.na(v) || !nzchar(v)) "-" else if (v %in% names(keys)) as.character(tr(keys[[v]])) else v
  }, character(1), USE.NAMES = FALSE)
  for (cn in intersect(c("cand", "ptype", "rank", "merged_into"), cols)) d[[cn]] <- word(d[[cn]], character(0))
  if ("status" %in% cols) d$status <- word(d$status, target_status_words)
  if ("reason" %in% cols) d$reason <- word(d$reason, setNames(target_reason_words, target_reason_words))
  # (after manual peak edits, design/peak_editor_spec.md 5.6: what the analyst did to a kept candidate, column "Edited" after
  # "Status"; a result without edits has no such column)
  if ("edit" %in% colnames(cand)) {
    ed <- word(as.data.frame(cand, stringsAsFactors = FALSE)$edit, target_candidate_edit_words)
    at <- match("status", colnames(d), nomatch = ncol(d))
    d <- cbind(d[, seq_len(at), drop = FALSE], edit = ed, d[, setdiff(seq_len(ncol(d)), seq_len(at)), drop = FALSE], stringsAsFactors = FALSE)
  }
  d
}
# (the header of that column and its words: translation keys)
target_candidate_edit_header <- c(edit = "Edited")
target_candidate_edit_words <- c(deleted = "deleted", merged = "merged", split = "split")
# The header of a column of the candidate table (translation key)
target_candidate_header <- function(cn) c(target_candidate_headers, target_candidate_edit_header)[[cn]]

# ---- manual peak edits (design/peak_editor_spec.md 3.3, 3.4, 5.1, 5.5, 5.7, 5.8) ----
# The edits live in the published detection result (results$Peak_Edits, made by lcqc_peak_edit() from the unedited result);
# the peak editor itself is utils/peak_editor.R.

# The applied edit log of a detection result 'out' (without the columns lcqc_peak_edit() adds to it), or a log with no rows
pe_t4_log <- function(out) {
  lg <- if (is.list(out) && is.list(out$results) && is.list(out$results$Peak_Edits)) out$results$Peak_Edits$log else NULL
  lcqc_peak_edits(lg)
}
pe_t4_n <- function(lg) if (is.data.frame(lg)) nrow(lg) else 0L

# The 'edit' column of an edited peak table in words for the "Edited" column of the peak table (5.6): each tag ("moved,joined")
# translated by 'tr' and joined with ", "; empty for a peak no edit touched
pe_t4_edit_words <- function(ed, tr = function(x) x) {
  vapply(as.character(ed), function(v) {
    if (is.na(v) || !nzchar(v)) return("")
    paste(vapply(strsplit(v, ",", fixed = TRUE)[[1]], function(w) as.character(tr(trimws(w))), ""), collapse = ", ")
  }, "", USE.NAMES = FALSE)
}

# The line of the Target Peaks table after manual edits (5.6, 5.8): "Number of peaks after manual edits: n (target N)" when the
# edits changed the number of peaks (the edited result 'outs' holds another number than the detection kept, summary$n_kept) and it
# is not the target; NULL otherwise, also when the detection itself kept fewer peaks than the target and the edits did not change
# their number ('tr' translates)
pe_t4_target_note <- function(outs, tr = function(x) x) {
  r <- if (is.list(outs) && is.list(outs$results)) outs$results else outs
  if (!is.list(r) || !is.list(r$Peak_Edits)) return(NULL)
  tgt <- suppressWarnings(as.integer(r$Target_Peaks$summary$npeaks))
  kept <- suppressWarnings(as.integer(r$Target_Peaks$summary$n_kept))
  n <- NROW(r$Peak_Extents)
  if (length(tgt) != 1 || is.na(tgt) || n == tgt) return(NULL)
  if (length(kept) == 1 && !is.na(kept) && n == kept) return(NULL)
  sprintf(as.character(tr("Number of peaks after manual edits: %s (target %s)")), n, tgt)
}

# The part of a result the restore check compares: $results without the record-only columns of the edit log
pe_t4_core <- function(res) {
  r <- if (is.list(res) && is.list(res$results)) res$results else res
  lg <- r$Peak_Edits$log
  if (is.data.frame(lg)) r$Peak_Edits$log <- lg[, setdiff(names(lg), lcqc:::.PE_RECORD_COLS), drop = FALSE]
  r
}

# The restore check (3.4 step 2): the saved edits, replayed on the saved unedited result 'base' by this LCQC version, give the
# saved (published) result 'published'. FALSE also when they are refused.
pe_t4_replays <- function(base, published) {
  r <- tryCatch(lcqc_peak_edit(base, pe_t4_log(published), plot = FALSE), error = function(e) e)
  !inherits(r, "condition") && identical(pe_t4_core(r), pe_t4_core(published))
}

# The rows of an edit log that were not applied to a new detection (Peak_Edits$skipped, or the attribute peak_edit_skipped when
# none applied) in the app language: each refusal's values are read back from its English message with its key's template
pe_t4_skip_text <- function(skipped, tr = function(x) x, lang = "en") {
  if (!is.data.frame(skipped) || !nrow(skipped)) return(character(0))
  dec <- if (isTRUE(lang %in% c("ru", "tr"))) "," else "."
  vapply(seq_len(nrow(skipped)), function(k) {
    key <- as.character(skipped$key[k]); msg <- as.character(skipped$message[k])
    if (is.na(key) || !nzchar(key)) return(msg)
    rx <- paste0("^", gsub("%s", "(.+?)", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", key), fixed = TRUE), "$")
    m <- regmatches(msg, regexec(rx, msg, perl = TRUE))[[1]]
    if (!length(m)) return(msg)
    vals <- m[-1]
    if (dec == ",") vals <- gsub("(?<=[0-9])\\.(?=[0-9])", ",", vals, perl = TRUE)
    tk <- as.character(tr(key))
    if (length(tk) != 1 || is.na(tk) || lengths(regmatches(tk, gregexpr("%s", tk, fixed = TRUE))) != length(vals)) tk <- key
    if (!length(vals)) tk else do.call(sprintf, c(list(gsub("%(?!s)", "%%", tk, perl = TRUE)), as.list(vals)))
  }, character(1))
}

peak_detect_server <- function(id, sync, main_input, config, i18n) {
    moduleServer(id, function(input, output, session) {
        ns <- session$ns

        #Reactive version of i18n
        i18n_r <- reactive({i18n})

        #Help buttons render (consolidated)
        observe_helpers(withMathJax = TRUE)
        register_help_buttons(output, i18n_r, list(tab4_HELP = "tab4_help_en"))

        #Update Dropdown lists
        amp_choices <- reactive({
          setNames(c("quant", "diff", "zscore"),
                   i18n_r()$t(c("Simple Quantiles",
                                "Relative Differences",
                                "Z-scores")))
        })

        # (Containers of server-rendered inputs are named '<input id>_ui': an
        # output and an input must not share an HTML id.)
        output$amp_thres_method_ui <- renderUI({
          current <- isolate(input$amp_thres_method)
          sel <- if (!is.null(current)) current else config$pdet$amp_thres_method$selected
          selectInput(ns("amp_thres_method"),
                      label = label_tooltip_help(
                        i18n_r()$t("Amplitude Threshold Method"),
                        i18n_r()$t("Method for setting amplitude threshold"),
                        i18n_r()$t("Method used to set the amplitude threshold below which peak detection is skipped. Pick one or more — when several are selected, the mean of their limits is used. Options: Simple Quantiles — uses a single quantile of the signal as the threshold (its probability is the Amplitude Fraction). Relative Differences — scans the signal's quantile distribution for the earliest quantile whose jump from the previous one exceeds the Amplitude Fraction of the largest jump, and uses that quantile. Z-scores — derives the threshold from the moving average and standard deviation of the signal, with sensitivity controlled in the Advanced tab."),
                        i18n_r()$t("Amplitude Threshold Method")),
                      choices = amp_choices(),
                      selected = sel, multiple = TRUE)
        })

        der1_choices <- reactive({
          setNames(c("ncore", "zscore", "vaz"),
                   i18n_r()$t(c("Noise core estimator", "Z-score based", "Vaz et al. (2016) method")))
        })

        output$der_thres_method1_ui <- renderUI({
          current <- isolate(input$der_thres_method1)
          sel <- if (!is.null(current)) current else config$pdet$der_thres_method1$selected
          selectInput(
            inputId = ns("der_thres_method1"),
            label = label_tooltip_help(
              i18n_r()$t("Derivative-based peak detection method"),
              i18n_r()$t("Algorithm for derivative thresholds"),
              i18n_r()$t("Primary algorithm for setting the first/second derivative thresholds that delimit peak regions. Options: Noise core estimator — places thresholds at a multiple of the standard deviation from the mean of the derivative noise (the classic noise-core approach). Z-score based — a simpler variant based on the median of the absolute differences between each derivative value and the mean of its two neighbours. Vaz method — measures differences between the derivative signal and its global median, deriving thresholds from the median of those differences."),
              i18n_r()$t("Derivative-based peak detection method")),
            choices = der1_choices(),
            selected = sel
          )
        })

        der2_choices <- reactive({
          setNames(c("none", "all", "iqr", "quant", "sd"),
                   i18n_r()$t(c("No filtering", "All methods", "Interquartile range",
                                "Quantile-based", "Standard deviation-based")))
        })

        output$der_thres_method2_ui <- renderUI({
          current <- isolate(input$der_thres_method2)
          sel <- if (!is.null(current)) current else config$pdet$der_thres_method2$selected
          selectInput(
            inputId = ns("der_thres_method2"),
            label = label_tooltip_help(
              i18n_r()$t("Outlier detection method"),
              i18n_r()$t("Optional outlier filter for derivative noise"),
              i18n_r()$t("Optional outlier filter applied to derivative noise before the derivative thresholds are computed. Removing noise outliers makes the threshold estimate cleaner and less sensitive to sporadic spikes. Options: No filtering — keep all noise points. All methods — apply the IQR, quantile and SD criteria together; a point is removed only if all three flag it. Interquartile range — drop points outside the inner-quartile fence (Q1 - 1.5·IQR and Q3 + 1.5·IQR). Quantile-based — drop points outside the 2.5% and 97.5% quantiles. Standard deviation-based — drop points beyond 2.24 standard deviations from the mean."),
              i18n_r()$t("Outlier detection method")),
            choices = der2_choices(),
            selected = sel
          )
        })

        logic_choices <- reactive({
          setNames(c("OR", "AND"),
                   i18n_r()$t(c("Or (Disjunction)","And (Conjunction)")))
        })

        output$rej_logic_pre_ui <- renderUI({
          current <- isolate(input$rej_logic_pre)
          sel <- if (!is.null(current)) current else config$pdet$rej_logic$pre$selected
          selectInput(
            inputId = ns("rej_logic_pre"),
            label = label_tooltip_help(
              i18n_r()$t("Height/S-N Logic"),
              i18n_r()$t("Logic for S/N and height filters"),
              i18n_r()$t("Logic combining the Minimum Height and S/N filters, both measured from the peak's baseline once the peak boundaries and types are known (Or = peak rejected if either filter triggers; And = peak rejected only if both trigger). A peak rejected by this group or by the Width/Area group is removed."),
              i18n_r()$t("Height/S-N Logic")),
            choices = logic_choices(),
            selected = sel
          )
        })

        output$rej_logic_post_ui <- renderUI({
          current <- isolate(input$rej_logic_post)
          sel <- if (!is.null(current)) current else config$pdet$rej_logic$post$selected
          selectInput(
            inputId = ns("rej_logic_post"),
            label = label_tooltip_help(
              i18n_r()$t("Width/Area Logic"),
              i18n_r()$t("Logic for width and area filters"),
              i18n_r()$t("Logic combining the Peak Width and Peak Area filters, applied together with the height and S/N filters once the peak boundaries and types are known (Or = peak rejected if either filter triggers; And = peak rejected only if both trigger). A peak rejected by this group or by the Height/S-N group is removed."),
              i18n_r()$t("Width/Area Logic")),
            choices = logic_choices(),
            selected = sel
          )
        })

        # --- Detection mode: Manual settings, or a target number of peaks ---
        # (a select: the settings loader updates selects, numbers and checkboxes)
        mode_choices <- reactive({
          setNames(c("manual", "target"), i18n_r()$t(c("Manual settings", "Target number of peaks")))
        })
        output$pdet_mode_ui <- renderUI({
          current <- isolate(input$pdet_mode)
          sel <- if (!is.null(current)) current else (config$pdet$mode$selected %||% "manual")
          selectInput(ns("pdet_mode"),
                      label = label_tooltip_help(
                        i18n_r()$t("Detection Mode"),
                        i18n_r()$t("Manual settings, or a target number of peaks with automatic detection settings"),
                        i18n_r()$t("Manual settings: the peaks are found with the amplitude threshold, the derivative methods and the peak filters set on this tab. Target number of peaks: enter how many peaks the chromatogram holds (e.g. the compounds of a column test mixture); the detection settings are set automatically, and the largest candidate peaks are kept. The settings of the Manual mode are hidden then, but kept. The S/N noise window, the blank injection, the Advanced settings of the peak boundaries and Manual Peak Filtering work in both modes."),
                        i18n_r()$t("Detection Mode")),
                      choices = mode_choices(), selected = sel)
        })

        output$target_npeaks_ui <- renderUI({
          current <- isolate(input$target_npeaks)
          val <- if (!is.null(current)) current else (config$pdet$target_n$value %||% 5)
          range_badge_input(
            ns, "target_npeaks", i18n_r()$t("Target Number of Peaks"),
            value = val,
            min_val = 1, max_val = 20, step = 1,
            tooltip = i18n_r()$t("Number of peaks to keep: the largest candidate peaks, ranked by area or height. Valid range: 1-20."),
            help = input_help(i18n_r()$t("How many peaks to keep. Peak detection runs with the default settings and without peak filters; each candidate peak is then measured above the straight line between its own start and end, and the candidates are ranked by that area or height. Candidates below an S/N ratio of 3 (the detection limit) or with fewer than 5 data points are not ranked. The largest candidates are kept; a removed shoulder or fused peak is merged into its kept neighbour, and other removed peaks become part of the baseline. If fewer candidates than the target are found, detection is repeated once with higher sensitivity. Count every compound of the test mixture, including the void marker (e.g. uracil) if it should be reported. Valid range: 1-20."), title = i18n_r()$t("Target Number of Peaks")))
        })

        target_by_choices <- reactive({
          setNames(c("area", "height"), i18n_r()$t(c("Peak area", "Peak height")))
        })
        output$target_by_ui <- renderUI({
          current <- isolate(input$target_by)
          sel <- if (!is.null(current)) current else (config$pdet$target_by$selected %||% "area")
          selectInput(ns("target_by"),
                      label = label_tooltip_help(
                        i18n_r()$t("Rank Peaks By"),
                        i18n_r()$t("Measure by which the candidate peaks are ranked"),
                        i18n_r()$t("Peak area (the default) ranks the candidates by their area above the straight line between their own start and end, as most chromatography data systems do; it keeps late, broad or tailing peaks and demotes narrow spikes and the solvent front. Peak height ranks them by their height above that line; it can drop a late, broad peak. When the two measures would keep different peaks, the peak detection information says so."),
                        i18n_r()$t("Rank Peaks By")),
                      choices = target_by_choices(), selected = sel)
        })

        # --- Server-rendered inputs for dynamic i18n ---
        output$use_manual_amp_thres_ui <- renderUI({
          current <- isolate(input$use_manual_amp_thres)
          val <- if (!is.null(current)) current else config$pdet$amp_thres_manual$value
          checkboxInput(ns("use_manual_amp_thres"),
            label = label_with_tooltip(i18n_r()$t("Use Manual Amplitude Threshold"), i18n_r()$t("Choose whether to use an automatic or manual amplitude threshold for peak detection.")),
            value = val)
        })

        output$manual_amp_thres_ui <- renderUI({
          current <- isolate(input$manual_amp_thres)
          val <- if (!is.null(current)) current else config$pdet$amp_manual$value
          range_badge_input(
            ns, "manual_amp_thres",
            i18n_r()$t("Manual Amplitude Threshold"),
            value = val,
            min_val = 0,
            step = 0.01,
            tooltip = i18n_r()$t("Manual Amplitude Threshold \u2014 fixed signal-intensity cutoff for peak detection. Valid range: 0 to the maximum signal value in the loaded chromatogram."),
            help = input_help(i18n_r()$t("Manually specify a fixed amplitude threshold for peak detection."), title = i18n_r()$t("Manual Amplitude Threshold")))
        })

        output$ampfrac_advanced_ui <- renderUI({
          current <- isolate(input$ampfrac_advanced)
          val <- if (!is.null(current)) current else ifelse(is.null(config$pdet$ampfrac$value), 5, config$pdet$ampfrac$value)
          range_badge_input(
            ns, "ampfrac_advanced", i18n_r()$t("Amplitude Fraction"),
            value = val,
            min_val = 0.001, max_val = 50, step = 0.1,
            tooltip = i18n_r()$t("Amplitude Fraction — quantile probability (Simple Quantiles) or percentage of the largest quantile jump (Relative Differences), in %"),
            help = input_help(i18n_r()$t("Adjust the amplitude fraction used by the selected thresholding method."), title = i18n_r()$t("Amplitude Fraction")))
        })

        output$det_bunch_ui <- renderUI({
          current <- isolate(input$det_bunch)
          val <- if (!is.null(current)) current else config$pdet$det_bunch$value
          checkboxInput(
            inputId = ns("det_bunch"),
            label = label_with_tooltip(i18n_r()$t("Detect and mitigate peak bunching"), i18n_r()$t("Enable detection and mitigation of closely eluting (bunched) peaks.")),
            value = val)
        })

        output$rej_sn_ui <- renderUI({
          current <- isolate(input$rej_sn)
          val <- if (!is.null(current)) current else config$pdet$rej$sn$value
          range_badge_input(
            ns, "rej_sn", i18n_r()$t("Signal/Noise"),
            value = val,
            min_val = NA, max_val = NA, step = NA,
            placeholder = i18n_r()$t("Not filtered"),
            tooltip = i18n_r()$t("S/N ratio threshold — peaks below this value are discarded"),
            help = input_help(i18n_r()$t("Signal-to-noise threshold below which peaks are discarded. S/N = 2H/h as in the European Pharmacopoeia and the USP: H is the peak height above the peak's baseline (see Minimum Height), so a signal offset does not inflate it, and h the peak-to-peak noise of the signal outside the peaks (see the help); the S/N column of the peak table shows the same value. A dash in that column means that the S/N ratio could not be measured: if the Peak height column shows a dash too, the top of the peak is not above its baseline, and this filter never removes the peak; otherwise the noise of the chromatogram could not be estimated, and this filter is not applied. Like all four filters, it is applied once the peak boundaries and types are known. Leave blank or at 0 to disable. Typical chromatographic cutoffs are around 3-10. Combined with the Minimum Height filter using the Height/S-N Logic dropdown."), title = i18n_r()$t("Signal/Noise")))
        })

        # ---- S/N noise: window and optional blank injection ----------------
        output$sn_win_ui <- renderUI({
          current <- isolate(input$sn_win)
          val <- if (!is.null(current)) current else (config$pdet$sn_win$value %||% 5)
          numericInput(ns("sn_win"),
            label = label_tooltip_help(
              i18n_r()$t("Noise Window (× W½)"),
              i18n_r()$t("Length of the noise window of the S/N ratio, in peak widths at half height"),
              i18n_r()$t("The noise h of the S/N ratio is measured over this many peak widths at half height. USP <621> and Ph. Eur. 2.2.46 ask for at least 5 (the default)."),
              i18n_r()$t("Noise Window (× W½)")),
            value = val, min = 1, step = 1)
        })
        output$blank_file_ui <- renderUI({
          tagList(
            fileInput(ns("blank_file"),
              label = label_with_tooltip(i18n_r()$t("Blank Injection (optional)"),
                i18n_r()$t("A chromatogram of a blank injection, recorded like the sample. When given, the noise h of each peak is the peak-to-peak range of the blank over the noise window centred where the peak elutes, as USP <621> and Ph. Eur. 2.2.46 define it.")),
              accept = c(".txt", ".lcd", ".gcd", ".qgd", ".cdf", ".csv"),
              buttonLabel = i18n_r()$t("Browse"), placeholder = i18n_r()$t("No file selected")),
            actionButton(ns("blank_clear"), i18n_r()$t("Remove Blank"), icon = icon("xmark"), class = "btn-default btn-sm",
                         style = "margin-top: -10px;")
          )
        })
        outputOptions(output, "sn_win_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "blank_file_ui", suspendWhenHidden = FALSE)

        # The blank injection in use: list(name, file (bytes, as kept in a saved
        # analysis), data (time and signal), channel), or NULL
        blank_state <- reactiveVal(NULL)
        # Its chromatogram: the channel named like the sample's (Data Import),
        # else the sample's time and intensity columns, else the first one
        blank_pick <- function(rd, prefer = NULL) {
          ch <- rd$chromatogram
          if (is.data.frame(ch)) ch <- list(Chromatogram = ch)
          if (!is.list(ch) || !length(ch)) stop("The file holds no chromatogram.")
          want <- prefer %||% main_input[["infile-chromatogramChoice"]]
          cols <- c(main_input[["infile-timeColumn"]], main_input[["infile-intensityColumn"]])
          nm <- if (length(want) == 1 && want %in% names(ch)) want else names(ch)[1]
          d <- ch[[nm]]
          if (length(cols) == 2 && all(nzchar(cols)) && all(cols %in% names(d))) d <- d[, cols] else d <- d[, 1:2]
          d <- d[is.finite(suppressWarnings(as.numeric(d[[1]]))) & is.finite(suppressWarnings(as.numeric(d[[2]]))), , drop = FALSE]
          if (nrow(d) < 10) stop("The blank injection holds fewer than 10 data points.")
          list(data = data.frame(Time = as.numeric(d[[1]]), Signal = as.numeric(d[[2]])), channel = nm)
        }
        read_blank <- function(entry, prefer = NULL) {
          f <- lcqc_file_staged(entry)
          on.exit(unlink(f$datapath))
          rd <- suppressMessages(suppressWarnings(read_chrom(f$datapath)))
          c(list(name = entry$name, file = entry), blank_pick(rd, prefer))
        }
        observeEvent(input$blank_file, {
          f <- input$blank_file
          req(f)
          b <- tryCatch(read_blank(lcqc_file_entry(list(name = f$name, type = f$type, datapath = f$datapath), "upload")),
                        error = function(e) e)
          if (inherits(b, "error")) {
            showNotification(paste(i18n_r()$t("The blank injection could not be read:"), conditionMessage(b)), type = "error", duration = 8)
            return()
          }
          blank_state(b)
          showNotification(i18n_r()$t("Blank injection loaded. Apply peak detection again to use it for the S/N ratios."), type = "message", duration = 5)
        })
        observeEvent(input$blank_clear, {
          if (is.null(blank_state())) return()
          blank_state(NULL)
          showNotification(i18n_r()$t("Blank injection removed. Apply peak detection again to measure the noise on the sample."), type = "message", duration = 5)
        })
        output$blank_status_ui <- renderUI({
          b <- blank_state()
          if (is.null(b)) {
            return(tags$p(style = "font-size: 12px; color: #666;",
                          i18n_r()$t("No blank injection: the noise is measured on the sample, outside its peaks.")))
          }
          rng <- range(b$data$Time)
          tags$div(style = "padding: 6px; background-color: #e8f5e9; border-radius: 4px; font-size: 12px;",
            icon("vial", style = "color: #2e7d32; margin-right: 6px;"),
            tags$strong(b$name), " — ", b$channel, " — ",
            sprintf("%.3f–%.3f min", rng[1], rng[2]))
        })
        outputOptions(output, "blank_status_ui", suspendWhenHidden = FALSE)
        # (a saved analysis keeps the blank with its file: utils/session_state.R)
        lcqc_state_register("peak_detect.blank",
          get = function() { b <- isolate(blank_state()); if (is.null(b)) NULL else b[c("name", "file", "channel")] },
          set = function(v) {
            if (is.null(v)) { blank_state(NULL); return() }
            b <- tryCatch(read_blank(v$file, v$channel), error = function(e) NULL)
            blank_state(b)
          })

        output$rej_ht_ui <- renderUI({
          current <- isolate(input$rej_ht)
          val <- if (!is.null(current)) current else config$pdet$rej$ht$value
          range_badge_input(
            ns, "rej_ht", i18n_r()$t("Minimum Height"),
            value = val,
            min_val = NA, max_val = NA, step = NA,
            placeholder = i18n_r()$t("Not filtered"),
            tooltip = i18n_r()$t("Minimum peak height above the peak's baseline \u2014 lower peaks are discarded"),
            help = input_help(i18n_r()$t("Minimum peak height below which peaks are discarded, in the same units as the chromatogram's intensity. The height is measured from the peak's baseline, not from zero signal, so a signal offset (e.g. a peak sitting on a plateau, or no baseline correction) does not inflate it. For baseline-resolved and fused peaks, the baseline is the straight line between the start and end of the peak; shoulder and round peaks sit on the flank of a neighbouring peak, so their baseline is that of their group of fused peaks (the straight line from the start to the end of the group, drawn under the signal). The Peak height column of the peak table shows the same value; a dash means that the height could not be measured, and such a peak is never removed by this filter. Like all four filters, it is applied once the peak boundaries and types are known. Leave blank or at 0 to disable. Combined with the S/N filter using the Height/S-N Logic dropdown."), title = i18n_r()$t("Minimum Height")))
        })

        output$rej_wd_ui <- renderUI({
          current <- isolate(input$rej_wd)
          val <- if (!is.null(current)) current else config$pdet$rej$wd$value
          range_badge_input(
            ns, "rej_wd", i18n_r()$t("Peak Width"),
            value = val,
            min_val = NA, max_val = NA, step = NA,
            placeholder = i18n_r()$t("Not filtered"),
            tooltip = i18n_r()$t("Minimum peak width — peaks narrower than this are discarded"),
            help = input_help(i18n_r()$t("Minimum peak width — measured between the inflection points on the leading and trailing slopes — below which peaks are discarded. Like all four filters, it is applied once the peak boundaries and types (baseline-resolved, fused, shoulder, round) are known; a peak whose two inflection points could not both be found counts as failing it, except a round peak (round peaks mostly have no inflection points; this filter never removes them). Leave blank or at 0 to disable. Combined with the Peak Area filter using the Width/Area Logic dropdown."), title = i18n_r()$t("Peak Width")))
        })

        output$rej_pa_ui <- renderUI({
          current <- isolate(input$rej_pa)
          val <- if (!is.null(current)) current else config$pdet$rej$pa$value
          range_badge_input(
            ns, "rej_pa", i18n_r()$t("Peak Area"),
            value = val,
            min_val = NA, max_val = NA, step = NA,
            placeholder = i18n_r()$t("Not filtered"),
            tooltip = i18n_r()$t("Minimum peak area (between the inflection points) — peaks with a smaller area are discarded"),
            help = input_help(i18n_r()$t("Minimum peak area, measured between the two inflection points of the peak above its baseline (see Minimum Height), below which peaks are discarded. Like all four filters, it is applied once the peak boundaries and types are known; a peak whose two inflection points could not both be found counts as failing it, except a round peak (round peaks mostly have no inflection points; this filter never removes them). An area that is not above the baseline cannot be measured (a dash in the Area of peak top column of the peak table while the width is shown); such a peak is never removed by this filter. Useful for catching low-area artefacts that slip through the height and S/N filters. Leave blank or at 0 to disable. Combined with the Peak Width filter using the Width/Area Logic dropdown."), title = i18n_r()$t("Peak Area")))
        })

        output$sens_fd_ui <- renderUI({
          current <- isolate(input$sens_fd)
          val <- if (!is.null(current)) current else config$pdet$sens_fd$value
          range_badge_input(
            ns, "sens_fd", i18n_r()$t("1st Deriv. Sens."),
            value = val,
            min_val = 1, max_val = 10, step = 0.1,
            tooltip = i18n_r()$t("First derivative sensitivity (sens1) — multiplies the noise band of the first- and second-derivative peak detection thresholds"),
            help = input_help(i18n_r()$t("Sensitivity factor sens1 of the derivative peak detection thresholds; it applies to both the first- and the second-derivative thresholds. Larger values broaden the band of derivative variation considered noise — fewer peaks are detected (more conservative). Smaller values narrow that band, so more candidate peaks are flagged (more sensitive). With the noise core estimator, a value of 4 (with a second-derivative sensitivity of 1) follows the common rule of thumb that chromatographic noise lies within about four standard deviations of the mean. Valid range: 1-10."), title = i18n_r()$t("1st Deriv. Sens.")))
        })

        output$sens_sd_ui <- renderUI({
          current <- isolate(input$sens_sd)
          val <- if (!is.null(current)) current else config$pdet$sens_sd$value
          range_badge_input(
            ns, "sens_sd", i18n_r()$t("2nd Deriv. Sens."),
            value = val,
            min_val = 1, max_val = 10, step = 0.1,
            tooltip = i18n_r()$t("Second derivative sensitivity (sens2) — divides the noise band of the first- and second-derivative peak detection thresholds"),
            help = input_help(i18n_r()$t("Sensitivity factor sens2 of the derivative peak detection thresholds, working inversely to the first-derivative sensitivity; it applies to both the first- and the second-derivative thresholds. Larger values narrow the noise band, so more peaks are flagged (more sensitive). Smaller values widen the band (more conservative). Usually left at its default while the first-derivative sensitivity is tuned. Valid range: 1-10."), title = i18n_r()$t("2nd Deriv. Sens.")))
        })

        output$sens_amp_ui <- renderUI({
          current <- isolate(input$sens_amp)
          val <- if (!is.null(current)) current else config$pdet$sens_amp$value
          range_badge_input(
            ns, "sens_amp", i18n_r()$t("Amplitude Limit Sensitivity (Z-score)"),
            value = val,
            min_val = 1, max_val = 10, step = 0.1,
            tooltip = i18n_r()$t("Amplitude limit sensitivity for Z-score method — controls threshold strictness"),
            help = input_help(i18n_r()$t("Sensitivity of the amplitude threshold when the Z-Scores method is chosen. Larger values lower the threshold, so weaker peaks make it through (more sensitive). Smaller values raise the threshold, so only stronger peaks are admitted (more conservative). Only used when 'Z-Scores' is among the selected Amplitude Threshold Methods. Valid range: 1-10."), title = i18n_r()$t("Amplitude Limit Sensitivity (Z-score)")))
        })

        output$amp_thres_pars_zscore_lag_ui <- renderUI({
          current <- isolate(input$amp_thres_pars_zscore_lag)
          val <- if (!is.null(current)) current else config$pdet$amp_thres_pars$zscore$lag$value
          range_badge_input(
            ns, "amp_thres_pars_zscore_lag",
            i18n_r()$t("Moving Average/SD Lag (% of data points)"),
            value = val,
            min_val = 0.1, max_val = 20, step = 0.1,
            tooltip = i18n_r()$t("Z-score lag — window length for the moving average/SD, as % of the data points"),
            help = input_help(i18n_r()$t("Window length that the Z-Scores method looks back over to characterize the local baseline, as a percentage of the number of data points in the chromatogram (1% of 6000 points = 60 points). LCQC tests the lag from 80% to 120% of this value. Smaller windows follow local changes closely — useful for chromatograms with rapidly shifting baselines, but noisier. Larger windows track the broader trend, giving a smoother reference at the cost of slower response to genuine signal changes. Valid range: 0.1-20."), title = i18n_r()$t("Moving Average/SD Lag (% of data points)")))
        })

        output$amp_thres_pars_zscore_thres_ui <- renderUI({
          current <- isolate(input$amp_thres_pars_zscore_thres)
          val <- if (!is.null(current)) current else config$pdet$amp_thres_pars$zscore$thres$value
          range_badge_input(
            ns, "amp_thres_pars_zscore_thres",
            i18n_r()$t("Threshold (factor of standard deviation)"),
            value = val,
            min_val = 1, max_val = 6, step = 0.1,
            tooltip = i18n_r()$t("Z-score threshold — deviation required to flag as peak (in SD units)"),
            help = input_help(i18n_r()$t("How far a point must deviate from the local baseline trend before the Z-Scores method considers it part of a peak. Lower values flag more points (more peaks detected, with a higher chance of catching noise). Higher values are stricter and surface only stronger deviations. Typical values lie around 3-5 for routine chromatograms and 5-6 for noisy data. Valid range: 1-6."), title = i18n_r()$t("Threshold (factor of standard deviation)")))
        })

        output$amp_thres_pars_zscore_sens_ui <- renderUI({
          current <- isolate(input$amp_thres_pars_zscore_sens)
          val <- if (!is.null(current)) current else config$pdet$amp_thres_pars$zscore$sens$value
          range_badge_input(
            ns, "amp_thres_pars_zscore_sens",
            i18n_r()$t("Sensitivity to average and SD"),
            value = val,
            min_val = 0, max_val = 1, step = 0.05,
            tooltip = i18n_r()$t("Z-score sensitivity — weight of flagged peaks in baseline estimate"),
            help = input_help(i18n_r()$t("How much weight the Z-Scores method gives points that have already been flagged as part of a peak when updating its running view of the baseline. A value of 0 (or near it) keeps peaks out of the baseline estimate, which is the usual choice for sparse-peak chromatograms. A value of 1 lets peaks influence the baseline estimate fully — useful only when peaks are very frequent and the running statistics need to reflect them. Valid range: 0-1."), title = i18n_r()$t("Sensitivity to average and SD")))
        })

        output$enable_fast_chrom_ui <- renderUI({
          current <- isolate(input$enable_fast_chrom)
          val <- if (!is.null(current)) current else config$pdet$enable_fast_chrom$value
          checkboxInput(
            inputId = ns("enable_fast_chrom"),
            label = label_with_tooltip(i18n_r()$t("Enable FastChrom Baseline Correction"), i18n_r()$t("Enable or disable FastChrom baseline correction: the straight start-end baseline of each baseline-resolved peak (group) is forced through signal points that lie below it, and the peak then starts and ends where its signal rises above that baseline.")),
            value = val)
        })

        output$auto_crit_width_fastchrom_ui <- renderUI({
          current <- isolate(input$auto_crit_width_fastchrom)
          val <- if (!is.null(current)) current else !isFALSE(config$pdet$fast_chrom_auto$value)
          checkboxInput(ns("auto_crit_width_fastchrom"),
                        label = label_with_tooltip(
                          i18n_r()$t("Determine critical width automatically"),
                          i18n_r()$t("Use the smallest inflection-point width of the detected peaks as the critical width of the FastChrom baselines; untick to enter it manually.")
                        ),
                        value = val)
        })

        output$fast_chrom_critical_width_ui <- renderUI({
          current <- isolate(input$fast_chrom_critical_width)
          val <- if (!is.null(current)) current else config$pdet$fast_chrom_critical_width$value
          range_badge_input(
            ns, "fast_chrom_critical_width",
            i18n_r()$t("FastChrom critical width"),
            value = val,
            min_val = 0, step = 1,
            tooltip = i18n_r()$t("FastChrom critical width — minimum number of consecutive signal points lying below the straight peak baseline that the FastChrom baseline is forced through. Valid range: 0 (no correction) to one fifth of the chromatogram length."),
            help = input_help(i18n_r()$t("Minimum number of consecutive points where the signal lies below the straight start-end baseline of a baseline-resolved peak (group) that makes FastChrom fit the baseline again through these points; the peak then starts and ends where its signal rises above the new baseline, so its outer boundaries move inwards. Larger values give a more conservative correction — only longer dips below the baseline count. Smaller values correct more aggressively. Set this to 0 to skip FastChrom altogether. Typical values are 1-5 points."), title = i18n_r()$t("FastChrom critical width")))
        })

        output$mpts_signal_ui <- renderUI({
          current <- isolate(input$mpts_signal)
          val <- if (!is.null(current)) current else config$pdet$mpts$signal$value
          range_badge_input(
            ns, "mpts_signal", i18n_r()$t("Sig. Conf. Pts"),
            value = val,
            min_val = 1, max_val = 20, step = 1,
            tooltip = i18n_r()$t("Signal Confirmation Points — points surveyed on either side to confirm or reject signal extrema"),
            help = input_help(i18n_r()$t("How many points on either side of a candidate signal maximum or minimum must support it before the apex (or trough) is accepted as real. Larger values reject narrow spikes that look like peaks but are noise — useful for already-smooth data or low-sampling-rate chromatograms. Smaller values preserve sharp, narrow peaks but admit more false positives. Around 3 is typical for HPLC; 5 or more suits smoothed or slow-acquisition data. Valid range: 1-20."), title = i18n_r()$t("Sig. Conf. Pts")))
        })

        output$mpts_deriv_ui <- renderUI({
          current <- isolate(input$mpts_deriv)
          val <- if (!is.null(current)) current else config$pdet$mpts$deriv$value
          range_badge_input(
            ns, "mpts_deriv", i18n_r()$t("Der. Conf. Pts"),
            value = val,
            min_val = 1, max_val = 20, step = 1,
            tooltip = i18n_r()$t("Derivative Confirmation Points — points surveyed on either side to confirm or reject derivative extrema"),
            help = input_help(i18n_r()$t("How many points on either side of a candidate extremum in the first or second derivative must support it before it's accepted. Derivatives tend to be smoother than the raw signal, so this can usually be set to the same value as the signal confirmation points or slightly lower. Used to filter out spurious derivative extrema caused by noise. Valid range: 1-20."), title = i18n_r()$t("Der. Conf. Pts")))
        })

        output$apex_pars_liftoff_ui <- renderUI({
          current <- isolate(input$apex_pars_liftoff)
          val <- if (!is.null(current)) current else config$pdet$apex_pars$liftoff$value
          range_badge_input(
            ns, "apex_pars_liftoff", i18n_r()$t("Liftoff (%)"),
            value = val,
            min_val = 0, max_val = 50, step = 0.1,
            tooltip = i18n_r()$t("Liftoff — slope criterion (in % of the inflection-point slope difference) that ends the expansion of the leading boundary"),
            help = input_help(i18n_r()$t("ApexTrack liftoff (%): starting at the left inflection point, the peak start is moved outwards until the slope at the boundary differs from the baseline slope by less than this percentage of the difference between the inflection-point slope and the initial baseline slope. Higher values stop the expansion earlier — narrower peaks, more conservative. At 0% the boundary is expanded until the slope difference merges with the baseline noise: the criterion is never below the noise level of the slope, except that it is at most 1% of the peak's own slope difference, so values below about 1% often change nothing. It applies to every peak (for a group of fused peaks, to the start of its first peak); a steady drift of the signal does not affect this search. Used alongside Touchdown to control how far ApexTrack expands the peak boundaries."), title = i18n_r()$t("Liftoff (%)")))
        })

        output$apex_pars_touchdown_ui <- renderUI({
          current <- isolate(input$apex_pars_touchdown)
          val <- if (!is.null(current)) current else config$pdet$apex_pars$touchdown$value
          range_badge_input(
            ns, "apex_pars_touchdown", i18n_r()$t("Touchdown (%)"),
            value = val,
            min_val = 0, max_val = 50, step = 0.1,
            tooltip = i18n_r()$t("Touchdown — slope criterion (in % of the inflection-point slope difference) that ends the expansion of the trailing boundary"),
            help = input_help(i18n_r()$t("ApexTrack touchdown (%): starting at the right inflection point, the peak end is moved outwards until the slope at the boundary differs from the baseline slope by less than this percentage of the difference between the inflection-point slope and the initial baseline slope. Higher values stop the expansion earlier — narrower peaks, more conservative. At 0% the boundary is expanded until the slope difference merges with the baseline noise: the criterion is never below the noise level of the slope, except that it is at most 1% of the peak's own slope difference, so values below about 1% often change nothing. It applies to every peak (for a group of fused peaks, to the end of its last peak); a steady drift of the signal does not affect this search. Used alongside Liftoff to control how far ApexTrack expands the peak boundaries."), title = i18n_r()$t("Touchdown (%)")))
        })

        output$crosspts_signal_ui <- renderUI({
          current <- isolate(input$crosspts_signal)
          val <- if (!is.null(current)) current else config$pdet$crosspts$signal$value
          range_badge_input(
            ns, "crosspts_signal", i18n_r()$t("Signal Pts."),
            value = val,
            min_val = 1, max_val = 20, step = 1,
            tooltip = i18n_r()$t("Signal Zero Crossing Points — points surveyed on either side to confirm or reject signal zero crossings"),
            help = input_help(i18n_r()$t("How many points on either side of a candidate signal zero-crossing must sit cleanly on opposite sides of zero before the crossing is accepted. Larger values are stricter and reject false crossings caused by noise — useful when peak boundaries are spurious. Smaller values follow sharper transitions more faithfully. The default of 2 suits most chromatograms."), title = i18n_r()$t("Signal Pts.")))
        })

        output$crosspts_deriv_ui <- renderUI({
          current <- isolate(input$crosspts_deriv)
          val <- if (!is.null(current)) current else config$pdet$crosspts$deriv$value
          range_badge_input(
            ns, "crosspts_deriv", i18n_r()$t("Deriv. Pts."),
            value = val,
            min_val = 1, max_val = 20, step = 1,
            tooltip = i18n_r()$t("Derivative Zero Crossing Points — points surveyed on either side to confirm or reject derivative zero crossings"),
            help = input_help(i18n_r()$t("How many points on either side of a candidate derivative zero-crossing must sit cleanly on opposite sides of zero before it's accepted. Derivative zero-crossings mark peak apices (first derivative) and inflection points (second derivative). Larger values are stricter and more noise-resistant; smaller values capture sharper features better. The default of 2 suits most chromatograms."), title = i18n_r()$t("Deriv. Pts.")))
        })

        #Prevent Lazy-Loading (needed for saved settings to load correctly)
        outputOptions(output, "tab4_HELP", suspendWhenHidden = FALSE)
        outputOptions(output, "amp_thres_method_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "der_thres_method1_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "der_thres_method2_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "rej_logic_pre_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "rej_logic_post_ui", suspendWhenHidden = FALSE)
        # Server-rendered inputs
        outputOptions(output, "use_manual_amp_thres_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "manual_amp_thres_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "ampfrac_advanced_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "det_bunch_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "rej_sn_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "rej_ht_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "rej_wd_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "rej_pa_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "sens_fd_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "sens_sd_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "sens_amp_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "amp_thres_pars_zscore_lag_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "amp_thres_pars_zscore_thres_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "amp_thres_pars_zscore_sens_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "enable_fast_chrom_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "fast_chrom_critical_width_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "auto_crit_width_fastchrom_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "mpts_signal_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "mpts_deriv_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "apex_pars_liftoff_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "apex_pars_touchdown_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "crosspts_signal_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "crosspts_deriv_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "pdet_mode_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "target_npeaks_ui", suspendWhenHidden = FALSE)
        outputOptions(output, "target_by_ui", suspendWhenHidden = FALSE)

        # ------------------------------------------------------------
        # Output-area gating: the tab4_ready output flag drives both
        # the conditionalPanels inside each output tabPanel (real
        # output vs empty-state placeholder) and a JS class toggle
        # that greys out the tab links until peak detection has run.
        # ------------------------------------------------------------
        output$tab4_ready <- reactive({
          isTRUE(sync$peak_detection$completed)
        })
        outputOptions(output, "tab4_ready", suspendWhenHidden = FALSE)
        # The result was obtained with a target number of peaks: its candidate
        # table is shown in the Information tab
        output$tab4_target <- reactive({
          !is.null(sync$peak_detection$outputs$results$Target_Peaks)
        })
        outputOptions(output, "tab4_target", suspendWhenHidden = FALSE)

        observe({
          # Belt-and-suspenders: use BOTH shinyjs::addCssClass (which
          # works when the id is on a single element) AND the custom
          # lcqc_toggle_tabset_disabled handler (which propagates the
          # class to .tabbable / .nav-tabs / .nav children too, so the
          # CSS selectors match regardless of where Shiny attached the
          # tabsetPanel id).
          disabled <- !isTRUE(sync$peak_detection$completed)
          if (disabled) {
            shinyjs::addCssClass(id = "peak_detection_tabs",
                                 class = "lcqc-output-disabled",
                                 asis = TRUE)
          } else {
            shinyjs::removeCssClass(id = "peak_detection_tabs",
                                    class = "lcqc-output-disabled",
                                    asis = TRUE)
          }
          session$sendCustomMessage("lcqc_toggle_tabset_disabled", list(
            id = "peak_detection_tabs",
            disabled = disabled
          ))
        })

        # =====================================================================
        # Tasks 11 & 16: live range checks with green/red badges + debounced
        # notifications + Apply-button gating for 13 numeric inputs.
        # =====================================================================

        # Maximum signal intensity in the loaded chromatogram.
        # Used as the dynamic upper bound for the Manual Amplitude
        # Threshold range check. Before any chromatogram is loaded
        # the reactive returns NA, which register_range_check treats
        # as "no constraint" — so the badge shows a neutral
        # placeholder and the input is not blocked.
        max_signal_intensity <- reactive({
          d <- sync$infile$chromatogram
          if (is.null(d) || nrow(d) == 0 || ncol(d) < 2) return(NA_real_)
          # (the signal is the second column, whatever its name: 'Signal' for
          # CSV files, e.g. 'Intensity_254' for instrument files)
          sig <- suppressWarnings(as.numeric(d[[2]]))
          v <- suppressWarnings(max(sig, na.rm = TRUE))
          if (!is.finite(v)) NA_real_ else v
        })

        # Upper bound for FastChrom critical width: floor(N/5) of the
        # loaded chromatogram length — same convention used by tab7's
        # Peak Symmetry critical-width input. NA before chromatogram
        # is loaded.
        crit_w_pdet_max <- reactive({
          d <- sync$infile$chromatogram
          if (is.null(d) || nrow(d) == 0) return(NA_real_)
          as.integer(floor(nrow(d) / 5))
        })

        # --- Task 11: Amplitude Fraction (0.001-50) ---
        is_ampfrac_valid <- register_range_check(
          input, output, session,
          input_id = "ampfrac_advanced",
          min_val = 0.001, max_val = 50,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Amplitude Fraction")
        )

        # --- Task 16: Sensitivity Parameters (all 1-10) ---
        is_sens_fd_valid <- register_range_check(
          input, output, session,
          input_id = "sens_fd",
          min_val = 1, max_val = 10,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("1st Deriv. Sens.")
        )
        is_sens_sd_valid <- register_range_check(
          input, output, session,
          input_id = "sens_sd",
          min_val = 1, max_val = 10,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("2nd Deriv. Sens.")
        )
        is_sens_amp_valid <- register_range_check(
          input, output, session,
          input_id = "sens_amp",
          min_val = 1, max_val = 10,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Amplitude Limit Sensitivity (Z-score)")
        )

        # --- Task 16: Z-score Parameters ---
        is_zscore_lag_valid <- register_range_check(
          input, output, session,
          input_id = "amp_thres_pars_zscore_lag",
          min_val = 0.1, max_val = 20,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Moving Average/SD Lag (% of data points)")
        )
        is_zscore_thres_valid <- register_range_check(
          input, output, session,
          input_id = "amp_thres_pars_zscore_thres",
          min_val = 1, max_val = 6,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Threshold (factor of standard deviation)")
        )
        is_zscore_sens_valid <- register_range_check(
          input, output, session,
          input_id = "amp_thres_pars_zscore_sens",
          min_val = 0, max_val = 1,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Sensitivity to average and SD")
        )

        # Manual Amplitude Threshold range check: 0 to the maximum
        # signal intensity in the loaded chromatogram. The upper
        # bound is a reactive function so the badge re-evaluates
        # whenever a new chromatogram is loaded (before that the badge
        # shows '?' and any number is accepted). A blank box is not a
        # threshold: it blocks Apply while the manual threshold is used.
        is_manual_amp_valid <- register_range_check(
          input, output, session,
          input_id = "manual_amp_thres",
          min_val = 0, max_val = max_signal_intensity,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Manual Amplitude Threshold")
        )

        # FastChrom critical width range check: 0 (disabled) to
        # floor(N/5) of the chromatogram length. allow_na = TRUE so
        # an empty field is also a valid "disabled" state.
        is_fast_chrom_crit_w_valid <- register_range_check(
          input, output, session,
          input_id = "fast_chrom_critical_width",
          min_val = 0, max_val = crit_w_pdet_max,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("FastChrom critical width"),
          allow_na = TRUE
        )

        # --- Task 16: Boundary Verification (Confirmation Points, 1-20) ---
        is_mpts_signal_valid <- register_range_check(
          input, output, session,
          input_id = "mpts_signal",
          min_val = 1, max_val = 20,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Sig. Conf. Pts")
        )
        is_mpts_deriv_valid <- register_range_check(
          input, output, session,
          input_id = "mpts_deriv",
          min_val = 1, max_val = 20,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Der. Conf. Pts")
        )

        # --- Task 16: ApexTrack (Liftoff / Touchdown, 0-50) ---
        is_liftoff_valid <- register_range_check(
          input, output, session,
          input_id = "apex_pars_liftoff",
          min_val = 0, max_val = 50,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Liftoff (%)")
        )
        is_touchdown_valid <- register_range_check(
          input, output, session,
          input_id = "apex_pars_touchdown",
          min_val = 0, max_val = 50,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Touchdown (%)")
        )

        # --- Task 16: Zero Crossing (1-20) ---
        is_crosspts_signal_valid <- register_range_check(
          input, output, session,
          input_id = "crosspts_signal",
          min_val = 1, max_val = 20,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Signal Pts.")
        )
        is_crosspts_deriv_valid <- register_range_check(
          input, output, session,
          input_id = "crosspts_deriv",
          min_val = 1, max_val = 20,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Deriv. Pts.")
        )

        # --- Target number of peaks (a whole number, 1-20) ---
        target_mode <- reactive(identical(input$pdet_mode, "target"))
        is_target_n_valid <- register_range_check(
          input, output, session,
          input_id = "target_npeaks",
          min_val = 1, max_val = 20,
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Target Number of Peaks")
        )
        target_n_ok <- reactive({
          v <- input$target_npeaks
          isTRUE(is_target_n_valid()) && is.numeric(v) && length(v) == 1 && isTRUE(v == round(v))
        })
        # (the range check above reports a blank or out-of-range box; this one
        # a number in the range that is not whole)
        target_n_typed <- debounce(reactive(input$target_npeaks), 500)
        observeEvent(target_n_typed(), {
          if (target_mode() && isTRUE(is_target_n_valid()) && !target_n_ok()) {
            showNotification(i18n_r()$t("Target number of peaks: enter a whole number from 1 to 20."), type = "warning", duration = 6)
          }
        }, ignoreInit = TRUE)

        # Combined validity. The z-score-specific inputs (sens_amp,
        # amp_thres_pars_zscore_*) live inside conditionalPanels that
        # only render when "zscore" is among the selected amp threshold
        # methods. They should only block Apply when they are active —
        # otherwise an unrelated panel's stale value would falsely
        # invalidate the form.
        zscore_active <- reactive({
          isTRUE(any(c("zscore") %in% input$amp_thres_method))
        })
        # The Amplitude Fraction is only shown when 'quant' or 'diff' is
        # selected — same gating logic.
        ampfrac_active <- reactive({
          isTRUE(any(c("quant", "diff") %in% input$amp_thres_method))
        })

        peak_detect_inputs_valid <- reactive({
          # Checks of the settings used in both modes (boundaries, zero crossings)
          common_ok <- is_mpts_signal_valid() && is_mpts_deriv_valid() &&
                       is_liftoff_valid() && is_touchdown_valid() &&
                       is_crosspts_signal_valid() && is_crosspts_deriv_valid()
          # FastChrom critical width check only matters when FastChrom
          # baseline correction is enabled.
          fast_chrom_ok <- if (isTRUE(input$enable_fast_chrom) && isFALSE(input$auto_crit_width_fastchrom)) {
            is_fast_chrom_crit_w_valid()
          } else TRUE
          # Target mode: the target number of peaks; the settings of the Manual
          # mode (amplitude threshold, sensitivities, z-scores, filters) are
          # hidden and not used, so they never block Apply
          if (target_mode()) return(isTRUE(common_ok && target_n_ok() && fast_chrom_ok))

          # Always-on checks (Manual mode)
          always_ok <- is_sens_fd_valid() && is_sens_sd_valid() && common_ok

          # Conditional checks (only enforce when the panel is showing)
          ampfrac_ok <- if (ampfrac_active()) is_ampfrac_valid() else TRUE
          zscore_ok  <- if (zscore_active()) {
            is_sens_amp_valid() && is_zscore_lag_valid() &&
              is_zscore_thres_valid() && is_zscore_sens_valid()
          } else TRUE
          # Manual amplitude threshold check only matters when the user
          # has ticked "Use Manual Amplitude Threshold".
          # Otherwise at least one threshold method must be chosen.
          manual_amp_ok <- if (isTRUE(input$use_manual_amp_thres)) {
            is_manual_amp_valid()
          } else !amp_method_missing()

          # Task 17: rejection-filter checks. Blank (or 0) means "not
          # filtered"; any value of 0 or more is accepted. The range in
          # their badges is only a guide and never blocks Apply.
          rej_ok <- is_rej_sn_valid() && is_rej_ht_valid() &&
                    is_rej_wd_valid() && is_rej_pa_valid()

          always_ok && ampfrac_ok && zscore_ok && manual_amp_ok && fast_chrom_ok && rej_ok
        })

        # No amplitude threshold method chosen (and no manual threshold):
        # Apply is blocked; say why once the selection is emptied. (Not in
        # Target mode, which does not use these settings.)
        amp_method_missing <- reactive({
          !target_mode() && !isTRUE(input$use_manual_amp_thres) && length(input$amp_thres_method) == 0
        })
        observeEvent(amp_method_missing(), {
          if (amp_method_missing()) {
            showNotification(i18n_r()$t("Select at least one amplitude threshold method, or use a manual amplitude threshold."),
                             type = "warning", duration = 6)
          }
        }, ignoreInit = TRUE)

        # ---------------------------------------------------------------
        # Task 17: guide ranges for the four peak filters, from the peaks
        # found WITHOUT filters (a filtered result only holds the peaks the
        # filters kept, so its range would start at the filter's own value).
        #
        # peak_filter_bounds() returns a list of 2-element numeric
        # vectors c(min, max), keyed by filter name (sn, ht, wd, pa).
        # They come from the last run without filters made with the same
        # chromatogram and settings; when there is none (e.g. the first run
        # already used a filter), from the peaks of the result shown.
        # Before peak detection has run all are c(NA, NA) ("?-?").
        # ---------------------------------------------------------------
        unfiltered_ranges <- reactiveVal(NULL)  # list(key = settings, upstream = data, ranges = ...)
        last_detect_key <- reactiveVal(NULL)
        # the data detection starts from: chromatogram, applied baseline and smoothing
        upstream_state <- function() list(sync$infile$chromatogram, sync$baseline$applied, sync$smoothing$params)

        peak_filter_bounds <- reactive({
          outs <- sync$peak_detection$outputs
          uf <- unfiltered_ranges()
          if (is.null(outs)) {
            # No result, e.g. the filters removed every peak: keep the guide
            # of the last run without filters on the same data
            if (!is.null(uf) && identical(uf$upstream, upstream_state())) return(uf$ranges)
            return(peak_filter_ranges(NULL))
          }
          if (!is.null(uf) && identical(uf$key, last_detect_key())) uf$ranges else peak_filter_ranges(outs)
        })

        # Helper to build per-filter guide-range reactives from the combined
        # peak_filter_bounds() reactive.
        make_hint <- function(key) {
          force(key)
          function() peak_filter_bounds()[[key]]
        }

        # Register the four range checks. Blank (NA) is a legitimate
        # "filter inactive" state; any value of 0 or more is accepted, the
        # range of the detected peaks is shown as a guide only.
        is_rej_sn_valid <- register_range_check(
          input, output, session,
          input_id = "rej_sn",
          min_val = 0, max_val = NA, hint_range = make_hint("sn"),
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Signal/Noise"),
          allow_na = TRUE
        )
        is_rej_ht_valid <- register_range_check(
          input, output, session,
          input_id = "rej_ht",
          min_val = 0, max_val = NA, hint_range = make_hint("ht"),
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Minimum Height"),
          allow_na = TRUE
        )
        is_rej_wd_valid <- register_range_check(
          input, output, session,
          input_id = "rej_wd",
          min_val = 0, max_val = NA, hint_range = make_hint("wd"),
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Peak Width"),
          allow_na = TRUE
        )
        is_rej_pa_valid <- register_range_check(
          input, output, session,
          input_id = "rej_pa",
          min_val = 0, max_val = NA, hint_range = make_hint("pa"),
          i18n_r = i18n_r,
          label_text = function() i18n_r()$t("Peak Area"),
          allow_na = TRUE
        )

        # Visually toggle the Apply Peak Detection button on validity.
        # Both wrappers (Basic + Advanced tabs) are kept in sync.
        observe({
          if (isTRUE(peak_detect_inputs_valid())) {
            shinyjs::enable(id = "apply_peak_detection_basic_wrapper")
            shinyjs::enable(id = "apply_peak_detection_advanced_wrapper")
          } else {
            shinyjs::disable(id = "apply_peak_detection_basic_wrapper")
            shinyjs::disable(id = "apply_peak_detection_advanced_wrapper")
          }
        })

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

        # Reactive value to trigger peak detection
        peak_detect_trigger <- reactiveVal(0)

        # (a saved analysis that is opened puts its result back: utils/session_state.R)
        peak_detect_rst <- lcqc_event_restore("peak_detect.outputs", function() peak_detect_trigger())
        peak_detection_outputs <- eventReactive(peak_detect_rst$event(), {
            if (peak_detect_rst$hit()) return(peak_detect_rst$value())
            # Ensure trigger is not 0 on initial load if no data
            if (peak_detect_trigger() == 0 && is.null(sync$infile$chromatogram)) {
                return(NULL)
            }

            source_data <- sync$infile$chromatogram


            if (is.null(source_data)) {
                showNotification(i18n_r()$t("No original chromatogram data available for peak detection. Please import data in the first tab."), type = "warning")
                return(NULL)
            }


            withProgress(message = i18n_r()$t("Performing Peak Detection..."), value = 0, {
                incProgress(0.1, detail = i18n_r()$t("Preparing parameters..."))

                params <- list() # Initialize params list here

                signal_col <- "Signal" # Always start with original signal

                # (the settings of tabs 2 and 3 come from sync, as applied there,
                # not from their inputs)

                source_data <- sync$infile$chromatogram

                # source_data  <- sync$smoothing$smoothed_data[, c("Time", "Smoothed_Signal")]


                if (is.null(source_data)) {
                    showNotification(i18n_r()$t("No original chromatogram data available for peak detection. Please import data in the first tab."), type = "warning")
                    return(NULL)
                }



                # The settings that depend on the detection mode: those of the
                # Basic and Advanced tabs (Manual), or the defaults with the
                # target number of peaks (Target)
                target_run <- identical(input$pdet_mode, "target")
                mp <- detect_mode_params(input, config)

                fast_chrom <- NA
                if (isTRUE(input$enable_fast_chrom)) {
                    if (!isFALSE(input$auto_crit_width_fastchrom)) {
                        fast_chrom <- "auto"   # the narrowest inflection-point width of the detected peaks
                    } else if (!is.na(input$fast_chrom_critical_width) && input$fast_chrom_critical_width != 0) {
                        fast_chrom <- as.numeric(input$fast_chrom_critical_width)
                    }
                }

                # Baseline correction: the method and settings APPLIED in Tab 2
                # (with Calculate Baseline), not what is selected there now,
                # including 'Remove Negatives'
                bline_applied <- sync$baseline$applied
                bline_method <- bline_applied$method %||% "None"
                bline_set <- bline_applied$params
                bline_pars <- if (bline_method %in% c("als", "chang", "isrea", "poly")) {
                    unlist(bline_set[setdiff(names(bline_set), "rm_neg")])
                } else "default"
                rm_neg <- if (is.null(bline_set$rm_neg)) TRUE else isTRUE(bline_set$rm_neg)

                # Smoothing: the settings APPLIED in Tab 3 (with Apply Smoothing)
                smoothing_params <- sync$smoothing$params

                # Tab 3's choices are passed on as they are: 'None' for the
                # signal means the signal is not smoothed (the derivatives
                # are still smoothed with the derivative method chosen there)
                to_method <- function(m) if (is.null(m) || identical(m, "None")) "none" else m
                smoothing_temp <- list(smooth = c(to_method(smoothing_params$signal_method), to_method(smoothing_params$deriv_method)))
                if (isTRUE(smoothing_params$is_auto)) {
                    smoothing_temp$ma_pts <- c("auto", smoothing_params$ma_pts)
                    smoothing_temp$ma_passes <- c("auto", smoothing_params$ma_passes)
                } else {
                    smoothing_temp$ma_pts <- rep(smoothing_params$ma_pts, 2)
                    smoothing_temp$ma_passes <- rep(smoothing_params$ma_passes, 3)
                }


                params <- list(
                    chrom = source_data,
                    vars = c(names(source_data)[1], names(source_data)[2]),
                    sens = mp$sens,
                    amp_thres = mp$amp_thres,
                    ampfrac = mp$ampfrac,
                    det_bunch = mp$det_bunch,
                    der_thres = mp$der_thres,
                    apex_pars = c(input$apex_pars_liftoff, input$apex_pars_touchdown), # in %, as chrom_detect() expects
                    rej = mp$rej,
                    mpts = c(input$mpts_signal, input$mpts_deriv),
                    crosspts = c(input$crosspts_signal, input$crosspts_deriv),
                    fchrom = fast_chrom,
                    trange = range(source_data[, 1]),
                    pnms = NA,
                    asprat = 0.71,
                    rej_logic = mp$rej_logic,
                    zscore_pars = mp$zscore_pars,
                    plot_corr = TRUE,
                    plotset = "make",
                    sn_win = if (isTRUE(is.finite(input$sn_win) && input$sn_win > 0)) input$sn_win else 5,
                    blank = if (!is.null(blank_state())) blank_state()$data else NULL,
                    npeaks = mp$npeaks  # NA in Manual mode (also part of the key of the filter guide ranges below)
                )
                if (target_run) {
                    params$npeaks_by <- mp$npeaks_by
                    params$tp_escalate <- mp$tp_escalate
                    params$pnms <- NULL  # (no peak names: their number would have to equal the target)
                }

                params$smooth <- smoothing_temp$smooth
                params$ma_pts <- smoothing_temp$ma_pts
                params$ma_passes <- smoothing_temp$ma_passes

                if (bline_method != "None") {
                    params$bline_method <- bline_method
                    params$bline_pars <- bline_pars
                }
                params$rm_neg <- rm_neg

                # A long chromatogram takes a while: say so in the progress box
                n_pts <- nrow(source_data)
                detail <- if (n_pts > 50000) {
                    sprintf(i18n_r()$t("Detecting peaks in %s data points. This long chromatogram can take a minute or more; please wait."),
                            format(n_pts, big.mark = ","))
                } else i18n_r()$t("Detecting peaks...")
                if (target_run) detail <- paste(detail, i18n_r()$t("(up to 2 runs if fewer peaks than the target are found)"))
                incProgress(0.3, detail = detail)


                tryCatch(
                    {
                        # browser()
                        #print(params)

                        all_outputs <- chrom_detect_call(params)

                        incProgress(0.9, detail = i18n_r()$t("Processing results..."))


                        # Check if the output structure is as expected (list with 'results' and 'plots')
                        if (!is.null(all_outputs) &&
                            is.list(all_outputs) &&
                            "results" %in% names(all_outputs) &&
                            "plots" %in% names(all_outputs) &&
                            is.list(all_outputs$results) &&
                            is.list(all_outputs$plots)) {
                            incProgress(1, detail = i18n_r()$t("Done."))
                            # Peaks found but removed (no start or end): say so, not only in the information text
                            n_rm <- regmatches(all_outputs$results$information,
                                               regexpr("(?<=Peaks removed because their start or end could not be found: )[0-9]+",
                                                       all_outputs$results$information, perl = TRUE))
                            if (length(n_rm) == 1) {
                                showNotification(sprintf(i18n_r()$t("Peaks removed because their start or end could not be found: %s. Their retention times are listed in the peak detection information."), n_rm),
                                                 type = "warning", duration = 8)
                            }
                            # Target mode: fewer peaks than the target, or a kept and
                            # a removed candidate of similar size
                            if (target_run) {
                                for (msg in target_run_warnings(all_outputs$results$information,
                                                                NROW(all_outputs$results$Peak_Extents), params$npeaks,
                                                                tr = function(x) i18n_r()$t(x))) {
                                    showNotification(msg, type = "warning", duration = 10)
                                }
                            }
                            sync$peak_detection$completed <- TRUE
                            # Guide ranges of the peak filters: kept from a run
                            # without filters, for later runs with the same settings
                            # (not from a Target run: it keeps only the largest peaks)
                            key <- params[setdiff(names(params), c("rej", "rej_logic"))]
                            last_detect_key(key)
                            if (!target_run && all(is.na(mp$rej))) unfiltered_ranges(list(key = key, upstream = upstream_state(),
                                                                                         ranges = peak_filter_ranges(all_outputs)))
                            all_outputs # Return the entire list of outputs
                        } else {
                            showNotification(i18n_r()$t("Peak detection returned unexpected results structure."), type = "error")
                            incProgress(1, detail = i18n_r()$t("Error."))
                            return(NULL)
                        }
                    },
                    error = function(e) {
                        # Data that do not allow detection give a plain-language
                        # message (class 'lcqc_detect_error'), shown as it is,
                        # translated; anything else is an unexpected error.
                        showNotification(lcqc_error_text(e, tr = function(x) suppressWarnings(i18n_r()$t(x))),
                                         type = "error", duration = if (inherits(e, "lcqc_detect_error")) 15 else 5)
                        cat(i18n_r()$t("Error details:\n"))
                        cat(i18n_r()$t("Message:"), e$message, "\n")
                        cat(i18n_r()$t("Call:"), deparse(e$call), "\n")
                        traceback()
                        incProgress(1, detail = i18n_r()$t("Error."))
                        return(NULL)
                    }
                )
            }) # End of withProgress
        })

        # Store the results in sync (publishing, design/peak_editor_spec.md 5.5). The published result is the
        # unedited detection (a new detection, an analysis opened) or, after Apply in the peak editor,
        # lcqc_peak_edit() of it; tabs 5-9 use the published result. publish() is the only writer of
        # sync$peak_detection$outputs in this tab. Peak detection counts as done only while it has a result:
        # a run that stopped with an error leaves none, so the later tabs are not offered with an earlier
        # run's state. A result cleared from outside (tabs 1-3: NULL) is never published again here.
        current_base <- reactiveVal(NULL)    # the unedited result behind the published one (NULL: none, or not available)
        pending_edits <- reactiveVal(NULL)   # an edit log set aside (5.7), offered again at the next detection; NULL when none
        pe_flags <- reactiveValues(mismatch = FALSE)  # the restore check (3.4 step 2) found other peaks: Apply again
        # (not reactive: pub_log/chrom = the edit log of the published result and the chromatogram it was made from;
        # pend_chrom = the chromatogram of the pending edits; review = the log to re-apply to the next detection, decided =
        # the re-detection dialog was answered (5.7); unedited = the base of an analysis being opened; self_null = this tab
        # published NULL itself; renum = the count of the peak-number maps of Apply; review_open = the editor is open on the edits
        # re-applied to a new detection, whose Apply completes that detection: see pe_on_apply())
        pe_mem <- new.env(parent = emptyenv())
        pe_mem$renum <- 0L
        pe_tr <- function(x) as.character(i18n_r()$t(x))
        pe_note <- function(text, type = "message", duration = if (identical(type, "message")) 5 else 10)
          showNotification(text, type = type, duration = duration)
        # (renumber, after Apply: element k = the new number of the published peak k, NA when it is gone; excluded = the
        # exclusions that Apply sets, in the new numbers, so that tabs 8 and 9 can tell them from a change made in Manual Peak
        # Filtering; excluded_before = the exclusions before Apply, in the old numbers: the peaks a report selection "all" named)
        publish <- function(out, renumber = NULL, excluded = NULL, excluded_before = NULL) {
          pe_mem$review_open <- FALSE
          if (!is.null(renumber)) {
            pe_mem$renum <- pe_mem$renum + 1L
            session$userData$lcqc_pe_renumber <- list(seq = pe_mem$renum, map = renumber,
                                                      excluded = sort(unique(as.integer(excluded))),
                                                      excluded_before = sort(unique(as.integer(excluded_before))))
          } else session$userData$lcqc_pe_renumber <- NULL
          pe_mem$pub_log <- pe_t4_log(out)
          pe_mem$pub_text <- if (pe_t4_n(pe_mem$pub_log)) tryCatch(lcqc_peak_edit_text(out), error = function(e) character(0)) else character(0)
          pe_mem$chrom <- isolate(sync$infile$chromatogram)
          pe_mem$self_null <- is.null(out)
          sync$peak_detection$outputs <- out
          if (is.null(out)) sync$peak_detection$completed <- FALSE
        }
        set_pending <- function(lg) {
          pending_edits(if (pe_t4_n(lg)) lcqc_peak_edits(lg) else NULL)
          pe_mem$pend_chrom <- isolate(sync$infile$chromatogram)
        }
        # (for the saved state: reads and sets like a reactiveVal; a restored log belongs to the restored chromatogram)
        pending_state <- function(x) if (missing(x)) pending_edits() else set_pending(x)
        # The edits kept for the next detection, with a notice: 'lines' NULL (the detection stopped, or was started
        # elsewhere) or the edits in words (the result was cleared by tabs 2-3: the notice names them)
        keep_pending <- function(lg, lines = NULL) {
          set_pending(lg)
          n <- pe_t4_n(lg)
          if (!n) return(invisible())
          txt <- if (is.null(lines)) {
            sprintf(pe_tr("The manual peak edits (%s) are kept and offered again at the next detection."), n)
          } else {
            paste(c(sprintf(pe_tr("The peak detection result was cleared; its manual peak edits (%s) are kept and offered again at the next detection:"), n),
                    paste(pe_info_lines(lines), collapse = " ")), collapse = " ")
          }
          pe_note(txt, "warning")
        }
        # The edit lines (English, R/peak_edit.R) in the app language, by the information translator when it is there
        pe_info_lines <- function(lines) {
          if (!length(lines) || !exists("translate_info_line", mode = "function")) return(as.character(lines))
          vapply(as.character(lines), function(l) tryCatch(as.character(translate_info_line(l, i18n_r()))[1], error = function(e) l), "", USE.NAMES = FALSE)
        }

        observeEvent(peak_detection_outputs(), {
            new <- peak_detection_outputs()
            if (lcqc_restoring()) {
                # An analysis being opened (3.4 step 1): the saved (published) result as it is; its base is the saved
                # unedited result when the published one holds edits (NULL: "edited, base not available"), else itself
                unedited <- pe_mem$unedited
                pe_mem$unedited <- NULL
                current_base(if (!is.null(new$results$Peak_Edits)) unedited else if (!is.null(unedited)) unedited else new)
                pe_flags$mismatch <- FALSE
                publish(new)
                return()
            }
            # A new detection (or one that failed): the unedited result is published first; edits of the result before it
            # are re-applied for review (the answer of the re-detection dialog), or kept for the next detection when no
            # answer was given (a detection started elsewhere)
            review <- pe_mem$review
            decided <- isTRUE(pe_mem$decided)
            pe_mem$review <- NULL
            pe_mem$decided <- FALSE
            old <- pe_t4_log(isolate(sync$peak_detection$outputs))
            held <- if (pe_t4_n(review)) review else if (!decided) { if (pe_t4_n(old)) old else isolate(pending_edits()) } else NULL
            pe_flags$mismatch <- FALSE
            if (is.null(new)) {
                current_base(NULL)
                publish(NULL)
                if (pe_t4_n(held)) keep_pending(held) else if (decided) set_pending(NULL)
                return()
            }
            current_base(new)
            publish(new)
            if (pe_t4_n(review)) {
                set_pending(NULL)
                pe_review(new, review)
            } else if (pe_t4_n(held)) {
                keep_pending(held)
            } else set_pending(NULL)
        }, ignoreNULL = FALSE)

        # =====================================================================
        # Manual Peak Filtering - allows users to exclude peaks post-detection
        # =====================================================================

        # Reactive value to store excluded peak indices (by peak ID)
        excluded_peaks <- reactiveVal(integer(0))
        # (an analysis keeps the PUBLISHED result, the one tabs 5-9 used, under peak_detect.outputs; the unedited result
        # behind it under peak_detect.unedited, only when the published result holds edits: 3.4)
        peak_detect_rst$register(function() sync$peak_detection$outputs)
        lcqc_state_register("peak_detect.unedited",
                            get = function() if (!is.null(isolate(sync$peak_detection$outputs)$results$Peak_Edits)) isolate(current_base()) else NULL,
                            set = function(v) pe_mem$unedited <- v)
        lcqc_state_vals("peak_detect.state", list(excluded_peaks = excluded_peaks, unfiltered_ranges = unfiltered_ranges,
                                                  last_detect_key = last_detect_key, pending_edits = pending_state))

        # Reset excluded peaks when new peak detection is run
        observeEvent(peak_detect_trigger(), {
          excluded_peaks(integer(0))
        })
        # ... and when the result is cleared (another chromatogram in tab 1)
        observeEvent(sync$peak_detection$outputs, {
          if (is.null(sync$peak_detection$outputs) && length(excluded_peaks())) excluded_peaks(integer(0))
        }, ignoreNULL = FALSE, ignoreInit = TRUE)

        # =====================================================================
        # Manual peak edits (design/peak_editor_spec.md 3.4, 5.1, 5.5, 5.7, 5.8)
        # =====================================================================

        # The result cleared from outside (tab 1: another chromatogram; tabs 2-3: a new baseline or smoothing): it is
        # never published again. Its edits are kept for the next detection of the same chromatogram (with a notice
        # naming them), and dropped with it for another chromatogram.
        observeEvent(sync$peak_detection$outputs, {
          if (!is.null(sync$peak_detection$outputs) || lcqc_restoring() || isTRUE(pe_mem$self_null)) return()
          lg <- pe_mem$pub_log
          lines <- pe_mem$pub_text
          pe_mem$pub_log <- NULL
          pe_mem$pub_text <- NULL
          same <- !is.null(pe_mem$chrom) && identical(isolate(sync$infile$chromatogram), pe_mem$chrom)
          current_base(NULL)
          pe_flags$mismatch <- FALSE
          # (inside Run all steps the edits were taken at its start: pe_run_start())
          if (!same || isTRUE(pe_mem$chain)) { set_pending(NULL); return() }
          if (pe_t4_n(lg)) keep_pending(lg, if (length(lines)) lines else character(0))
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        # Edits set aside go with their chromatogram: another one in tab 1 clears them (as the exclusions)
        observeEvent(sync$infile$chromatogram, {
          if (lcqc_restoring() || is.null(isolate(pending_edits()))) return()
          if (!identical(sync$infile$chromatogram, pe_mem$pend_chrom)) set_pending(NULL)
        }, ignoreNULL = FALSE, ignoreInit = TRUE)

        # The number of edits a new detection would replace: those of the published result, else those set aside
        pe_held_log <- function() {
          lg <- pe_t4_log(isolate(sync$peak_detection$outputs))
          if (pe_t4_n(lg)) lg else isolate(pending_edits())
        }
        # Detect (also "Detect again" in the editor): with edits, the re-detection dialog first (5.7)
        pe_request_detection <- function() {
          # (inside Run all steps the dialog never opens: its confirmation asked keep or discard, 5.7)
          n <- if (isTRUE(pe_mem$chain)) 0L else pe_t4_n(pe_held_log())
          if (!n) {
            pe_mem$review <- NULL
            pe_mem$decided <- TRUE
            peak_detect_trigger(isolate(peak_detect_trigger()) + 1)
            return(invisible())
          }
          showModal(modalDialog(
            title = pe_tr("Detect peaks again"),
            tags$p(sprintf(pe_tr("This chromatogram has manual peak edits (%s). A new detection replaces the peaks they were made on."), n)),
            tags$p(class = "text-muted", pe_tr("Detect and review the edits: the edits are applied to the new peaks where they still fit, and the peak editor opens so that you can check them; nothing changes until you press Apply.")),
            footer = tagList(
              actionButton(ns("pe_redetect_review"), pe_tr("Detect and review the edits"), class = "btn-primary"),
              actionButton(ns("pe_redetect_discard"), pe_tr("Detect and discard the edits")),
              modalButton(pe_tr("Cancel"))),
            easyClose = FALSE))
        }
        observeEvent(input$pe_redetect_review, {
          removeModal()
          pe_mem$review <- pe_held_log()
          pe_mem$decided <- TRUE
          peak_detect_trigger(isolate(peak_detect_trigger()) + 1)
        })
        observeEvent(input$pe_redetect_discard, {
          removeModal()
          pe_mem$review <- NULL
          pe_mem$decided <- TRUE
          set_pending(NULL)
          peak_detect_trigger(isolate(peak_detect_trigger()) + 1)
        })

        # The peak editor (utils/peak_editor.R; created once; absent where that file is not loaded)
        pe_mod <- NULL
        pe_db_connected <- function() {
          db <- session$userData$lcqc_db
          is.function(db) && !is.null(db())
        }
        # Apply in the editor (5.5): lcqc_peak_edit() of the unedited result is published (a log with no rows: the
        # unedited result itself); the exclusions follow their peaks (an excluded peak deleted or merged away drops out,
        # with a notice) and the peaks the editor chose to exclude are added. A refusal stops here: the editor stays open
        # with its message and nothing is published.
        # The Apply of a review (5.7: the edits re-applied to a new detection) completes that detection: tabs 8 and 9 had the
        # unedited new detection as a new detection (their fields refilled or kept by number, as after any detection), so the
        # edited result is published as the same new detection, without a peak-number map. (A map from the unedited detection
        # would move their numbers, which still name the peaks of the result before the detection, onto other peaks.)
        pe_on_apply <- function(log, exclude = integer(0)) {
          base <- isolate(current_base())
          if (is.null(base)) { pe_note(pe_tr("There is no peak detection result to edit."), "warning"); return(FALSE) }
          old <- isolate(sync$peak_detection$outputs)
          res <- if (pe_t4_n(log)) lcqc_peak_edit(base, log) else base
          n_new <- NROW(res$results$Peak_Extents)
          n_old <- NROW(old$results$Peak_Extents)
          ren <- if (n_old) lcqc_peak_renumber(seq_len(n_old), old, to = res) else integer(0)
          ex_old <- as.integer(isolate(excluded_peaks()))
          ex_old <- ex_old[!is.na(ex_old) & ex_old >= 1 & ex_old <= length(ren)]
          ex_map <- ren[ex_old]
          gone <- sum(is.na(ex_map))
          ex_new <- sort(unique(as.integer(c(ex_map[!is.na(ex_map)], exclude))))
          ex_new <- ex_new[!is.na(ex_new) & ex_new >= 1 & ex_new <= n_new]
          if (n_new > 0 && length(ex_new) >= n_new) {
            pe_note(pe_tr("Cannot exclude all peaks. At least one peak must remain for downstream analysis."), "error")
            return(FALSE)
          }
          review <- isTRUE(pe_mem$review_open)
          if (review) publish(res) else publish(res, ren, excluded = ex_new, excluded_before = ex_old)
          excluded_peaks(ex_new)
          set_pending(NULL)
          pe_flags$mismatch <- FALSE
          if (gone > 0) pe_note(sprintf(pe_tr("Excluded peaks that the edits deleted or merged (no longer excluded): %s."), gone), "warning")
          # (Target Peaks, 5.8: a deletion below the target is allowed, and said; only when this Apply lowered the number of peaks,
          # not when the detection itself kept fewer than the target)
          tgt <- suppressWarnings(as.integer(base$results$Target_Peaks$summary$npeaks))
          if (length(tgt) == 1 && !is.na(tgt) && n_new < tgt && n_new < n_old)
            pe_note(sprintf(pe_tr("Number of peaks now: %s; the target was %s."), n_new, tgt), "warning")
          # (5.5 "After Apply": the later steps were cleared; Phase 3's Run all steps redoes them from tab 5)
          if (is.function(session$userData$lcqc_run_all_steps))
            pe_note(tags$div(tags$p(pe_tr("Integration and the later steps were cleared: they use the edited peaks once they are run again.")),
                             actionButton(ns("lcqc_pe-recompute"), pe_tr("Recompute integration and the later steps now"),
                                          icon = icon("forward"), class = "btn-sm btn-primary")), "message", duration = 15)
          TRUE
        }
        observeEvent(input[["lcqc_pe-recompute"]], {
          f <- session$userData$lcqc_run_all_steps
          if (is.function(f)) f(from = "integ")
        }, ignoreInit = TRUE)

        # Phase 3 Run all steps (5.7; utils/db_engine_run.R). run_start(): the edits of the published result (else those set
        # aside) are taken by the chain, which then detects without the re-detection dialog; replay(log): after the chain's
        # detection, the log applied exactly (as Apply does) and published as the new detection, TRUE; when a row does not
        # fit, the editor opens for review (as "Detect and review the edits") and FALSE; run_end(log): the chain is over, a
        # log it did not use is kept for the next detection.
        pe_run_start <- function() {
          lg <- pe_held_log()
          pe_mem$chain <- TRUE
          set_pending(NULL)
          if (pe_t4_n(lg)) lcqc_peak_edits(lg) else NULL
        }
        pe_run_replay <- function(log) {
          base <- isolate(current_base())
          if (!pe_t4_n(log) || is.null(base)) return(TRUE)
          res <- tryCatch(lcqc_peak_edit(base, log), error = function(e) e)
          if (!inherits(res, "condition")) {
            publish(res)
            set_pending(NULL)
            return(TRUE)
          }
          pe_review(base, log)
          FALSE
        }
        pe_run_end <- function(log = NULL) {
          pe_mem$chain <- FALSE
          if (pe_t4_n(log)) keep_pending(log)
          invisible()
        }
        if (exists(".pe_server", mode = "function")) {
          pe_mod <- .pe_server("lcqc_pe", base = current_base,
                               applied_log = reactive(pe_t4_log(sync$peak_detection$outputs)),
                               integ_args = reactive(lcqc_integ_args(main_input, config, ns = "integration-")),
                               excluded = excluded_peaks,
                               published = reactive(sync$peak_detection$outputs),
                               i18n = i18n,
                               lang = reactive({ l <- tryCatch(main_input$selected_language, error = function(e) NULL); if (is.null(l)) "en" else l }),
                               on_apply = pe_on_apply,
                               # (a review left without applying: the new detection stays unedited, as published)
                               on_cancel = function() pe_mem$review_open <- FALSE,
                               on_redetect = function() {
                                 if (isTRUE(isolate(peak_detect_inputs_valid()))) pe_request_detection()
                                 else pe_note(pe_tr("Cannot apply peak detection: one or more parameters are out of range."), "error")
                               },
                               read_only = reactive(is.null(current_base())),
                               reason_required = reactive(pe_db_connected()),
                               # (PE4: the windows of a linked Phase 3 method, set by the database link)
                               method_windows = function(det) {
                                 f <- session$userData$lcqc_pe_method_windows
                                 if (is.function(f)) f(det) else NULL
                               },
                               tr_info = pe_info_lines,
                               notify = pe_note,
                               # (the database login, DOMAIN\user, written into the rows: the four-eyes rule compares it)
                               login = function() tryCatch(lcqc::lcqc_db_actor()$login, error = function(e) NULL),
                               file_name = reactive({
                                 fn <- sync$status_bar$file_name
                                 if (is.null(fn) || identical(fn, "-") || identical(fn, pe_tr("-"))) NULL else fn
                               }))
        }
        # Re-detection with "review" (5.7): the edits re-applied to the new detection where they still fit (matched by
        # their extent); the editor opens with them as unapplied changes (nothing counts until Apply). The rows that do not
        # fit any more are listed in a notice.
        pe_review <- function(new, log) {
          r <- tryCatch(lcqc_peak_edit(new, log, match = "extent", on_fail = "skip", plot = FALSE), error = function(e) e)
          if (inherits(r, "condition")) {
            pe_note(paste(pe_tr("The manual peak edits could not be applied to the new detection:"), conditionMessage(r)), "warning")
            return(invisible(FALSE))
          }
          rr <- r$results
          ap <- if (is.list(rr$Peak_Edits)) rr$Peak_Edits$log else NULL
          sk <- if (is.list(rr$Peak_Edits)) rr$Peak_Edits$skipped else attr(r, "peak_edit_skipped")
          lang <- tryCatch(main_input$selected_language, error = function(e) NULL)
          if (NROW(sk)) {
            pe_note(tags$div(tags$p(sprintf(pe_tr("Manual peak edits that do not fit the new detection and were left out: %s of %s."), NROW(sk), pe_t4_n(log))),
                             tags$ul(lapply(pe_t4_skip_text(sk, pe_tr, if (is.null(lang)) "en" else lang), tags$li))), "warning", duration = NULL)
          }
          if (!NROW(ap)) {
            pe_note(sprintf(pe_tr("None of the manual peak edits (%s) fit the new detection: it is used without them."), pe_t4_n(log)), "warning")
            return(invisible(FALSE))
          }
          if (is.null(pe_mod)) return(invisible(FALSE))
          pe_mod$open(log = ap, unapplied = TRUE)
          pe_mem$review_open <- TRUE
          invisible(TRUE)
        }
        pe_open <- function() {
          outs <- isolate(sync$peak_detection$outputs)
          if (is.null(pe_mod)) return(invisible())
          if (is.null(outs) || !NROW(outs$results$Peak_Extents)) {
            pe_note(pe_tr("No peaks detected. Please run peak detection first."), "warning")
            return(invisible())
          }
          pe_mem$review_open <- FALSE
          # (after a restore check that found other peaks: the saved edits are offered as changes, and the published result counts
          # as one to update ('stale'), so that Apply, also after Reset, replaces it)
          if (isTRUE(isolate(pe_flags$mismatch)) && !is.null(isolate(current_base()))) pe_mod$open(log = pe_t4_log(outs), unapplied = TRUE, stale = TRUE)
          else pe_mod$open()
        }
        observeEvent(input$open_peak_editor, pe_open())
        observeEvent(input[["lcqc_pe-open"]], pe_open())   # (the badge)
        observe({
          shinyjs::toggleState("open_peak_editor", condition = !is.null(pe_mod) && NROW(sync$peak_detection$outputs$results$Peak_Extents) > 0)
        })
        # The badge beside the exclusions: "Edited by hand: N peaks" (opens the editor), or the edits kept for the next
        # detection
        output$edited_peaks_badge <- renderUI({
          outs <- sync$peak_detection$outputs
          style <- "font-size: 13px; padding: 5px 10px; white-space: nowrap; vertical-align: middle; line-height: 1.4;"
          if (!is.null(outs$results$Peak_Edits)) {
            n <- lcqc_peak_edit_summary(outs)$n_peaks
            js <- sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("lcqc_pe-open"))
            bad <- isTRUE(pe_flags$mismatch)
            return(tags$span(class = paste("badge lcqc-pe-badge", if (bad) "badge-danger" else "badge-info"), style = paste(style, "cursor: pointer;"),
                             role = "button", tabindex = "0", onclick = js, onkeydown = paste0("if (event.key === 'Enter') ", js),
                             title = pe_tr(if (bad) "The manual edits give slightly different peaks in this LCQC version. Open the editor and press Apply to update the analysis." else "Edit peaks…"),
                             icon(if (bad) "triangle-exclamation" else "pen"), " ",
                             sprintf(pe_tr("Peaks edited by hand: %s"), n)))
          }
          p <- pending_edits()
          if (pe_t4_n(p)) return(tags$span(class = "badge badge-secondary lcqc-pe-badge", style = style,
                                            sprintf(pe_tr("Manual peak edits kept for the next detection: %s"), pe_t4_n(p))))
          NULL
        })

        # The restore check (3.4 step 2), once the analysis is open: the saved edits replayed on the saved unedited result
        # by this LCQC version. When they give other peaks, the saved result stays, a notice says so and the database Save
        # is refused until the edits are applied again, the peaks detected again or the edits reset.
        pe_restore_check <- function() {
          pub <- isolate(sync$peak_detection$outputs)
          if (is.null(pub$results$Peak_Edits)) return(NULL)
          base <- isolate(current_base())
          if (is.null(base)) return(pe_tr("This analysis holds manual peak edits without the unedited detection result (it was saved again by an earlier LCQC version): the peak editor shows them read-only; detect the peaks again to edit them."))
          if (pe_t4_replays(base, pub)) return(NULL)
          pe_flags$mismatch <- TRUE
          pe_tr("The manual edits give slightly different peaks in this LCQC version. Open the editor and press Apply to update the analysis.")
        }
        if (exists("lcqc_after_restore", mode = "function")) lcqc_after_restore("peak_detect.edits", pe_restore_check)

        # For the other parts of the app (the database Save dialog, Phase 3 "Run all steps", the peak-number fields of
        # tabs 8 and 9): the applied edits, those kept for the next detection, the unedited result, the restore check
        # and the actions. (session$userData$lcqc_pe_renumber: the old -> new peak numbers of the last Apply.)
        session$userData$lcqc_pe <- list(
          log = reactive(pe_t4_log(sync$peak_detection$outputs)),
          pending = reactive(pending_edits()),
          base = reactive(current_base()),
          mismatch = reactive(isTRUE(pe_flags$mismatch)),
          # (the reason the database Save is refused, NULL when it is not)
          save_block = reactive(if (isTRUE(pe_flags$mismatch)) "The manual edits give slightly different peaks in this LCQC version. Open the editor and press Apply to update the analysis." else NULL),
          request_detection = pe_request_detection,
          open = pe_open,
          review = function(new, log) pe_review(new, log),
          apply = pe_on_apply,
          # (Phase 3 Run all steps; whether the editor is open on edits re-applied to a new detection)
          run_start = pe_run_start,
          replay = pe_run_replay,
          run_end = pe_run_end,
          review_open = function() isTRUE(pe_mem$review_open))

        # Badge showing number of excluded peaks (compact, inline display)
        output$excluded_peaks_badge <- renderUI({
          n_excluded <- length(excluded_peaks())
          outs <- sync$peak_detection$outputs
          n_total <- if (!is.null(outs) && !is.null(outs$results$Peak_Extents)) {
            nrow(outs$results$Peak_Extents)
          } else 0

          badge_style <- "font-size: 13px; padding: 5px 10px; white-space: nowrap; vertical-align: middle; line-height: 1.4;"

          if (n_total == 0) {
            # Red badge when no peaks detected
            span(class = "badge badge-danger", style = badge_style,
                 i18n_r()$t("No peaks detected"))
          } else if (n_excluded == 0) {
            # Green badge when all peaks included
            span(class = "badge badge-success", style = badge_style,
                 sprintf(i18n_r()$t("All %d peaks included"), n_total))
          } else {
            # Warning (yellow/orange) badge when some peaks excluded
            span(class = "badge badge-warning", style = badge_style,
                 sprintf(i18n_r()$t("%d of %d peaks excluded"), n_excluded, n_total))
          }
        })

        # Open the manual peak filtering modal
        observeEvent(input$open_peak_filter_modal, {
          outs <- sync$peak_detection$outputs
          if (is.null(outs) || is.null(outs$results$Peak_Extents) || nrow(outs$results$Peak_Extents) == 0) {
            showNotification(i18n_r()$t("No peaks detected. Please run peak detection first."),
                             type = "warning")
            return()
          }

          pe <- outs$results$Peak_Extents
          max_peaks <- nrow(pe)

          # RT range for filtering
          rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax
          rt_min <- floor(min(rt_col, na.rm = TRUE) * 100) / 100
          rt_max <- ceiling(max(rt_col, na.rm = TRUE) * 100) / 100

          # Available peak types (only show those present in data)
          available_types <- unique(pe$ptype)
          type_labels <- c(B = "B", F = "F", S = "S", R = "R")
          type_tooltips <- c(
            B = i18n_r()$t("Baseline-resolved peak"),
            F = i18n_r()$t("Fused peak"),
            S = i18n_r()$t("Shoulder peak"),
            R = i18n_r()$t("Round peak")
          )

          # Build the new vertical layout modal
          modal_body <- div(
            # Top toolbar row - single line, no wrapping
            div(
              class = "pf-toolbar",
              style = "display: flex; align-items: center; gap: 12px; padding: 12px; background: #f8f9fa; border-radius: 4px; margin-bottom: 15px; white-space: nowrap; overflow-x: auto;",

              # Action buttons section (all btn-secondary style, normal size)
              div(
                style = "display: flex; align-items: center; gap: 8px;",
                tags$button(
                  type = "button", class = "btn btn-secondary",
                  onclick = "window.lcqcPfSetAll(true);",
                  icon("check-square"), HTML("&nbsp;"), i18n_r()$t("Select All")
                ),
                tags$button(
                  type = "button", class = "btn btn-secondary",
                  onclick = "window.lcqcPfSetAll(false);",
                  icon("square"), HTML("&nbsp;"), i18n_r()$t("Deselect All")
                ),
                tags$button(
                  type = "button", class = "btn btn-secondary",
                  onclick = "window.lcqcPfSetAll(true);",
                  icon("refresh"), HTML("&nbsp;"), i18n_r()$t("Reset")
                )
              ),

              # Vertical separator
              div(style = "width: 1px; height: 36px; background: #dee2e6; flex-shrink: 0;"),

              # Exclude by Type section (checkboxes with tooltips, better alignment)
              div(
                style = "display: flex; align-items: center; gap: 12px;",
                tags$label(i18n_r()$t("Exclude Type:"), style = "font-weight: 600; margin: 0; font-size: 14px;"),
                lapply(c("B", "F", "S", "R"), function(t) {
                  if (t %in% available_types) {
                    tags$label(
                      style = "display: inline-flex; align-items: center; gap: 4px; margin: 0; cursor: pointer; font-size: 14px; line-height: 1;",
                      title = type_tooltips[t],
                      tags$input(
                        type = "checkbox", class = "pf-type-checkbox",
                        id = paste0("pf_type_", t), `data-type` = t,
                        style = "width: 16px; height: 16px; margin: 0; cursor: pointer;"
                      ),
                      tags$span(type_labels[t], style = "vertical-align: middle;")
                    )
                  }
                }),
                tags$button(
                  type = "button", class = "btn btn-danger",
                  onclick = "window.lcqcPfExcludeTypes();",
                  title = i18n_r()$t("Exclude peaks of selected types"),
                  icon("ban"), HTML("&nbsp;"), i18n_r()$t("Exclude")
                )
              ),

              # Vertical separator
              div(style = "width: 1px; height: 36px; background: #dee2e6; flex-shrink: 0;"),

              # Include by RT Range section (INCLUSIVE - keeps peaks within range)
              div(
                style = "display: flex; align-items: center; gap: 8px;",
                tags$label(i18n_r()$t("Keep RT:"), style = "font-weight: 600; margin: 0; font-size: 14px;"),
                tags$input(
                  type = "number", id = ns("pf_rt_lower"), class = "form-control",
                  value = rt_min, min = rt_min, max = rt_max, step = 0.01,
                  style = "width: 80px; height: 34px;"
                ),
                span("-", style = "font-weight: bold; font-size: 16px;"),
                tags$input(
                  type = "number", id = ns("pf_rt_upper"), class = "form-control",
                  value = rt_max, min = rt_min, max = rt_max, step = 0.01,
                  style = "width: 80px; height: 34px;"
                ),
                tags$button(
                  type = "button", class = "btn btn-success",
                  onclick = sprintf("window.lcqcPfIncludeRtRange('%s', '%s');", ns("pf_rt_lower"), ns("pf_rt_upper")),
                  title = i18n_r()$t("Keep only peaks within this RT range"),
                  icon("check"), HTML("&nbsp;"), i18n_r()$t("Apply")
                )
              ),

              # Vertical separator
              div(style = "width: 1px; height: 36px; background: #dee2e6; flex-shrink: 0;"),

              # Show/hide peak labels toggle (longer label)
              tags$label(
                style = "display: inline-flex; align-items: center; gap: 6px; margin: 0; cursor: pointer; font-size: 14px; line-height: 1;",
                title = i18n_r()$t("Show or hide peak ID labels on the chromatogram"),
                tags$input(
                  type = "checkbox", id = ns("pf_show_labels"), checked = "checked",
                  style = "width: 16px; height: 16px; margin: 0; cursor: pointer;",
                  onchange = sprintf("Shiny.setInputValue('%s', this.checked, {priority: 'event'});", ns("pf_show_labels"))
                ),
                tags$span(i18n_r()$t("Show Peak IDs"), style = "vertical-align: middle; font-weight: 600;")
              )
            ),

            # Status badge row (larger, green background)
            div(
              style = "margin-bottom: 15px;",
              uiOutput(ns("pf_status_badge"))
            ),

            # Peak table (full width)
            div(
              style = "margin-bottom: 15px;",
              DT::dataTableOutput(ns("pf_table"))
            ),

            # Chromatogram (full width, below table)
            div(
              plotly::plotlyOutput(ns("pf_chromatogram"), height = "350px")
            )
          )

          # Modal styles - wider modal
          modal_styles <- tags$style(HTML("
            .modal-dialog.modal-lg { max-width: 1300px; width: 98%; }
            .pf-toolbar .btn { min-width: auto; }
            .pf-toolbar .form-control-sm { padding: 0.2rem 0.4rem; }
          "))

          # JS bridge for checkbox handling and actions
          js_bridge <- shiny::HTML(sprintf("
            (function() {
              var nsPrefix = '%s';

              function gatherExcluded() {
                var boxes = document.querySelectorAll('.modal .pf-include-checkbox');
                var excluded = [];
                var totalChecked = 0;
                boxes.forEach(function(b) {
                  if (!b.checked) {
                    excluded.push(parseInt(b.getAttribute('data-peak'), 10));
                  } else {
                    totalChecked++;
                  }
                });
                Shiny.setInputValue(nsPrefix + 'pf_excluded_csv', excluded.join(','), {priority: 'event'});

                // Disable Apply button if all peaks are excluded
                var applyBtn = document.querySelector('.modal button[id$=\"pf_apply\"]');
                if (applyBtn) {
                  if (totalChecked === 0 && boxes.length > 0) {
                    applyBtn.disabled = true;
                    applyBtn.classList.add('disabled');
                    applyBtn.style.opacity = '0.5';
                    applyBtn.style.cursor = 'not-allowed';
                  } else {
                    applyBtn.disabled = false;
                    applyBtn.classList.remove('disabled');
                    applyBtn.style.opacity = '';
                    applyBtn.style.cursor = '';
                  }
                }
              }

              // Listen for checkbox changes
              document.addEventListener('change', function(e) {
                if (e.target && e.target.classList && e.target.classList.contains('pf-include-checkbox')) {
                  gatherExcluded();
                }
              });

              // Initial gather after table renders
              [100, 300, 700, 1500].forEach(function(t) {
                setTimeout(gatherExcluded, t);
              });

              // Select All / Deselect All
              window.lcqcPfSetAll = function(checked) {
                var boxes = document.querySelectorAll('.modal .pf-include-checkbox');
                boxes.forEach(function(b) { b.checked = checked; });
                gatherExcluded();
              };

              // Exclude by Type - unchecks peaks of selected types
              window.lcqcPfExcludeTypes = function() {
                var typeBoxes = document.querySelectorAll('.modal .pf-type-checkbox:checked');
                if (typeBoxes.length === 0) {
                  alert('%s');
                  return;
                }
                var types = [];
                typeBoxes.forEach(function(b) { types.push(b.getAttribute('data-type')); });
                Shiny.setInputValue(nsPrefix + 'pf_exclude_types', {
                  types: types.join(','),
                  ts: Date.now()
                }, {priority: 'event'});
              };

              // Include by RT Range - keeps only peaks within range, unchecks others
              window.lcqcPfIncludeRtRange = function(lowerId, upperId) {
                var lower = parseFloat(document.getElementById(lowerId).value);
                var upper = parseFloat(document.getElementById(upperId).value);
                if (isNaN(lower) || isNaN(upper) || lower >= upper) {
                  alert('%s');
                  return;
                }
                Shiny.setInputValue(nsPrefix + 'pf_include_rt_range', {
                  rt_lower: lower,
                  rt_upper: upper,
                  ts: Date.now()
                }, {priority: 'event'});
              };

              // Function to uncheck specific peaks (called from Shiny via custom message)
              window.lcqcPfUncheckPeaks = function(peakIds) {
                if (!peakIds || !Array.isArray(peakIds)) return;
                var boxes = document.querySelectorAll('.modal .pf-include-checkbox');
                boxes.forEach(function(b) {
                  var peakId = parseInt(b.getAttribute('data-peak'), 10);
                  if (peakIds.indexOf(peakId) >= 0) {
                    b.checked = false;
                  }
                });
                gatherExcluded();
              };

              // Function to check specific peaks (for RT range inclusion)
              window.lcqcPfCheckOnlyPeaks = function(peakIds) {
                if (!peakIds || !Array.isArray(peakIds)) return;
                if (peakIds.length === 0) {
                  alert('%s');
                  return;
                }
                var boxes = document.querySelectorAll('.modal .pf-include-checkbox');
                boxes.forEach(function(b) {
                  var peakId = parseInt(b.getAttribute('data-peak'), 10);
                  b.checked = peakIds.indexOf(peakId) >= 0;
                });
                gatherExcluded();
              };
            })();
          ", ns(""),
             i18n_r()$t("Please select at least one peak type"),
             i18n_r()$t("Invalid RT range"),
             i18n_r()$t("No peaks in the specified RT range")))

          showModal(modalDialog(
            title = i18n_r()$t("Manual Peak Filtering"),
            size = "l",
            modal_styles,
            # (the difference from deleting a peak in the peak editor, design/peak_editor_spec.md 5.1)
            tags$p(class = "pf-pe-note", style = "font-size: 12px; color: #555; margin-bottom: 8px;",
                   i18n_r()$t("Exclude keeps the integration and leaves a peak out of the results; Delete (Edit peaks…) removes the peak, and its range becomes baseline or part of a neighbour.")),
            modal_body,
            tags$script(js_bridge),
            footer = tagList(
              modalButton(i18n_r()$t("Cancel")),
              actionButton(ns("pf_apply"), i18n_r()$t("Apply"), class = "btn-primary")
            )
          ))
        })

        # Render the peak filter table inside the modal
        output$pf_table <- DT::renderDataTable({
          outs <- sync$peak_detection$outputs
          req(outs, outs$results$Peak_Extents)
          pe <- outs$results$Peak_Extents
          excluded <- excluded_peaks()
          rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax

          # Build table with checkbox column
          df <- data.frame(
            Include = vapply(seq_len(nrow(pe)), function(i) {
              checked <- if (!pe$peak[i] %in% excluded) "checked" else ""
              sprintf('<input type="checkbox" class="pf-include-checkbox" data-peak="%d" %s style="width:18px; height:18px;"/>',
                      pe$peak[i], checked)
            }, character(1)),
            Peak = pe$peak,
            RT = round(rt_col, 3),
            Type = pe$ptype,
            `S/N` = ifelse(is.finite(pe$sn_ratio), formatC(pe$sn_ratio, format = "f", digits = 1), "-"),  # dash: height not measured
            stringsAsFactors = FALSE,
            check.names = FALSE
          )

          DT::datatable(
            df,
            escape = FALSE,
            selection = "none",
            rownames = FALSE,
            options = list(
              dom = "t",
              paging = FALSE,
              ordering = TRUE,
              scrollY = "380px",
              scrollCollapse = TRUE,
              autoWidth = FALSE,
              language = tablang(),
              columnDefs = list(
                list(className = "dt-center", targets = 0, width = "60px"),  # Include
                list(className = "dt-center", targets = 1, width = "60px"),  # Peak
                list(className = "dt-right", targets = 2, width = "80px"),   # RT
                list(className = "dt-center", targets = 3, width = "60px"),  # Type
                list(className = "dt-right", targets = 4, width = "70px")    # S/N
              )
            ),
            colnames = c(i18n_r()$t("Include"), i18n_r()$t("Peak"),
                         i18n_r()$t("RT (min)"), i18n_r()$t("Type"), i18n_r()$t("S/N"))
          )
        })

        # Render status badge inside modal (color changes based on state)
        output$pf_status_badge <- renderUI({
          outs <- sync$peak_detection$outputs
          req(outs, outs$results$Peak_Extents)
          n_total <- nrow(outs$results$Peak_Extents)

          # Parse excluded from the modal's CSV input
          # Empty CSV means no peaks excluded (e.g., after Reset)
          csv <- input$pf_excluded_csv
          n_excluded <- if (is.null(csv)) {
            # Modal just opened - use persisted value
            length(excluded_peaks())
          } else if (!nzchar(csv)) {
            # Empty string means no peaks excluded
            0L
          } else {
            exc_vals <- strsplit(csv, ",", fixed = TRUE)[[1]]
            exc_vals <- exc_vals[nzchar(exc_vals)]
            length(exc_vals)
          }
          n_included <- n_total - n_excluded

          # Determine alert class and icon based on state
          if (n_included == 0) {
            # All peaks excluded - info state (prompting user to select at least one)
            alert_class <- "alert alert-info"
            alert_icon <- "info-circle"
            alert_text <- i18n_r()$t("Select at least one peak.")
          } else if (n_excluded > 0) {
            # Some peaks excluded - warning state
            alert_class <- "alert alert-warning"
            alert_icon <- "info-circle"
            alert_text <- sprintf(i18n_r()$t("%d of %d peaks included"), n_included, n_total)
          } else {
            # All peaks included - success state
            alert_class <- "alert alert-success"
            alert_icon <- "check-circle"
            alert_text <- sprintf(i18n_r()$t("%d of %d peaks included"), n_included, n_total)
          }

          div(
            class = paste(alert_class, "lcqc-status-pill"),
            style = "display: inline-flex; align-items: center; padding: 8px 16px; margin: 0; min-height: 38px; font-size: 14px; font-weight: 500;",
            icon(alert_icon, style = "font-size: 16px;"),
            HTML("&nbsp;&nbsp;"),
            alert_text
          )
        })

        # Render chromatogram inside modal
        output$pf_chromatogram <- plotly::renderPlotly({
          outs <- sync$peak_detection$outputs
          req(outs, outs$results$Peak_Extents, outs$results$Chromatogram)
          pe <- outs$results$Peak_Extents
          chrom <- outs$results$Chromatogram
          rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax

          # Parse excluded from modal CSV (as the status badge does: NULL =
          # modal just opened, use the persisted value; "" = none excluded,
          # e.g. after Select All)
          csv <- input$pf_excluded_csv
          current_excluded <- if (is.null(csv)) {
            excluded_peaks()
          } else if (!nzchar(csv)) {
            integer(0)
          } else {
            as.integer(strsplit(csv, ",", fixed = TRUE)[[1]])
          }
          current_excluded <- current_excluded[!is.na(current_excluded)]

          # Check if labels should be shown (default TRUE)
          show_labels <- isTRUE(input$pf_show_labels) || is.null(input$pf_show_labels)

          # Determine column names
          cn <- colnames(chrom)
          time_col <- if ("rtime" %in% cn) "rtime" else cn[1]
          int_col <- if ("intensity" %in% cn) "intensity" else cn[2]

          # Base chromatogram trace
          p <- plotly::plot_ly() %>%
            plotly::add_lines(
              x = chrom[[time_col]],
              y = chrom[[int_col]],
              line = list(color = "#444", width = 1.5),
              name = i18n_r()$t("Signal"),
              hoverinfo = "skip",
              showlegend = FALSE
            )

          # Prepare annotations for labels
          annotations <- list()

          # Add markers for included peaks (blue)
          included_idx <- which(!pe$peak %in% current_excluded)
          if (length(included_idx) > 0) {
            xs <- rt_col[included_idx]
            ys <- vapply(included_idx, function(i) {
              ind <- pe$ind_finmax[i]
              if (is.na(ind) || ind < 1 || ind > nrow(chrom)) return(NA_real_)
              as.numeric(chrom[[int_col]][ind])
            }, numeric(1))
            p <- plotly::add_markers(
              p, x = xs, y = ys,
              marker = list(color = "#1f77b4", symbol = "circle", size = 12,
                            line = list(color = "white", width = 1.5)),
              text = pe$peak[included_idx],
              hovertemplate = paste0(i18n_r()$t("Peak"), ": %{text}<br>",
                                     i18n_r()$t("RT"), ": %{x:.2f}<br>",
                                     i18n_r()$t("Signal"), ": %{y:.2f}<extra></extra>"),
              name = i18n_r()$t("Included"),
              showlegend = TRUE
            )

            # Add labels for included peaks
            if (show_labels) {
              for (j in seq_along(included_idx)) {
                annotations <- c(annotations, list(list(
                  x = xs[j], y = ys[j],
                  text = as.character(pe$peak[included_idx[j]]),
                  showarrow = FALSE,
                  yshift = 15,
                  font = list(size = 10, color = "#1f77b4")
                )))
              }
            }
          }

          # Add markers for excluded peaks (gray, smaller)
          excluded_idx <- which(pe$peak %in% current_excluded)
          if (length(excluded_idx) > 0) {
            xs <- rt_col[excluded_idx]
            ys <- vapply(excluded_idx, function(i) {
              ind <- pe$ind_finmax[i]
              if (is.na(ind) || ind < 1 || ind > nrow(chrom)) return(NA_real_)
              as.numeric(chrom[[int_col]][ind])
            }, numeric(1))
            p <- plotly::add_markers(
              p, x = xs, y = ys,
              marker = list(color = "#aaaaaa", symbol = "x", size = 10,
                            line = list(color = "#666666", width = 1)),
              text = pe$peak[excluded_idx],
              hovertemplate = paste0(i18n_r()$t("Peak"), ": %{text} (", i18n_r()$t("excluded"), ")<br>",
                                     i18n_r()$t("RT"), ": %{x:.2f}<br>",
                                     i18n_r()$t("Signal"), ": %{y:.2f}<extra></extra>"),
              name = i18n_r()$t("Excluded"),
              showlegend = TRUE
            )

            # Add labels for excluded peaks (in gray)
            if (show_labels) {
              for (j in seq_along(excluded_idx)) {
                annotations <- c(annotations, list(list(
                  x = xs[j], y = ys[j],
                  text = as.character(pe$peak[excluded_idx[j]]),
                  showarrow = FALSE,
                  yshift = 15,
                  font = list(size = 10, color = "#999999")
                )))
              }
            }
          }

          plotly::layout(
            p,
            xaxis = list(title = i18n_r()$t("Retention Time (min)")),
            yaxis = list(title = i18n_r()$t("Intensity")),
            margin = list(l = 50, r = 10, t = 30, b = 50),
            legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.02),
            annotations = annotations
          ) %>%
            plotly::config(displayModeBar = FALSE)
        })

        # Exclude by Type handler
        observeEvent(input$pf_exclude_types, {
          outs <- sync$peak_detection$outputs
          if (is.null(outs) || is.null(outs$results$Peak_Extents)) return()
          pe <- outs$results$Peak_Extents

          data <- input$pf_exclude_types
          if (is.null(data)) return()

          types_csv <- data$types
          if (is.null(types_csv) || !nzchar(types_csv)) return()

          types <- strsplit(types_csv, ",", fixed = TRUE)[[1]]
          types <- trimws(types)
          types <- types[nzchar(types)]

          if (length(types) == 0) return()

          # Find peaks matching selected types
          peaks_to_exclude <- pe$peak[pe$ptype %in% types]

          if (length(peaks_to_exclude) == 0) {
            showNotification(
              i18n_r()$t("No peaks found matching selected types"),
              type = "warning", duration = 2
            )
            return()
          }

          # Use shinyjs to directly call the JS function (more reliable than sendCustomMessage)
          js_code <- sprintf("if(typeof window.lcqcPfUncheckPeaks === 'function') { window.lcqcPfUncheckPeaks([%s]); }",
                             paste(peaks_to_exclude, collapse = ","))
          shinyjs::runjs(js_code)

          showNotification(
            sprintf(i18n_r()$t("%d peak(s) excluded by type"), length(peaks_to_exclude)),
            type = "message", duration = 2
          )
        }, ignoreInit = TRUE)

        # Include by RT Range handler (INCLUSIVE - keeps peaks within range)
        observeEvent(input$pf_include_rt_range, {
          outs <- sync$peak_detection$outputs
          if (is.null(outs) || is.null(outs$results$Peak_Extents)) return()
          pe <- outs$results$Peak_Extents
          rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax

          data <- input$pf_include_rt_range
          if (is.null(data)) return()

          rt_lower <- data$rt_lower
          rt_upper <- data$rt_upper

          if (is.null(rt_lower) || is.null(rt_upper) || rt_lower >= rt_upper) {
            showNotification(i18n_r()$t("Invalid RT range"), type = "error", duration = 2)
            return()
          }

          # Find peaks WITHIN the range (these will be KEPT/checked)
          peaks_to_include <- pe$peak[rt_col >= rt_lower & rt_col <= rt_upper]

          if (length(peaks_to_include) == 0) {
            showNotification(i18n_r()$t("No peaks in the specified RT range"), type = "warning", duration = 2)
            return()
          }

          # Use shinyjs to directly call the JS function
          js_code <- sprintf("if(typeof window.lcqcPfCheckOnlyPeaks === 'function') { window.lcqcPfCheckOnlyPeaks([%s]); }",
                             paste(peaks_to_include, collapse = ","))
          shinyjs::runjs(js_code)

          showNotification(
            sprintf(i18n_r()$t("%d peak(s) kept within RT range"), length(peaks_to_include)),
            type = "message", duration = 2
          )
        }, ignoreInit = TRUE)

        # Apply button - save excluded peaks and close modal
        observeEvent(input$pf_apply, {
          outs <- sync$peak_detection$outputs
          n_total <- if (!is.null(outs) && !is.null(outs$results$Peak_Extents)) {
            nrow(outs$results$Peak_Extents)
          } else 0

          csv <- input$pf_excluded_csv
          if (is.null(csv) || !nzchar(csv)) {
            new_excluded <- integer(0)
          } else {
            new_excluded <- as.integer(strsplit(csv, ",", fixed = TRUE)[[1]])
            new_excluded <- new_excluded[!is.na(new_excluded)]
          }

          # Prevent excluding all peaks
          if (length(new_excluded) >= n_total && n_total > 0) {
            showNotification(
              i18n_r()$t("Cannot exclude all peaks. At least one peak must remain for downstream analysis."),
              type = "error", duration = 4
            )
            return()
          }

          excluded_peaks(new_excluded)
          removeModal()
          n_excluded <- length(excluded_peaks())
          if (n_excluded > 0) {
            showNotification(
              sprintf(i18n_r()$t("%d peak(s) excluded from analysis"), n_excluded),
              type = "message", duration = 3
            )
          }
        })

        # Filtered peaks reactive for downstream modules
        filtered_peak_data <- reactive({
          outs <- sync$peak_detection$outputs
          if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NULL)
          pe <- outs$results$Peak_Extents
          excluded <- excluded_peaks()

          if (length(excluded) == 0) {
            pe
          } else {
            pe[!pe$peak %in% excluded, ]
          }
        })

        # Store filtered peaks in sync for downstream modules
        observe({
          sync$peak_detection$filtered_peaks <- filtered_peak_data()
          sync$peak_detection$excluded_peaks <- excluded_peaks()
        })

        # Trigger peak detection when apply button is clicked
        observeEvent(input$apply_peak_detection, {
            # Tasks 11 & 16: defensive guard. The Apply button is normally
            # visually disabled when peak_detect_inputs_valid() is FALSE,
            # but we re-check here in case the click bypassed the UI
            # state (e.g. via the browser dev console).
            if (!isTRUE(peak_detect_inputs_valid())) {
                msg <- if (target_mode() && !target_n_ok()) {
                    i18n_r()$t("Target number of peaks: enter a whole number from 1 to 20.")
                } else if (target_mode()) {
                    i18n_r()$t("Cannot apply peak detection: one or more parameters are out of range.")
                } else if (amp_method_missing()) {
                    i18n_r()$t("Select at least one amplitude threshold method, or use a manual amplitude threshold.")
                } else if (isTRUE(input$use_manual_amp_thres) && is.na(suppressWarnings(as.numeric(input$manual_amp_thres)))) {
                    paste0(i18n_r()$t("Manual Amplitude Threshold"), ": ", i18n_r()$t("Enter a value."))
                } else i18n_r()$t("Cannot apply peak detection: one or more parameters are out of range.")
                showNotification(msg, type = "error", duration = 4)
                return()
            }
            # (with manual peak edits, the re-detection dialog first: design/peak_editor_spec.md 5.7)
            pe_request_detection()
        })

        # Update slider input range based on original data
        observeEvent(sync$infile$chromatogram, {
            data <- sync$infile$chromatogram
            req(data)
        })


        # Render Plots - Use the 'Chromatogram' element from the results for plotting
        output$peak_plot <- renderPlotly({
          peak_outputs <- sync$peak_detection$outputs
          if (!is.null(peak_outputs) && !is.null(peak_outputs$plots) && !is.null(peak_outputs$plots$Chromatogram)) {
            p <- ggplotly(peak_outputs$plots$Chromatogram)

            # Translation mapping for peak markers
            legend_translations <- list(
              "Apex" = i18n_r()$t("Apex"),
              "Inflection" = i18n_r()$t("Inflection"),
              "Upslope" = i18n_r()$t("Upslope"),
              "Boundary" = i18n_r()$t("Boundary")
            )

            # Update trace names for legend
            for (i in seq_along(p$x$data)) {
              trace_name <- p$x$data[[i]]$name
              if (!is.null(trace_name) && trace_name %in% names(legend_translations)) {
                p$x$data[[i]]$name <- legend_translations[[trace_name]]
              }
            }

            p %>%
              layout(
                title = list(text = i18n_r()$t("Peak detection chromatogram (with peak markers)")),
                xaxis = list(title = i18n_r()$t("Time (min)")),
                yaxis = list(title = i18n_r()$t("Signal")),
                legend = list(
                  x = 1,
                  y = 1,
                  xanchor = "right",
                  yanchor = "top",
                  title = list(text = "")
                )
              )
          } else {
            req(sync$infile$chromatogram)
            plot_dat <- sync$infile$chromatogram
            time_col <- names(plot_dat)[1]
            signal_col <- names(plot_dat)[2]
            if (is.null(time_col) || is.null(signal_col)) {
              showNotification(i18n_r()$t("Could not identify Time or Signal column for fallback plot."), type = "error")
              return(NULL)
            }

            plot_ly(data = plot_dat, x = ~ get(time_col), y = ~ get(signal_col), type = "scatter", mode = "lines", name = i18n_r()$t("Original Signal")) %>%
              layout(
                title = list(text = i18n_r()$t("Chromatogram (No Peak Detection Results Yet)")),
                xaxis = list(title = i18n_r()$t("Time (min)")),
                yaxis = list(title = i18n_r()$t("Signal (pre-processed)"), autorange = TRUE),
                legend = list(
                  x = 1,
                  y = 1,
                  xanchor = "right",
                  yanchor = "top",
                  title = list(text = "")
                )
              )
          }
        })

        # Filtered chromatogram showing included peaks (and excluded in gray)
        output$filtered_peak_plot <- renderPlotly({
          peak_outputs <- sync$peak_detection$outputs
          req(peak_outputs, peak_outputs$results$Peak_Extents, peak_outputs$results$Chromatogram)

          pe <- peak_outputs$results$Peak_Extents
          chrom <- peak_outputs$results$Chromatogram
          excl <- excluded_peaks()

          # Determine column names
          cn <- colnames(chrom)
          time_col <- if ("rtime" %in% cn) "rtime" else cn[1]
          int_col <- if ("intensity" %in% cn) "intensity" else cn[2]

          # RT column for peaks
          rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax

          # Split peaks into included and excluded
          included_pe <- pe[!pe$peak %in% excl, ]
          excluded_pe <- pe[pe$peak %in% excl, ]

          # Base chromatogram
          p <- plot_ly() %>%
            add_lines(
              x = chrom[[time_col]],
              y = chrom[[int_col]],
              line = list(color = "#444", width = 1.5),
              name = i18n_r()$t("Signal"),
              hoverinfo = "skip",
              showlegend = FALSE
            )

          annotations <- list()

          # Add markers for included peaks
          if (nrow(included_pe) > 0) {
            inc_rt <- if ("rt_finmax" %in% colnames(included_pe)) included_pe$rt_finmax else included_pe$rt_sigmax
            inc_ys <- vapply(seq_len(nrow(included_pe)), function(i) {
              ind <- included_pe$ind_finmax[i]
              if (is.na(ind) || ind < 1 || ind > nrow(chrom)) return(NA_real_)
              as.numeric(chrom[[int_col]][ind])
            }, numeric(1))

            p <- add_markers(
              p, x = inc_rt, y = inc_ys,
              marker = list(color = "#1f77b4", symbol = "circle", size = 12,
                            line = list(color = "white", width = 1.5)),
              text = included_pe$peak,
              hovertemplate = paste0(i18n_r()$t("Peak"), ": %{text}<br>",
                                     i18n_r()$t("RT"), ": %{x:.2f}<br>",
                                     i18n_r()$t("Signal"), ": %{y:.2f}<extra></extra>"),
              name = i18n_r()$t("Included"),
              showlegend = TRUE
            )

            # Add peak ID labels for included peaks
            for (i in seq_len(nrow(included_pe))) {
              annotations <- c(annotations, list(list(
                x = inc_rt[i], y = inc_ys[i],
                text = as.character(included_pe$peak[i]),
                showarrow = FALSE,
                yshift = 15,
                font = list(size = 10, color = "#1f77b4")
              )))
            }
          }

          # Add markers for excluded peaks (gray X markers)
          if (nrow(excluded_pe) > 0) {
            exc_rt <- if ("rt_finmax" %in% colnames(excluded_pe)) excluded_pe$rt_finmax else excluded_pe$rt_sigmax
            exc_ys <- vapply(seq_len(nrow(excluded_pe)), function(i) {
              ind <- excluded_pe$ind_finmax[i]
              if (is.na(ind) || ind < 1 || ind > nrow(chrom)) return(NA_real_)
              as.numeric(chrom[[int_col]][ind])
            }, numeric(1))

            p <- add_markers(
              p, x = exc_rt, y = exc_ys,
              marker = list(color = "#aaaaaa", symbol = "x", size = 10,
                            line = list(color = "#666666", width = 1)),
              text = excluded_pe$peak,
              hovertemplate = paste0(i18n_r()$t("Peak"), ": %{text} (", i18n_r()$t("excluded"), ")<br>",
                                     i18n_r()$t("RT"), ": %{x:.2f}<br>",
                                     i18n_r()$t("Signal"), ": %{y:.2f}<extra></extra>"),
              name = i18n_r()$t("Excluded"),
              showlegend = TRUE
            )

            # Add peak ID labels for excluded peaks (gray)
            for (i in seq_len(nrow(excluded_pe))) {
              annotations <- c(annotations, list(list(
                x = exc_rt[i], y = exc_ys[i],
                text = as.character(excluded_pe$peak[i]),
                showarrow = FALSE,
                yshift = 15,
                font = list(size = 10, color = "#999999")
              )))
            }
          }

          # Status text
          n_included <- nrow(included_pe)
          n_total <- nrow(pe)
          n_excluded <- n_total - n_included

          subtitle <- if (n_excluded > 0) {
            sprintf(i18n_r()$t("Showing %d of %d peaks (%d excluded)"), n_included, n_total, n_excluded)
          } else {
            sprintf(i18n_r()$t("Showing all %d peaks"), n_total)
          }

          p %>%
            layout(
              title = list(text = subtitle, font = list(size = 14)),
              xaxis = list(title = i18n_r()$t("Retention Time (min)")),
              yaxis = list(title = i18n_r()$t("Intensity")),
              margin = list(l = 50, r = 10, t = 40, b = 50),
              legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.02),
              annotations = annotations
            ) %>%
            config(displayModeBar = FALSE)
        })

        #FD Noise Plot
        output$fd_noise_plot <- renderPlotly({
          peak_outputs <- sync$peak_detection$outputs
          if (!is.null(peak_outputs) && !is.null(peak_outputs$plots) && !is.null(peak_outputs$plots$FD_noise)) {
            p <- peak_outputs$plots$FD_noise
            ggplotly(p) %>%
              layout(
                title = list(text = i18n_r()$t("First Derivative Peak Detection Threshold")),
                xaxis = list(title = i18n_r()$t("Index")),
                yaxis = list(title = i18n_r()$t("First Derivative (Noise)")),
                legend = list(title = list(text = ""))
              )
          } else {
            # Create an empty plot with specific title and axis labels
            plot_ly() %>%
              add_trace(type = "scatter", mode = "markers") %>%
              layout(
                title = list(text = i18n_r()$t("First Derivative Peak Detection Threshold")),
                xaxis = list(title = i18n_r()$t("Index")),
                yaxis = list(title = i18n_r()$t("First Derivative (Noise)"))
              )
          }
        })

        #SD Noise Plot
        output$sd_noise_plot <- renderPlotly({
          peak_outputs <- sync$peak_detection$outputs
          if (!is.null(peak_outputs) && !is.null(peak_outputs$plots) && !is.null(peak_outputs$plots$SD_noise)) {
            p <- peak_outputs$plots$SD_noise
            ggplotly(p) %>%
              layout(
                title = list(text = i18n_r()$t("Second Derivative Peak Detection Threshold")),
                xaxis = list(title = i18n_r()$t("Index")),
                yaxis = list(title = i18n_r()$t("Second Derivative (Noise)")),
                legend = list(title = list(text = ""))
              )
          } else {
            # Create an empty plot with specific title and axis labels
            plot_ly() %>%
              add_trace(type = "scatter", mode = "markers") %>%
              layout(
                title = list(text = i18n_r()$t("Second Derivative Peak Detection Threshold")),
                xaxis = list(title = i18n_r()$t("Index")),
                yaxis = list(title = i18n_r()$t("Second Derivative (Noise)"))
              )
          }
        })


        # Table for Chromatogram data (can be large)
        output$chrom_table <- renderDT({
            req(sync$peak_detection$outputs$results$Chromatogram)
            datatable(sync$peak_detection$outputs$results$Chromatogram, options = list(pageLength = 50, language = tablang()))
        })

        # Table for Derivative Noise
        output$derivative_noise_table <- renderDT({
            req(sync$peak_detection$outputs$results$Derivative_Noise)
            datatable(sync$peak_detection$outputs$results$Derivative_Noise, options = list(pageLength = 50, language = tablang()))
        })


        # Table for Peak Extents (summary table)

        #Replacement column names
        #Pretty column names, by column of Peak_Extents
        peak_extents_prettynames <- reactive({c(
          group = i18n_r()$t("Group ID"),
          peak = i18n_r()$t("Peak ID"),
          inf_wd = i18n_r()$t("Inflection width"),
          top_pa = i18n_r()$t("Area of peak top"),
          pk_ht = i18n_r()$t("Peak height"),
          sn_ratio = i18n_r()$t("Signal-to-Noise Ratio"),
          ptype = i18n_r()$t("Peak type"),
          lb_type = i18n_r()$t("Left boundary type"),
          rb_type = i18n_r()$t("Right boundary type"),
          ind_dermax = i18n_r()$t("Index of derivative maximum"),
          ind_sigmax = i18n_r()$t("Index of signal maximum"),
          ind_finmax = i18n_r()$t("Index of final maximum"),
          ind_starts = i18n_r()$t("Index of peak start"),
          ind_ends = i18n_r()$t("Index of peak end"),
          ind_lups = i18n_r()$t("Index of left upslope"),
          ind_rups = i18n_r()$t("Index of right upslope"),
          ind_linf = i18n_r()$t("Index of left inflection point"),
          ind_rinf = i18n_r()$t("Index of right inflection point"),
          rt_dermax = i18n_r()$t("RT at derivative maximum"),
          rt_sigmax = i18n_r()$t("RT at signal maximum"),
          rt_finmax = i18n_r()$t("RT at final maximum"),
          rt_starts = i18n_r()$t("RT at peak start"),
          rt_ends = i18n_r()$t("RT at peak end"),
          rt_lups = i18n_r()$t("RT at left upslope"),
          rt_rups = i18n_r()$t("RT at right upslope"),
          rt_linf = i18n_r()$t("RT at left inflection point"),
          rt_rinf = i18n_r()$t("RT at right inflection point")
        )})

        #Table rendering (with excluded peaks highlighted)
        output$peak_extents_table <- renderDT({
            req(sync$peak_detection$outputs$results$Peak_Extents)

            pe <- sync$peak_detection$outputs$results$Peak_Extents
            excl <- excluded_peaks()

            # Add excluded status column
            pe$excluded <- ifelse(pe$peak %in% excl, i18n_r()$t("Yes"), i18n_r()$t("No"))

            # (a result edited by hand: its 'edit' column, in words, as "Edited" after the exclusions; design/peak_editor_spec.md 5.6)
            edited <- "edit" %in% colnames(pe)
            if (edited) pe$edit <- pe_t4_edit_words(pe$edit, function(x) as.character(i18n_r()$t(x)))

            # Reorder columns to put excluded near the beginning
            col_order <- c("peak", "excluded", if (edited) "edit", setdiff(colnames(pe), c("peak", "excluded", "edit")))
            pe <- pe[, col_order]

            # Get row indices of excluded peaks (0-based for JS)
            excluded_rows <- which(pe$peak %in% excl) - 1

            # Headers by column name (a column without a pretty name keeps its own);
            # width, area, height and S/N with a dash where not measured
            pn <- peak_extents_prettynames()
            hdr <- ifelse(colnames(pe) %in% names(pn), pn[colnames(pe)], colnames(pe))
            hdr[colnames(pe) == "peak"] <- i18n_r()$t("Peak")
            hdr[colnames(pe) == "excluded"] <- i18n_r()$t("Excluded")
            hdr[colnames(pe) == "edit"] <- i18n_r()$t("Edited")
            meas <- which(colnames(pe) %in% c("inf_wd", "top_pa", "pk_ht", "sn_ratio")) - 1
            pe <- peak_extents_display(pe)

            dt <- datatable(pe,
                            extensions = "Buttons",
                options = list(dom = "Bfrtip", pageLength = 50, language = tablang(),
                               columnDefs = list(list(className = "dt-right", targets = meas)),
                               buttons = list(
                                 list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                                      action = copy_button_no_popup(
                                        copy_label = i18n_r()$t("Copy"),
                                        copied_label = i18n_r()$t("Copied!")
                                      )),
                                 list(extend = "csv", filename = generate_filename_with_timestamp("peakdetect")),
                                 list(extend = "excel", filename = generate_filename_with_timestamp("peakdetect")),
                                 list(extend = "pdf", filename = generate_filename_with_timestamp("peakdetect"))
                               )),
                class = "display compact table table-bordered table-striped",
                colnames = unname(hdr),
                rownames = FALSE,
            )

            # Style excluded rows with gray background
            if (length(excluded_rows) > 0) {
              dt <- dt %>%
                formatStyle(
                  "excluded",
                  target = "row",
                  backgroundColor = styleEqual(i18n_r()$t("Yes"), "#f0f0f0"),
                  color = styleEqual(i18n_r()$t("Yes"), "#888888")
                )
            }
            # (the edits in the colour of the editor's edited peaks)
            if (edited) dt <- dt %>% formatStyle("edit", color = "#8a4b00", fontWeight = "bold")

            dt %>%
                formatRound(columns = intersect(c("rt_dermax", "rt_sigmax", "rt_finmax", "rt_starts", "rt_ends",
                                                  "rt_lups", "rt_rups", "rt_linf", "rt_rinf"), colnames(pe)), digits = 2)
        })

        # Display peak parameters (if available)
        output$peak_info_text <- renderUI({
            outputs <- sync$peak_detection$outputs
            if (!is.null(outputs) && !is.null(outputs$results$information)) {

              # The methods are named from the codes in the text itself, i.e.
              # the methods this result was obtained with (not what is
              # selected in the tabs now)
              html_content <- translate_info(
                outputs$results$information,
                i18n_r()
              )

              # Add excluded peaks statement if any are excluded
              excl <- excluded_peaks()
              excluded_statement <- ""
              if (length(excl) > 0) {
                n_total <- nrow(outputs$results$Peak_Extents)
                n_excl <- length(excl)
                excluded_statement <- sprintf(
                  "<p style='color: #856404; background: #fff3cd; padding: 8px; border-radius: 4px; margin-top: 10px;'><strong>%s:</strong> %s</p>",
                  i18n_r()$t("Manual Peak Filtering"),
                  sprintf(i18n_r()$t("%d of %d peaks have been excluded from downstream analysis (Peak IDs: %s)."),
                          n_excl, n_total, paste(excl, collapse = ", "))
                )
              }

              HTML(paste0("<h4>", i18n_r()$t("Peak Detection Summary Information"), "</h4><hr>", html_content, excluded_statement))
            } else {
              HTML(paste0("<p>", i18n_r()$t("No peak detection information available yet."), "</p>"))
            }
        })


        # Target mode: the candidate peaks, ranked, and what became of each
        # (kept, merged into a neighbouring peak, returned to the baseline, ...)
        output$target_table <- renderDT({
            cand <- sync$peak_detection$outputs$results$Target_Peaks$candidates
            req(is.data.frame(cand), nrow(cand) > 0)
            tr <- function(x) as.character(i18n_r()$t(x))
            d <- target_candidates_display(cand, tr)
            hdr <- vapply(colnames(d), function(cn) tr(target_candidate_header(cn)), character(1), USE.NAMES = FALSE)
            num <- which(colnames(d) %in% names(target_candidate_digits)) - 1
            # (after manual edits that changed the number of peaks: said above the table; design/peak_editor_spec.md 5.6)
            note <- pe_t4_target_note(sync$peak_detection$outputs, tr)
            dt <- datatable(d, rownames = FALSE, colnames = hdr, selection = "none",
                            caption = if (!is.null(note)) htmltools::tags$caption(class = "lcqc-pe-target-note",
                                                                                  style = "caption-side: top; color: #8a4b00; font-weight: bold;", note),
                            class = "display compact table table-bordered",
                            options = list(dom = "t", paging = FALSE, ordering = TRUE, language = tablang(),
                                           columnDefs = list(list(className = "dt-right", targets = num))))
            # (numbers rounded for display only: the table sorts the values)
            for (cn in intersect(names(target_candidate_digits), colnames(d))) {
                dt <- formatRound(dt, cn, digits = target_candidate_digits[[cn]])
            }
            st <- intersect(names(target_status_words), as.character(cand$status))
            if ("status" %in% colnames(d) && length(st)) {
                dt <- formatStyle(dt, "status", target = "row",
                                  backgroundColor = styleEqual(vapply(st, function(s) tr(target_status_words[[s]]), character(1), USE.NAMES = FALSE),
                                                               unname(target_status_colours[st])))
            }
            # (the edits in the colour of the editor's edited peaks)
            if ("edit" %in% colnames(d)) dt <- formatStyle(dt, "edit", color = "#8a4b00", fontWeight = "bold")
            dt
        })

        # Display Amplitude Limit
        output$amplitude_limit_text <- renderPrint({
            outputs <- sync$peak_detection$outputs
            if (!is.null(outputs) && !is.null(outputs$results$Amplitude_Limit)) {
                cat(i18n_r()$t("Amplitude Limit:"), "\n")
                cat("------------------\n")
                if (is.list(outputs$results$Amplitude_Limit)) {
                    print(unlist(outputs$results$Amplitude_Limit))
                } else {
                    print(outputs$results$Amplitude_Limit) # Display the numeric value
                }
            } else {
                cat(i18n_r()$t("No amplitude limit data available yet."))
            }
        })

        # Display Derivative Limits
        output$derivative_limits_text <- renderPrint({
            outputs <- sync$peak_detection$outputs
            if (!is.null(outputs) && !is.null(outputs$results$Derivative_Limits)) {
                cat(i18n_r()$t("Derivative Limits:"), "\n")

                cat("--------------------\n")
                print(outputs$results$Derivative_Limits)
            } else {
                cat(i18n_r()$t("No derivative limits data available yet."))
            }
        })

        # Display Z-score Limits
        output$zscore_limits_text <- renderPrint({
            outputs <- sync$peak_detection$outputs
            if (!is.null(outputs) && !is.null(outputs$results$Zscore_Limits)) {
                cat(i18n_r()$t("Z-score Limits:"), "\n")
                cat("-----------------\n")
                if (is.list(outputs$results$Zscore_Limits)) {
                    print(unlist(outputs$results$Zscore_Limits))
                } else {
                    print(outputs$results$Zscore_Limits) # Display the numeric value
                }
            } else {
                cat(i18n_r()$t("No Z-score limits data available yet."))
            }
        })




        # Peak summary - Combine relevant info from $results
        output$peak_summary <- renderUI({
            results <- sync$peak_detection$outputs$results
            if (!is.null(results)) {

                # Helper function to format scientific notation elegantly
                # e.g., 3.05e+03 becomes "3.05 × 10³"
                format_sci <- function(x, digits = 2) {
                  if (is.na(x) || !is.finite(x)) return("NA")
                  if (x == 0) return("0")
                  exp <- floor(log10(abs(x)))
                  mantissa <- x / (10^exp)
                  # Unicode superscript digits
                  superscripts <- c("⁰", "¹", "²", "³", "⁴", "⁵", "⁶", "⁷", "⁸", "⁹")
                  exp_str <- as.character(abs(exp))
                  exp_super <- paste0(sapply(strsplit(exp_str, "")[[1]], function(d) superscripts[as.integer(d) + 1]), collapse = "")
                  if (exp < 0) exp_super <- paste0("⁻", exp_super)
                  paste0(formatC(mantissa, format = "f", digits = digits), " \u00d7 10", exp_super)
                }

                # Amplitude Limit - inline display
                amp_content <- if (!is.null(results$Amplitude_Limit)) {
                    value <- if (is.list(results$Amplitude_Limit)) {
                        unlist(results$Amplitude_Limit)
                    } else {
                        results$Amplitude_Limit
                    }
                    p(HTML(paste0(
                        "<strong>", i18n_r()$t("Amplitude Limit:"), "</strong> ",
                        formatC(value, format = "f", digits = 2, big.mark = ",")
                    )))
                } else {
                    NULL
                }

                # Derivative Limits (with elegant scientific notation)
                # Format: "lower value and upper value" (Inferior first, Superior second)
                deriv_content <- if (!is.null(results$Derivative_Limits)) {
                    fd <- results$Derivative_Limits$FD
                    sd <- results$Derivative_Limits$SD

                    tagList(
                        h5(tags$strong(i18n_r()$t("Derivative Limits"))),
                        p(HTML(paste0(
                            "<strong>", i18n_r()$t("First Derivative (FD):"), "</strong> ",
                            format_sci(fd["TI_FD"]), " ", i18n_r()$t("and"), " ", format_sci(fd["TS_FD"])
                        ))),
                        p(HTML(paste0(
                            "<strong>", i18n_r()$t("Second Derivative (SD):"), "</strong> ",
                            format_sci(sd["TI_SD"]), " ", i18n_r()$t("and"), " ", format_sci(sd["TS_SD"])
                        )))
                    )
                } else {
                    NULL
                }

                # Z-score Limits - inline display
                zscore_content <- if (!is.null(results$Zscore_Limits)) {
                    values <- if (is.list(results$Zscore_Limits)) {
                        unlist(results$Zscore_Limits)
                    } else {
                        results$Zscore_Limits
                    }
                    formatted_vals <- paste(formatC(values, format = "f", digits = 2), collapse = ", ")

                    p(HTML(paste0(
                        "<strong>", i18n_r()$t("Z-score Limits:"), "</strong> ",
                        formatted_vals
                    )))
                } else {
                    NULL
                }

                # Combine all sections
                tagList(
                    h4(i18n_r()$t("Detection Thresholds")),
                    hr(),
                    amp_content,
                    hr(),
                    deriv_content,
                    hr(),
                    zscore_content
                )
            } else {
                p(i18n_r()$t("No peak detection results available yet."))
            }
        })

        # Task 13: render as HTML with the leading label in <strong>.
        # Switched from `output$X <- reactive({...})` (which becomes
        # renderText and HTML-escapes <strong>) to renderUI with HTML().
        output$der_thres_text <- renderUI({
          if (target_mode()) return(NULL)  # (Target mode: the mode line only)
          dermet_nms1 <- der1_choices()
          dermet_nms2 <- der2_choices()
          HTML(paste0(
            "<strong>", i18n_r()$t("Methods for derivative threshold:"), "</strong> ",
            names(dermet_nms1)[dermet_nms1 %in% input$der_thres_method1],
            ", ", names(dermet_nms2)[dermet_nms2 %in% input$der_thres_method2]
          ))
        })

        # Task 13: bold "Amplitude Threshold Method:" via renderUI/HTML.
        output$amp_thres_method_text <- renderUI({

          #Output the value for use in UI (include the NAME of the choice in selectInput or other module, rather than the value)
          ampnms <- amp_choices()

            # Target mode: the mode, the target and the ranking measure
            # instead of the amplitude, derivative and bunching lines
            if (target_mode()) {
                n <- input$target_npeaks
                n <- if (length(n) == 1 && is.finite(n)) n else "-"
                return(HTML(paste0(
                  "<strong>", i18n_r()$t("Mode:"), "</strong> ",
                  sprintf(i18n_r()$t(if (identical(input$target_by, "height")) "target number of peaks (%s, ranked by height)"
                                     else "target number of peaks (%s, ranked by area)"), n)
                )))
            }
            if (isTRUE(input$use_manual_amp_thres)) {
                HTML(paste0(
                  "<strong>", i18n_r()$t("Amplitude Threshold Method:"), "</strong> ",
                  i18n_r()$t("Manual"), " (",
                  input$manual_amp_thres, ")"
                ))
            } else {
                HTML(paste0(
                  "<strong>", i18n_r()$t("Amplitude Threshold Method:"), "</strong> ",
                  paste0(names(ampnms)[ampnms %in% input$amp_thres_method], collapse = ", ")
                ))
            }
        })

        # Reactive expressions for the amplitude threshold parameters based on the selected method
        output$amp_thres_pars_text <- reactive({
            if (isTRUE(input$use_manual_amp_thres)) {
              i18n_r()$t("Manual amplitude threshold is active.")
            } else {
                method <- input$amp_thres_method
                texts <- c()
                if ("quant" %in% method) {
                    texts <- c(texts, paste0(i18n_r()$t("Quantile Probability:"), " ", input$amp_thres_pars_quant, "%"))
                }
                if ("diff" %in% method) {
                    texts <- c(texts, paste0(i18n_r()$t("Max Difference Percentage:"), " ", input$amp_thres_pars_diff, "%"))
                }
                if ("zscore" %in% method) {
                    texts <- c(texts, paste0(
                      i18n_r()$t("Z-score Lag:"), " ", input$amp_thres_pars_zscore_lag, "%",
                        ", ", i18n_r()$t("Threshold:"), " ", input$amp_thres_pars_zscore_thres,
                        ", ", i18n_r()$t("Sensitivity:"), " ", input$amp_thres_pars_zscore_sens
                    ))
                }
                paste(texts, collapse = "; ")
            }
        })

        # Reactive expression for the amplitude fraction parameter.
        # Task 13: bold "Amplitude Fraction:" label via renderUI/HTML
        # so it matches the other section labels in the Advanced tab.
        # The leading "Amplitude Fraction:" portion is split from the
        # rest at output time so we can wrap it in <strong>.
        output$ampfrac_text <- renderUI({
            # Helper to bold the leading "<Label>:" prefix of a string
            # already pulled from i18n, preserving the existing
            # translation entries. Splits on the FIRST ":" and bolds
            # everything to the left of (and including) it.
            bold_prefix <- function(s) {
              colon_idx <- regexpr(":", s, fixed = TRUE)
              if (colon_idx == -1) return(HTML(s))
              prefix <- substr(s, 1, colon_idx)
              suffix <- substr(s, colon_idx + 1, nchar(s))
              HTML(paste0("<strong>", prefix, "</strong>", suffix))
            }
            if (target_mode()) return(NULL)
            if (isTRUE(input$use_manual_amp_thres)) {
              bold_prefix(i18n_r()$t("Amplitude Fraction: Not applicable when using manual threshold."))
            } else if (!is.null(input$ampfrac_advanced) && (("quant" %in% input$amp_thres_method) || ("diff" %in% input$amp_thres_method))) {
              HTML(paste0(
                "<strong>", i18n_r()$t("Amplitude Fraction:"), "</strong> ",
                input$ampfrac_advanced, "%"
              ))
            } else if ("quant" %in% input$amp_thres_method) {
              HTML(paste0(
                "<strong>", i18n_r()$t("Amplitude Fraction (Quantile):"), "</strong> ",
                input$amp_thres_pars_quant, "%"
              ))
            } else if ("diff" %in% input$amp_thres_method) {
              HTML(paste0(
                "<strong>", i18n_r()$t("Amplitude Fraction (Max Difference):"), "</strong> ",
                input$amp_thres_pars_diff, "%"
              ))
            } else {
              bold_prefix(i18n_r()$t("Amplitude Fraction: Not applicable or not set"))
            }
        })

        # Reactive expression for the sensitivity parameter
        output$sens_text <- reactive({
            if (isTRUE(input$use_manual_amp_thres)) {
                paste0(
                  i18n_r()$t("First Derivative Sensitivity:"), " ", input$sens_fd,
                    ", ", i18n_r()$t("Second Derivative Sensitivity:"), " ", input$sens_sd
                )
            } else {
                paste0(
                  i18n_r()$t("First Derivative Sensitivity:"), " ", input$sens_fd,
                    ", ", i18n_r()$t("Second Derivative Sensitivity:"), " ", input$sens_sd,
                    if ("zscore" %in% input$amp_thres_method) paste0(", ", i18n_r()$t("Amplitude Limit Sensitivity (Z-score):"), " ", input$sens_amp) else ""
                )
            }
        })

        # Task 13: bold "Detect and mitigate peak bunching:" via renderUI/HTML.
        output$det_bunch_text <- renderUI({
            if (target_mode()) return(NULL)
            det_bunch_status <- if (isTRUE(input$det_bunch)) i18n_r()$t("Yes") else i18n_r()$t("No")
            HTML(paste0(
              "<strong>", i18n_r()$t("Detect and mitigate peak bunching:"), "</strong> ",
              det_bunch_status
            ))
        })

# Task 12: Reset Filters resets all four rejection filters AND
        # the Height/S-N and Width/Area Logic dropdowns. It does NOT
        # trigger peak detection to re-run — previously a 100ms-delayed
        # peak_detect_trigger bump fired here, but that surprises users
        # who just wanted to clear values and decide what to do next.
        # If the user wants a re-run after resetting, they click Apply.
        observeEvent(input$reset_peak_filters, {
            updateNumericInput(session, "rej_sn", value = NA)
            updateNumericInput(session, "rej_ht", value = NA)
            updateNumericInput(session, "rej_wd", value = NA)
            updateNumericInput(session, "rej_pa", value = NA)
            # Reset the logic dropdowns to their package defaults (both OR).
            # These come from default_settings.json -> pdet.rej_logic.pre/post.
            updateSelectInput(session, "rej_logic_pre",
                              selected = config$pdet$rej_logic$pre$selected)
            updateSelectInput(session, "rej_logic_post",
                              selected = config$pdet$rej_logic$post$selected)
        })
    })
}
