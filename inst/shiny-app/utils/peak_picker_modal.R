# =============================================================================
# Shared peak-picker modal helper.
#
# Provides peak_picker_modal() — the "Select Peaks for X" modal used by:
#   - Peak Symmetry (tab 7):       single-selector
#   - Resolution / Sep. Factor:    paired-selector (visual)
#   - Retention Factor:            single-selector
#   - Reporting:                   single-selector + per-peak name & conc
#
# DESIGN
# ======
#
# SINGLE / REPORT modes:
#   * A DataTable with a Select-column of checkboxes inline at row index 1.
#   * Above the table: "Select All" / "Deselect All" buttons (single mode).
#   * Validation alert pill that sizes to its text width.
#   * Disabled rows (e.g. non-baseline-resolved for Peak Symmetry) render
#     greyed-out with disabled checkboxes.
#
# PAIRED mode (Resolution / Separation Factor):
#   Two-column "Pairs Assignment" table on the LEFT:
#     - Columns: "Peak 1", "Peak 2"
#     - One row per pair. "Add Pair" / "Remove Pair" buttons control rows.
#     - Each cell is a Shiny selectInput with all peak IDs as choices.
#   A "Chromatogram" plotly plot on the RIGHT:
#     - Full RT vs Signal trace.
#     - Per-pair MARKERS at the two peak apex positions, each pair getting
#       a unique (color, symbol) combination.
#     - The plotly legend lists each pair; clicking a legend entry toggles
#       that pair's markers on/off (native plotly behavior).
#
# WHY A SHARED HELPER
# ===================
# Five near-identical modal definitions used to exist across three server
# files. Centralizing them means: one place to fix, one place to translate,
# one place to apply design changes.
# =============================================================================


# ---------- Palette: 12 unique (color, symbol) combinations for pairs ----
.lcqc_pair_palette <- list(
  list(color = "#1f77b4", symbol = "circle"),
  list(color = "#ff7f0e", symbol = "square"),
  list(color = "#2ca02c", symbol = "diamond"),
  list(color = "#d62728", symbol = "triangle-up"),
  list(color = "#9467bd", symbol = "triangle-down"),
  list(color = "#8c564b", symbol = "star"),
  list(color = "#e377c2", symbol = "hexagon"),
  list(color = "#17becf", symbol = "cross"),
  list(color = "#bcbd22", symbol = "pentagon"),
  list(color = "#7f7f7f", symbol = "x"),
  list(color = "#393b79", symbol = "star-square"),
  list(color = "#637939", symbol = "diamond-tall")
)

.pair_style <- function(pair_index) {
  n <- length(.lcqc_pair_palette)
  .lcqc_pair_palette[[((pair_index - 1) %% n) + 1]]
}

# Render a small inline SVG that mimics a plotly marker symbol, so the
# "row icon" next to each pair in the assignment table matches the
# chromatogram marker (not just the color). Size = 16px box.
.pair_marker_svg <- function(color, symbol) {
  # All shapes are drawn in a 16x16 viewBox, centered at (8,8), with a
  # ~12px overall extent (so they show clearly within the box).
  shape <- switch(
    symbol,
    "circle"        = sprintf('<circle cx="8" cy="8" r="6" fill="%s"/>', color),
    "square"        = sprintf('<rect x="2" y="2" width="12" height="12" fill="%s"/>', color),
    "diamond"       = sprintf('<polygon points="8,1 15,8 8,15 1,8" fill="%s"/>', color),
    "triangle-up"   = sprintf('<polygon points="8,2 15,14 1,14" fill="%s"/>', color),
    "triangle-down" = sprintf('<polygon points="1,2 15,2 8,14" fill="%s"/>', color),
    "star"          = sprintf(
      '<polygon points="8,1 9.8,6.2 15.5,6.2 10.85,9.6 12.65,14.8 8,11.4 3.35,14.8 5.15,9.6 0.5,6.2 6.2,6.2" fill="%s"/>',
      color
    ),
    "hexagon"       = sprintf(
      '<polygon points="4,2 12,2 15,8 12,14 4,14 1,8" fill="%s"/>', color
    ),
    "cross"         = sprintf(
      '<polygon points="6,1 10,1 10,6 15,6 15,10 10,10 10,15 6,15 6,10 1,10 1,6 6,6" fill="%s"/>',
      color
    ),
    "pentagon"      = sprintf(
      '<polygon points="8,1 15,6.5 12.3,14.8 3.7,14.8 1,6.5" fill="%s"/>', color
    ),
    "x"             = sprintf(
      '<polygon points="2,4 4,2 8,6 12,2 14,4 10,8 14,12 12,14 8,10 4,14 2,12 6,8" fill="%s"/>',
      color
    ),
    "star-square"   = sprintf(
      '<rect x="3" y="3" width="10" height="10" fill="%s" transform="rotate(45 8 8)"/><rect x="3" y="3" width="10" height="10" fill="%s"/>',
      color, color
    ),
    "diamond-tall"  = sprintf('<polygon points="8,1 13,8 8,15 3,8" fill="%s"/>', color),
    # Fallback: simple circle.
    sprintf('<circle cx="8" cy="8" r="6" fill="%s"/>', color)
  )
  sprintf(
    '<svg width="16" height="16" viewBox="0 0 16 16" style="display:inline-block; vertical-align:middle;">%s</svg>',
    shape
  )
}


# ---------- Single-mode table builder ------------------------------------
#
# Renders the data.frame for DT::renderDataTable: an inline checkbox per row
# in column 1, then Peak / RT / Area / S-N / Width columns. Disabled rows
# get greyed cell text and a disabled checkbox.
# Parameters:
#   disabled_rows: row indices that are disabled (non-baseline-resolved peaks)
#   excluded_rows: row indices that are manually excluded by the user
#   (both get disabled checkboxes, but with different tooltip messages)
#   disabled_tip: the tooltip of the disabled rows (default: not baseline-resolved)
#   show_group: adds the peak group column after Peak (e.g. Deconvolution, where
#   the peaks of a group are modelled together)
.build_single_table <- function(peak_data, max_peaks,
                                current_selection = integer(0),
                                disabled_rows = integer(0),
                                excluded_rows = integer(0),
                                include_extras = TRUE,
                                i18n_r, tablang,
                                disabled_tip = NULL,
                                show_group = FALSE) {

  rt_col <- if ("rt_finmax" %in% colnames(peak_data)) peak_data$rt_finmax else peak_data$rt_sigmax
  disabled_vec <- seq_len(max_peaks) %in% disabled_rows
  excluded_vec <- seq_len(max_peaks) %in% excluded_rows
  any_disabled_vec <- disabled_vec | excluded_vec

  first_col_html <- vapply(seq_len(max_peaks), function(i) {
    is_disabled <- any_disabled_vec[i]
    checked  <- if (!is_disabled && i %in% current_selection) "checked" else ""
    dis_attr <- if (is_disabled) "disabled" else ""
    # Use different tooltip based on reason for disabling
    title_attr <- if (excluded_vec[i]) {
      i18n_r()$t("Peak excluded via Manual Peak Filtering")
    } else if (disabled_vec[i]) {
      if (is.null(disabled_tip)) i18n_r()$t("Peak not eligible (not baseline-resolved)") else disabled_tip
    } else ""
    sprintf(
      '<input type="checkbox" class="lcqc-picker-sel" data-row="%d" %s %s title="%s" style="width:18px; height:18px; cursor:%s;" />',
      i, checked, dis_attr, title_attr,
      if (is_disabled) "not-allowed" else "pointer"
    )
  }, character(1))

  fmt_int <- function(val, dis) {
    txt <- if (is.na(val)) "&mdash;" else sprintf("%d", as.integer(val))
    if (dis) sprintf('<span style="color: #adb5bd; font-style: italic;">%s</span>', txt) else txt
  }
  fmt_num <- function(val, dis) {
    txt <- if (is.na(val)) "&mdash;" else sprintf("%.2f", val)
    if (dis) sprintf('<span style="color: #adb5bd; font-style: italic;">%s</span>', txt) else txt
  }

  # Build a base data.frame with the always-present columns: Select,
  # Peak, RT, Area. Append SN and Width only when include_extras is TRUE
  # (e.g. in the Reporting modal where the user wants full peak info).
  display_df <- data.frame(
    Sel    = first_col_html,
    Peak   = vapply(seq_len(max_peaks), function(i) fmt_int(peak_data$peak[i],    any_disabled_vec[i]), character(1)),
    RT     = vapply(seq_len(max_peaks), function(i) fmt_num(rt_col[i],            any_disabled_vec[i]), character(1)),
    Area   = vapply(seq_len(max_peaks), function(i) fmt_num(peak_data$top_pa[i],  any_disabled_vec[i]), character(1)),
    stringsAsFactors = FALSE
  )
  colheaders <- c(
    i18n_r()$t("Select"),
    i18n_r()$t("Peak"),
    i18n_r()$t("RT (min)"),
    i18n_r()$t("Area")
  )
  if (show_group && "group" %in% colnames(peak_data)) {
    grp_html <- vapply(seq_len(max_peaks), function(i) fmt_int(peak_data$group[i], any_disabled_vec[i]), character(1))
    display_df <- data.frame(display_df[, 1:2], Group = grp_html, display_df[, -(1:2), drop = FALSE], stringsAsFactors = FALSE)
    colheaders <- append(colheaders, i18n_r()$t("Group ID"), after = 2)
  }
  if (include_extras) {
    display_df$SN <- vapply(seq_len(max_peaks),
                            function(i) fmt_num(peak_data$sn_ratio[i], any_disabled_vec[i]),
                            character(1))
    display_df$Width <- vapply(seq_len(max_peaks),
                               function(i) fmt_num(peak_data$inf_wd[i], any_disabled_vec[i]),
                               character(1))
    colheaders <- c(colheaders, i18n_r()$t("Signal/Noise"), i18n_r()$t("Width"))
  }

  scroll_height <- if (max_peaks <= 15) paste0(max(160, max_peaks * 36 + 50), "px") else "540px"

  # Column-width directives:
  #   Select   : ~46px (just the checkbox)
  #   Peak     : ~50px (1-3 digit integer — very compact)
  #   RT/Area  : auto (~80px each)
  # autoWidth = TRUE is REQUIRED for the explicit `width` directives in
  # columnDefs to be honoured by DT/DataTables. Without it, widths are
  # ignored and the browser sizes columns to content (which gives wide
  # Peak columns because the header "Peak" is longer than "1").
  n_cols <- ncol(display_df)
  num_cols_targets <- 2:(n_cols - 1)
  DT::datatable(
    display_df,
    colnames = colheaders,
    escape = FALSE,
    rownames = FALSE,
    selection = "none",
    options = list(
      paging = FALSE,
      searching = FALSE,
      info = FALSE,
      ordering = FALSE,
      scrollY = scroll_height,
      scrollX = FALSE,
      scrollCollapse = TRUE,
      autoWidth = TRUE,
      language = tablang(),
      columnDefs = list(
        list(targets = 0, className = "dt-center", width = "44px"),
        list(targets = 1, className = "dt-center", width = "50px"),
        list(targets = num_cols_targets, className = "dt-right")
      )
    )
  )
}


# ---------- Report-mode table builder ------------------------------------
#
# Renders a 5-column DT table for report mode:
#   [Select] [Peak] [RT (min)] [Name] [Concentration]
#
# The Name and Concentration cells are raw <input> elements (text and
# number) that are gathered via the same JS-bridge pattern used for the
# checkbox column. Each row's name/conc inputs are disabled until that
# row's checkbox is checked.
#
# The concentration cell shows the unit string as a trailing label
# (input-group append) so the user can see "5.0 ppm" in context.
#
# Parameters:
#   excluded_rows: row indices that are manually excluded by the user
#   (these get permanently disabled checkboxes with a tooltip)
.build_report_table <- function(peak_data, max_peaks,
                                current_selection = integer(0),
                                current_names = character(0),
                                current_concs = numeric(0),
                                excluded_rows = integer(0),
                                conc_unit = NULL,
                                i18n_r, tablang) {

  rt_col <- if ("rt_finmax" %in% colnames(peak_data)) peak_data$rt_finmax else peak_data$rt_sigmax
  excluded_vec <- seq_len(max_peaks) %in% excluded_rows

  # Map each peak row to its initial name/conc from current_* vectors.
  # current_names[i] and current_concs[i] are indexed against
  # current_selection[i], NOT against the peak ID. So we have to invert.
  init_name_for_row <- character(max_peaks); init_name_for_row[] <- ""
  init_conc_for_row <- character(max_peaks); init_conc_for_row[] <- ""
  if (length(current_selection) > 0) {
    for (k in seq_along(current_selection)) {
      pk <- current_selection[k]
      if (!is.na(pk) && pk >= 1 && pk <= max_peaks) {
        if (length(current_names) >= k) init_name_for_row[pk] <- as.character(current_names[k])
        if (length(current_concs) >= k && !is.na(current_concs[k])) {
          init_conc_for_row[pk] <- format(current_concs[k], nsmall = 0)
        }
      }
    }
  }

  fmt_int <- function(val, dis) {
    txt <- if (is.na(val)) "&mdash;" else sprintf("%d", as.integer(val))
    if (dis) sprintf('<span style="color: #adb5bd; font-style: italic;">%s</span>', txt) else txt
  }
  fmt_num <- function(val, dis) {
    txt <- if (is.na(val)) "&mdash;" else sprintf("%.2f", val)
    if (dis) sprintf('<span style="color: #adb5bd; font-style: italic;">%s</span>', txt) else txt
  }

  unit_suffix <- if (!is.null(conc_unit) && nzchar(conc_unit)) {
    sprintf('<span class="input-group-text" style="padding:2px 6px; font-size:12px; background:#f0f0f0; border:1px solid #ced4da; border-left:none; border-radius:0 3px 3px 0; line-height:24px; display:inline-block;">%s</span>',
            htmltools::htmlEscape(conc_unit))
  } else ""

  # Build each row's HTML for the five interactive cells.
  cells <- lapply(seq_len(max_peaks), function(i) {
    is_excluded <- excluded_vec[i]
    is_checked <- !is_excluded && i %in% current_selection
    checked_attr <- if (is_checked) "checked" else ""
    # Excluded rows get permanently disabled checkbox
    # Non-excluded: inputs are DISABLED unless the row is selected. JS toggles this on checkbox change.
    chk_dis_attr <- if (is_excluded) "disabled" else ""
    input_dis_attr <- if (is_checked) "" else "disabled"
    title_attr <- if (is_excluded) i18n_r()$t("Peak excluded via Manual Peak Filtering") else ""
    chk <- sprintf(
      '<input type="checkbox" class="lcqc-picker-sel" data-row="%d" %s %s title="%s" style="width:18px; height:18px; cursor:%s;" />',
      i, checked_attr, chk_dis_attr, title_attr,
      if (is_excluded) "not-allowed" else "pointer"
    )
    name_input <- sprintf(
      '<input type="text" class="form-control lcqc-picker-name" data-row="%d" value="%s" %s style="width:100%%; height:28px; padding:2px 6px; font-size:12px;%s" />',
      i, htmltools::htmlEscape(init_name_for_row[i]), input_dis_attr,
      if (is_excluded) " opacity: 0.5;" else ""
    )
    conc_radius <- if (nzchar(unit_suffix)) " border-radius: 3px 0 0 3px;" else ""
    conc_input <- paste0(
      '<div style="display:flex; align-items:stretch;">',
        sprintf(
          '<input type="number" class="form-control lcqc-picker-conc" data-row="%d" value="%s" %s step="any" min="0" style="flex:1 1 0; min-width:0; height:28px; padding:2px 6px; font-size:12px;%s%s" />',
          i, htmltools::htmlEscape(init_conc_for_row[i]), input_dis_attr, conc_radius,
          if (is_excluded) " opacity: 0.5;" else ""
        ),
        unit_suffix,
      '</div>'
    )
    list(chk = chk, name = name_input, conc = conc_input)
  })

  display_df <- data.frame(
    Sel  = vapply(cells, `[[`, character(1), "chk"),
    Peak = vapply(seq_len(max_peaks), function(i) fmt_int(peak_data$peak[i], excluded_vec[i]), character(1)),
    RT   = vapply(seq_len(max_peaks), function(i) fmt_num(rt_col[i], excluded_vec[i]), character(1)),
    Name = vapply(cells, `[[`, character(1), "name"),
    Conc = vapply(cells, `[[`, character(1), "conc"),
    stringsAsFactors = FALSE
  )

  colheaders <- c(
    i18n_r()$t("Select"),
    i18n_r()$t("Peak"),
    i18n_r()$t("RT (min)"),
    i18n_r()$t("Name"),
    i18n_r()$t("Concentration")
  )

  scroll_height <- if (max_peaks <= 15) paste0(max(160, max_peaks * 38 + 50), "px") else "540px"

  DT::datatable(
    display_df,
    colnames = colheaders,
    escape = FALSE,
    rownames = FALSE,
    selection = "none",
    options = list(
      paging = FALSE,
      searching = FALSE,
      info = FALSE,
      ordering = FALSE,
      scrollY = scroll_height,
      scrollX = FALSE,
      scrollCollapse = TRUE,
      autoWidth = TRUE,
      language = tablang(),
      columnDefs = list(
        list(targets = 0, className = "dt-center", width = "44px"),
        list(targets = 1, className = "dt-center", width = "50px"),
        list(targets = 2, className = "dt-right",  width = "70px"),
        list(targets = 3, className = "dt-left"),
        list(targets = 4, className = "dt-left")
      )
    )
  )
}


# ---------- JS bridge for single/report-mode form fields -----------------
# DT renders the checkboxes (and, in report mode, name + concentration
# inputs) as raw HTML. This bridge:
#   - Gathers checkbox state into ns_id_sel (CSV of selected row indices)
#   - Gathers name/conc values into ns_id_names / ns_id_concs (when
#     ns_id_names is non-empty — i.e. for report mode only)
#   - Toggles each row's name/conc input disabled state when its checkbox
#     changes (so the user can't edit a name for a peak that isn't
#     selected)
#   - Fires multiple deferred init calls to handle DT's async rendering
#   - Exposes window.lcqcPickerSetAll(true|false) for the Select All /
#     Deselect All buttons
.picker_js_single <- function(ns_id_sel, ns_id_names = "", ns_id_concs = "") {
  shiny::HTML(sprintf("
  (function() {
    function gatherSel() {
      var boxes = document.querySelectorAll('.modal .lcqc-picker-sel');
      var selected = [];
      boxes.forEach(function(b) {
        if (b.checked) selected.push(parseInt(b.getAttribute('data-row'), 10));
      });
      Shiny.setInputValue('%s', selected.join(','), {priority: 'event'});
    }
    // Names/concs gatherers — only meaningful in report mode.
    function gatherNames() {
      var nsId = '%s';
      if (!nsId) return;
      var inputs = document.querySelectorAll('.modal .lcqc-picker-name');
      var pairs = [];
      inputs.forEach(function(inp) {
        var row = inp.getAttribute('data-row');
        var val = inp.value;
        pairs.push(row + '=' + encodeURIComponent(val || ''));
      });
      Shiny.setInputValue(nsId, pairs.join(';'), {priority: 'event'});
    }
    function gatherConcs() {
      var nsId = '%s';
      if (!nsId) return;
      var inputs = document.querySelectorAll('.modal .lcqc-picker-conc');
      var pairs = [];
      inputs.forEach(function(inp) {
        var row = inp.getAttribute('data-row');
        var val = inp.value;
        pairs.push(row + '=' + encodeURIComponent(val || ''));
      });
      Shiny.setInputValue(nsId, pairs.join(';'), {priority: 'event'});
    }
    // Sync the disabled state of name/conc inputs in a row to that row's
    // checkbox. Called whenever a checkbox change event fires.
    function syncRowDisabled(box) {
      var row = box.getAttribute('data-row');
      var enabled = box.checked;
      var name = document.querySelector('.modal .lcqc-picker-name[data-row=\"' + row + '\"]');
      var conc = document.querySelector('.modal .lcqc-picker-conc[data-row=\"' + row + '\"]');
      if (name) {
        if (enabled) { name.removeAttribute('disabled'); }
        else { name.setAttribute('disabled', 'disabled'); name.value = ''; }
      }
      if (conc) {
        if (enabled) { conc.removeAttribute('disabled'); }
        else { conc.setAttribute('disabled', 'disabled'); conc.value = ''; }
      }
    }
    function syncAllDisabled() {
      var boxes = document.querySelectorAll('.modal .lcqc-picker-sel');
      boxes.forEach(syncRowDisabled);
    }
    document.addEventListener('change', function(e) {
      if (!e.target || !e.target.classList) return;
      if (e.target.classList.contains('lcqc-picker-sel')) {
        syncRowDisabled(e.target);
        gatherSel();
        gatherNames();
        gatherConcs();
      }
      if (e.target.classList.contains('lcqc-picker-name')) gatherNames();
      if (e.target.classList.contains('lcqc-picker-conc')) gatherConcs();
    });
    // Also catch live typing for snappy validation.
    document.addEventListener('input', function(e) {
      if (!e.target || !e.target.classList) return;
      if (e.target.classList.contains('lcqc-picker-name')) gatherNames();
      if (e.target.classList.contains('lcqc-picker-conc')) gatherConcs();
    });
    // Multiple deferred init calls — DT may render rows late.
    [100, 300, 700, 1500].forEach(function(t) {
      setTimeout(function() {
        gatherSel();
        gatherNames();
        gatherConcs();
        syncAllDisabled();
      }, t);
    });

    // Expose a helper for Select-All / Deselect-All buttons.
    window.lcqcPickerSetAll = function(checked) {
      var boxes = document.querySelectorAll('.modal .lcqc-picker-sel:not([data-permanent-disabled])');
      boxes.forEach(function(b) {
        if (b.disabled) return;  // skip greyed-out (e.g. non-baseline) peaks
        b.checked = checked;
        syncRowDisabled(b);
      });
      gatherSel();
      gatherNames();
      gatherConcs();
    };
  })();
  ", ns_id_sel, ns_id_names, ns_id_concs))
}

.parse_sel_csv <- function(s) {
  if (is.null(s) || !nzchar(s)) return(integer(0))
  out <- suppressWarnings(as.integer(strsplit(s, ",", fixed = TRUE)[[1]]))
  out[!is.na(out)]
}

# Parse the JS-bridge format "row=val;row=val;..." used for report-mode
# name / concentration fields. Returns a named character/numeric vector
# indexed by row (peak ID as character). URL-decodes each value.
.parse_kv_csv <- function(s) {
  if (is.null(s) || !nzchar(s)) return(character(0))
  parts <- strsplit(s, ";", fixed = TRUE)[[1]]
  out <- character(0)
  for (p in parts) {
    kv <- strsplit(p, "=", fixed = TRUE)[[1]]
    if (length(kv) >= 1) {
      row <- kv[1]
      raw <- if (length(kv) >= 2) paste(kv[-1], collapse = "=") else ""
      val <- tryCatch(utils::URLdecode(raw), error = function(e) raw)
      out[as.character(row)] <- val
    }
  }
  out
}


# ---------- Public API: peak_picker_modal --------------------------------
peak_picker_modal <- function(session, input, output,
                              i18n_r, tablang,
                              ns,
                              title,
                              peak_data,
                              chromatogram_data = NULL,
                              mode = c("single", "paired", "report"),
                              current = list(),
                              disabled_rows = integer(0),
                              # Peaks excluded via Manual Peak Filtering.
                              # These also get disabled checkboxes but with
                              # a different tooltip message.
                              excluded_rows = integer(0),
                              # NEW: report-mode concentration-unit suffix
                              # (e.g. "ppm", "mg/L"). Pulled from the main
                              # page's "Concentration units" input. Shown
                              # as a static label next to each row's
                              # numeric concentration input in the table.
                              conc_unit = NULL,
                              on_apply = function(...) {},
                              picker_id_suffix = "default",
                              # Single mode: tooltip of the disabled rows
                              # (NULL: not baseline-resolved) and an extra
                              # peak group column.
                              disabled_tip = NULL,
                              show_group = FALSE) {
  mode <- match.arg(mode)

  max_peaks <- nrow(peak_data)
  if (is.null(max_peaks) || max_peaks == 0) {
    showNotification(i18n_r()$t("No peaks detected. Please perform peak detection first."),
                     type = "warning")
    return(invisible(NULL))
  }

  current_selection <- if (mode %in% c("single", "report") && !is.null(current$selection)) current$selection else integer(0)
  current_peaks1    <- if (mode == "paired"  && !is.null(current$peaks1)) current$peaks1 else integer(0)
  current_peaks2    <- if (mode == "paired"  && !is.null(current$peaks2)) current$peaks2 else integer(0)
  current_names     <- if (mode == "report"  && !is.null(current$names))  current$names  else character(0)
  current_concs     <- if (mode == "report"  && !is.null(current$concs))  current$concs  else numeric(0)

  # Internal IDs (per-picker so multiple modals on the same session don't collide).
  sel_id     <- paste0("picker_sel_",       picker_id_suffix)
  apply_id   <- paste0("picker_apply_",     picker_id_suffix)
  table_id   <- paste0("picker_table_",     picker_id_suffix)
  valid_id   <- paste0("picker_validation_",picker_id_suffix)
  selall_id  <- paste0("picker_selall_",    picker_id_suffix)
  deselall_id<- paste0("picker_deselall_",  picker_id_suffix)
  names_id   <- paste0("picker_names_",     picker_id_suffix)
  concs_id   <- paste0("picker_concs_",     picker_id_suffix)
  # Toggle Peak ID labels above markers (single + report modes).
  toggle_ids_id <- paste0("picker_toggle_ids_", picker_id_suffix)
  # Paired-mode specifics:
  pairs_state_id <- paste0("picker_pairs_state_", picker_id_suffix)  # reactiveVal name (in caller's scope is fine)
  addpair_id  <- paste0("picker_addpair_",  picker_id_suffix)
  rmpair_id   <- paste0("picker_rmpair_",   picker_id_suffix)
  deleteall_id <- paste0("picker_deleteall_", picker_id_suffix)
  pairs_ui_id <- paste0("picker_pairs_ui_", picker_id_suffix)
  chrom_id    <- paste0("picker_chrom_",    picker_id_suffix)
  # Per-row selectInputs are named: paste0(p1_input_prefix, "_", row_idx)
  p1_prefix <- paste0("picker_p1_", picker_id_suffix)
  p2_prefix <- paste0("picker_p2_", picker_id_suffix)

  # Observers of an earlier opening of this picker are removed before new
  # ones are made: otherwise every opening adds another set, and after N
  # openings one Apply runs N handlers (N notices). The handles are kept in
  # session$userData per picker.
  obs_key <- paste0("lcqc_picker_obs_", ns(picker_id_suffix))
  for (o in session$userData[[obs_key]]) o$destroy()
  pick_obs <- list()

  # =========================================================================
  # MODAL BODY
  # =========================================================================
  modal_body <- if (mode == "report") {
    # Same shape as single mode: compact 5-column table with inline
    # Name/Concentration inputs on the left, plotly chromatogram on
    # the right with markers reflecting the current checkbox selection.
    fluidRow(
      column(5,
        # Action row with Select All / Deselect All + Show/Hide Peak IDs.
        # All on a single line; user asked for IDs button INLINE to the
        # right of Deselect All in the reporting modal.
        div(
          style = "display: flex; align-items: stretch; gap: 8px; margin-bottom: 10px; flex-wrap: wrap;",
          actionButton(ns(selall_id),   i18n_r()$t("Select All"),
                       icon = icon("check-square"),
                       class = "btn-primary",
                       onclick = "window.lcqcPickerSetAll(true)"),
          actionButton(ns(deselall_id), i18n_r()$t("Deselect All"),
                       icon = icon("square"),
                       class = "btn-primary",
                       onclick = "window.lcqcPickerSetAll(false)"),
          actionButton(ns(toggle_ids_id), i18n_r()$t("Show Peak IDs"),
                       icon = icon("tag"),
                       class = "btn-primary"),
          uiOutput(ns(valid_id), inline = TRUE)
        ),
        DT::dataTableOutput(ns(table_id))
      ),
      column(7,
        plotly::plotlyOutput(ns(chrom_id), height = "560px")
      )
    )
  } else if (mode == "single") {
    # Two-column layout: compact table on the left (Peak / RT / Area
    # only), plotly chromatogram on the right with markers that appear
    # as peaks are checked.
    fluidRow(
      column(3,
        # Action row with Select All / Deselect All on top, then the
        # Show/Hide Peak IDs toggle BELOW (the assignment column is
        # narrow in single mode, so the third button gets its own row).
        div(
          style = "display: flex; align-items: stretch; gap: 8px; margin-bottom: 6px; flex-wrap: wrap;",
          actionButton(ns(selall_id),   i18n_r()$t("Select All"),
                       icon = icon("check-square"),
                       class = "btn-primary",
                       onclick = "window.lcqcPickerSetAll(true)"),
          actionButton(ns(deselall_id), i18n_r()$t("Deselect All"),
                       icon = icon("square"),
                       class = "btn-primary",
                       onclick = "window.lcqcPickerSetAll(false)")
        ),
        div(
          style = "display: flex; align-items: stretch; gap: 8px; margin-bottom: 10px; flex-wrap: wrap;",
          actionButton(ns(toggle_ids_id), i18n_r()$t("Show Peak IDs"),
                       icon = icon("tag"),
                       class = "btn-primary"),
          uiOutput(ns(valid_id), inline = TRUE)
        ),
        DT::dataTableOutput(ns(table_id))
      ),
      column(9,
        plotly::plotlyOutput(ns(chrom_id), height = "560px")
      )
    )
  } else {
    # paired mode — completely different layout
    fluidRow(
      # Narrower assignment column (3/12) leaves more room for the chromatogram.
      column(3,
        h4(i18n_r()$t("Pairs Assignment"), style = "margin-top: 0;"),
        # Add Pair + Delete All + status pill row.
        # The Delete All button is red (btn-danger) and triggers a
        # JS confirm() dialog so the user must explicitly approve the
        # destructive action before all pair rows are wiped.
        div(
          style = "display: flex; align-items: stretch; gap: 8px; margin-bottom: 10px; flex-wrap: wrap;",
          actionButton(ns(addpair_id), i18n_r()$t("Add Pair"),
                       icon = icon("plus"),
                       class = "btn-primary"),
          tags$button(
            id = session$ns(deleteall_id),
            type = "button",
            # NOTE: deliberately NOT using the "action-button" class.
            # That class makes Shiny auto-wire a click → input event,
            # which would fire the delete handler regardless of the
            # confirm() dialog result. Our manual onclick is the SOLE
            # path that triggers the input update.
            class = "btn btn-danger",
            onclick = sprintf(
              "if (confirm('%s')) { Shiny.setInputValue('%s', Date.now(), {priority: 'event'}); }",
              i18n_r()$t("Are you sure you want to delete all pairs? This cannot be undone."),
              session$ns(deleteall_id)
            ),
            icon("trash"), HTML("&nbsp;"), i18n_r()$t("Delete All")
          ),
          uiOutput(ns(valid_id), inline = TRUE)
        ),
        # The table of (Peak 1, Peak 2) row selectors is rendered dynamically.
        uiOutput(ns(pairs_ui_id))
      ),
      column(9,
        plotly::plotlyOutput(ns(chrom_id), height = "560px")
      )
    )
  }

  # Paired, single, and report modes all have side-by-side panels (table
  # or pairs UI on the left, chromatogram on the right), so all need a
  # wider modal than the default modal-lg (~900px).
  modal_extra_style <- if (mode %in% c("paired", "single", "report")) {
    tags$style(HTML("
      .modal-dialog.modal-lg { max-width: 1400px; width: 95%; }
    "))
  } else NULL

  # JS bridge wiring: report mode also needs the name/conc gathers.
  js_names_ns <- if (mode == "report") session$ns(names_id) else ""
  js_concs_ns <- if (mode == "report") session$ns(concs_id) else ""

  showModal(modalDialog(
    title = title,
    size = "l",
    modal_extra_style,
    modal_body,
    tags$script(.picker_js_single(session$ns(sel_id),
                                  js_names_ns,
                                  js_concs_ns)),
    footer = tagList(
      modalButton(i18n_r()$t("Cancel")),
      actionButton(ns(apply_id), i18n_r()$t("Apply"), class = "btn-primary")
    )
  ))

  # =========================================================================
  # SINGLE / REPORT modes: render the table
  # =========================================================================
  if (mode == "single") {
    output[[table_id]] <- DT::renderDataTable({
      .build_single_table(peak_data, max_peaks,
                          current_selection = current_selection,
                          disabled_rows = disabled_rows,
                          excluded_rows = excluded_rows,
                          # Compact single mode (Peak / RT / Area only).
                          include_extras = FALSE,
                          i18n_r = i18n_r, tablang = tablang,
                          disabled_tip = disabled_tip, show_group = show_group)
    })
  }
  if (mode == "report") {
    output[[table_id]] <- DT::renderDataTable({
      .build_report_table(peak_data, max_peaks,
                          current_selection = current_selection,
                          current_names = current_names,
                          current_concs = current_concs,
                          excluded_rows = excluded_rows,
                          conc_unit = conc_unit,
                          i18n_r = i18n_r, tablang = tablang)
    })
  }

  # Single + report mode chromatogram: markers appear at each selected
  # peak's apex as checkboxes are toggled. Uses a single (color, symbol)
  # pair for all selected peaks since there's no "pair" concept here —
  # just the set of selected peaks shown uniformly.
  if (mode %in% c("single", "report")) {
    # Toggle state for the "Show Peak IDs" button — when TRUE, render
    # bold colored numeric peak labels above each marker.
    show_peak_ids <- reactiveVal(FALSE)
    pick_obs[[length(pick_obs) + 1]] <- observeEvent(input[[toggle_ids_id]], {
      show_peak_ids(!show_peak_ids())
      # Update the button label to reflect the next-action verb.
      new_label <- if (isTRUE(show_peak_ids())) {
        i18n_r()$t("Hide Peak IDs")
      } else {
        i18n_r()$t("Show Peak IDs")
      }
      updateActionButton(session, toggle_ids_id, label = new_label,
                         icon = icon("tag"))
    }, ignoreInit = TRUE)

    # Defensive: if the caller didn't pass chromatogram_data (or it has
    # zero rows), surface a one-time notification so the issue is
    # visible rather than silent. The renderer still runs, but with
    # only the peak-apex markers, no signal trace.
    if (is.null(chromatogram_data) || nrow(chromatogram_data) == 0) {
      showNotification(
        i18n_r()$t("Chromatogram data not available — showing peak markers only."),
        type = "warning", duration = 5
      )
    }
    output[[chrom_id]] <- plotly::renderPlotly({
      # Resolve current selection. Fall back to current_selection on the
      # very first paint when the JS bridge hasn't yet populated input.
      sel <- if (is.null(input[[sel_id]])) current_selection else .parse_sel_csv(input[[sel_id]])

      have_chrom <- !is.null(chromatogram_data) && nrow(chromatogram_data) > 0
      time_col <- intensity_col <- NULL
      if (have_chrom) {
        cn <- colnames(chromatogram_data)
        numeric_cn <- cn[vapply(chromatogram_data, is.numeric, logical(1))]
        numeric_cn <- setdiff(numeric_cn, c("Peak_ID", "Peak_IDsec", "peak"))
        time_col <- if ("rtime" %in% cn) "rtime" else if (length(numeric_cn) >= 1) numeric_cn[1] else cn[1]
        rest <- setdiff(numeric_cn, time_col)
        intensity_col <- if ("intensity" %in% cn) "intensity" else if (length(rest) >= 1) rest[1] else cn[2]
      }

      p <- if (have_chrom) {
        plotly::plot_ly() %>%
          plotly::add_lines(
            x = chromatogram_data[[time_col]],
            y = chromatogram_data[[intensity_col]],
            line = list(color = "#444", width = 1.5),
            name = i18n_r()$t("Signal"),
            hoverinfo = "skip",
            showlegend = FALSE
          )
      } else {
        plotly::plot_ly()
      }

      # Add markers for selected peaks. Look up apex intensity from
      # ind_finmax for accurate Y placement (same approach as paired mode).
      ids_on <- isTRUE(show_peak_ids())
      if (have_chrom && length(sel) > 0 && "ind_finmax" %in% colnames(peak_data)) {
        rt_col <- if ("rt_finmax" %in% colnames(peak_data)) peak_data$rt_finmax else peak_data$rt_sigmax
        sel_valid <- sel[sel >= 1 & sel <= max_peaks]
        if (length(sel_valid) > 0) {
          xs <- rt_col[sel_valid]
          ys <- vapply(sel_valid, function(idx) {
            ind <- peak_data$ind_finmax[idx]
            if (is.na(ind) || ind < 1 || ind > nrow(chromatogram_data)) return(NA_real_)
            as.numeric(chromatogram_data[[intensity_col]][ind])
          }, numeric(1))
          p <- plotly::add_markers(
            p,
            x = xs, y = ys,
            marker = list(
              color = "#1f77b4", symbol = "circle", size = 14,
              line = list(color = "white", width = 1.5)
            ),
            text = sel_valid,
            hovertemplate = paste0(
              i18n_r()$t("Peak"), ": %{text}<br>",
              i18n_r()$t("RT"), ": %{x:.2f}<br>",
              i18n_r()$t("Signal"), ": %{y:.2f}<extra></extra>"
            ),
            showlegend = FALSE
          )
          # Optional bold-colored Peak ID labels above each marker.
          # `textposition = "top center"` places text with a small
          # native gap above the anchor point. We add a tiny extra
          # Y-shift (~1.5% of intensity range) so the digit sits just
          # above the marker without touching it, but not so far that
          # the connection becomes unclear.
          if (ids_on) {
            y_range <- if (have_chrom) {
              ivals <- chromatogram_data[[intensity_col]]
              max(ivals, na.rm = TRUE) - min(ivals, na.rm = TRUE)
            } else {
              y_max <- max(ys, na.rm = TRUE); y_min <- min(ys, na.rm = TRUE)
              if (is.finite(y_max) && is.finite(y_min)) y_max - y_min else 1
            }
            y_offset <- if (is.finite(y_range) && y_range > 0) y_range * 0.015 else 0
            p <- plotly::add_text(
              p,
              x = xs, y = ys + y_offset,
              text = as.character(sel_valid),
              textposition = "top center",
              textfont = list(
                color = "#1f77b4",
                size = 14,
                family = "Arial Black, sans-serif"
              ),
              showlegend = FALSE,
              hoverinfo = "skip",
              cliponaxis = FALSE
            )
          }
        }
      }

      plotly::layout(
        p,
        xaxis = list(title = i18n_r()$t("Retention Time (min)")),
        yaxis = list(title = i18n_r()$t("Intensity")),
        margin = list(l = 50, r = 10, t = 20, b = 50)
      ) %>%
        plotly::config(displayModeBar = FALSE)
    })
    # Ensure the chromatogram is rendered eagerly even if the modal's
    # output container isn't observed at registration time. Without this,
    # under certain race conditions the renderer never runs and the user
    # sees blank axes only.
    outputOptions(output, chrom_id, suspendWhenHidden = FALSE)
  }

  # =========================================================================
  # PAIRED mode: dynamic row state, pairs-table renderer, chromatogram plot
  # =========================================================================
  if (mode == "paired") {

    # Build initial rows from current_peaks1/2. If none, start with ONE empty row.
    initial_rows <- if (length(current_peaks1) > 0 && length(current_peaks1) == length(current_peaks2)) {
      lapply(seq_along(current_peaks1), function(i) {
        list(p1 = current_peaks1[i], p2 = current_peaks2[i])
      })
    } else {
      list(list(p1 = NA_integer_, p2 = NA_integer_))
    }

    # Two pieces of state, decoupled:
    #   row_count   : how many pair rows are visible (drives renderUI)
    #   initial_set : the (p1, p2) values to inject the FIRST time a given
    #                 row is rendered. After that, the selectInputs own the
    #                 state (Shiny re-creates them with the current value
    #                 when row_count grows; if a row's input already has a
    #                 value, that value sticks).
    row_count <- reactiveVal(length(initial_rows))
    # Map from row index -> list(p1, p2) of pre-fill values.
    # initial_seed is captured at modal open; on Add Pair we extend with NAs.
    initial_seed <- reactiveVal(initial_rows)

    # Visibility state: integer indices of pairs to HIDE in the chromatogram.
    hidden_pairs <- reactiveVal(integer(0))
    # Bus the click events from row-marker buttons.
    marker_click_id <- paste0("picker_marker_click_", picker_id_suffix)
    pick_obs[[length(pick_obs) + 1]] <- observeEvent(input[[marker_click_id]], {
      v <- input[[marker_click_id]]
      idx <- tryCatch({
        if (is.list(v)) as.integer(v$idx)
        else as.integer(v)
      }, warning = function(w) NA_integer_, error = function(e) NA_integer_)
      if (length(idx) != 1 || is.na(idx)) return()
      cur <- hidden_pairs()
      if (idx %in% cur) hidden_pairs(setdiff(cur, idx)) else hidden_pairs(c(cur, idx))
    }, ignoreInit = TRUE)

    # ---- Renderer: pairs UI -------------------------------------------
    # Re-renders only when row_count changes — values typed into the
    # selectInputs persist because we don't blow them away on every keystroke.
    #
    # Layout per row: [marker icon (clickable)] [Peak 1 dropdown] [Peak 2 dropdown] [×]
    # All vertically centered, all 34px tall, aligned along the same
    # horizontal baselines so there's no apparent vertical offset.
    rm_input_id <- paste0("picker_rmpair_row_", picker_id_suffix)
    output[[pairs_ui_id]] <- renderUI({
      n <- row_count()
      seeds <- initial_seed()
      hidden <- hidden_pairs()
      # Build peak choices excluding manually excluded peaks
      available_peaks <- setdiff(seq_len(max_peaks), excluded_rows)
      peak_choices <- c(setNames(list(""), "—"),
                        setNames(as.list(available_peaks), as.character(available_peaks)))

      # The selectInputs need their default 15px form-group bottom margin
      # neutralized so multiple rows stack cleanly. We also force their
      # height to exactly 34px so flex-row alignment with the marker
      # and × button is precise.
      style_block <- tags$style(HTML(sprintf("
        .lcqc-pair-row .form-group { margin-bottom: 0 !important; }
        .lcqc-pair-row .selectize-input,
        .lcqc-pair-row .form-control,
        .lcqc-pair-row select { height: 34px !important; min-height: 34px !important; }
        .lcqc-pair-row .selectize-input { line-height: 26px; padding-top: 3px; padding-bottom: 3px; }
        .lcqc-pair-marker {
          background: transparent; border: none; padding: 0; cursor: pointer;
          display: flex; align-items: center; justify-content: center;
          width: 28px; height: 34px;
        }
        .lcqc-pair-marker[data-hidden='1'] { opacity: 0.25; }
        .lcqc-pair-marker:hover { opacity: 0.7; }
        .lcqc-pair-marker[data-hidden='1']:hover { opacity: 0.5; }
        .lcqc-status-pill { min-height: 34px; display: inline-flex; align-items: center; }
      ")))

      sel_w <- "100%"   # let dropdowns fill their flex slot
      # Total row width should roughly match the [Add Pair][status pill] row.
      # We allocate: marker 28px + 4 + Peak1 + 4 + Peak2 + 4 + × 34px.

      header <- div(
        style = "display: flex; align-items: center; gap: 4px; font-weight: bold; margin-bottom: 4px;",
        div(style = "flex: 0 0 28px;"),
        div(style = "flex: 1 1 0;",  i18n_r()$t("Peak 1")),
        div(style = "flex: 1 1 0;",  i18n_r()$t("Peak 2")),
        div(style = "flex: 0 0 34px;")
      )

      rows_ui <- lapply(seq_len(n), function(i) {
        seed <- if (i <= length(seeds)) seeds[[i]] else list(p1 = NA_integer_, p2 = NA_integer_)
        st <- .pair_style(i)
        marker_html <- .pair_marker_svg(st$color, st$symbol)
        is_hidden <- if (i %in% hidden) 1 else 0
        marker_onclick <- sprintf(
          "Shiny.setInputValue('%s', {idx: %d, ts: Date.now()}, {priority: 'event'});",
          session$ns(marker_click_id), i
        )
        rm_onclick <- sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'});",
                              session$ns(rm_input_id), i)
        rm_disabled <- if (n <= 1) "disabled" else ""
        rm_btn <- sprintf(
          '<button type="button" class="btn btn-danger" %s onclick="%s" title="%s"
             style="height:34px; width:34px; padding:0; line-height:1; font-size:20px; font-weight:bold; display:flex; align-items:center; justify-content:center; flex: 0 0 34px;">&times;</button>',
          rm_disabled, rm_onclick, i18n_r()$t("Remove this pair")
        )
        # Marker button: clickable, sets opacity 0.25 when the pair is
        # hidden in the chromatogram.
        marker_btn <- sprintf(
          '<button type="button" class="lcqc-pair-marker" data-hidden="%d" onclick="%s" title="%s">%s</button>',
          is_hidden, marker_onclick, i18n_r()$t("Toggle pair markers"), marker_html
        )
        div(
          class = "lcqc-pair-row",
          style = "display: flex; align-items: center; gap: 4px; margin-bottom: 6px;",
          HTML(marker_btn),
          div(style = "flex: 1 1 0; min-width: 0;",
              selectInput(ns(paste0(p1_prefix, "_", i)), label = NULL,
                          choices = peak_choices,
                          selected = if (is.na(seed$p1)) "" else as.character(seed$p1),
                          width = sel_w)
          ),
          div(style = "flex: 1 1 0; min-width: 0;",
              selectInput(ns(paste0(p2_prefix, "_", i)), label = NULL,
                          choices = peak_choices,
                          selected = if (is.na(seed$p2)) "" else as.character(seed$p2),
                          width = sel_w)
          ),
          HTML(rm_btn)
        )
      })
      # Wrap rows in a scrollable container with max-height matching chromatogram
      # (approximately 400px to match the plotly height)
      scrollable_rows <- div(
        style = "max-height: 400px; overflow-y: auto; overflow-x: hidden; padding-right: 4px;",
        do.call(tagList, rows_ui)
      )
      tagList(style_block, header, scrollable_rows)
    })

    # ---- Helper to read current pair state from inputs ---------------
    read_pairs <- function() {
      n <- row_count()
      lapply(seq_len(n), function(i) {
        v1 <- input[[paste0(p1_prefix, "_", i)]]
        v2 <- input[[paste0(p2_prefix, "_", i)]]
        list(
          p1 = if (is.null(v1) || !nzchar(v1)) NA_integer_ else as.integer(v1),
          p2 = if (is.null(v2) || !nzchar(v2)) NA_integer_ else as.integer(v2)
        )
      })
    }

    # ---- Add Pair handler ---------------------------------------------
    pick_obs[[length(pick_obs) + 1]] <- observeEvent(input[[addpair_id]], {
      cur_n <- row_count()
      if (cur_n >= length(.lcqc_pair_palette)) {
        showNotification(
          sprintf(i18n_r()$t("Maximum %d pairs supported."), length(.lcqc_pair_palette)),
          type = "warning"
        )
        return()
      }
      # Snapshot current dropdown values so they aren't lost when renderUI re-fires.
      seeds <- read_pairs()
      seeds <- c(seeds, list(list(p1 = NA_integer_, p2 = NA_integer_)))
      initial_seed(seeds)
      row_count(cur_n + 1)
    })

    # ---- Per-row Remove handler ---------------------------------------
    # Listens for the JS button click that fires Shiny.setInputValue with
    # the row index to remove. We always keep at least one row.
    pick_obs[[length(pick_obs) + 1]] <- observeEvent(input[[rm_input_id]], {
      idx <- input[[rm_input_id]]
      cur_n <- row_count()
      if (is.null(idx) || cur_n <= 1) return()
      idx <- as.integer(idx)
      if (is.na(idx) || idx < 1 || idx > cur_n) return()
      seeds <- read_pairs()
      seeds <- seeds[-idx]
      initial_seed(seeds)
      row_count(cur_n - 1)
    }, ignoreInit = TRUE)

    # ---- Delete All handler -------------------------------------------
    # The button fires this only after a confirm() dialog accept on the
    # client side (see the tags$button onclick). We reset to a single
    # empty row and clear any hidden_pairs state.
    pick_obs[[length(pick_obs) + 1]] <- observeEvent(input[[deleteall_id]], {
      initial_seed(list(list(p1 = NA_integer_, p2 = NA_integer_)))
      row_count(1)
      hidden_pairs(integer(0))
      showNotification(
        i18n_r()$t("All pairs cleared."),
        type = "message", duration = 3
      )
    }, ignoreInit = TRUE)

    # ---- Chromatogram plot --------------------------------------------
    output[[chrom_id]] <- plotly::renderPlotly({
      rows <- read_pairs()  # depends on row_count + each selectInput

      # Base plot: the chromatogram trace.
      # Detect time + intensity columns dynamically — the user's data
      # may use any column names. Strategy:
      #   1. If standard names "rtime"/"intensity" are present, use them.
      #   2. Otherwise pick the first two NUMERIC columns (excluding
      #      anything that looks like a peak-id column).
      # --- Resolve which columns of chromatogram_data hold time + intensity.
      have_chrom <- !is.null(chromatogram_data) && nrow(chromatogram_data) > 0
      time_col <- intensity_col <- NULL
      if (have_chrom) {
        cn <- colnames(chromatogram_data)
        # Standard internal names first; otherwise the first two NUMERIC
        # columns that aren't peak-id columns.
        numeric_cn <- cn[vapply(chromatogram_data, is.numeric, logical(1))]
        numeric_cn <- setdiff(numeric_cn, c("Peak_ID", "Peak_IDsec", "peak"))
        time_col <- if ("rtime" %in% cn) "rtime" else if (length(numeric_cn) >= 1) numeric_cn[1] else cn[1]
        rest <- setdiff(numeric_cn, time_col)
        intensity_col <- if ("intensity" %in% cn) "intensity" else if (length(rest) >= 1) rest[1] else cn[2]
      }

      hidden <- hidden_pairs()  # take reactive dependency

      # Base plot: the chromatogram trace.
      # Bolder line (color #444, width 1.5) so the signal is clearly
      # visible behind the colored peak markers.
      p <- if (have_chrom) {
        plotly::plot_ly() %>%
          plotly::add_lines(
            x = chromatogram_data[[time_col]],
            y = chromatogram_data[[intensity_col]],
            line = list(color = "#444", width = 1.5),
            name = i18n_r()$t("Signal"),
            hoverinfo = "skip",
            showlegend = FALSE
          )
      } else {
        plotly::plot_ly()
      }
      rt_col <- if ("rt_finmax" %in% colnames(peak_data)) peak_data$rt_finmax else peak_data$rt_sigmax

      # Y coordinate of each peak: look up the chromatogram INTENSITY at
      # the peak's apex INDEX (peak_data$ind_finmax). top_pa is peak AREA,
      # NOT apex height — using it would put the marker at the baseline.
      get_apex_y <- function(peak_idx) {
        if (!have_chrom) return(NA_real_)
        if (!"ind_finmax" %in% colnames(peak_data)) return(NA_real_)
        ind <- peak_data$ind_finmax[peak_idx]
        if (is.null(ind) || is.na(ind) || ind < 1 || ind > nrow(chromatogram_data)) return(NA_real_)
        as.numeric(chromatogram_data[[intensity_col]][ind])
      }

      # Per-pair markers. X = peak apex RT; Y = peak apex INTENSITY.
      # Pairs in hidden_pairs() are drawn with reduced opacity (still
      # visible in the legend, but visually de-emphasized). The legend's
      # own click-to-toggle behavior is suppressed below via
      # layout(legend = list(itemclick = FALSE)) so the row markers are
      # the sole toggle UI.
      for (i in seq_along(rows)) {
        r <- rows[[i]]
        if (is.na(r$p1) || is.na(r$p2)) next
        if (r$p1 < 1 || r$p1 > max_peaks || r$p2 < 1 || r$p2 > max_peaks) next
        # If this pair is toggled OFF via the row marker button, skip
        # the trace entirely so it COMPLETELY disappears from the plot.
        if (i %in% hidden) next
        style <- .pair_style(i)
        xs <- rt_col[c(r$p1, r$p2)]
        ys <- c(get_apex_y(r$p1), get_apex_y(r$p2))
        p <- plotly::add_markers(
          p,
          x = xs, y = ys,
          name = sprintf(i18n_r()$t("Pair %d (%d-%d)"), i, r$p1, r$p2),
          marker = list(
            color = style$color,
            symbol = style$symbol,
            size = 14,
            line = list(color = "white", width = 1.5)
          ),
          showlegend = FALSE,
          hovertemplate = paste0(
            "<b>", sprintf(i18n_r()$t("Pair %d"), i), "</b><br>",
            i18n_r()$t("Peak"), ": %{text}<br>",
            i18n_r()$t("RT"), ": %{x:.2f}<br>",
            i18n_r()$t("Signal"), ": %{y:.2f}<extra></extra>"
          ),
          text = c(r$p1, r$p2)
        )
      }

      # Per-trace showlegend=FALSE on the line trace and add_markers calls
      # below, plus layout(showlegend = FALSE), removes the legend
      # entirely. The user toggles pair visibility via row marker
      # buttons, so the plot legend would be redundant.
      plotly::layout(
        p,
        xaxis = list(title = i18n_r()$t("Retention Time (min)")),
        yaxis = list(title = i18n_r()$t("Intensity")),
        margin = list(l = 50, r = 10, t = 20, b = 50),
        showlegend = FALSE
      ) %>%
        plotly::config(displayModeBar = FALSE)
    })
  }

  # =========================================================================
  # Validation reactive
  # =========================================================================
  validate <- reactive({
    if (mode %in% c("single", "report")) {
      sel <- if (is.null(input[[sel_id]])) current_selection else .parse_sel_csv(input[[sel_id]])
      if (length(sel) == 0) {
        return(list(ok = FALSE,
                    msg = i18n_r()$t("Select at least one peak."),
                    class = "info"))
      }
      return(list(ok = TRUE,
                  msg = sprintf(i18n_r()$t("Ready: %d peaks selected"), length(sel)),
                  class = "success"))
    } else {
      # paired — check the in-memory pair rows.
      rows <- read_pairs()
      complete <- vapply(rows, function(r) {
        !is.na(r$p1) && !is.na(r$p2) && r$p1 != r$p2 && r$p1 >= 1 && r$p2 >= 1
      }, logical(1))
      if (!any(complete)) {
        return(list(ok = FALSE,
                    msg = i18n_r()$t("Define at least one pair with two distinct peaks."),
                    class = "info"))
      }
      # Look for invalid rows (only one of two peaks selected, or same-peak).
      part_filled <- vapply(rows, function(r) {
        any_filled <- !is.na(r$p1) || !is.na(r$p2)
        any_missing <- is.na(r$p1) || is.na(r$p2)
        is_self <- !is.na(r$p1) && !is.na(r$p2) && r$p1 == r$p2
        (any_filled && any_missing) || is_self
      }, logical(1))
      if (any(part_filled)) {
        return(list(ok = FALSE,
                    msg = i18n_r()$t("One or more pair rows are incomplete or invalid (same peak in both columns)."),
                    class = "warning"))
      }
      # Detect duplicates among complete pairs.
      keys <- vapply(rows[complete], function(r) {
        sprintf("%d-%d", min(r$p1, r$p2), max(r$p1, r$p2))
      }, character(1))
      if (length(keys) != length(unique(keys))) {
        return(list(ok = FALSE,
                    msg = i18n_r()$t("Duplicate pairs detected. Each pair must be unique."),
                    class = "warning"))
      }
      return(list(ok = TRUE,
                  msg = sprintf(i18n_r()$t("Ready: %d peak pair(s) defined."), sum(complete)),
                  class = "success"))
    }
  })

  output[[valid_id]] <- renderUI({
    v <- validate()
    cls <- switch(v$class,
                  info = "alert alert-info lcqc-status-pill",
                  warning = "alert alert-warning lcqc-status-pill",
                  success = "alert alert-success lcqc-status-pill",
                  "alert alert-secondary lcqc-status-pill")
    ico <- switch(v$class,
                  info = "info-circle",
                  warning = "exclamation-triangle",
                  success = "check-circle",
                  "info-circle")
    # Sized to its text content (display: inline-flex via .lcqc-status-pill
    # in the paired modal CSS block; falls back to inline-block elsewhere).
    div(class = cls,
        style = "display: inline-flex; align-items: center; padding: 4px 12px; margin: 0; min-height: 34px;",
        icon(ico), HTML("&nbsp;"), v$msg)
  })

  # ---- Apply button enable/disable ----------------------------------------
  pick_obs[[length(pick_obs) + 1]] <- observe({
    shinyjs::toggleState(apply_id, condition = isTRUE(validate()$ok))
  })

  # =========================================================================
  # Apply handler
  # =========================================================================
  pick_obs[[length(pick_obs) + 1]] <- observeEvent(input[[apply_id]], {
    if (mode %in% c("single", "report")) {
      sel <- .parse_sel_csv(input[[sel_id]])
      if (mode == "single") {
        on_apply(sel)
      } else {
        # report — names and concs were gathered by the JS bridge into
        # input[[names_id]] / input[[concs_id]] as "row=val;row=val" CSVs.
        name_map <- .parse_kv_csv(input[[names_id]])
        conc_map <- .parse_kv_csv(input[[concs_id]])
        nm <- vapply(sel, function(p) {
          v <- name_map[as.character(p)]
          if (is.null(v) || is.na(v)) "" else as.character(v)
        }, character(1))
        cc <- vapply(sel, function(p) {
          v <- conc_map[as.character(p)]
          if (is.null(v) || is.na(v) || !nzchar(v)) return(NA_real_)
          out <- suppressWarnings(as.numeric(v))
          if (is.na(out)) NA_real_ else out
        }, numeric(1))
        on_apply(sel, nm, cc)
      }
    } else {
      # paired
      rows <- read_pairs()
      complete <- vapply(rows, function(r) {
        !is.na(r$p1) && !is.na(r$p2) && r$p1 != r$p2
      }, logical(1))
      kept <- rows[complete]
      if (length(kept) == 0) return()
      peak_rts <- if ("rt_finmax" %in% colnames(peak_data)) peak_data$rt_finmax else peak_data$rt_sigmax
      peaks1 <- integer(0); peaks2 <- integer(0)
      for (r in kept) {
        # Earlier-eluting → peaks1; later → peaks2.
        # Handle NA RT values explicitly: if either RT is NA, keep original order
        # (can't determine elution order without valid retention times).
        rt1 <- peak_rts[r$p1]
        rt2 <- peak_rts[r$p2]
        if (is.na(rt1) || is.na(rt2)) {
          # Can't compare - keep user-specified order
          peaks1 <- c(peaks1, r$p1); peaks2 <- c(peaks2, r$p2)
        } else if (rt1 > rt2) {
          # p1 elutes later, so swap to put earlier-eluting peak in peaks1
          peaks1 <- c(peaks1, r$p2); peaks2 <- c(peaks2, r$p1)
        } else {
          # p1 elutes first or same time - keep original order
          peaks1 <- c(peaks1, r$p1); peaks2 <- c(peaks2, r$p2)
        }
      }
      on_apply(peaks1, peaks2)
    }
    removeModal()
  }, ignoreInit = TRUE)

  session$userData[[obs_key]] <- pick_obs
  invisible(NULL)
}
