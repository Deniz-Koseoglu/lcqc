# helper.R
library(jsonlite)
add_annotations_from_table <- function(p, showAnnotations, peak_table_data, chromatogram_data, rtime_col, name_col, time_col, intensity_col, tolerance = 0.01, custom_peakname = "Peaks") {
  if (showAnnotations) {
    if (!is.null(peak_table_data) && nrow(peak_table_data) > 0) {
      if (is.na(name_col)) {
        name_col <- "Name"
        peak_table_data$Name <- ""
      }
      peak_times <- numeric(nrow(peak_table_data))
      peak_intensities <- numeric(nrow(peak_table_data))
      hover_texts <- character(nrow(peak_table_data))
      for (i in seq_len(nrow(peak_table_data))) {
        retention_time <- peak_table_data[[rtime_col]][i]
        peak_name <- as.character(peak_table_data[[name_col]][i])
        if (!is.na(retention_time) && is.numeric(retention_time)) {
          time_diff <- abs(chromatogram_data[[time_col]] - retention_time)
          closest_index <- which.min(time_diff)
          closest_time <- chromatogram_data[[time_col]][closest_index]
          peak_intensity <- chromatogram_data[[intensity_col]][closest_index]
          if (time_diff[closest_index] <= tolerance) {
            peak_times[i] <- closest_time
            peak_intensities[i] <- peak_intensity
            hover_texts[i] <- peak_name
          } else {
            peak_times[i] <- NA
            peak_intensities[i] <- NA
            hover_texts[i] <- ""
          }
        } else {
          peak_times[i] <- NA
          peak_intensities[i] <- NA
          hover_texts[i] <- ""
        }
      }
      p <- p %>% add_trace(
        x = peak_times,
        y = peak_intensities,
        type = "scatter",
        mode = "markers",
        marker = list(color = "red", symbol = "inverted-triangle"),
        text = hover_texts,
        hoverinfo = "text",
        name = custom_peakname
      )
    }
  }
  return(p)
}


safe_return <- function(data, element = NULL) {
  # Get the actual data to check
  actual_data <- if (!is.null(element)) {
    data[[element]]
  } else {
    data
  }

  # Check for NULL
  if (is.null(actual_data)) {
    return(NULL)
  }

  # Check for empty data structures (data.frame, tibble, vector)
  if (is.data.frame(actual_data) || is.list(actual_data)) {
    if (nrow(actual_data) == 0) {
      return(NULL)
    }
  } else if (is.vector(actual_data)) {
    if (length(actual_data) == 0 || all(is.na(actual_data)) || all(actual_data %in% c("NA", "0-00-0"))) {
      return(NULL)
    }
  }

  # If none of the above conditions are met, return the actual data
  return(actual_data)
}




get_num_or_auto <- function(value) {

  if (is.character(value) && value == "auto") {
    return("auto")
  } else {

    numeric_value <- suppressWarnings(as.numeric(value))


    if (!is.na(numeric_value)) {
      return(numeric_value)
    } else {

      return("auto")
    }
  }
}

# Parser Function (Secure Implementation)
# The peaks are sorted and given once each, except with keep_order = TRUE
# (the Peaks 1 / Peaks 2 boxes of peak pairs in Performance Metrics: the n-th
# peaks of the two boxes form a pair, so their order and repeats are kept).
# tr(text) translates the error messages (e.g. function(x) i18n_r()$t(x)).
# The one definition of the app (Peak Symmetry, Performance Metrics, Report).
parse_peak_indices <- function(text, max_peaks, keep_order = FALSE, tr = function(x) x) {
  if (is.null(text) || trimws(text) == "") return(integer(0))

  text <- tolower(gsub("\\s+", "", text))  # Remove whitespace and convert to lowercase

  if (text == "all") {
    return("all") # Return "all" string directly
  }

  parts <- unlist(strsplit(text, ","))

  indices <- integer(0)
  for (part in parts) {
    if (grepl("^\\d+:\\d+$", part)) {  # Range validation
      range_parts <- as.integer(strsplit(part, ":")[[1]])
      if (length(range_parts) == 2 && !anyNA(range_parts)) {
        indices <- c(indices, seq(range_parts[1], range_parts[2]))
      } else {
        stop(tr("Invalid range format: "), part)
      }
    } else if (grepl("^\\d+$", part)) {  # Single number
      idx <- as.integer(part)
      if (!is.na(idx)) indices <- c(indices, idx)
    } else {
      stop(tr("Invalid format: '"), part, tr("'. Use numbers and ranges (e.g., 1,2,5:7) or 'all'"))
    }
  }

  if (!keep_order) indices <- sort(unique(indices))

  # Bounds validation
  if (any(indices < 1 | indices > max_peaks)) {
    invalid <- indices[indices < 1 | indices > max_peaks]
    stop(tr("Peak indices out of range ("), paste(invalid, collapse=", "),
         tr("). Valid range: 1-"), max_peaks)
  }

  indices
}

# ---- peak numbers after manual peak edits (design/peak_editor_spec.md 5.5) ----
# After Apply in the peak editor of tab 4 the peaks are renumbered (session$userData$lcqc_pe_renumber$map: element k = the new
# number of peak k, NA when the edits deleted it or merged it into a neighbour). The peak list 'text' of a peak-number field in the
# new numbers; peaks in 'drop' (the exclusions after Apply) are left out too. NULL when the text holds no peak numbers that can be
# read (empty, "all", a typing error or a number that is not a peak: left as it is); else list(text = the new list ("," separated),
# new = the new number of each peak of the old list, keep = which of them stay, gone = the old numbers whose peak is gone).
lcqc_pe_remap_list <- function(text, map, drop = integer(0), keep_order = TRUE) {
  idx <- tryCatch(parse_peak_indices(text, length(map), keep_order = keep_order), error = function(e) NULL)
  if (is.null(idx) || identical(idx, "all") || !length(idx)) return(NULL)
  new <- as.integer(map[idx])
  keep <- !is.na(new) & !(new %in% drop)
  list(text = paste(new[keep], collapse = ","), new = new, keep = keep, gone = as.integer(idx[is.na(new)]))
}
# The same for the two boxes of peak pairs (Peaks 1 / Peaks 2): the n-th peaks of the two boxes form a pair, so a pair is dropped
# when either of its peaks is gone (or excluded). Boxes of different lengths are renumbered each on its own. list(a, b), as above.
lcqc_pe_remap_pairs <- function(text1, text2, map, drop = integer(0)) {
  a <- lcqc_pe_remap_list(text1, map, drop)
  b <- lcqc_pe_remap_list(text2, map, drop)
  if (!is.null(a) && !is.null(b) && length(a$keep) == length(b$keep)) {
    k <- a$keep & b$keep
    a$keep <- k; b$keep <- k
    a$text <- paste(a$new[k], collapse = ","); b$text <- paste(b$new[k], collapse = ",")
  }
  list(a = a, b = b)
}
# One peak number 'v' (a dead-time peak, a reference peak) in the new numbers: NULL when 'v' is not a peak number of the old result
# (left as it is), else the new number (NA: the peak is gone)
lcqc_pe_remap_one <- function(v, map) {
  v <- suppressWarnings(as.numeric(v))
  if (length(v) != 1 || is.na(v) || v != round(v) || v < 1 || v > length(map)) return(NULL)
  as.integer(map[v])
}

merge_translation_jsons <- function(
    dir_path = "./www/i18n/",
    output_filename = "translation.json",
    exclude_files = output_filename,
    special_keys = c("cultural_date_format", "languages"),
    verbose = FALSE, # New parameter: to show outputs
    output_dir = dir_path # Where the merged file is written (the app uses a temp folder: the install may be read-only)
) {
    # Ensure dir_path ends with a slash
    if (!endsWith(dir_path, "/")) {
        dir_path <- paste0(dir_path, "/")
    }
    if (!endsWith(output_dir, "/")) {
        output_dir <- paste0(output_dir, "/")
    }
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    output_filepath <- paste0(output_dir, output_filename)
    # Special keys are read from the merged file shipped next to the per-tab JSONs
    source_filepath <- paste0(dir_path, output_filename)
    if (verbose) {
        print(paste0("merge_translation_jsons is running. Output file: ", output_filepath)) # Debug print
    }

    # 1. Pull special keys (languages, cultural_date_format) from the
    # existing translation.json IF it exists — these come from a top-level
    # config not present in per-tab JSONs and we want to preserve them.
    #
    # NOTE: we deliberately do NOT seed merged_translation_list from the
    # existing file. The previous behaviour was additive-only: any
    # translation entry in the old translation.json was kept forever,
    # even if the per-tab JSON had since been edited. That caused stale
    # translations (and likely the tooltip "length-3 in coercion" crash
    # when shiny.i18n indexed into a duplicated-rownames data.frame).
    # Now the merge always rebuilds the translation block fresh from the
    # per-tab JSON files on every run.
    # Safe defaults for the special keys (cultural_date_format,
    # languages). These get used when translation.json is missing or
    # unreadable — for instance when the user deletes it to force a
    # clean rebuild after editing per-tab JSONs. Without these defaults
    # the merged file would have no header and the i18n Translator
    # would not know which languages exist, breaking the app at startup.
    special_key_defaults <- list(
        cultural_date_format = "%d-%m-%Y",
        languages = list("en", "ru", "tr")
    )
    special_key_values <- list()
    if (file.exists(source_filepath)) {
        tryCatch({
            current_main_json <- jsonlite::read_json(source_filepath, simplifyVector = FALSE)
            for (key in special_keys) {
                if (!is.null(current_main_json[[key]])) {
                    special_key_values[[key]] <- current_main_json[[key]]
                }
            }
        }, error = function(e) {
            message("Warning: Could not read existing ", output_filename, " for special keys. Error: ", e$message)
        })
    }
    # Fill in any missing special keys from the defaults. This is what
    # makes deleting translation.json safe.
    for (key in special_keys) {
        if (is.null(special_key_values[[key]]) && !is.null(special_key_defaults[[key]])) {
            special_key_values[[key]] <- special_key_defaults[[key]]
        }
    }

    # 2. Discover and read all other JSON files. Build the merged list
    # from scratch each run; within-run dedup by English key prevents a
    # single key appearing twice if the same key was (accidentally)
    # placed in multiple per-tab JSONs.
    all_files <- list.files(dir_path, pattern = "\\.json$", full.names = TRUE)
    files_to_merge <- setdiff(all_files, c(output_filepath, source_filepath))
    merged_translation_list <- list()
    existing_lookup <- list()
    if (verbose) {
        print(paste0("Number of files to merge: ", length(files_to_merge))) # Debug print
    }

    for (file_path in files_to_merge) {
        if (basename(file_path) %in% exclude_files) {
            next
        }
        if (verbose) {
            print(paste0("Processing file: ", basename(file_path))) # Debug print
        }
        tryCatch({
            json_data <- jsonlite::read_json(file_path, simplifyVector = FALSE)
            if (!is.null(json_data$translation)) {
                for (item in json_data$translation) {
                    if (!is.null(item$en) && is.null(existing_lookup[[item$en]])) {
                        # Only add if not already seen in THIS merge run.
                        merged_translation_list <- c(merged_translation_list, list(item))
                        existing_lookup[[item$en]] <- item
                        if (verbose) {
                            print(paste0("Translation added (EN): ", item$en))
                        }
                    } else if (!is.null(item$en)) {
                        if (verbose) {
                            print(paste0("Duplicate skipped (EN): ", item$en))
                        }
                    }
                }
            }
        }, error = function(e) {
            message("Warning: Could not read or parse ", basename(file_path), ". Error: ", e$message)
        })
    }

    # 3. Reconstruct the final JSON with preserved special keys and merged translations
    final_json_content <- list(translation = merged_translation_list)
    for (key in names(special_key_values)) {
        final_json_content[[key]] <- special_key_values[[key]]
    }

    # Reorder elements to ensure special keys are at the top if they were originally
    ordered_final_json_content <- list()
    for (key in special_keys) {
        if (!is.null(final_json_content[[key]])) {
            ordered_final_json_content[[key]] <- final_json_content[[key]]
        }
    }
    ordered_final_json_content[["translation"]] <- final_json_content[["translation"]]
    for (key in names(final_json_content)) {
        if (!(key %in% names(ordered_final_json_content))) {
            ordered_final_json_content[[key]] <- final_json_content[[key]]
        }
    }

    # 4. Write the result back to translation.json
    tryCatch({
        jsonlite::write_json(ordered_final_json_content, output_filepath, pretty = TRUE, auto_unbox = TRUE)
        message("Translation files successfully merged into ", output_filename, ".")
        if (verbose) {
            print(paste0("Total number of translation entries: ", length(ordered_final_json_content$translation))) # Debug print final count
        }
    }, error = function(e) {
        message("Error: Could not write to ", output_filename, " file. Error: ", e$message)
    })
}

#FUNCTION TO CUSTOMIZE THE COPY BUTTON OF THE BUTTONS EXTENSION (DT PACKAGE)
copy_button_no_popup <- function(copy_label = "Copy", copied_label = "Copied!") {
  JS(sprintf("
      function (e, dt, node, config) {
        // Temporarily disable the info popup
        var oldInfo = dt.buttons.info;
        dt.buttons.info = function() {};

        // Perform copy without popup
        $.fn.dataTable.ext.buttons.copyHtml5.action.call(this, e, dt, node, config);

        // Restore the original info function
        dt.buttons.info = oldInfo;

        // Change button text to a green check mark
        $(node).html('<span style=\\\"color:green;\\\">✔ %s</span>');

        // Revert after 2 seconds
        setTimeout(function(){
          $(node).html('%s');
        }, 2000);
      }
    ",
             copied_label, copy_label
  ))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION TO TOGGLE UNUSED OUTPUT TABS
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
toggle_tab_enabled <- function(
    session,
    tabset_id,
    tab_value,
    enabled,
    fallback_tab = NULL
) {
  tab_selector <- sprintf("a[data-value='%s']", tab_value)

  if (isTRUE(enabled)) {

    # Enable the tab
    shinyjs::enable(selector = tab_selector)

  } else {

    # If currently active, move away first
    if (!is.null(fallback_tab) &&
        identical(session$input[[tabset_id]], tab_value)) {

      updateTabsetPanel(
        session,
        inputId = tabset_id,
        selected = fallback_tab
      )
    }

    # Disable the tab
    shinyjs::disable(selector = tab_selector)
  }
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Which of the later tabs are open
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The later tabs and the step each one needs (sync$<step>$completed).
lcqc_tab_needs <- c(bline = "infile", smooth = "baseline", pdet = "smoothing", integ = "peak_detection",
                    dconv = "integration", psym = "integration", perf = "integration", rpr = "metrics")
# TRUE/FALSE for each later tab, from 'done': a list of the steps' completed
# flags (infile, baseline, smoothing, ...). A tab is open while there is an
# input chromatogram and the step it needs is done. The Data Import tab marks
# all later steps as not done whenever the chromatogram it passes on changes,
# so 'done' always refers to the chromatogram in use.
lcqc_open_tabs <- function(done) {
  ok <- function(step) isTRUE(done[[step]])
  vapply(lcqc_tab_needs, function(step) ok("infile") && ok(step), logical(1))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: ShinyJs disableTab extension
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
distabs <- function() {
  jscode <- "
shinyjs.disableTab = function(name) {
  var tab = $('.nav li a[data-value=' + name + ']');
  tab.bind('click.tab', function(e) {
    e.preventDefault();
    return false;
  });
  tab.addClass('tab-disabled');
}

shinyjs.enableTab = function(name) {
  var tab = $('.nav li a[data-value=' + name + ']');
  tab.unbind('click.tab');
  tab.removeClass('tab-disabled');
}
"

# .nav li a.disabled {
#   background-color: #eee !important;
#     opacity: 0.2;
# };

css <- "
.tab-disabled {
  opacity: 0.5;
  cursor: not-allowed;
}
"
return(list(jscode = jscode, css = css))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# DATATABLE HELPER FUNCTIONS
#
# These functions reduce boilerplate in server modules that render DataTables.
# They centralize the language strings and button configurations so any future
# changes (new buttons, new translations) only need to be made in one place.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' Create DataTable language configuration
#'
#' Returns a list suitable for the `language` option of DT::datatable().
#' All strings are translated via the provided i18n object.
#'
#' @param i18n The i18n translator object (reactive or non-reactive).
#'             If you have i18n_r() (the reactive wrapper), pass i18n_r()
#'             to get the unwrapped translator.
#' @return A list of DataTables language options.
#'
#' @examples
#' \dontrun{
#' # In a reactive context (e.g., renderDT):
#' tablang <- reactive({ create_datatable_language(i18n_r()) })
#'
#' DT::datatable(data, options = list(language = tablang()))
#' }
create_datatable_language <- function(i18n) {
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
      sFirst = i18n$t("First"),
      sPrevious = i18n$t("Previous"),
      sNext = i18n$t("Next"),
      sLast = i18n$t("Last")
    ),
    oAria = list(
      sSortAscending = i18n$t(": activate to sort column ascending"),
      sSortDescending = i18n$t(": activate to sort column descending")
    )
  )
}

#' Create DataTable export buttons configuration
#'
#' Returns a list of button configurations for DT's Buttons extension.
#' Includes Copy, CSV, Excel, and PDF buttons with translated labels and
#' timestamped filenames.
#'
#' @param i18n The i18n translator object (reactive or non-reactive).
#' @param table_name Base name for exported files (e.g., "chromatogram").
#'                   The actual filename will include a timestamp.
#' @return A list of button configurations for the `buttons` option.
#'
#' @examples
#' \dontrun{
#' # In a DT::datatable() call:
#' DT::datatable(data,
#'   extensions = "Buttons",
#'   options = list(
#'     dom = "Bfrtip",
#'     buttons = create_datatable_buttons(i18n_r(), "results")
#'   )
#' )
#' }
create_datatable_buttons <- function(i18n, table_name) {
  list(
    list(
      extend = "copy",
      text = i18n$t("Copy"),
      titleAttr = i18n$t("Copy"),
      action = copy_button_no_popup(
        copy_label = i18n$t("Copy"),
        copied_label = i18n$t("Copied!")
      )
    ),
    list(extend = "csv", filename = generate_filename_with_timestamp(table_name)),
    list(extend = "excel", filename = generate_filename_with_timestamp(table_name)),
    list(extend = "pdf", filename = generate_filename_with_timestamp(table_name))
  )
}

#' Generate a filename with timestamp
#'
#' Creates a filename with the current date/time appended for unique exports.
#'
#' @param base_name Base name for the file (e.g., "chromatogram", "results").
#' @return A string like "chromatogram_2024-01-15_14-30-25".
generate_filename_with_timestamp <- function(base_name) {
  paste0(base_name, "_", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
}

# The user's home folder, never fatal. R garbles a home path with non-ASCII letters on some Windows PCs
# (user "Türker Ayan" -> "C:\Users\T rker Ayan\Documents"), and dir.exists()/normalizePath() on it then throw
# "file name conversion problem -- name too long?", which closed every session in simdisR 0.1.1. Each candidate
# is checked in its own tryCatch; the first usable one wins, tempdir() as the last resort (R made that one work).
# attr(, "home") is FALSE when the result is not the real home folder (the Home picker root is then left out).
lcqc_home <- function(winslash = "\\") {
  safe <- function(p) tryCatch({
    if (is.character(p) && length(p) == 1 && !is.na(p) && nzchar(p) && dir.exists(p))
      suppressWarnings(normalizePath(p, winslash = winslash, mustWork = FALSE)) else NA_character_
  }, error = function(e) NA_character_)
  h <- safe(tryCatch(path.expand("~"), error = function(e) NA_character_))
  if (!is.na(h)) return(structure(h, home = TRUE))
  h <- safe(Sys.getenv("USERPROFILE"))
  if (!is.na(h)) return(structure(h, home = TRUE))
  structure(normalizePath(tempdir(), winslash = winslash, mustWork = FALSE), home = FALSE)
}

# shinyFiles directory-picker roots: the home folder (only when R can use it) plus the local drives.
lcqc_roots <- function() {
  h <- lcqc_home()
  if (isTRUE(attr(h, "home"))) c(Home = as.vector(h), lcqc_get_volumes()) else lcqc_get_volumes()
}

# Hang-proof replacement for shinyFiles::getVolumes()() — builds the shinyFiles directory-picker roots
# WITHOUT letting a slow drive stall app startup. Every stock enumeration method BLOCKS on this machine:
# shinyFiles shells out to `wmic logicaldisk get VolumeName`, and probing letters via dir.exists() or asking
# .NET's GetLogicalDrives() all stall for ~2-3 MINUTES on G:, which is a Google Drive (a cloud virtual drive
# whose first touch wakes the sync engine). Both the export module (export_server.R) and the report module
# (tab9_report_server.R) build their roots EAGERLY at init (volumes <- c(Home = ..., getVolumes()())), so that
# stall freezes server() before waiter_hide() runs and the app is stuck forever on the loading splash.
#
# Strategy: (1) env-derived roots (pure string ops, zero filesystem access) are ALWAYS included — the system
# drive, the home drive, and the drive the app runs from. (2) To also surface other LOCAL drives (e.g. D:)
# without risking the hang, a short-lived CHILD process probes A..Z IN ORDER and appends each existing letter
# as it finds it; the parent gives it a brief window, then kills it and harvests whatever it confirmed. Fast
# local drives are recorded before the probe reaches a slow cloud/virtual drive and hangs, so they're
# included and the slow one is simply skipped. The APP process never stats any drive. Cached per session.
.lcqc_vol_cache <- new.env(parent = emptyenv())
lcqc_get_volumes <- function() {
  if (.Platform$OS.type != "windows") return(c(Computer = "/"))
  if (!is.null(.lcqc_vol_cache$v)) return(.lcqc_vol_cache$v)

  as_root <- function(p) {
    p <- toupper(trimws(p))
    if (grepl("^[A-Z]:", p)) paste0(substr(p, 1, 2), "/") else NA_character_
  }
  drives <- stats::na.omit(c(
    as_root(Sys.getenv("SystemDrive")),   # usually C:
    as_root(Sys.getenv("HOMEDRIVE")),     # user's home drive
    as_root(getwd())                      # the drive the app is running from (e.g. the data/app drive)
  ))

  # Discover other local drive letters via a kill-after-timeout child probe (see note above). Any drive that
  # hangs (e.g. a Google Drive mount) is never reached in time and is simply left out — no stall > the budget.
  if (requireNamespace("callr", quietly = TRUE)) {
    extra <- tryCatch({
      tf <- tempfile(fileext = ".txt")
      p <- callr::r_bg(function(f) {
        for (L in LETTERS) if (dir.exists(paste0(L, ":/"))) cat(L, ":/\n", sep = "", file = f, append = TRUE)
      }, args = list(f = tf))
      p$wait(timeout = 2500)
      if (p$is_alive()) p$kill()
      if (file.exists(tf)) toupper(trimws(readLines(tf, warn = FALSE))) else character(0)
    }, error = function(e) character(0))
    drives <- c(drives, extra[nzchar(extra)])
  }

  drives <- sort(unique(drives))
  if (length(drives) == 0) drives <- "C:/"
  res <- stats::setNames(drives, sub("/$", "", drives))
  .lcqc_vol_cache$v <- res
  res
}

# The integration settings of tab 5 as chrom_skim() arguments: list(method, skim, dyson, crit_w) (design/peak_editor_spec.md
# 5.2). Tab 5 integrates with them and the peak editor of tab 4 previews with them, so the two cannot drift. 'input' is tab 5's
# input (ns = "") or the app's root input (ns = "integration-"); an input that is not there yet (tab 5 not rendered) takes the
# default of 'config' (integ.*), as tab 5 renders it.
lcqc_integ_args <- function(input, config = NULL, ns = "") {
  get <- function(k) tryCatch(input[[paste0(ns, k)]], error = function(e) NULL)
  ci <- if (is.list(config)) config$integ else NULL
  or <- function(a, b) if (is.null(a)) b else a
  auto <- or(get("auto_crit_width_int"), ci$manual_crit$value)
  list(method = or(get("integration_method"), ci$method$selected),
       skim = or(get("integration_skim"), ci$skim$value),
       dyson = or(get("integration_dyson"), ci$dyson$value),
       crit_w = if (isTRUE(auto)) "auto" else as.numeric(or(get("manual_width_int"), ci$crit_w$value)))
}
