# utils/db_testmix.R
#
# Standard test mixes in the app (design/phase6_trending_exports_testmixes_spec.md 4.4 and 11; Phase 6 wave 2, unit E3).
# Self-contained pieces the pages call; the package does the work (R/testmix.R). Column QC only: LCQC does not
# quantify, the presets carry no sorbent data.
#
#   Lineages and kinds
#     db_testmix_lineages()                 every preset solute: data.frame(preset, run, kind, solute, lineage_uid)
#     db_testmix_runs_of(lineages)          the preset runs these lineages belong to: data.frame(preset, run, kind)
#     db_testmix_kind(lineages)             "characterisation", "release" or NA (a characterisation preset wins)
#     db_testmix_purpose(session, version_id = NULL, peaks = NULL)
#                                           "other" when the method version (or its named peaks) came from a
#                                           characterisation preset, else NULL (the Save dialog's preselection)
#   New method from a test mix (Database > Products & methods > Test methods)
#     db_testmix_method_button(ns, session, tr)   the toolbar button (input "tm_new"; greyed when read-only)
#     db_testmix_method_server(input, output, session, i18n, settings_fun, editor = NULL, current_fun = NULL,
#                              on_created = NULL)
#                                           the preset and run picker -> lcqc_db_method_from_testmix(); when the peaks
#                                           are not saved (no chromatogram, or a solute without a peak) the editor gets
#                                           them with their lineages (editor$seed(version_id, peaks)); on_created(res)
#                                           afterwards. Returns a reactiveVal with the last result.
#     db_testmix_select_new(session, methods, m_sel, versions)
#                                           an on_created() for the products page: selects the new method and its
#                                           draft version in the tables, so that the method editor opens on it
#     db_testmix_pk_model(peaks, keys)      the method editor's peak model from lcqc_testmix_peaks() rows
#   Method editor: "Add the preset's parameters" (LCQC 1.4.0: a method from a preset gets them at once, as information
#   specifications without limits; the button adds the missing ones, limits optional)
#     db_testmix_info_rows(pk, sp, lang)    the preset parameters the editor's named peaks can compute, with the editor's
#                                           peak names, labels EN/RU/TR, decimals and whether a row already exists
#     db_testmix_info_modal(ns, rows, gen, tr, lang)   the dialog: one optional limits box per parameter
#     db_testmix_param_sp(rows, keys, s0, limits = NULL)   the editor's specification rows (db_meth_sp_row()) of the
#                                           parameters: severity info, the preset's decimals and labels, the limits
#                                           typed (none: no limit, not on the certificate)
#   Analyses: "Test-mix parameters" on a selection
#     db_testmix_analysis_params(db, ids)   one row per analysis and parameter of the preset runs its method holds
#     db_testmix_params_wide(long, lang, tr)   the table shown (a row per parameter, a column per analysis)
#     db_testmix_analyses_server(input, output, session, root, i18n, ids_fun)   the action (input "tm_params")
#   Column card: "Test-mix profile"
#     db_testmix_card_profiles(db, column_id)   the profiles (lcqc_db_testmix_profile()) of the presets the column has
#                                           analyses of (named list; empty when none)
#     db_testmix_card_ui(ns, profiles, lang, tr, help)   the section (NULL when there are no profiles)
#     db_testmix_card_server(input, output, session, card, i18n)   renders output$card_testmix and its radar
#   Radar
#     db_testmix_radar_plotly(profile, lang, reference = NULL)   plotly scatterpolar from attr(g, "lcqc_radar")

`%||%` <- function(x, y) if (is.null(x)) y else x

.db_tm_cache <- new.env(parent = emptyenv())

# The flags of the package -> their i18n keys.
DB_TM_FLAGS <- c("no analysis" = "Run not measured", "no evaluation" = "Peaks not identified",
                 "peak not found" = "Named peak not found", "no value" = "No value computed")

# ---- lineages and kinds -------------------------------------------------------------------------------------------------

db_testmix_lineages <- function() {
  if (!is.null(.db_tm_cache$lin)) return(.db_tm_cache$lin)
  pr <- tryCatch(lcqc::lcqc_testmix_presets(), error = function(e) NULL)
  rows <- list()
  for (i in seq_len(NROW(pr))) {
    p <- tryCatch(lcqc::lcqc_testmix_preset(pr$preset[i], pr$run[i]), error = function(e) NULL)
    if (is.null(p)) next
    s <- p$runs[[1]]$solutes
    rows[[length(rows) + 1L]] <- data.frame(preset = pr$preset[i], run = pr$run[i], kind = pr$kind[i],
                                            solute = vapply(s, function(x) as.character(x$key), ""),
                                            lineage_uid = vapply(s, function(x) as.character(x$lineage_uid), ""),
                                            stringsAsFactors = FALSE)
  }
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(preset = character(), run = character(), kind = character(), solute = character(),
               lineage_uid = character(), stringsAsFactors = FALSE)
  .db_tm_cache$lin <- out
  out
}

db_testmix_runs_of <- function(lineages) {
  t <- db_testmix_lineages()
  t <- t[t$lineage_uid %in% as.character(lineages), , drop = FALSE]
  t <- t[!duplicated(paste(t$preset, t$run)), c("preset", "run", "kind"), drop = FALSE]
  rownames(t) <- NULL
  t
}

db_testmix_kind <- function(lineages) {
  k <- unique(db_testmix_runs_of(lineages)$kind)
  if (!length(k)) NA_character_ else if ("characterisation" %in% k) "characterisation" else k[1]
}

db_testmix_purpose <- function(session, version_id = NULL, peaks = NULL) {
  lin <- if (is.data.frame(peaks)) peaks$lineage_uid else NULL
  v <- suppressWarnings(as.numeric(unlist(version_id))[1])
  if (is.null(lin) && length(v) && !is.na(v)) {
    db <- shiny::isolate(session$userData$lcqc_db())
    if (is.null(db) || !isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)) return(NULL)
    d <- tryCatch(lcqc::lcqc_db_method_definition(db, v), error = function(e) NULL)
    lin <- if (is.list(d) && is.data.frame(d$peaks)) d$peaks$lineage_uid
  }
  if (identical(db_testmix_kind(lin), "characterisation")) "other" else NULL
}

.db_tm_schema2 <- function(session) {
  db <- shiny::isolate(session$userData$lcqc_db())
  !is.null(db) && isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)
}

# ---- new method from a test mix -----------------------------------------------------------------------------------------

db_testmix_method_button <- function(ns, session, tr) {
  if (!.db_tm_schema2(session)) return(NULL)
  db_write_button(ns("tm_new"), tr("New method from a test mix..."), "flask", session, tr, class = "btn-default btn-sm")
}

# The method editor's peak rows (db_meth_pk_row()) from lcqc_testmix_peaks(): names EN/RU/TR, void marker, windows
# where the run gave them, and each solute's lineage.
db_testmix_pk_model <- function(peaks, keys) {
  if (!NROW(peaks)) return(db_meth_pk_empty())
  txt <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  rows <- lapply(seq_len(nrow(peaks)), function(i) {
    r <- db_meth_pk_row(keys[i], peaks$seq[i], peaks$name[i], suppressWarnings(as.numeric(peaks$target[i])),
                        role = peaks$role[i], lineage = peaks$lineage_uid[i])
    r$name_ru <- txt(peaks$name_ru[i])
    r$name_tr <- txt(peaks$name_tr[i])
    if (!is.na(suppressWarnings(as.numeric(peaks$lo[i])))) r$lo <- signif(as.numeric(peaks$lo[i]), 6)
    if (!is.na(suppressWarnings(as.numeric(peaks$hi[i])))) r$hi <- signif(as.numeric(peaks$hi[i]), 6)
    r
  })
  do.call(rbind, rows)
}

# The choices of the run picker ("srm870|1" -> "NIST SRM 870 ..."), in the language.
.db_tm_run_choices <- function(lang) {
  pr <- tryCatch(lcqc::lcqc_testmix_presets(lang), error = function(e) NULL)
  if (!NROW(pr)) return(character(0))
  multi <- pr$preset %in% pr$preset[duplicated(pr$preset)]
  stats::setNames(paste0(pr$preset, "|", pr$run), ifelse(multi, paste0(pr$preset_title, ": ", pr$title), pr$preset_title))
}

db_testmix_method_server <- function(input, output, session, i18n, settings_fun, editor = NULL, current_fun = NULL,
                                     on_created = NULL) {
  ns <- session$ns
  ud <- session$userData
  trp <- db_tr(session)
  lang <- function() db_lang(session)
  if (is.null(current_fun)) current_fun <- function() db_meth_current(session, NULL)
  last <- shiny::reactiveVal(NULL)
  current_summary <- function() {
    cur <- tryCatch(current_fun(), error = function(e) NULL)
    if (is.list(cur) && is.list(cur$summary) && NROW(cur$summary$peaks)) cur$summary else NULL
  }

  shiny::observeEvent(input$tm_new, {
    if (!.db_tm_schema2(session)) return(db_alert(session, trp("Database"), db_p3_ready(session, trp), "info"))
    ch <- .db_tm_run_choices(lang())
    has_run <- !is.null(current_summary())
    db_modal(session, shiny::modalDialog(
      title = tagList(trp("New method from a test mix"), " ", db_help_icon("db_testmix_help", i18n)), size = "l",
      easyClose = FALSE,
      shiny::selectInput(ns("tm_run"), trp("Test mix and run"), choices = ch, width = "100%"),
      shiny::uiOutput(ns("tm_info")),
      shiny::textInput(ns("tm_name"), trp("Name"), width = "100%",
                       placeholder = trp("Empty: the name of the test mix (and run)")),
      shiny::checkboxInput(ns("tm_windows"), trp("Set the peak windows from the loaded chromatogram"), value = has_run),
      if (!has_run) tags$p(class = "lcqc-db-muted", shiny::icon("circle-info"), " ",
                           trp("No processed chromatogram is loaded: the named peaks open in the method editor without windows.")),
      tags$h5(tags$strong(trp("Register the test mix (optional)"))),
      shiny::fluidRow(shiny::column(6, shiny::textInput(ns("tm_lot"), trp("Lot number"), width = "100%")),
                      shiny::column(6, shiny::textInput(ns("tm_expires"), trp("Expires on"), width = "100%",
                                                        placeholder = "YYYY-MM-DD"))),
      tags$p(class = "lcqc-db-muted", trp("The method gets a draft version with the current settings, the conditions of the test mix, its named peaks and its parameters as information specifications without limits: once approved, its tests are evaluated and trended but never pass. Limits can only be determined experimentally: set them later from measured data (Database > Trends, Propose specification limits).")),
      footer = tagList(shiny::modalButton(trp("Cancel")),
                       db_write_button(ns("tm_ok"), trp("Make the method"), "flask", session, trp, class = "btn-primary"))),
      "testmix_new")
  })

  sel_run <- shiny::reactive({
    v <- input$tm_run
    if (is.null(v) || !nzchar(v)) return(NULL)
    x <- strsplit(v, "|", fixed = TRUE)[[1]]
    if (length(x) != 2L) NULL else list(preset = x[1], run = x[2])
  })
  output$tm_info <- shiny::renderUI({
    s <- sel_run()
    if (is.null(s)) return(NULL)
    p <- tryCatch(lcqc::lcqc_testmix_preset(s$preset, s$run), error = function(e) NULL)
    if (is.null(p)) return(NULL)
    L <- lang()
    r <- p$runs[[1]]
    sol <- vapply(r$solutes, function(x) {
      nm <- db_lbl(L, "testmix", paste0("solute:", x$key))
      if (identical(x$role, "void")) paste0(nm, " (", trp("void marker"), ")") else nm
    }, "")
    cond <- r$conditions
    labs <- c(mp = "Mobile phase", flow = "Flow rate", temp = "Temperature", inj = "Injection volume", wl = "Wavelength")
    conf <- c(vapply(p$confirm %||% list(), function(x) as.character(x$item %||% ""), ""))
    tagList(
      div(class = "lcqc-db-kv",
          tags$span(trp("Kind")), tags$span(if (identical(p$kind, "characterisation"))
            trp("Characterisation: saved with purpose Other, never a release test") else trp("Release test")),
          tags$span(trp("Solutes (expected order)")), tags$span(paste(sol, collapse = ", ")),
          lapply(intersect(names(labs), names(cond)), function(k) tagList(tags$span(trp(labs[[k]])),
                                                                            tags$span(paste(unlist(cond[[k]]), collapse = " ")))),
          tags$span(trp("Reference")), tags$span(as.character(unlist(p$reference))[1])),
      if ("benzylamine" %in% vapply(r$solutes, function(x) as.character(x$key), ""))
        tags$p(class = "lcqc-db-warn", shiny::icon("triangle-exclamation"), " ",
               trp("Benzylamine elutes near the void in this run: check in the method editor that the void marker and benzylamine have the right peaks.")),
      if (length(conf) || length(r$confirm))
        tags$p(class = "lcqc-db-muted", shiny::icon("circle-info"), " ",
               trp("Some conditions of this test mix could not be checked against the original paper: confirm them before you approve the method."),
               if (length(conf)) tags$br(), paste(conf, collapse = "; ")))
  })

  shiny::observeEvent(input$tm_ok, {
    s <- shiny::isolate(sel_run())
    if (is.null(s)) return(db_alert(session, trp("Database"), trp("Choose a test mix and run."), "warning"))
    settings <- tryCatch(settings_fun(), error = function(e) e)
    if (inherits(settings, "condition") || !is.list(settings)) {
      return(db_alert(session, trp("Database"), paste(trp("The current settings cannot be read:"),
                                                      if (inherits(settings, "condition")) conditionMessage(settings)), "error"))
    }
    sm <- if (isTRUE(input$tm_windows)) current_summary() else NULL
    nm <- db_val(input$tm_name)
    lot <- db_val(input$tm_lot)
    mix <- if (!is.na(lot)) {
      ex <- db_val(input$tm_expires)
      c(list(lot_number = lot), if (!is.na(ex)) list(expires_on = ex))
    }
    db_call(lcqc::lcqc_db_method_from_testmix, s$preset, s$run, name = if (!is.na(nm)) nm, settings = settings,
            summary = sm, test_mix = mix, write = TRUE, session = session, success = function(res) {
              db_modal_close(session)
              last(res)
              if (!isTRUE(res$peaks_saved) && is.list(editor) && is.function(editor$seed)) editor$seed(res$version_id, res$peaks)
              msg <- sprintf(trp("Method %s made with a draft version and the parameters of the test mix as information specifications: check the named peaks, then approve."),
                             res$name)
              um <- as.character(res$unmatched %||% character(0))
              if (!isTRUE(res$peaks_saved)) {
                msg <- paste(msg, if (length(um) && length(um) < NROW(res$peaks))
                  paste(trp("No peak was found for:"), paste(um, collapse = ", ")) else "",
                  trp("Set the windows in the method editor and save the definition."))
              }
              tryCatch(shiny::showNotification(msg, duration = 10, session = session), error = function(e) NULL)
              ud$lcqc_db_last_note <- msg
              if (is.function(on_created)) on_created(res)
            })
  })
  last
}

db_testmix_select_new <- function(session, methods, m_sel, versions) {
  pend <- shiny::reactiveVal(NULL)
  sel <- function(id, i) {
    if (is.na(i)) return(invisible())
    session$onFlushed(function() tryCatch(DT::selectRows(DT::dataTableProxy(id, session = session), i),
                                          error = function(e) NULL), once = TRUE)
  }
  shiny::observe({
    p <- pend()
    shiny::req(!is.null(p))
    x <- methods()
    m <- m_sel()
    if (is.null(m) || !identical(as.numeric(m$method_id), as.numeric(p$method_id))) {
      if (!isTRUE(p$asked) && !is.null(x)) {
        sel("m_table", match(as.numeric(p$method_id), as.numeric(x$method_id)))
        p$asked <- TRUE
        pend(p)
      }
      return()
    }
    v <- versions()
    shiny::req(!is.null(v))
    v <- v[order(v$version_no, decreasing = TRUE), , drop = FALSE]
    pend(NULL)
    sel("v_table", match(as.numeric(p$version_id), as.numeric(v$version_id)))
  })
  function(res) {
    tryCatch(shiny::updateTabsetPanel(session, "tab", selected = "methods"), error = function(e) NULL)
    pend(list(method_id = res$method_id, version_id = res$version_id, asked = FALSE))
  }
}

# ---- method editor: Add the preset's parameters -----------------------------------------------------------------------

db_testmix_info_rows <- function(pk, sp = NULL, lang = "en") {
  empty <- data.frame(preset = character(), run = character(), param = character(), metric = character(),
                      peak = character(), peak2 = character(), decimals = numeric(), label = character(),
                      label_ru = character(), label_tr = character(), exists = logical(), stringsAsFactors = FALSE)
  if (!NROW(pk)) return(empty)
  lin <- as.character(pk$lineage_uid)
  runs <- db_testmix_runs_of(lin[!is.na(lin) & nzchar(lin)])
  rows <- list()
  for (i in seq_len(nrow(runs))) {
    p <- tryCatch(lcqc::lcqc_testmix_preset(runs$preset[i]), error = function(e) NULL)
    r <- if (!is.null(p)) Filter(function(x) identical(as.character(x$run), runs$run[i]), p$runs)
    if (!length(r)) next
    q <- tryCatch(lcqc:::.lcqc_testmix_param_rows(p, r[[1]]), error = function(e) NULL)
    if (!NROW(q)) next
    n1 <- pk$name[match(q$lineage, lin)]
    n2 <- ifelse(is.na(q$lineage2), NA_character_, pk$name[match(q$lineage2, lin)])
    ok <- !is.na(n1) & (q$scope != "pair" | !is.na(n2))
    if (!any(ok)) next
    code <- paste0("param:", q$param)
    rows[[length(rows) + 1L]] <- data.frame(
      preset = runs$preset[i], run = runs$run[i], param = q$param, metric = q$metric, peak = n1,
      peak2 = ifelse(is.na(n2), "", n2), decimals = as.numeric(q$decimals),
      label = db_lbl("en", "testmix", code), label_ru = db_lbl("ru", "testmix", code),
      label_tr = db_lbl("tr", "testmix", code), exists = FALSE, stringsAsFactors = FALSE)[ok, , drop = FALSE]
  }
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  if (NROW(sp)) {
    key <- function(m, a, b) tolower(paste(m, a, ifelse(is.na(b), "", b), sep = "\r"))
    out$exists <- key(out$metric, out$peak, out$peak2) %in% key(sp$metric, sp$peak, sp$peak2)
  }
  rownames(out) <- NULL
  out
}

db_testmix_info_modal <- function(ns, rows, gen, tr, lang = "en") {
  L <- db_lang(lang)
  lab <- switch(L, ru = rows$label_ru, tr = rows$label_tr, rows$label)
  body <- tags$table(class = "lcqc-meth-grid",
    tags$thead(tags$tr(tags$th(tr("Parameter")), tags$th(tr("Metric")), tags$th(tr("Peaks")), tags$th(tr("Limits")))),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) tags$tr(
      tags$td(lab[i]), tags$td(db_lbl(L, "metric", rows$metric[i])),
      tags$td(if (nzchar(rows$peak2[i])) paste0(rows$peak[i], " / ", rows$peak2[i]) else rows$peak[i]),
      tags$td(class = "lcqc-meth-txt",
              if (isTRUE(rows$exists[i])) tags$span(class = "lcqc-db-muted", tr("Already a specification")) else
                shiny::textInput(ns(paste0("tm_lim_", gen, "_", i)), NULL, placeholder = tr("no limit")))))))
  shiny::modalDialog(
    title = tr("Add the preset's parameters"), size = "l", easyClose = FALSE,
    tags$p(tr("Every parameter that is not a specification yet is added as an information specification: its value is stored and trended, it never decides pass or fail. Limits are optional (for example >= 1.5, <= 1.30 or 0.8-1.2): they can only be determined experimentally, so leave them empty and set them later from measured data (Database > Trends, Propose specification limits).")),
    div(class = "lcqc-meth-scroll", body),
    footer = tagList(shiny::modalButton(tr("Cancel")),
                     shiny::actionButton(ns("sp_tm_ok"), tr("Add"), class = "btn-primary")))
}

# The editor's specification rows of preset parameters (rows of db_testmix_info_rows()): one per row, keys 'keys',
# numbered from s0, severity info, the preset's decimals and labels; 'limits' the texts typed (NULL or "": no limit,
# and then not on the certificate).
db_testmix_param_sp <- function(rows, keys, s0, limits = NULL) {
  if (!NROW(rows)) return(db_meth_sp_empty())
  lim <- if (is.null(limits)) rep("", nrow(rows)) else as.character(limits)
  lim[is.na(lim)] <- ""
  out <- lapply(seq_len(nrow(rows)), function(i) {
    r <- db_meth_sp_row(keys[i], s0 + i - 1, rows$metric[i], rows$peak[i], rows$peak2[i], lim[i])
    r$decimals <- rows$decimals[i]
    r$severity <- "info"
    r$label <- rows$label[i]
    r$label_ru <- rows$label_ru[i]
    r$label_tr <- rows$label_tr[i]
    r$on_certificate <- nzchar(trimws(lim[i]))
    r
  })
  do.call(rbind, out)
}

# ---- analyses: Test-mix parameters ------------------------------------------------------------------------------------

db_testmix_analysis_params <- function(db, ids) {
  ids <- unique(suppressWarnings(as.numeric(ids)))
  ids <- ids[!is.na(ids)]
  out0 <- data.frame(analysis_id = numeric(), serial = character(), preset = character(), run = character(),
                     param = character(), metric = character(), value = numeric(), decimals = integer(),
                     flag = character(), stringsAsFactors = FALSE)
  if (!length(ids)) return(out0)
  lcqc::lcqc_db_read(db, function(con) {
    idl <- paste(format(ids, scientific = FALSE, trim = TRUE), collapse = ", ")
    lin <- DBI::dbGetQuery(con, paste0(
      "SELECT a.analysis_id, c.serial, mp.lineage_uid FROM analysis a
         JOIN method_peak mp ON mp.version_id = a.method_version_id
         LEFT JOIN lc_column c ON c.column_id = a.column_id
        WHERE a.analysis_id IN (", idl, ") AND mp.lineage_uid IS NOT NULL"))
    if (!nrow(lin)) return(out0)
    rows <- list()
    for (p in lcqc:::.lcqc_testmix_all()) for (r in p$runs) {
      rl <- lcqc:::.lcqc_testmix_solutes(p, r)$lineage_uid
      aids <- unique(lin$analysis_id[lin$lineage_uid %in% rl])
      if (!length(aids)) next
      q <- lcqc:::.lcqc_testmix_param_rows(p, r)
      fb <- NULL
      for (j in seq_len(nrow(q))) {
        sel <- list(by = "named", lineage = q$lineage[j], lineage2 = if (q$scope[j] == "pair") q$lineage2[j] else NULL)
        v <- lcqc:::.lcqc_named_values(con, aids, q$metric[j], sel)
        ne <- which(v$flag %in% "no evaluation")
        if (length(ne)) {
          if (is.null(fb)) fb <- lcqc:::.lcqc_testmix_unevaluated(con, v$analysis_id[ne], p, r)
          f <- fb[fb$param == q$param[j], , drop = FALSE]
          m <- match(v$analysis_id[ne], f$analysis_id)
          v$value[ne] <- f$value[m]
          v$flag[ne] <- f$flag[m]
        }
        rows[[length(rows) + 1L]] <- data.frame(
          analysis_id = v$analysis_id, serial = lin$serial[match(v$analysis_id, lin$analysis_id)], preset = p$preset,
          run = as.character(r$run), param = q$param[j], metric = q$metric[j], value = v$value,
          decimals = q$decimals[j], flag = ifelse(is.na(v$value), ifelse(is.na(v$flag), "no value", v$flag), NA_character_),
          stringsAsFactors = FALSE)
      }
    }
    if (!length(rows)) return(out0)
    out <- do.call(rbind, rows)
    out <- out[order(match(out$analysis_id, ids)), , drop = FALSE]
    rownames(out) <- NULL
    out
  })
}

.db_tm_flag <- function(flag, tr) {
  k <- DB_TM_FLAGS[as.character(flag)]
  ifelse(is.na(k), as.character(flag), vapply(as.character(k), function(z) if (is.na(z)) "" else tr(z), ""))
}

.db_tm_a_number <- function(id) sprintf("A-%06d", as.integer(id))

db_testmix_params_wide <- function(long, lang = "en", tr = function(x) x) {
  if (!NROW(long)) return(NULL)
  L <- db_lang(lang)
  key <- paste(long$preset, long$run, long$param, sep = "|")
  k <- unique(key)
  first <- match(k, key)
  out <- data.frame(a = db_lbl(L, "testmix", paste0("preset:", long$preset[first])),
                    b = db_lbl(L, "testmix", paste0("param:", long$param[first])), stringsAsFactors = FALSE)
  names(out) <- c(tr("Test mix"), tr("Parameter"))
  txt <- ifelse(is.na(long$value), .db_tm_flag(long$flag, tr), db_fmt_num(long$value, L, long$decimals))
  for (a in unique(long$analysis_id)) {
    w <- long$analysis_id == a
    s <- long$serial[w][1]
    nm <- paste0(.db_tm_a_number(a), if (!is.na(s)) paste0(" ", s))
    out[[nm]] <- txt[w][match(k, key[w])]
    out[[nm]][is.na(out[[nm]])] <- ""
  }
  out
}

db_testmix_analyses_server <- function(input, output, session, root, i18n, ids_fun) {
  ns <- session$ns
  trs <- db_tr(root)
  tr <- function(x) i18n$t(x)
  res <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$tm_params, {
    ids <- ids_fun()
    if (is.null(ids) || !length(ids)) return()
    db <- shiny::isolate(session$userData$lcqc_db())
    if (is.null(db) || !isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)) {
      return(db_alert(root, trs("Analyses"), trs("Test-mix parameters need the database upgrade of LCQC 1.4.0 (Database > Settings > Upgrade)."), "info"))
    }
    long <- db_call(db_testmix_analysis_params, ids, session = root)
    if (is.null(long)) return()
    if (!nrow(long)) {
      return(db_alert(root, trs("Analyses"), trs("None of the selected analyses was made with a method from a test mix preset."), "info"))
    }
    res(long)
    shiny::showModal(shiny::modalDialog(
      title = tagList(shiny::icon("flask"), " ", trs("Test-mix parameters"), " ", db_help_icon("db_testmix_help", i18n)),
      size = "l", easyClose = TRUE,
      div(class = "lcqc-meth-scroll", shiny::tableOutput(ns("tm_table"))),
      shiny::uiOutput(ns("tm_radar_box")),
      footer = tagList(shiny::downloadButton(ns("tm_csv"), trs("Export CSV")), shiny::modalButton(trs("Close")))))
  })
  output$tm_table <- shiny::renderTable(db_testmix_params_wide(res(), db_lang(root), trs), striped = TRUE,
                                        spacing = "xs", na = "")
  radar_profile <- shiny::reactive({
    long <- res()
    if (!NROW(long)) return(NULL)
    t <- long[long$preset == "tanaka", , drop = FALSE]
    if (!nrow(t)) return(NULL)
    t$serial <- ifelse(is.na(t$serial), .db_tm_a_number(t$analysis_id), t$serial)
    t
  })
  output$tm_radar_box <- shiny::renderUI({
    pr <- radar_profile()
    if (is.null(pr)) return(NULL)
    if (length(unique(pr$serial)) > 8L) return(tags$p(class = "lcqc-db-muted", trs("The radar plot shows at most 8 columns: select fewer.")))
    tagList(tags$h5(tags$strong(trs("Tanaka radar"))),
            tags$p(class = "lcqc-db-muted", trs("Each axis from 0 to 1.1 times the largest value shown. The analyses of one column are averaged.")),
            plotly::plotlyOutput(ns("tm_radar"), height = "420px"))
  })
  output$tm_radar <- plotly::renderPlotly({
    pr <- radar_profile()
    shiny::req(!is.null(pr), length(unique(pr$serial)) <= 8L)
    db_testmix_radar_plotly(pr, db_lang(root))
  })
  output$tm_csv <- shiny::downloadHandler(
    filename = function() paste0("lcqc-testmix-parameters-", format(Sys.Date()), ".csv"),
    content = function(file) {
      long <- res()
      long$a_number <- .db_tm_a_number(long$analysis_id)
      db_write_csv(long[, c("a_number", "serial", "preset", "run", "param", "metric", "value", "flag")], file)
    })
  invisible(res)
}

# ---- column card: Test-mix profile ------------------------------------------------------------------------------------

db_testmix_card_profiles <- function(db, column_id) {
  out <- list()
  if (is.null(db) || !isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)) return(out)
  pr <- tryCatch(unique(lcqc::lcqc_testmix_presets()$preset), error = function(e) character(0))
  for (p in pr) {
    x <- tryCatch(lcqc::lcqc_db_testmix_profile(db, as.numeric(column_id), p), error = function(e) NULL)
    if (NROW(x) && any(x$n_inj > 0)) out[[p]] <- x
  }
  out
}

db_testmix_card_ui <- function(ns, profiles, lang = "en", tr = function(x) x, help = NULL) {
  if (!length(profiles)) return(NULL)
  L <- db_lang(lang)
  secs <- lapply(names(profiles), function(p) {
    x <- profiles[[p]]
    multi <- length(unique(x$run)) > 1L
    df <- data.frame(
      a = db_lbl(L, "testmix", paste0("param:", x$param)),
      b = if (multi) x$run else NULL,
      c = ifelse(is.na(x$value), .db_tm_flag(x$flag, tr), db_fmt_num(x$value, L, x$decimals)),
      d = ifelse(x$n_inj > 1, as.character(x$n_inj), ifelse(x$n_inj == 1, "1", "")),
      e = ifelse(is.na(x$analysis_id), "", paste0(x$a_number, ifelse(is.na(x$g_number), "", paste0(" / ", x$g_number)))),
      f = ifelse(is.na(x$tested_at), "", db_fmt_time(x$tested_at)), stringsAsFactors = FALSE)
    names(df) <- c(tr("Parameter"), if (multi) tr("Run"), tr("Value"), tr("Injections"), tr("Analysis"), tr("Tested on"))
    tagList(tags$h6(tags$strong(db_lbl(L, "testmix", paste0("preset:", p)))), db_html_table(df),
            if (identical(p, "tanaka")) plotly::plotlyOutput(ns("card_tm_radar"), height = "360px"))
  })
  div(class = "lcqc-db-section lcqc-db-card-testmix",
      tags$h5(tags$strong(tr("Test-mix profile")), " ", help),
      tags$p(class = "lcqc-db-muted", tr("Per run the newest current analysis (the mean of its replicate group). Characterisation runs never decide a release.")),
      secs)
}

db_testmix_card_server <- function(input, output, session, card, i18n) {
  tr <- function(x) i18n$t(x)
  profiles <- shiny::reactive({
    cd <- card()
    if (is.null(cd) || !NROW(cd$column)) return(list())
    db_testmix_card_profiles(session$userData$lcqc_db(), cd$column$column_id[1])
  })
  output$card_testmix <- shiny::renderUI(db_testmix_card_ui(session$ns, profiles(), db_lang(session), tr,
                                                             help = db_help_icon("db_testmix_help", i18n)))
  output$card_tm_radar <- plotly::renderPlotly({
    x <- profiles()$tanaka
    shiny::req(NROW(x))
    db_testmix_radar_plotly(x, db_lang(session))
  })
  invisible(profiles)
}

# ---- radar --------------------------------------------------------------------------------------------------------------

DB_TM_COLOURS <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#000000", "#F0E442")

db_testmix_radar_plotly <- function(profile, lang = "en", reference = NULL) {
  L <- db_lang(lang)
  g <- tryCatch(lcqc::lcqc_testmix_radar(profile, lang = L, reference = reference), error = function(e) NULL)
  d <- if (!is.null(g)) attr(g, "lcqc_radar")
  if (!is.data.frame(d) || !nrow(d)) return(NULL)
  cols <- unique(d$column)
  p <- plotly::plot_ly()
  for (k in seq_along(cols)) {
    z <- d[d$column == cols[k], , drop = FALSE]
    z <- z[order(z$axis_no), , drop = FALSE]
    z <- rbind(z, z[1, , drop = FALSE])
    ref <- isTRUE(z$reference[1])
    hover <- paste0(z$axis, ": ", ifelse(is.na(z$value), "\u2014", db_fmt_num(z$value, L, 3)))
    p <- plotly::add_trace(p, type = "scatterpolar", mode = "lines+markers", r = z$scaled, theta = z$axis,
                           name = cols[k], text = hover, hoverinfo = "text+name", connectgaps = FALSE,
                           line = list(color = DB_TM_COLOURS[(k - 1L) %% 8L + 1L], dash = if (ref) "dash" else "solid"),
                           marker = list(color = DB_TM_COLOURS[(k - 1L) %% 8L + 1L]))
  }
  p <- plotly::layout(p, polar = list(radialaxis = list(range = c(0, 1), showticklabels = FALSE)),
                      showlegend = TRUE, margin = list(t = 30, b = 30))
  plotly::config(p, displaylogo = FALSE)
}
