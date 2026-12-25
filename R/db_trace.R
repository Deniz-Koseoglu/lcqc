#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#TRACE (section 4.8 of design/phase2_database_spec.md): forward trace from a lot, hardware lot, packing station,
#test-mix lot or instrument to every column it touched, every shipment of those columns (the recall list) and the
#columns needing attention; backward trace from a serial number (or an order / return reference) to its product,
#lot, analyses, documents, shipments and history. Export as CSV (UTF-8 with BOM, one 'section' column) or PDF (A4,
#EN/RU/TR, fonts embedded, footer with the database identity and the last event hash).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The default key results of an analysis in a trace: N (USP) min, Tf max, Rs (USP) min over the peaks with k >= 1.
.lcqc_trace_key_metrics <- list(list(metric = "N_USP", peak = list(by = "min")),
                                list(metric = "Tf", peak = list(by = "max")),
                                list(metric = "Rs_USP", peak = list(by = "min")))

#' @title Trace columns forward or backward
#'
#' @description Collects everything the database knows along one trace: from a lot (with its child lots), a hardware
#' lot, a packing station (with dates), a test-mix lot or an instrument (with dates) forward to every column it
#' touched; or from a serial number (or an order or return reference, through their columns) backward to the product,
#' lot, analyses, documents, shipments and history.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param lot A lot (id or lot number): forward.
#' @param serial A column (id or serial number): backward.
#' @param order_ref An order or delivery reference: backward, for every column ever shipped against it.
#' @param return_ref A return (RMA / complaint) reference: backward, for the columns returned under it.
#' @param hardware_lot A hardware lot: forward, the columns with it.
#' @param test_mix_lot A test-mix lot number: forward, the analyses that used it and their columns.
#' @param instrument An instrument (id or name): forward, the analyses run on it (between \code{from} and \code{to})
#' and their columns.
#' @param station A packing station: forward, the columns packed there (between \code{from} and \code{to}).
#' @param from,to Dates (\code{Date} or \code{"YYYY-MM-DD"}, both included) for \code{instrument} and \code{station};
#' for \code{instrument} they are days of this computer's time zone (times are stored in UTC).
#'
#' @return A \code{list} with \code{direction} (\code{"forward"} or \code{"backward"}), \code{root}
#' (\code{list(kind, value, from, to)}), \code{lots} (with their parent lot), \code{lot_properties}, \code{products},
#' \code{columns} (status, attention, deciding analysis and its verdict and date, counts), \code{shipments} (every
#' shipment, undone ones marked), \code{analyses} (with relation and the key results \code{N_USP} min, \code{Tf} max,
#' \code{Rs_USP} min over the peaks with \code{k >= 1}), \code{raw_files}, \code{documents}, \code{events} (the
#' history of the columns, their analyses and lots), \code{recall} (every order reference these columns were ever
#' shipped against: \code{order_ref}, \code{n_columns}, \code{serials}, \code{first_shipped}, \code{last_shipped},
#' \code{n_returned}), \code{attention} (columns whose release basis changed), \code{batches} (the batches that tested
#' these columns, and in a forward trace those made for these lots: \code{number}, status, start, counts and
#' \code{not_saved}, the test files of the batch that were not saved with their state and reason), \code{certificates}
#' and \code{requests} (LCQC 1.4.0: the certificates of these columns and lots with number, revision, status, who
#' requested and approved them and when, self-approval, deviation, the revision they superseded, verification code
#' and languages, and every certificate request with its decision), \code{evaluations} (LCQC 1.4.0: every evaluation
#' of these analyses and of their replicate groups against a method version, current or not: \code{test} (A- or
#' G-number), \code{cause} (labels \code{lcqc_labels(lang, "eval_cause")}), \code{reason}, method and version,
#' \code{auto_verdict}, \code{flags}, \code{acks} and \code{flag_detail} (JSON texts), \code{spec_source}
#' (\code{"one_off"} with the specification applied in \code{spec_json}), \code{run_values}, who and when) and
#' \code{meta}
#' (database uid and name,
#' last event id and hash at the time of the trace, who and when).
#'
#' @details Exactly one starting point must be given (\code{from} and \code{to} go with \code{instrument} or
#' \code{station}). All queries run in one read transaction, so the parts agree. Shipments that were undone (entered by
#' mistake) are listed but not part of the recall list.
#'
#' @seealso \code{\link{lcqc_trace_report}}
#' @export
lcqc_db_trace <- function(db, lot = NULL, serial = NULL, order_ref = NULL, return_ref = NULL, hardware_lot = NULL,
                          test_mix_lot = NULL, instrument = NULL, station = NULL, from = NULL, to = NULL) {
  .lcqc_need_db()
  roots <- list(lot = lot, serial = serial, order_ref = order_ref, return_ref = return_ref, hardware_lot = hardware_lot,
                test_mix_lot = test_mix_lot, instrument = instrument, station = station)
  given <- names(roots)[!vapply(roots, function(x) is.null(x) || (length(x) == 1L && is.na(x)), logical(1))]
  if (length(given) != 1L) stop("Give exactly one starting point for the trace.", call. = FALSE)
  kind <- given
  value <- roots[[kind]]
  direction <- if (kind %in% c("serial", "order_ref", "return_ref")) "backward" else "forward"
  d_from <- .lcqc_day(from)
  d_to <- .lcqc_day(to, end = TRUE)
  out <- lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    root_analyses <- numeric()
    lot_ids <- numeric()
    col_ids <- switch(kind,
      lot = {
        lot_ids <- .lcqc_lot_tree(con, .lcqc_ref_id(con, value, "lot", "lot_id", keycol = "lot_key", entity = "lot"))
        DBI::dbGetQuery(con, paste0("SELECT column_id FROM lc_column WHERE lot_id IN (", .lcqc_id_list(lot_ids), ")"))$column_id
      },
      serial = .lcqc_column_id(con, value),
      order_ref = .lcqc_q(con, "SELECT DISTINCT column_id FROM shipment WHERE order_key = ?", lcqc_key(value))$column_id,
      return_ref = .lcqc_q(con, "SELECT DISTINCT column_id FROM shipment WHERE return_key = ?", lcqc_key(value))$column_id,
      hardware_lot = .lcqc_q(con, "SELECT column_id FROM lc_column WHERE hardware_key = ?", lcqc_key(value))$column_id,
      station = {
        w <- "packing_station = ? COLLATE NOCASE"; p <- list(trimws(value))
        if (!is.null(d_from)) { w <- paste(w, "AND packed_on >= ?"); p <- c(p, d_from) }
        if (!is.null(d_to)) { w <- paste(w, "AND packed_on < ?"); p <- c(p, d_to) }
        DBI::dbGetQuery(con, paste("SELECT column_id FROM lc_column WHERE", w), params = p)$column_id
      },
      test_mix_lot = {
        a <- .lcqc_q(con, "SELECT a.analysis_id, a.column_id FROM analysis a JOIN test_mix t ON t.test_mix_id = a.test_mix_id
                            WHERE t.lot_number = ? COLLATE NOCASE", trimws(value))
        root_analyses <- a$analysis_id
        a$column_id[!is.na(a$column_id)]
      },
      instrument = {
        iid <- .lcqc_ref_id(con, value, "instrument", "instrument_id", namecol = "name", entity = "instrument")
        w <- "instrument_id = ?"; p <- list(iid)
        if (!is.null(d_from)) { w <- paste(w, "AND saved_at >= ?"); p <- c(p, .lcqc_day_utc(from)) }
        if (!is.null(d_to)) { w <- paste(w, "AND saved_at < ?"); p <- c(p, .lcqc_day_utc(to, end = TRUE)) }
        a <- DBI::dbGetQuery(con, paste("SELECT analysis_id, column_id FROM analysis WHERE", w), params = p)
        root_analyses <- a$analysis_id
        a$column_id[!is.na(a$column_id)]
      })
    col_ids <- unique(as.numeric(col_ids[!is.na(col_ids)]))
    cl <- .lcqc_id_list(col_ids)
    columns <- DBI::dbGetQuery(con, paste0("
      SELECT c.column_id, c.serial, c.status, c.attention, c.attention_at, p.part_number, p.name AS product_name,
             c.product_id, c.lot_id, l.lot_number, c.packed_on, c.packing_station, c.hardware_lot, c.packed_by,
             c.order_ref, c.shipped_on, v.analysis_id AS deciding_analysis_id, a.verdict AS latest_verdict,
             a.saved_at AS tested_on, v.n_analyses, v.n_retests, c.pattern_ok, c.notes
        FROM lc_column c JOIN product p ON p.product_id = c.product_id LEFT JOIN lot l ON l.lot_id = c.lot_id
        LEFT JOIN v_column_latest v ON v.column_id = c.column_id LEFT JOIN analysis a ON a.analysis_id = v.analysis_id
       WHERE c.column_id IN (", cl, ") ORDER BY c.serial_key"))
    lot_ids <- unique(c(lot_ids, columns$lot_id[!is.na(columns$lot_id)]))
    parents <- DBI::dbGetQuery(con, paste0("SELECT parent_lot_id FROM lot WHERE lot_id IN (", .lcqc_id_list(lot_ids),
                                           ") AND parent_lot_id IS NOT NULL"))$parent_lot_id
    lot_ids <- unique(c(lot_ids, parents))
    ll <- .lcqc_id_list(lot_ids)
    lots <- DBI::dbGetQuery(con, paste0("SELECT l.lot_id, l.lot_number, l.kind, l.status, l.material, l.manufactured_on,
                                                l.supplier, l.supplier_lot, pl.lot_number AS parent_lot, l.notes
                                           FROM lot l LEFT JOIN lot pl ON pl.lot_id = l.parent_lot_id
                                          WHERE l.lot_id IN (", ll, ") ORDER BY l.lot_key"))
    props <- DBI::dbGetQuery(con, paste0("SELECT p.lot_id, l.lot_number, p.name, p.value_num, p.value_text, p.unit, p.method
                                            FROM lot_property p JOIN lot l ON l.lot_id = p.lot_id
                                           WHERE p.lot_id IN (", ll, ") ORDER BY l.lot_key, p.name"))
    prod_ids <- unique(columns$product_id)
    products <- DBI::dbGetQuery(con, paste0("SELECT p.product_id, p.part_number, p.name, pl.name AS line, p.phase,
                                                    p.length_mm, p.id_mm, p.particle_um, p.pore_A, p.status
                                               FROM product p LEFT JOIN product_line pl ON pl.line_id = p.line_id
                                              WHERE p.product_id IN (", .lcqc_id_list(prod_ids), ") ORDER BY p.part_key"))
    shipments <- DBI::dbGetQuery(con, paste0("SELECT s.shipment_id, c.serial, s.column_id, s.order_ref, s.shipped_on,
                                                     s.shipped_by, s.returned_on, s.return_ref, s.return_reason,
                                                     s.undone_at, s.undo_reason
                                                FROM shipment s JOIN lc_column c ON c.column_id = s.column_id
                                               WHERE s.column_id IN (", cl, ") ORDER BY c.serial_key, s.shipped_on, s.shipment_id"))
    shipments$undone <- !is.na(shipments$undone_at)
    an <- DBI::dbGetQuery(con, paste0(.lcqc_analysis_select(), " WHERE a.column_id IN (", cl, ") OR a.analysis_id IN (",
                                      .lcqc_id_list(root_analyses), ") ORDER BY c.serial_key, a.saved_at, a.analysis_id"))
    an <- .lcqc_analysis_tidy(an)
    an$root_match <- if (length(root_analyses)) an$analysis_id %in% root_analyses else rep(TRUE, nrow(an))
    an$relation <- ifelse(!is.na(an$retest_of), paste("retest", .lcqc_a_number(an$retest_of)),
                          ifelse(!is.na(an$reprocess_of), paste("reprocess", .lcqc_a_number(an$reprocess_of)), NA_character_))
    for (km in .lcqc_trace_key_metrics) {
      v <- .lcqc_key_metric(con, an$analysis_id, km$metric, km$peak)
      an[[paste0(km$metric, "_", km$peak$by)]] <- v$value[match(an$analysis_id, v$analysis_id)]
    }
    al <- .lcqc_id_list(an$analysis_id)
    raw <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, seq, role, file_name, size_bytes, md5, sha256 FROM analysis_raw_file
                                         WHERE analysis_id IN (", al, ") ORDER BY analysis_id, seq"))
    docs <- DBI::dbGetQuery(con, paste0("
      SELECT DISTINCT d.document_id, d.kind, d.number, d.revision, d.title, d.status, d.analysis_id, d.column_id, d.lot_id,
             d.product_id, d.file_sha256, d.issued_at, d.issued_by
        FROM document d LEFT JOIN document_link k ON k.document_id = d.document_id
       WHERE d.column_id IN (", cl, ") OR d.lot_id IN (", ll, ") OR d.analysis_id IN (", al, ")",
      if (direction == "backward") paste0(" OR d.product_id IN (", .lcqc_id_list(prod_ids), ")"), "
          OR (k.entity = 'column' AND k.entity_id IN (", cl, ")) OR (k.entity = 'lot' AND k.entity_id IN (", ll, "))
          OR (k.entity = 'analysis' AND k.entity_id IN (", al, "))
       ORDER BY d.issued_at, d.document_id"))
    events <- DBI::dbGetQuery(con, paste0("
      SELECT event_id, at, by_login, by_name, computer, entity, entity_id, action, from_status, to_status, analysis_id,
             detail, reason, hash
        FROM event
       WHERE (entity = 'column' AND entity_id IN (", cl, ")) OR (entity = 'analysis' AND entity_id IN (", al, "))
          OR (entity = 'lot' AND entity_id IN (", ll, "))",
      if (direction == "backward") paste0(" OR (entity = 'product' AND entity_id IN (", .lcqc_id_list(prod_ids), "))"), "
       ORDER BY event_id"))
    #the batches that tested these columns (forward: also the batches made for these lots), with the files of each that
    #were not saved (excluded, refused, failed; Phase 3, 4.5)
    batches <- DBI::dbGetQuery(con, paste0("
      SELECT b.batch_id, b.uid, b.status, b.started_at, b.analyst, b.n_files, b.n_columns, b.n_pass, b.n_fail,
             b.n_incomplete, b.n_excluded, l.lot_number, b.comment
        FROM batch_run b LEFT JOIN lot l ON l.lot_id = b.lot_id
       WHERE EXISTS (SELECT 1 FROM batch_item bi WHERE bi.batch_id = b.batch_id AND bi.column_id IN (", cl, "))",
      if (direction == "forward") paste0(" OR b.lot_id IN (", ll, ")"), "
       ORDER BY b.started_at, b.batch_id"))
    bx <- DBI::dbGetQuery(con, paste0("SELECT batch_id, seq, file_name, serial_text, state, reason FROM batch_item
                                        WHERE batch_id IN (", .lcqc_id_list(batches$batch_id), ") AND role = 'test'
                                          AND state <> 'saved' ORDER BY batch_id, seq"))
    batches <- cbind(number = .lcqc_b_number(batches$batch_id), batches, stringsAsFactors = FALSE)
    batches$not_saved <- vapply(batches$batch_id, function(b) {
      x <- bx[bx$batch_id == b, , drop = FALSE]
      if (!nrow(x)) return(NA_character_)
      paste0(x$seq, " ", x$file_name, " (", x$state, ifelse(is.na(x$reason), "", paste0(": ", x$reason)), ")", collapse = "; ")
    }, character(1))
    #the certificates of these columns (and of these lots) and their requests (Phase 3, 5.6, 6.10; schema 2), and every
    #evaluation of the analyses and of their replicate groups, with its cause (6.10; one-off specifications, 5.9)
    certs <- reqs <- evals <- NULL
    if (isTRUE(.lcqc_con_schema(con) >= 2L)) {
      certs <- DBI::dbGetQuery(con, paste0("
        SELECT d.document_id, d.number, d.revision, d.status, c.serial, d.column_id, d.lot_id, d.issued_at, d.issued_by,
               ce.requested_by, ce.approved_by, ce.approved_name, ce.approved_at, ce.self_approved, ce.deviation_ref,
               ce.verify_code, ce.test_date, d.void_reason, s.number AS supersedes_number, s.revision AS supersedes_revision,
               (SELECT group_concat(f.lang, ',') FROM certificate_file f WHERE f.document_id = d.document_id) AS langs
          FROM document d JOIN certificate ce ON ce.document_id = d.document_id
          LEFT JOIN document s ON s.document_id = d.supersedes_id
          LEFT JOIN lc_column c ON c.column_id = d.column_id
         WHERE d.column_id IN (", cl, ") OR d.lot_id IN (", ll, ")
         ORDER BY c.serial_key, d.issued_at, d.document_id"))
      certs$self_approved <- as.logical(certs$self_approved)
      reqs <- DBI::dbGetQuery(con, paste0("
        SELECT r.request_id, r.kind, r.number, r.revision, r.status, c.serial, r.column_id, r.lot_id, r.langs,
               r.requested_at, r.requested_by, r.reason, r.deviation_ref, r.supersedes_id, r.decided_at, r.decided_by,
               r.decision_reason, r.document_id
          FROM cert_request r LEFT JOIN lc_column c ON c.column_id = r.column_id
         WHERE r.column_id IN (", cl, ") OR r.lot_id IN (", ll, ")
         ORDER BY c.serial_key, r.requested_at, r.request_id"))
      has_fd <- "flag_detail" %in% DBI::dbListFields(con, "evaluation")
      evals <- DBI::dbGetQuery(con, paste0("
        SELECT e.eval_id, e.uid, e.analysis_id, e.group_id, COALESCE(a.column_id, g.column_id) AS column_id, c.serial,
               e.eval_no, e.cause, e.reason, e.version_id, m.name AS method_name, v.version_no, e.auto_verdict, e.flags,
               e.acks, ", if (has_fd) "e.flag_detail" else "NULL AS flag_detail", ", e.spec_json, e.run_values,
               e.results_sha256, e.evaluated_at, e.evaluated_by,
               (e.eval_id = COALESCE(a.eval_id, g.eval_id)) AS current
          FROM evaluation e JOIN method_version v ON v.version_id = e.version_id
          JOIN test_method m ON m.method_id = v.method_id
          LEFT JOIN analysis a ON a.analysis_id = e.analysis_id
          LEFT JOIN replicate_group g ON g.group_id = e.group_id
          LEFT JOIN lc_column c ON c.column_id = COALESCE(a.column_id, g.column_id)
         WHERE e.analysis_id IN (", al, ")
            OR e.group_id IN (SELECT group_id FROM analysis WHERE analysis_id IN (", al, ") AND group_id IS NOT NULL)
         ORDER BY c.serial_key, e.evaluated_at, e.eval_id"))
      evals$test <- ifelse(is.na(evals$group_id), .lcqc_a_number(evals$analysis_id), .lcqc_g_number(evals$group_id))
      evals$current <- evals$current %in% 1L
      evals$spec_source <- ifelse(is.na(evals$spec_json), "version", "one_off")
      evals$flag_detail <- as.character(evals$flag_detail)
      evals <- evals[, c("eval_id", "uid", "test", setdiff(names(evals), c("eval_id", "uid", "test")))]
    }
    last <- .lcqc_q(con, "SELECT event_id, hash FROM event ORDER BY event_id DESC LIMIT 1")
    list(columns = columns, lots = lots, lot_properties = props, products = products, shipments = shipments,
         analyses = an, raw_files = raw, documents = docs, events = events, batches = batches, certificates = certs,
         requests = reqs, evaluations = evals, last = last)
  })
  sh <- out$shipments[!out$shipments$undone, , drop = FALSE]
  recall <- if (nrow(sh)) {
    do.call(rbind, lapply(split(sh, lcqc_key(sh$order_ref)), function(s) {
      data.frame(order_ref = s$order_ref[1], n_columns = length(unique(s$column_id)),
                 serials = paste(unique(s$serial), collapse = ", "), first_shipped = min(s$shipped_on),
                 last_shipped = max(s$shipped_on), n_returned = sum(!is.na(s$returned_on)), stringsAsFactors = FALSE)
    }))
  } else {
    data.frame(order_ref = character(), n_columns = integer(), serials = character(), first_shipped = character(),
               last_shipped = character(), n_returned = integer())
  }
  recall <- recall[order(recall$first_shipped, recall$order_ref), , drop = FALSE]
  rownames(recall) <- NULL
  attention <- out$columns[!is.na(out$columns$attention), c("column_id", "serial", "status", "attention", "attention_at",
                                                            "order_ref", "shipped_on", "latest_verdict"), drop = FALSE]
  actor <- db$actor %||% lcqc_db_actor()
  list(direction = direction,
       root = list(kind = kind, value = if (is.numeric(value)) value else as.character(value), from = d_from,
                   to = if (is.null(to)) NULL else .lcqc_day(to)),
       lots = out$lots, lot_properties = out$lot_properties, products = out$products, columns = out$columns,
       shipments = out$shipments, analyses = out$analyses, raw_files = out$raw_files, documents = out$documents,
       events = out$events, recall = recall, attention = attention, batches = out$batches,
       certificates = out$certificates, requests = out$requests, evaluations = out$evaluations,
       meta = list(db_uid = db$uid, db_name = db$name, last_event_id = if (nrow(out$last)) out$last$event_id else NA,
                   last_event_hash = if (nrow(out$last)) out$last$hash else NA_character_, generated_at = lcqc_now_utc(),
                   generated_by = .lcqc_chr(actor$name) %|na|% .lcqc_chr(actor$login),
                   lcqc_version = .lcqc_version()))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Report
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The sections of a trace as printable tables: list(name = list(title, head (labels), body (character matrix))).
.lcqc_trace_tables <- function(trace, lab) {
  ch <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  num <- function(x, d = 0) { y <- ifelse(is.na(x), "", formatC(as.numeric(x), format = "f", digits = d, big.mark = "")); y }
  day <- function(x) substr(ch(x), 1, 10)
  tm <- function(x) sub("T", " ", substr(ch(x), 1, 16))
  sec <- list()
  put <- function(name, title, cols) {
    body <- if (length(cols) && length(cols[[1]])) do.call(cbind, lapply(cols, ch)) else matrix(character(), 0, length(cols))
    sec[[name]] <<- list(title = title, head = unname(names(cols)), body = body)
  }
  c_ <- function(...) stats::setNames(list(...), NULL)
  L <- function(k) lab[[k]]
  lt <- trace$lots
  put("lots", L("lots"), stats::setNames(list(lt$lot_number, lt$status, lt$material, lt$manufactured_on, lt$parent_lot),
                                         c(L("lot"), L("status"), L("material"), L("manufactured"), L("parent"))))
  co <- trace$columns
  put("columns", L("columns"), stats::setNames(
    list(co$serial, co$part_number, co$lot_number, co$status, co$latest_verdict, day(co$tested_on), co$packed_on,
         ifelse(is.na(co$attention), "", L("attention_flag"))),
    c(L("serial"), L("part"), L("lot"), L("status"), L("verdict"), L("tested"), L("packed"), L("attention_flag"))))
  sh <- trace$shipments
  put("shipments", L("shipments"), stats::setNames(
    list(sh$serial, ifelse(sh$undone, paste0(ch(sh$order_ref), " (", L("undone"), ")"), ch(sh$order_ref)), sh$shipped_on,
         sh$returned_on, sh$return_ref),
    c(L("serial"), L("order"), L("shipped"), L("returned"), L("rma"))))
  an <- trace$analyses
  rel <- ifelse(!is.na(an$retest_of), paste(L("retest"), .lcqc_a_number(an$retest_of)),
                ifelse(!is.na(an$reprocess_of), paste(L("reprocess"), .lcqc_a_number(an$reprocess_of)), ""))
  rel <- ifelse(!is.na(an$invalidated_at), trimws(paste(rel, paste0("[", L("invalid"), "]"))), rel)
  meth <- ifelse(is.na(an$method), ch(an$method_name), paste0(an$method, " v", an$method_version_no))
  put("analyses", L("analyses"), stats::setNames(
    list(an$a_number, an$serial, tm(an$saved_at), an$verdict, rel, meth, an$instrument, an$analyst,
         num(an$N_USP_min), num(an$Tf_max, 2), num(an$Rs_USP_min, 2), substr(ch(an$file_sha256), 1, 12)),
    c(L("analysis"), L("serial"), L("date"), L("verdict"), L("relation"), L("method"), L("instrument"), L("analyst"),
      "N (USP) min", "Tf max", "Rs (USP) min", L("file"))))
  dc <- trace$documents
  put("documents", L("documents"), stats::setNames(list(dc$kind, dc$title, tm(dc$issued_at), dc$issued_by),
                                                   c(L("kind"), L("doc_title"), L("issued"), L("who"))))
  rc <- trace$recall
  put("recall", L("recall"), stats::setNames(list(rc$order_ref, rc$n_columns, rc$serials, rc$first_shipped, rc$last_shipped),
                                             c(L("order"), L("n_columns"), L("serial"), L("first_shipped"), L("last_shipped"))))
  at <- trace$attention
  put("attention", L("attention"), stats::setNames(list(at$serial, at$status, tm(at$attention_at), at$order_ref, at$shipped_on),
                                                   c(L("serial"), L("status"), L("when"), L("order"), L("shipped"))))
  ev <- trace$events
  who <- ifelse(is.na(ev$by_name), ch(ev$by_login), ev$by_name)
  stat <- ifelse(is.na(ev$to_status), "", paste0(ch(ev$from_status), " -> ", ev$to_status))
  put("events", L("events"), stats::setNames(list(ev$event_id, tm(ev$at), who, paste(ev$entity, ev$entity_id), ev$action, stat, ev$reason),
                                             c("#", L("when"), L("who"), L("kind"), L("action"), L("status"), L("reason"))))
  bt <- trace$batches
  if (!is.null(bt)) {
    put("batches", L("batches"), stats::setNames(
      list(bt$number, tm(bt$started_at), bt$status, bt$lot_number, num(bt$n_columns),
           ifelse(is.na(bt$n_pass), "", paste(num(bt$n_pass), "/", num(bt$n_fail))), bt$not_saved),
      c(L("batch"), L("when"), L("status"), L("lot"), L("n_columns"), L("pass_fail"), L("not_saved"))))
  }
  lg <- if (".lang" %in% names(lab)) lab[[".lang"]] else "en"
  code_lab <- function(group, x) {
    x <- ch(x)
    l <- tryCatch(lcqc_labels(lg, group), error = function(e) character())
    out <- unname(l[x])
    ifelse(is.na(out), x, out)
  }
  flag_lab <- function(j) vapply(j, function(x) {
    f <- .lcqc_eval_flags_of(x)
    if (!length(f)) return("")
    paste(ifelse(grepl(":", f, fixed = TRUE), paste0(code_lab("flag", sub(":.*$", "", f)), " (", sub("^[^:]*:", "", f), ")"),
                 code_lab("flag", f)), collapse = "; ")
  }, "", USE.NAMES = FALSE)
  ce <- trace$certificates
  if (!is.null(ce) && "certificates" %in% names(lab)) {
    #(superseded and void certificates are marked as such; the printed report cannot strike them through)
    st <- ifelse(ce$status %in% c("superseded", "void"), paste0("[", ch(ce$status), "]"), ch(ce$status))
    put("certificates", L("certificates"), stats::setNames(
      list(ce$number, ce$revision, ce$serial, st, tm(ce$issued_at), ce$requested_by, ce$approved_name,
           tm(ce$approved_at), ce$verify_code, ce$langs),
      c(L("cert_number"), L("cert_revision"), L("serial"), L("status"), L("issued"), L("requested_by"),
        L("cert_approved"), L("approved_at"), L("cert_verify"), L("cert_langs"))))
  }
  rq <- trace$requests
  if (!is.null(rq) && "requests" %in% names(lab)) {
    put("requests", L("requests"), stats::setNames(
      list(rq$number, rq$revision, rq$serial, code_lab("request_status", rq$status), tm(rq$requested_at), rq$requested_by,
           tm(rq$decided_at), rq$decided_by, ifelse(is.na(rq$decision_reason), ch(rq$reason), rq$decision_reason)),
      c(L("cert_number"), L("cert_revision"), L("serial"), L("status"), L("when"), L("requested_by"), L("decided"),
        L("decided_by"), L("reason"))))
  }
  ev <- trace$evaluations
  if (!is.null(ev) && "evaluations" %in% names(lab)) {
    cause <- code_lab("eval_cause", ev$cause)
    cause <- ifelse(ev$current %in% TRUE, paste0(cause, " (", L("current"), ")"), cause)
    put("evaluations", L("evaluations"), stats::setNames(
      list(ev$test, ev$serial, ev$eval_no, cause, paste0(ch(ev$method_name), " v", ch(ev$version_no),
                                                         ifelse(ev$spec_source == "one_off", paste0(", ", L("one_off")), "")),
           code_lab("auto_verdict", ev$auto_verdict), flag_lab(ev$flags), tm(ev$evaluated_at), ev$evaluated_by, ev$reason),
      c(L("test"), L("serial"), L("eval_no"), L("cause"), L("method"), L("auto_verdict"), L("flags"), L("when"), L("who"),
        L("reason"))))
  }
  if (trace$direction == "forward") sec$events <- NULL
  order <- if (trace$direction == "forward") c("lots", "columns", "shipments", "analyses", "evaluations", "batches", "certificates", "requests", "documents", "recall", "attention")
           else c("columns", "lots", "analyses", "evaluations", "batches", "certificates", "requests", "documents", "shipments", "recall", "attention", "events")
  sec[intersect(order, names(sec))]
}

#Write the CSV of a trace: UTF-8 with BOM (opens in Excel), one table with a 'section' column.
.lcqc_trace_csv <- function(trace, file) {
  parts <- list(
    root = data.frame(direction = trace$direction, root = trace$root$kind,
                      value = paste(trace$root$value, collapse = " "), from = trace$root$from %||% NA,
                      to = trace$root$to %||% NA, db_uid = trace$meta$db_uid, db_name = trace$meta$db_name,
                      last_event_id = trace$meta$last_event_id, last_event_hash = trace$meta$last_event_hash,
                      generated_at = trace$meta$generated_at, generated_by = trace$meta$generated_by,
                      lcqc_version = trace$meta$lcqc_version, stringsAsFactors = FALSE),
    lots = trace$lots, lot_properties = trace$lot_properties, products = trace$products, columns = trace$columns,
    shipments = trace$shipments, analyses = trace$analyses, raw_files = trace$raw_files, documents = trace$documents,
    recall = trace$recall, attention = trace$attention, events = trace$events, batches = trace$batches,
    certificates = trace$certificates, requests = trace$requests, evaluations = trace$evaluations)
  parts <- Filter(function(d) is.data.frame(d) && nrow(d) > 0, parts)
  cols <- unique(unlist(lapply(parts, names)))
  all <- do.call(rbind, lapply(names(parts), function(s) {
    d <- parts[[s]]
    d[] <- lapply(d, function(x) { x <- as.character(x); x })
    for (k in setdiff(cols, names(d))) d[[k]] <- NA_character_
    cbind(section = s, d[, cols, drop = FALSE], stringsAsFactors = FALSE)
  }))
  if (is.null(all)) all <- data.frame(section = character())
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  utils::write.csv(all, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  body <- readBin(tmp, "raw", file.size(tmp))
  con <- file(file, "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(body, con)
  invisible(file)
}

#Column widths of a printed table, filling the width. Each column needs its longest text (capped at 2.2 in). When the
#headers do not fit, they are shortened first; when the cells do not fit either, only the widest columns are narrowed
#(to a common width), so that short values such as analysis numbers, serials and verdicts are never cut.
.lcqc_trace_widths <- function(body, head, width, gp) {
  tw <- function(txt) if (length(txt)) max(vapply(txt, .rpt_tw, numeric(1), gp = gp)) + 0.1 else 0.1
  b <- vapply(seq_along(head), function(k) min(tw(if (nrow(body)) body[, k] else character()), 2.2), numeric(1))
  full <- pmax(b, vapply(seq_along(head), function(k) min(tw(head[[k]]), 2.2), numeric(1)))
  if (sum(full) <= width) return(full * width / sum(full))
  if (sum(b) <= width) return(b + (full - b) * (width - sum(b)) / sum(full - b))
  s <- sort(b)
  n <- length(s)
  for (i in seq_len(n)) {
    cap <- (width - sum(s[seq_len(i - 1L)])) / (n - i + 1L)
    if (cap <= s[i]) break
  }
  pmin(b, cap)
}

#Shorten a text to fit 'w' inches (with an ellipsis).
.lcqc_fit_text <- function(x, w, gp) {
  w <- rep_len(w, length(x))
  vapply(seq_along(x), function(i) {
    s <- x[i]
    if (!nzchar(s) || .rpt_tw(s, gp) <= w[i]) return(s)
    while (nchar(s) > 1 && .rpt_tw(paste0(s, "..."), gp) > w[i]) s <- substr(s, 1, nchar(s) - 1)
    paste0(s, "...")
  }, character(1))
}

#Header and footer of a trace report page.
.lcqc_trace_frame <- function(page, total, lab, trace, subtitle) {
  G <- .rpt_geom()
  .rpt_text_fit(lab[["title"]], G$x, G$ph - 0.57, G$w, size = 14, family = "sans")
  .rpt_text_fit(subtitle, G$x, G$ph - 0.80, G$w, size = 10, family = "sans")
  .rpt_line(G$x, G$x + G$w, G$head_rule, lwd = 0.6)
  .rpt_line(G$x, G$x + G$w, G$foot_rule, lwd = 0.6)
  m <- trace$meta
  gp <- .rpt_gp(8)
  l1 <- paste0(lab[["database"]], ": ", m$db_name %||% "", " (", m$db_uid %||% "", ")")
  l2 <- paste0(lab[["last_event"]], ": ", m$last_event_id %||% "", "  ", m$last_event_hash %||% "")
  l3 <- sprintf(lab[["generated"]], m$generated_by %||% "", sub("T", " ", substr(m$generated_at %||% "", 1, 19)),
                m$lcqc_version %||% "")
  y <- G$foot_rule - 0.18
  for (l in c(l1, l2, l3)) {
    grid::grid.text(l, x = grid::unit(G$x, "in"), y = grid::unit(y, "in"), just = c("left", "bottom"), gp = gp)
    y <- y - 0.17
  }
  grid::grid.text(sprintf(lab[["page"]], page, total), x = grid::unit(G$x + G$w, "in"), y = grid::unit(G$foot_rule - 0.18, "in"),
                  just = c("right", "bottom"), gp = gp)
}

#Write the PDF of a trace (A4, cairo device: every letter of the three languages, fonts embedded).
.lcqc_trace_pdf <- function(trace, file, lang) {
  lab <- .lcqc_trace_labels(lang)
  G <- .rpt_geom()
  tmp <- tempfile("lcqc_trace_", fileext = ".pdf")
  n_dev <- length(grDevices::dev.list())
  tryCatch(grDevices::cairo_pdf(filename = tmp, width = G$pw, height = G$ph, onefile = TRUE),
           error = function(e) NULL, warning = function(w) NULL)
  if (length(grDevices::dev.list()) == n_dev) grDevices::pdf(file = tmp, width = G$pw, height = G$ph, onefile = TRUE)
  dev <- grDevices::dev.cur()
  on.exit({
    if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
    unlink(tmp)
  }, add = TRUE)
  size <- 7.5
  gp <- .rpt_gp(size)
  blocks <- list()
  push <- function(b) blocks[[length(blocks) + 1L]] <<- b
  #the starting point in the report's language; a serial number as registered (the search matches its key)
  root_kind <- c(lot = "lot", serial = "serial", order_ref = "order", return_ref = "rma", hardware_lot = "hardware",
                 test_mix_lot = "test_mix", instrument = "instrument", station = "station")[[trace$root$kind]]
  root_value <- if (identical(trace$root$kind, "serial") && NROW(trace$columns) == 1L) trace$columns$serial
                else paste(trace$root$value, collapse = " ")
  root_txt <- paste0(lab[["root"]], ": ", lab[[if (trace$direction == "forward") "forward" else "backward"]], ", ",
                     lab[[root_kind]], " ", root_value,
                     if (!is.null(trace$root$from) || !is.null(trace$root$to))
                       paste0(" (", trace$root$from %||% "...", " - ", trace$root$to %||% "...", ")"))
  #(each section in a function of its own: the drawing closures of the blocks keep their own values)
  add_section <- function(s) {
    force(s)
    hd <- .rpt_heading(s$title, size = 10.5)
    hd$keep_next <- TRUE
    push(hd)
    if (!nrow(s$body)) {
      push(.rpt_note(lab[["none"]], G$w, size = size))
      push(.rpt_spacer(0.08))
      return(invisible())
    }
    w <- .lcqc_trace_widths(s$body, s$head, G$w, gp)
    body <- s$body
    for (k in seq_len(ncol(body))) body[, k] <- .lcqc_fit_text(body[, k], w[k] - 0.08, gp)
    head <- as.list(.lcqc_fit_text(unlist(s$head), w - 0.08, .rpt_gp(size, "bold")))
    push(.rpt_table(body, head, w, size = size, bold_head = TRUE, wrap_col = NA))
    push(.rpt_spacer(0.08))
  }
  for (s in .lcqc_trace_tables(trace, lab)) add_section(s)
  pages <- .rpt_paginate(blocks)
  total <- max(1L, length(pages))
  for (p in seq_len(total)) {
    if (p > 1) grid::grid.newpage()
    .lcqc_trace_frame(p, total, lab, trace, root_txt)
    top <- G$top
    for (it in pages[[p]]) { it$draw(G$x, top, G$w); top <- top - it$h - G$gap }
  }
  grDevices::dev.off(dev)
  if (!isTRUE(file.copy(tmp, file, overwrite = TRUE))) {
    stop("The trace report could not be saved in the folder '", dirname(file), "'.", call. = FALSE)
  }
  invisible(file)
}

#' @title Write a trace report
#'
#' @description Exports a trace (\code{\link{lcqc_db_trace}}) as a PDF report or a CSV file.
#'
#' @param trace The result of \code{\link{lcqc_db_trace}}.
#' @param file The path of the file to write.
#' @param format \code{"pdf"} (default) or \code{"csv"}.
#' @param lang The language of the PDF: \code{"en"} (default), \code{"ru"} or \code{"tr"}.
#'
#' @return \code{file}, invisibly.
#'
#' @details The PDF (A4) lists the sections of the trace as tables, each on as many pages as it needs, with the
#' starting point in the header and, on every page, a footer with the database's name and uid, the last event (id and
#' hash) at the time of the trace, who made it and when, and the LCQC version. It is drawn with the cairo PDF device,
#' which embeds the fonts (Cyrillic and Turkish letters included). The CSV is one UTF-8 file with a byte-order mark
#' (so Excel reads it correctly), with a \code{section} column and the union of all sections' columns. Either can be
#' filed in the database as a document of kind \code{"trace_report"} (\code{\link{lcqc_db_add_document}}).
#'
#' @export
lcqc_trace_report <- function(trace, file, format = c("pdf", "csv"), lang = c("en", "ru", "tr")) {
  format <- match.arg(format)
  lang <- match.arg(lang)
  if (!is.list(trace) || is.null(trace$direction)) stop("'trace' must be the result of lcqc_db_trace().", call. = FALSE)
  if (format == "csv") .lcqc_trace_csv(trace, file) else .lcqc_trace_pdf(trace, file, lang)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Texts of the trace report in the three languages (ASCII-only source: non-ASCII letters are escaped)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_trace_labels <- function(lang = "en") {
  L <- list(
    en = c(
      title = "Trace report",
      forward = "Forward trace",
      backward = "Backward trace",
      root = "Starting point",
      lots = "Lots",
      products = "Products",
      columns = "Columns",
      shipments = "Shipments",
      analyses = "Analyses",
      documents = "Documents",
      batches = "Batches: the batches that tested these columns",
      batch = "Batch",
      pass_fail = "Passed / failed",
      not_saved = "Files not saved",
      recall = "Recall list: every order these columns were shipped against",
      attention = "Attention: shipped columns whose release basis changed",
      events = "History",
      none = "None",
      database = "Database",
      last_event = "Last event",
      generated = "Generated by %s on %s (UTC) with LCQC %s",
      serial = "Serial number",
      part = "Part number",
      product = "Product",
      lot = "Lot",
      status = "Status",
      verdict = "Verdict",
      tested = "Tested on",
      packed = "Packed on",
      station = "Station",
      hardware = "Hardware lot",
      order = "Order reference",
      shipped = "Shipped on",
      returned = "Returned on",
      rma = "Return reference",
      undone = "undone",
      analysis = "Analysis",
      date = "Date",
      method = "Method",
      instrument = "Instrument",
      test_mix = "Test mix",
      analyst = "Analyst",
      relation = "Relation",
      file = "File SHA-256",
      kind = "Kind",
      doc_title = "Title",
      issued = "Issued",
      n_columns = "Columns",
      when = "When",
      who = "Who",
      action = "Action",
      reason = "Reason",
      material = "Material",
      manufactured = "Manufactured",
      parent = "Parent lot",
      retest = "retest of",
      reprocess = "re-processing of",
      invalid = "invalidated",
      key = "Key results",
      attention_flag = "Attention",
      first_shipped = "First shipped",
      last_shipped = "Last shipped",
      page = "Page %d of %d"),
    ru = c(
      title = "\u041e\u0442\u0447\u0451\u0442 \u043e \u043f\u0440\u043e\u0441\u043b\u0435\u0436\u0438\u0432\u0430\u0435\u043c\u043e\u0441\u0442\u0438",
      forward = "\u041f\u0440\u044f\u043c\u043e\u0435 \u043f\u0440\u043e\u0441\u043b\u0435\u0436\u0438\u0432\u0430\u043d\u0438\u0435",
      backward = "\u041e\u0431\u0440\u0430\u0442\u043d\u043e\u0435 \u043f\u0440\u043e\u0441\u043b\u0435\u0436\u0438\u0432\u0430\u043d\u0438\u0435",
      root = "\u0418\u0441\u0445\u043e\u0434\u043d\u0430\u044f \u0442\u043e\u0447\u043a\u0430",
      lots = "\u041f\u0430\u0440\u0442\u0438\u0438",
      products = "\u041f\u0440\u043e\u0434\u0443\u043a\u0442\u044b",
      columns = "\u041a\u043e\u043b\u043e\u043d\u043a\u0438",
      shipments = "\u041e\u0442\u0433\u0440\u0443\u0437\u043a\u0438",
      analyses = "\u0410\u043d\u0430\u043b\u0438\u0437\u044b",
      documents = "\u0414\u043e\u043a\u0443\u043c\u0435\u043d\u0442\u044b",
      batches = "\u041f\u0430\u043a\u0435\u0442\u044b: \u043f\u0430\u043a\u0435\u0442\u044b, \u0432 \u043a\u043e\u0442\u043e\u0440\u044b\u0445 \u0438\u0441\u043f\u044b\u0442\u044b\u0432\u0430\u043b\u0438\u0441\u044c \u044d\u0442\u0438 \u043a\u043e\u043b\u043e\u043d\u043a\u0438",
      batch = "\u041f\u0430\u043a\u0435\u0442",
      pass_fail = "\u0413\u043e\u0434\u043d\u044b\u0435 / \u043d\u0435\u0433\u043e\u0434\u043d\u044b\u0435",
      not_saved = "\u041d\u0435\u0441\u043e\u0445\u0440\u0430\u043d\u0451\u043d\u043d\u044b\u0435 \u0444\u0430\u0439\u043b\u044b",
      recall = "\u0421\u043f\u0438\u0441\u043e\u043a \u0434\u043b\u044f \u043e\u0442\u0437\u044b\u0432\u0430: \u0432\u0441\u0435 \u0437\u0430\u043a\u0430\u0437\u044b, \u043f\u043e \u043a\u043e\u0442\u043e\u0440\u044b\u043c \u043e\u0442\u0433\u0440\u0443\u0436\u0430\u043b\u0438\u0441\u044c \u044d\u0442\u0438 \u043a\u043e\u043b\u043e\u043d\u043a\u0438",
      attention = "\u0412\u043d\u0438\u043c\u0430\u043d\u0438\u0435: \u043e\u0442\u0433\u0440\u0443\u0436\u0435\u043d\u043d\u044b\u0435 \u043a\u043e\u043b\u043e\u043d\u043a\u0438, \u043e\u0441\u043d\u043e\u0432\u0430\u043d\u0438\u0435 \u0432\u044b\u043f\u0443\u0441\u043a\u0430 \u043a\u043e\u0442\u043e\u0440\u044b\u0445 \u0438\u0437\u043c\u0435\u043d\u0438\u043b\u043e\u0441\u044c",
      events = "\u0418\u0441\u0442\u043e\u0440\u0438\u044f \u0438\u0437\u043c\u0435\u043d\u0435\u043d\u0438\u0439",
      none = "\u041d\u0435\u0442",
      database = "\u0411\u0430\u0437\u0430 \u0434\u0430\u043d\u043d\u044b\u0445",
      last_event = "\u041f\u043e\u0441\u043b\u0435\u0434\u043d\u0435\u0435 \u0441\u043e\u0431\u044b\u0442\u0438\u0435",
      generated = "\u0421\u043e\u0441\u0442\u0430\u0432\u0438\u043b %s %s (UTC), LCQC %s",
      serial = "\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440",
      part = "\u0410\u0440\u0442\u0438\u043a\u0443\u043b",
      product = "\u041f\u0440\u043e\u0434\u0443\u043a\u0442",
      lot = "\u041f\u0430\u0440\u0442\u0438\u044f",
      status = "\u0421\u0442\u0430\u0442\u0443\u0441",
      verdict = "\u0417\u0430\u043a\u043b\u044e\u0447\u0435\u043d\u0438\u0435",
      tested = "\u0414\u0430\u0442\u0430 \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u044f",
      packed = "\u0414\u0430\u0442\u0430 \u043d\u0430\u0431\u0438\u0432\u043a\u0438",
      station = "\u041f\u043e\u0441\u0442 \u043d\u0430\u0431\u0438\u0432\u043a\u0438",
      hardware = "\u041f\u0430\u0440\u0442\u0438\u044f \u043a\u043e\u0440\u043f\u0443\u0441\u043e\u0432",
      order = "\u041d\u043e\u043c\u0435\u0440 \u0437\u0430\u043a\u0430\u0437\u0430",
      shipped = "\u0414\u0430\u0442\u0430 \u043e\u0442\u0433\u0440\u0443\u0437\u043a\u0438",
      returned = "\u0414\u0430\u0442\u0430 \u0432\u043e\u0437\u0432\u0440\u0430\u0442\u0430",
      rma = "\u041d\u043e\u043c\u0435\u0440 \u0432\u043e\u0437\u0432\u0440\u0430\u0442\u0430",
      undone = "\u043e\u0442\u043c\u0435\u043d\u0435\u043d\u0430",
      analysis = "\u0410\u043d\u0430\u043b\u0438\u0437",
      date = "\u0414\u0430\u0442\u0430",
      method = "\u041c\u0435\u0442\u043e\u0434\u0438\u043a\u0430",
      instrument = "\u041f\u0440\u0438\u0431\u043e\u0440",
      test_mix = "\u0422\u0435\u0441\u0442\u043e\u0432\u0430\u044f \u0441\u043c\u0435\u0441\u044c",
      analyst = "\u0410\u043d\u0430\u043b\u0438\u0442\u0438\u043a",
      relation = "\u0421\u0432\u044f\u0437\u044c",
      file = "SHA-256 \u0444\u0430\u0439\u043b\u0430",
      kind = "\u0412\u0438\u0434",
      doc_title = "\u041d\u0430\u0437\u0432\u0430\u043d\u0438\u0435",
      issued = "\u0412\u044b\u0434\u0430\u043d",
      n_columns = "\u041a\u043e\u043b\u043e\u043d\u043a\u0438",
      when = "\u041a\u043e\u0433\u0434\u0430",
      who = "\u041a\u0442\u043e",
      action = "\u0414\u0435\u0439\u0441\u0442\u0432\u0438\u0435",
      reason = "\u041f\u0440\u0438\u0447\u0438\u043d\u0430",
      material = "\u041c\u0430\u0442\u0435\u0440\u0438\u0430\u043b",
      manufactured = "\u0414\u0430\u0442\u0430 \u0438\u0437\u0433\u043e\u0442\u043e\u0432\u043b\u0435\u043d\u0438\u044f",
      parent = "\u0420\u043e\u0434\u0438\u0442\u0435\u043b\u044c\u0441\u043a\u0430\u044f \u043f\u0430\u0440\u0442\u0438\u044f",
      retest = "\u043f\u043e\u0432\u0442\u043e\u0440\u043d\u043e\u0435 \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u0435",
      reprocess = "\u043f\u043e\u0432\u0442\u043e\u0440\u043d\u0430\u044f \u043e\u0431\u0440\u0430\u0431\u043e\u0442\u043a\u0430",
      invalid = "\u043d\u0435\u0434\u0435\u0439\u0441\u0442\u0432\u0438\u0442\u0435\u043b\u0435\u043d",
      key = "\u041a\u043b\u044e\u0447\u0435\u0432\u044b\u0435 \u0440\u0435\u0437\u0443\u043b\u044c\u0442\u0430\u0442\u044b",
      attention_flag = "\u0412\u043d\u0438\u043c\u0430\u043d\u0438\u0435",
      first_shipped = "\u041f\u0435\u0440\u0432\u0430\u044f \u043e\u0442\u0433\u0440\u0443\u0437\u043a\u0430",
      last_shipped = "\u041f\u043e\u0441\u043b\u0435\u0434\u043d\u044f\u044f \u043e\u0442\u0433\u0440\u0443\u0437\u043a\u0430",
      page = "\u0421\u0442\u0440\u0430\u043d\u0438\u0446\u0430 %d \u0438\u0437 %d"),
    tr = c(
      title = "\u0130zlenebilirlik raporu",
      forward = "\u0130leriye do\u011fru izleme",
      backward = "Geriye do\u011fru izleme",
      root = "Ba\u015flang\u0131\u00e7 noktas\u0131",
      lots = "Lotlar",
      products = "\u00dcr\u00fcnler",
      columns = "Kolonlar",
      shipments = "Sevkiyatlar",
      analyses = "Analizler",
      documents = "Belgeler",
      batches = "Toplu i\u015fler: bu kolonlar\u0131 test eden toplu i\u015fler",
      batch = "Toplu i\u015f",
      pass_fail = "Uygun / uygun de\u011fil",
      not_saved = "Kaydedilmeyen dosyalar",
      recall = "Geri \u00e7a\u011f\u0131rma listesi: bu kolonlar\u0131n sevk edildi\u011fi t\u00fcm sipari\u015fler",
      attention = "Dikkat: serbest b\u0131rakma dayana\u011f\u0131 de\u011fi\u015fen sevk edilmi\u015f kolonlar",
      events = "De\u011fi\u015fiklik ge\u00e7mi\u015fi",
      none = "Yok",
      database = "Veritaban\u0131",
      last_event = "Son olay",
      generated = "%s taraf\u0131ndan %s (UTC) tarihinde LCQC %s ile olu\u015fturuldu",
      serial = "Seri numaras\u0131",
      part = "Par\u00e7a numaras\u0131",
      product = "\u00dcr\u00fcn",
      lot = "Lot",
      status = "Durum",
      verdict = "Karar",
      tested = "Test tarihi",
      packed = "Dolum tarihi",
      station = "Dolum istasyonu",
      hardware = "Donan\u0131m lotu",
      order = "Sipari\u015f referans\u0131",
      shipped = "Sevk tarihi",
      returned = "\u0130ade tarihi",
      rma = "\u0130ade referans\u0131",
      undone = "geri al\u0131nd\u0131",
      analysis = "Analiz",
      date = "Tarih",
      method = "Y\u00f6ntem",
      instrument = "Cihaz",
      test_mix = "Test kar\u0131\u015f\u0131m\u0131",
      analyst = "Analist",
      relation = "\u0130li\u015fki",
      file = "Dosya SHA-256",
      kind = "T\u00fcr",
      doc_title = "Ba\u015fl\u0131k",
      issued = "D\u00fczenlenme",
      n_columns = "Kolonlar",
      when = "Ne zaman",
      who = "Kim",
      action = "\u0130\u015flem",
      reason = "Gerek\u00e7e",
      material = "Malzeme",
      manufactured = "\u00dcretim tarihi",
      parent = "\u00dcst lot",
      retest = "yeniden testi:",
      reprocess = "yeniden i\u015flemesi:",
      invalid = "ge\u00e7ersiz",
      key = "Anahtar sonu\u00e7lar",
      attention_flag = "Dikkat",
      first_shipped = "\u0130lk sevk",
      last_shipped = "Son sevk",
      page = "Sayfa %d / %d")
  )
  if (!lang %in% names(L)) lang <- "en"
  #(Phase 3: the words of the certificates section come from lcqc_labels(); the evaluation and request sections have
  #their own words here, and the codes in them are labelled in the report's language, '.lang')
  P3 <- list(
    en = c(evaluations = "Evaluations: every evaluation of these tests against a method version, with its cause",
           test = "Test", eval_no = "No.", cause = "Cause", auto_verdict = "Automatic verdict", flags = "Flags",
           current = "current", one_off = "one-off specification", requested_by = "Requested by",
           approved_at = "Approved at", decided = "Decided", decided_by = "Decided by"),
    ru = c(evaluations = "\u041e\u0446\u0435\u043d\u043a\u0438: \u0432\u0441\u0435 \u043e\u0446\u0435\u043d\u043a\u0438 \u044d\u0442\u0438\u0445 \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u0439 \u043f\u043e \u0432\u0435\u0440\u0441\u0438\u0438 \u043c\u0435\u0442\u043e\u0434\u0438\u043a\u0438, \u0441 \u043e\u0441\u043d\u043e\u0432\u0430\u043d\u0438\u0435\u043c",
           test = "\u0418\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u0435", eval_no = "\u2116",
           cause = "\u041e\u0441\u043d\u043e\u0432\u0430\u043d\u0438\u0435 \u043e\u0446\u0435\u043d\u043a\u0438",
           auto_verdict = "\u0410\u0432\u0442\u043e\u043c\u0430\u0442\u0438\u0447\u0435\u0441\u043a\u043e\u0435 \u0437\u0430\u043a\u043b\u044e\u0447\u0435\u043d\u0438\u0435",
           flags = "\u041e\u0442\u043c\u0435\u0442\u043a\u0438", current = "\u0442\u0435\u043a\u0443\u0449\u0430\u044f",
           one_off = "\u0440\u0430\u0437\u043e\u0432\u0430\u044f \u0441\u043f\u0435\u0446\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u044f",
           requested_by = "\u0417\u0430\u043f\u0440\u043e\u0441\u0438\u043b",
           approved_at = "\u0414\u0430\u0442\u0430 \u0443\u0442\u0432\u0435\u0440\u0436\u0434\u0435\u043d\u0438\u044f",
           decided = "\u0414\u0430\u0442\u0430 \u0440\u0435\u0448\u0435\u043d\u0438\u044f",
           decided_by = "\u041f\u0440\u0438\u043d\u044f\u043b \u0440\u0435\u0448\u0435\u043d\u0438\u0435"),
    tr = c(evaluations = "De\u011ferlendirmeler: bu testlerin y\u00f6ntem s\u00fcr\u00fcm\u00fcne g\u00f6re t\u00fcm de\u011ferlendirmeleri ve nedenleri",
           test = "Test", eval_no = "No.", cause = "De\u011ferlendirme nedeni", auto_verdict = "Otomatik karar",
           flags = "\u0130\u015faretler", current = "g\u00fcncel", one_off = "tek seferlik spesifikasyon",
           requested_by = "Talep eden", approved_at = "Onay tarihi", decided = "Karar tarihi",
           decided_by = "Karar veren"))
  req <- tryCatch(lcqc_labels(lang, "cert_section")[["requests"]], error = function(e) NULL)
  c(L[[lang]], .lcqc_trace_cert_labels(lang), P3[[lang]], if (!is.null(req)) c(requests = req), .lang = lang)
}
