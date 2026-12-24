#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# REPLICATE STATISTICS PREVIEW (Phase 3 WP5, design/phase3_certificates_spec.md 2.4 and 6.9): what forming a
# replicate group of the selected analyses would give, before anything is written (the Analyses page's "Replicate
# statistics" dialog). The checks and the completeness rule mirror .lcqc_group_save_con() (R/db_eval.R); the
# statistics and the group evaluation are .lcqc_group_eval_con() itself.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Preview a replicate group
#'
#' @description What \code{\link{lcqc_db_group_save}} would store for the selected analyses, without writing: per
#' named peak the number of injections, mean, SD and %RSD of retention time, area and height
#' (\code{\link{lcqc_replicate_stats}} of the stored peak tables), the version's specifications evaluated for the group
#' (\code{\link{lcqc_replicate_eval}}, with their limits and results), the flags and automatic verdict, the analyses
#' that would have to join the group or be invalidated (the completeness rule of 2.4), and the codes that would refuse
#' the group.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); read-only is enough.
#' @param analyses Two or more analyses (ids, uids or \code{"A-000124"}).
#'
#' @return A \code{list} with \code{ok} (\code{TRUE} when \code{lcqc_db_group_save()} would accept the selection as
#' it is), \code{problems} (\code{data.frame(code, analyses)}: the refusal codes of \code{lcqc_db_group_save()},
#' \code{"group_n"}, \code{"invalidated"}, \code{"not_current"}, \code{"same_injection"}, \code{"group_column"},
#' \code{"not_evaluated"}, \code{"group_version"}, \code{"grouped"}, \code{"group_spec"} and
#' \code{"group_incomplete"}, with the analysis numbers concerned), \code{missing} (\code{data.frame(analysis_id,
#' a_number)}: current analyses of the column and version in no valid group that are not selected), \code{analyses}
#' (the selection in injection order: \code{analysis_id}, \code{a_number}, \code{injected_at}), \code{column_id},
#' \code{version_id}, \code{stats} (\code{data.frame} as \code{lcqc_replicate_stats()} gives it),
#' \code{specs} (one row per specification: \code{spec_id}, \code{seq}, \code{metric}, \code{scope}, \code{peak_name},
#' \code{lower}, \code{upper}, \code{limit_rule}, \code{decimals}, \code{severity}, \code{value}, \code{value_printed},
#' \code{limit_lower}, \code{limit_upper}, \code{pass}, \code{problem}, \code{detail}), \code{flags},
#' \code{auto_verdict} and \code{spec_source} (\code{"version"} or \code{"one_off"}). \code{stats}, \code{specs},
#' \code{flags} and \code{auto_verdict} are \code{NULL} when the selection cannot be evaluated (different columns or
#' versions, not evaluated, different specification sets, fewer than two).
#'
#' @seealso \code{\link{lcqc_db_group_save}}, \code{\link{lcqc_replicate_stats}}
#' @export
lcqc_db_group_preview <- function(db, analyses) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    aids <- unique(vapply(as.list(analyses), function(x) as.numeric(.lcqc_a_ref(con, x)), numeric(1)))
    codes <- character()
    who <- list()
    no <- function(code, ids = numeric()) {
      codes <<- c(codes, code)
      who[[length(who) + 1L]] <<- .lcqc_a_number(ids)
    }
    probs_df <- function() {
      d <- data.frame(code = codes, stringsAsFactors = FALSE)
      d$analyses <- who
      d
    }
    out <- list(ok = FALSE, problems = NULL, missing = data.frame(analysis_id = integer(), a_number = character()),
                analyses = NULL, column_id = NA_integer_, version_id = NA_integer_, stats = NULL, specs = NULL,
                flags = NULL, auto_verdict = NULL, spec_source = NA_character_)
    if (length(aids) < 2L) no("group_n", aids)
    a <- if (length(aids)) DBI::dbGetQuery(con, paste0("SELECT a.*, e.version_id AS eval_version FROM analysis a
                                                        LEFT JOIN evaluation e ON e.eval_id = a.eval_id
                                                       WHERE a.analysis_id IN (", .lcqc_id_list(aids), ")")) else NULL
    if (is.null(a) || !nrow(a)) {
      out$problems <- probs_df()
      return(out)
    }
    a <- a[match(aids, a$analysis_id), , drop = FALSE]
    if (any(!is.na(a$invalidated_at))) no("invalidated", a$analysis_id[!is.na(a$invalidated_at)])
    cur <- DBI::dbGetQuery(con, paste0("SELECT a.analysis_id FROM analysis a WHERE a.analysis_id IN (",
                                       .lcqc_id_list(aids), ") AND ", .lcqc_sql_current("a")))$analysis_id
    if (!all(aids %in% cur)) no("not_current", aids[!(aids %in% cur)])
    raw <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT analysis_id, sha256 FROM analysis_raw_file
                                         WHERE role = 'chromatogram' AND analysis_id IN (", .lcqc_id_list(aids), ")"))
    dup_sha <- unique(raw$sha256[duplicated(raw$sha256)])
    if (length(dup_sha)) no("same_injection", sort(unique(raw$analysis_id[raw$sha256 %in% dup_sha])))
    one_col <- !anyNA(a$column_id) && length(unique(a$column_id)) == 1L
    if (any(a$purpose != "column_test") || !one_col) no("group_column", a$analysis_id)
    if (anyNA(a$eval_id)) no("not_evaluated", a$analysis_id[is.na(a$eval_id)])
    vs <- unique(a$eval_version[!is.na(a$eval_version)])
    if (length(unique(a$eval_version)) != 1L) no("group_version", a$analysis_id)
    for (i in seq_len(nrow(a))) if (!is.null(.lcqc_valid_group(con, a$group_id[i]))) no("grouped", a$analysis_id[i])
    ord <- order(is.na(a$injected_at), a$injected_at, seq_len(nrow(a)))
    a <- a[ord, , drop = FALSE]
    out$analyses <- data.frame(analysis_id = as.integer(a$analysis_id), a_number = .lcqc_a_number(a$analysis_id),
                               injected_at = a$injected_at, stringsAsFactors = FALSE)
    if (one_col) out$column_id <- .lcqc_id(a$column_id[1])
    if (length(vs) == 1L) out$version_id <- .lcqc_id(vs)
    # completeness (R4): every current column test of this column and version in no valid group
    if (one_col && length(vs) == 1L) {
      others <- DBI::dbGetQuery(con, paste0("
        SELECT a.analysis_id FROM analysis a LEFT JOIN evaluation e ON e.eval_id = a.eval_id
         WHERE a.column_id = ? AND a.purpose = 'column_test' AND ", .lcqc_sql_current("a"), "
           AND (e.version_id = ? OR (a.eval_id IS NULL AND a.method_version_id = ?))
           AND (a.group_id IS NULL OR EXISTS (SELECT 1 FROM replicate_group g WHERE g.group_id = a.group_id
                                                AND g.invalidated_at IS NOT NULL))
           AND a.analysis_id NOT IN (", .lcqc_id_list(aids), ")
         ORDER BY a.analysis_id"), params = list(out$column_id, out$version_id, out$version_id))$analysis_id
      out$missing <- data.frame(analysis_id = as.integer(others), a_number = .lcqc_a_number(others), stringsAsFactors = FALSE)
      if (length(others)) no("group_incomplete", others)
    }
    can_eval <- nrow(a) >= 2L && one_col && length(vs) == 1L && !anyNA(a$eval_id)
    if (can_eval) {
      sjs <- vapply(a$eval_id, function(e) .lcqc_chr(.lcqc_q(con, "SELECT spec_json FROM evaluation WHERE eval_id = ?",
                                                             e)$spec_json), character(1))
      if (length(unique(sjs)) != 1L) {
        no("group_spec", a$analysis_id)
        can_eval <- FALSE
      }
    }
    if (can_eval) {
      def <- .lcqc_method_def_con(con, out$version_id)
      if (!is.na(sjs[1])) def$specs <- .lcqc_spec_set_apply(def$specs, sjs[1])
      ge <- .lcqc_group_eval_con(con, a, def, sjs[1])
      st <- ge$stats
      if (is.data.frame(st)) attr(st, "values") <- NULL
      res <- ge$ev$results
      sp <- def$specs
      k <- match(res$spec_id, sp$spec_id)
      specs <- data.frame(spec_id = res$spec_id, seq = sp$seq[k], metric = sp$metric[k], scope = sp$scope[k],
                          peak_name = sp$peak_name[k], peak2_name = sp$peak2_name[k], lower = sp$lower[k],
                          upper = sp$upper[k], limit_rule = sp$limit_rule[k], decimals = sp$decimals[k],
                          severity = sp$severity[k], stringsAsFactors = FALSE)
      for (f in c("value", "value_printed", "limit_lower", "limit_upper", "pass", "problem", "detail")) specs[[f]] <- res[[f]]
      specs <- specs[order(specs$seq, specs$spec_id), , drop = FALSE]
      rownames(specs) <- NULL
      out$stats <- st
      out$specs <- specs
      out$flags <- ge$ev$flags
      out$auto_verdict <- ge$ev$auto_verdict
      out$acks <- ge$acks
      out$spec_source <- if (is.na(sjs[1])) "version" else "one_off"
    }
    out$problems <- probs_df()
    out$ok <- !length(codes)
    out
  })
}
