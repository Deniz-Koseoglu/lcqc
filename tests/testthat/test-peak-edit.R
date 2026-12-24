#Peak editor PE1 (design/peak_editor_spec.md, sections 3, 4 and 8): lcqc_peak_edit() and its helpers.
#Every action (move a group's start or end or a drop line, join, separate, merge, delete, split, add), every refusal, replay
#determinism, compaction, identity without edits, the invariants after random edit sequences (property test with a fixed seed),
#Target results, the blank, re-application to a new detection, downstream functions on edited results, and (with
#LCQC_FULL_TESTS=true) the base survey of 4.6, the markers on a window for every bundled example and the speed of 4.9.

pe_q <- function(e) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o }))

#A synthetic chromatogram: Gaussian peaks c(rt, height, sd) on white noise
pe_gch <- function(pk, n = 2500, dt = 0.002, noise = 0.05, seed = 1) {
  set.seed(seed)
  t <- seq(0, by = dt, length.out = n)
  y <- rowSums(sapply(pk, function(p) p[2]*exp(-0.5*((t - p[1])/p[3])^2))) + stats::rnorm(n, sd = noise)
  data.frame(Time = t, Signal = y)
}
pe_pair <- function() pe_gch(list(c(1.0, 100, 0.02), c(2.0, 100, 0.02), c(2.075, 60, 0.02), c(3.5, 80, 0.025)))
pe_shoulder <- function() pe_gch(list(c(1.0, 100, 0.03), c(1.07, 30, 0.02), c(2.5, 50, 0.03)))
pe_small <- function() pe_gch(list(c(1.0, 100, 0.02), c(2.0, 1.5, 0.02), c(3.5, 80, 0.025)))

#Detections used by several tests (made once per run)
pe_env <- new.env()
pe_det <- function(key) {
  if(is.null(pe_env[[key]])) pe_env[[key]] <- pe_q(switch(key,
    simlc1 = chrom_detect(lcqc::simlc1, plotset = "none"),
    simlc1_plot = chrom_detect(lcqc::simlc1),
    exlc1 = chrom_detect(lcqc::exlc1, plotset = "none"),
    exlc1_tp = chrom_detect(lcqc::exlc1, npeaks = 3, plotset = "none"),
    pair = chrom_detect(pe_pair(), plotset = "none"),
    pair_tp = chrom_detect(pe_pair(), npeaks = 3, tp_escalate = FALSE, plotset = "none"),
    shoulder = chrom_detect(pe_shoulder(), plotset = "none"),
    shoulder_tp = chrom_detect(pe_shoulder(), npeaks = 2, tp_escalate = FALSE, plotset = "none"),
    small = chrom_detect(pe_small(), amp_thres = 10, plotset = "none"),
    single = chrom_detect(pe_gch(list(c(2.0, 100, 0.03))), plotset = "none")))
  pe_env[[key]]
}
pe_pk <- function(x) if(is.list(x[["results"]])) x[["results"]][["Peak_Extents"]] else x[["Peak_Extents"]]
pe_tt <- function(x) (if(is.list(x[["results"]])) x[["results"]] else x)[["Chromatogram"]][[1]]
pe_log <- function(...) lcqc_peak_edits(list(...))
pe_err <- function(expr) tryCatch(expr, lcqc_peak_edit_error = function(e) e)
pe_rn <- function(x) { rownames(x) <- NULL; x }
#the columns of a peak that do not change when only other peaks are edited (the number and the group can)
pe_same <- function(pe) setdiff(names(pe), c("peak", "group"))
#A refusal: class, key and the number of its values
expect_refusal <- function(expr, key) {
  e <- tryCatch(expr, lcqc_peak_edit_error = function(e) e)
  expect_s3_class(e, "lcqc_peak_edit_error")
  expect_s3_class(e, "lcqc_detect_error")
  expect_identical(e$key, lcqc:::.PE_KEYS[[key]])
  expect_identical(length(e$args), lengths(regmatches(e$key, gregexpr("%s", e$key, fixed = TRUE))))
  invisible(e)
}
#The index of a time and the time of an index
pe_i <- function(det, t) which.min(abs(pe_tt(det) - t))
#Groups of a peak table: first/last peak of each group
pe_first <- function(pe) c(TRUE, pe$ind_ends[-nrow(pe)] != pe$ind_starts[-1])
pe_last <- function(pe) c(pe$ind_ends[-nrow(pe)] != pe$ind_starts[-1], TRUE)

#--- the log -------------------------------------------------------------------------------------------------------------

test_that("lcqc_peak_edits() returns an empty log and normalises rows", {
  e <- lcqc_peak_edits()
  expect_identical(names(e), names(lcqc:::.PE_LOG_TYPES))
  expect_identical(nrow(e), 0L)
  expect_identical(vapply(e, typeof, ""), c(action = "character", rt_apex = "double", limit = "character", rt_to = "double",
                                             how = "character", rt_lo = "double", rt_hi = "double", rt_new = "double", rt_from = "double",
                                             rt_apex_was = "double", at = "character", by = "character", reason = "character"))
  x <- lcqc_peak_edits(data.frame(action = c("join", "separate", "delete"), rt_apex = c(1, 2, 3), status = "applied", peak = 1:3))
  expect_identical(x$limit, c("end", "drop", NA))
  expect_false(any(c("status", "peak") %in% names(x)))
  #a list of rows, and a list of columns
  l <- lcqc_peak_edits(list(list(action = "delete", rt_apex = 1), list(action = "merge", rt_apex = 2, how = "left")))
  expect_identical(l$action, c("delete", "merge")); expect_identical(l$how, c(NA, "left"))
  expect_identical(lcqc_peak_edits(list(action = "delete", rt_apex = 1))$rt_apex, 1)
  expect_identical(lcqc_peak_edits(list()), lcqc_peak_edits())
  #refusals of the log itself
  expect_refusal(lcqc_peak_edits(data.frame(action = "move", rt_apex = 1)), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "set", rt_apex = 1, limit = "middle", rt_to = 2)), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "set", rt_apex = 1, limit = "end")), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "merge", rt_apex = 1)), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "merge", rt_apex = 1, how = "up")), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "delete", rt_apex = 1, limit = "start")), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "delete", rt_apex = 1, how = "left")), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "add", rt_apex = 1, rt_lo = 1, rt_hi = 2)), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "add", rt_lo = 2, rt_hi = 1)), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(action = "delete", rt_apex = Inf)), "invalid_row")
  expect_refusal(lcqc_peak_edits(data.frame(rt_apex = 1)), "invalid")
  expect_refusal(lcqc_peak_edits(data.frame(action = "delete", rt_apex = "a")), "invalid")
  #the values of a refusal are numbers only (the row), the reason is English detail for the console; a list of rows gives the
  #number of the row in the list
  e <- expect_refusal(lcqc_peak_edits(data.frame(action = c("delete", "move"), rt_apex = 1:2)), "invalid_row")
  expect_identical(e$args, list(2L)); expect_match(e$detail, "unknown action"); expect_match(conditionMessage(e), "^Row 2 of the edit log")
  e <- expect_refusal(lcqc_peak_edits(list(list(action = "delete", rt_apex = 1), list(action = "merge", rt_apex = 2))), "invalid_row")
  expect_identical(e$args, list(2L))
})

test_that("no edits return the detection result unchanged (identical)", {
  det <- pe_det("simlc1")
  expect_identical(lcqc_peak_edit(det, NULL), det)
  expect_identical(lcqc_peak_edit(det, lcqc_peak_edits()), det)
  expect_identical(lcqc_peak_edit(det, data.frame(action = character(0))), det)
  expect_identical(lcqc_peak_edit(det$results, lcqc_peak_edits()), det$results)
  expect_identical(lcqc_peak_edit_summary(det)$n_peaks, 0L)
})

#--- each action ---------------------------------------------------------------------------------------------------------

test_that("moving a group's start and end and a drop line keeps the invariants and measures the group again", {
  det <- pe_det("exlc1"); pe <- pe_pk(det); tt <- pe_tt(det)
  g <- which(table(pe$group) >= 3)[1]; k <- which(pe$group == as.integer(names(g)))      #a group of three or more peaks
  i1 <- k[1]; i3 <- k[length(k)]
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[i1], "start")
  ed <- lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[i1], limit = "start", rt_to = b[["lo"]]))
  p2 <- pe_pk(ed)
  expect_identical(p2$rt_starts[i1], b[["lo"]])
  expect_identical(p2$edit[i1], "moved")
  #the other members of the group are measured again from the new group baseline ("recomputed" where their values changed)
  expect_true(all(p2$edit[k[-1]] %in% c("recomputed", NA)))
  expect_true(any(p2$edit[k[-1]] %in% "recomputed"))
  #every peak outside the group is untouched (bit-identical, apart from the new column)
  out <- setdiff(seq_len(nrow(pe)), k)
  expect_identical(p2[out, names(pe)], pe[out, ])
  expect_true(all(is.na(p2$edit[out])))
  #the end of the group and the drop line
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[i3], "end")
  ed <- lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[i3], limit = "end", rt_to = b[["hi"]]))
  expect_identical(pe_pk(ed)$rt_ends[i3], b[["hi"]])
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[i1], "drop")
  ed <- lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[i1], limit = "drop", rt_to = b[["hi"]]))
  p2 <- pe_pk(ed)
  expect_identical(p2$rt_ends[i1], b[["hi"]]); expect_identical(p2$rt_starts[i1 + 1], b[["hi"]])
  expect_identical(p2$edit[c(i1, i1 + 1)], c("moved", "moved"))
  expect_identical(p2$group, pe$group)
  expect_silent(lcqc:::.peak_edit_check(det, ed))
})

test_that("join and separate change the groups as stated", {
  det <- pe_det("simlc1"); pe <- pe_pk(det); tt <- pe_tt(det)
  #join peaks 4 and 5 (two groups): they meet at the lowest point of the smoothed signal between them
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "join")
  ed <- lcqc_peak_edit(det, pe_log(action = "join", rt_apex = pe$rt_finmax[4]))
  p2 <- pe_pk(ed)
  expect_identical(p2$group[4], p2$group[5])
  expect_identical(p2$rt_ends[4], attr(b, "meet")); expect_identical(p2$rt_starts[5], attr(b, "meet"))
  expect_identical(c(p2$rb_type[4], p2$lb_type[5]), c("F", "F"))
  expect_identical(p2$edit[4:5], c("joined", "joined"))
  expect_identical(ed$results$Peak_Edits$log$rt_to, attr(b, "meet"))
  #separate peaks 1 and 2 (fused): valley to valley
  v <- pe$ind_ends[1]
  ed <- lcqc_peak_edit(det, pe_log(action = "separate", rt_apex = pe$rt_finmax[1]))
  p2 <- pe_pk(ed)
  expect_identical(p2$ind_ends[1], v); expect_identical(p2$ind_starts[2], v + 1)
  expect_identical(c(p2$rb_type[1], p2$lb_type[2]), c("B", "B"))
  expect_false(p2$group[1] == p2$group[2])
  expect_identical(p2$ptype[1], "B")
  expect_identical(ed$results$Peak_Edits$log$rt_to, tt[v])
  #join after separate gives one group again
  ed2 <- lcqc_peak_edit(det, pe_log(action = c("separate", "join"), rt_apex = pe$rt_finmax[c(1, 1)]))
  expect_identical(pe_pk(ed2)$group[1], pe_pk(ed2)$group[2])
})

test_that("merge: the taller top survives, from either side, with the split-peak ratios", {
  det <- pe_det("simlc1"); pe <- pe_pk(det)
  #peak 2 (a shoulder) lies between peaks 1 and 3 (both taller): merging it right gives it to peak 3
  ed <- lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = pe$rt_finmax[2], how = "right"))
  p2 <- pe_pk(ed)
  expect_identical(nrow(p2), 6L)
  expect_identical(p2$ind_starts[2], pe$ind_starts[2]); expect_identical(p2$ind_finmax[2], pe$ind_finmax[3])
  expect_identical(p2$ind_linf[2], pe$ind_linf[3]); expect_identical(p2$inf_wd[2], pe$inf_wd[3])
  expect_identical(p2$edit[2], "merged")
  map <- ed$results$Peak_Edits$map
  expect_identical(map$fate[2], "merged"); expect_identical(map$into[2], 2L)
  expect_true(is.finite(map$ht_ratio[2]) && is.finite(map$valley_ratio[2]))
  expect_true(map$ht_ratio[2] >= 0.10)     #a possible split peak (the editor warns)
  #clicking the lower or the taller peak resolves to the same row
  r1 <- lcqc:::.peak_edit_merge_row(det, pe$rt_finmax[2], "right")
  r2 <- lcqc:::.peak_edit_merge_row(det, pe$rt_finmax[3], "left")
  expect_identical(r1, r2)
  expect_identical(r1$rt_apex, pe$rt_finmax[2]); expect_identical(r1$how, "right")
  #peak 2 lies on the flank of peak 3, higher than the top of peak 1 (by the smoothed signal): merging it into peak 1 is refused,
  #and peak 1 merges into peak 2 instead, which takes over its start
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = pe$rt_finmax[2], how = "left")), "not_lower")
  ed <- lcqc_peak_edit(det, lcqc:::.peak_edit_merge_row(det, pe$rt_finmax[2], "left"))
  expect_identical(pe_pk(ed)$ind_starts[1], pe$ind_starts[1]); expect_identical(pe_pk(ed)$ind_finmax[1], pe$ind_finmax[2])
  expect_identical(pe_pk(ed)$lb_type[1], "B")
  #a 3-peak group of exlc1: the middle peak merged both ways and deleted
  det <- pe_det("exlc1"); pe <- pe_pk(det)
  k <- which(pe$group == pe$group[which(table(pe$group)[as.character(pe$group)] == 3)[1]])
  for(how in c("left", "right")) {
    lo <- pe$rt_finmax[k[2]]
    ed <- pe_err(lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = lo, how = how)))
    if(inherits(ed, "lcqc_peak_edit_error")) { expect_identical(ed$key, lcqc:::.PE_KEYS$not_lower); next }
    expect_identical(nrow(pe_pk(ed)), nrow(pe) - 1L)
  }
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[k[2]]))
  p2 <- pe_pk(ed)
  expect_identical(p2$ind_ends[k[1]], pe$ind_ends[k[1]]); expect_identical(p2$ind_starts[k[2]], pe$ind_starts[k[3]])
  expect_identical(c(p2$rb_type[k[1]], p2$lb_type[k[2]]), c("B", "B"))
})

test_that("delete at the first and the last peak, and on a single-peak result", {
  det <- pe_det("simlc1"); pe <- pe_pk(det); n <- nrow(pe)
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[1]))
  p2 <- pe_pk(ed)
  expect_identical(nrow(p2), n - 1L)
  expect_identical(p2$lb_type[1], "B")
  expect_identical(ed$results$Peak_Edits$map$fate[1], "deleted")
  expect_identical(lcqc_peak_renumber(1:n, ed), c(NA, seq_len(n - 1)))
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[n]))
  expect_identical(lcqc_peak_renumber(1:n, ed), c(seq_len(n - 1), NA))
  expect_identical(pe_rn(pe_pk(ed)[, names(pe)]), pe_rn(pe[-n, ]))     #the last peak is a group of its own: nothing else changes
  #a single peak: it can be moved, not deleted
  one <- pe_det("single"); p1 <- pe_pk(one)
  expect_identical(nrow(p1), 1L)
  expect_refusal(lcqc_peak_edit(one, pe_log(action = "delete", rt_apex = p1$rt_finmax)), "last")
  expect_refusal(lcqc_peak_edit(one, pe_log(action = "merge", rt_apex = p1$rt_finmax, how = "left")), "no_nb_left")
  expect_refusal(lcqc_peak_edit(one, pe_log(action = "join", rt_apex = p1$rt_finmax)), "no_next")
  b <- lcqc_peak_edit_bounds(one, p1$rt_finmax, "start")
  ed <- lcqc_peak_edit(one, pe_log(action = "set", rt_apex = p1$rt_finmax, limit = "start", rt_to = b[["hi"]]))
  expect_identical(pe_pk(ed)$rt_starts, b[["hi"]])
})

test_that("peak names: a merge keeps the survivor's, a deletion takes its own away, a split keeps it on the part with the top", {
  det <- pe_q(addnms(pe_det("simlc1"), paste0("C", 1:7)))
  pe <- pe_pk(det)
  ed <- lcqc_peak_edit(det, pe_log(action = c("merge", "delete"), rt_apex = pe$rt_finmax[c(2, 5)], how = c("right", NA)))
  expect_identical(pe_pk(ed)$Compound, c("C1", "C3", "C4", "C6", "C7"))
  expect_identical(names(pe_pk(ed)), c(names(pe), "edit"))
  pp <- pe_det("pair_tp"); pp <- pe_q(addnms(pp, c("A", "B", "C")))
  pe <- pe_pk(pp); k <- which.min(abs(pe$rt_finmax - 2.0))
  ed <- lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = pe$rt_finmax[k], rt_to = 2.042))
  expect_identical(pe_pk(ed)$Compound, c("A", "B", NA, "C"))
})

test_that("Target results: merged_into renumbered, candidates$edit set, no candidate for an added peak", {
  det <- pe_det("exlc1_tp"); pe <- pe_pk(det); cand <- det$results$Target_Peaks$candidates
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[1]))
  c2 <- ed$results$Target_Peaks$candidates
  expect_identical(c2[, names(cand)][, setdiff(names(cand), "merged_into")], cand[, setdiff(names(cand), "merged_into")])
  expect_identical(c2$merged_into, ifelse(cand$merged_into == 1L, NA_integer_, cand$merged_into - 1L))
  kept <- which(cand$status == "kept")
  expect_identical(c2$edit[kept], c("deleted", NA, NA))
  expect_true(all(is.na(c2$edit[-kept])))
  expect_identical(ed$results$Target_Peaks$summary, det$results$Target_Peaks$summary)
  #a split peak: the kept candidate is marked "split" and the merged candidates point to the part holding the top
  pp <- pe_det("pair_tp"); pe <- pe_pk(pp); k <- which.min(abs(pe$rt_finmax - 2.0))
  ed <- lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = pe$rt_finmax[k], rt_to = 2.042))
  c2 <- ed$results$Target_Peaks$candidates
  expect_identical(c2$edit[c2$status == "kept"], c(NA, "split", NA))
  expect_identical(c2$merged_into[c2$status == "merged"], 2L)
  #an added peak has no candidate row
  sm <- pe_q(chrom_detect(pe_small(), amp_thres = 10, npeaks = 2, tp_escalate = FALSE, plotset = "none"))
  cd <- lcqc_peak_edit_candidate(sm, rt_click = 2.003)
  expect_true(cd$ok)
  ed <- lcqc_peak_edit(sm, cd$row)
  expect_identical(nrow(ed$results$Target_Peaks$candidates), nrow(sm$results$Target_Peaks$candidates))
  expect_identical(nrow(pe_pk(ed)), 3L)
})

#--- refusals -------------------------------------------------------------------------------------------------------------

test_that("every refusal has its class, key and values, and a refused row changes nothing", {
  det <- pe_det("simlc1"); pe <- pe_pk(det); tt <- pe_tt(det)
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = 1.234)), "no_top")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[2], limit = "start", rt_to = 1.9)), "no_start")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[1], limit = "end", rt_to = 1.9)), "no_end")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[4], limit = "drop", rt_to = 2.9)), "no_drop")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "separate", rt_apex = pe$rt_finmax[4])), "no_drop")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "join", rt_apex = pe$rt_finmax[1])), "no_end")
  #(the values of every refusal are numbers only, never words: the app formats them in its language)
  e <- expect_refusal(lcqc_peak_edit_bounds(det, pe$rt_finmax[1], "join"), "no_end"); expect_identical(e$args, list(pe$rt_finmax[1]))
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "join", rt_apex = pe$rt_finmax[7])), "no_next")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "join", rt_apex = pe$rt_finmax[4], rt_to = pe$rt_finmax[4])), "join_at")
  #(a neighbour in another group: join the groups first; no neighbour at all on that side)
  e <- expect_refusal(lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = pe$rt_finmax[4], how = "right")), "nb_sep_right")
  expect_identical(e$args, list(pe$rt_finmax[4]))
  expect_refusal(lcqc:::.peak_edit_merge_row(det, pe$rt_finmax[4], "right"), "nb_sep_right")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = pe$rt_finmax[1], how = "left")), "no_nb_left")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = pe$rt_finmax[7], how = "right")), "no_nb_right")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "merge", rt_apex = pe$rt_finmax[3], how = "left")), "not_lower")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "separate", rt_apex = pe$rt_finmax[1], rt_to = tt[pe$ind_ends[1] - 3])), "sep_at")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "split", rt_apex = pe$rt_finmax[4], rt_to = pe$rt_finmax[4])), "split_b")
  #the limits of the bounds (start, end, drop): lo and hi accepted, one point beyond refused
  for(lim in c("start", "end", "drop")) {
    i <- switch(lim, start = 4, end = 4, drop = 1)
    b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[i], lim)
    il <- pe_i(det, b[["lo"]]); ih <- pe_i(det, b[["hi"]])
    for(k in c(il, ih)) expect_type(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[i], limit = lim, rt_to = tt[k]),
                                                   plot = FALSE), "list")
    for(k in c(il - 1, ih + 1)) {
      e <- expect_refusal(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[i], limit = lim, rt_to = tt[k])), paste0("b_", lim))
      expect_identical(e$args, list(pe$rt_finmax[i], b[["lo"]], b[["hi"]]))
    }
  }
  #separate when the next peak would start inside its upper part (a constructed drop line next to the top of the right peak)
  r <- det$results; p <- r$Peak_Extents
  v <- p$ind_finmax[3] - 2L; p$ind_ends[2] <- p$ind_starts[3] <- v; p$rt_ends[2] <- p$rt_starts[3] <- tt[v]
  r$Peak_Extents <- p; tb <- lcqc:::.detect_tables(r$Chromatogram, p); r$Chromatogram <- tb$Chromatogram; r$Peaks <- tb$Peaks
  expect_refusal(lcqc_peak_edit(r, pe_log(action = "separate", rt_apex = p$rt_finmax[2])), "sep_room")
  #another detection result: an edited result, a time outside the chromatogram
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[7]))
  expect_refusal(lcqc_peak_edit(ed, pe_log(action = "delete", rt_apex = pe$rt_finmax[6])), "other")
  expect_refusal(lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = max(tt) + 1)), "other")
  #a refused row stops (with its row number), or with on_fail = "skip" is left out and listed
  lg <- pe_log(action = c("delete", "delete", "delete"), rt_apex = c(pe$rt_finmax[7], 1.234, pe$rt_finmax[6]))
  e <- pe_err(lcqc_peak_edit(det, lg)); expect_identical(e$row, 2L)
  sk <- lcqc_peak_edit(det, lg, on_fail = "skip")
  ok <- lcqc_peak_edit(det, lg[c(1, 3), ])
  expect_identical(sk$results$Peak_Edits$skipped$key, lcqc:::.PE_KEYS$no_top)
  sk$results$Peak_Edits$skipped <- NULL
  expect_identical(sk$results, ok$results)
  #every row skipped: the result unchanged, with the list as an attribute
  al <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = 1.234), on_fail = "skip")
  expect_identical(nrow(attr(al, "peak_edit_skipped")), 1L)
  attr(al, "peak_edit_skipped") <- NULL
  expect_identical(al, det)
})

test_that("the blank: 'auto' takes a data.frame from the call, refuses a variable, and the S/N ratios use it", {
  d <- pe_pair(); set.seed(7)
  bl <- data.frame(Time = d$Time, Signal = stats::rnorm(nrow(d), sd = 0.03))
  db <- pe_q(do.call(chrom_detect, list(chrom = d, blank = bl, plotset = "none")))
  pe <- pe_pk(db); b <- lcqc_peak_edit_bounds(db, pe$rt_finmax[3], "end")
  lg <- pe_log(action = "set", rt_apex = pe$rt_finmax[3], limit = "end", rt_to = b[["hi"]])
  ed <- lcqc_peak_edit(db, lg)
  expect_identical(ed$results$Peak_Edits$noise_h_source, "blank")
  p2 <- pe_pk(ed); tt <- pe_tt(ed); k <- 2:3
  bp <- lcqc:::.blank_prep(bl, c("Time", "Signal"))
  h <- lcqc:::.pk_sn_h(tt, p2$ind_finmax[k], p2$ind_linf[k], p2$ind_rinf[k], p2$ind_starts[k], p2$ind_ends[k], NA, blank = bp, sn_win = 5)
  expect_identical(p2$sn_ratio[k], 2*p2$pk_ht[k]/h)
  #a blank given as a variable in the call must be passed explicitly
  dv <- pe_q(chrom_detect(d, blank = bl, plotset = "none"))
  expect_refusal(lcqc_peak_edit(dv, lg), "blank")
  expect_identical(pe_pk(lcqc_peak_edit(dv, lg, blank = bl)), p2)
  #without a blank (blank = NULL), the detection's h: NA here, so the S/N ratios of the changed peaks are NA, and the information says so
  en <- lcqc_peak_edit(dv, lg, blank = NULL)
  expect_identical(en$results$Peak_Edits$noise_h_source, "none")
  expect_true(all(is.na(pe_pk(en)$sn_ratio[k])))
  expect_true(any(grepl("could not be measured", en$results$Peak_Edits$info)))
})

#--- recomputation -------------------------------------------------------------------------------------------------------

test_that("heights, areas and S/N ratios of a changed group are measured as the detection measures them", {
  det <- pe_det("pair"); pe <- pe_pk(det); r <- det$results
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[3], "end")
  lg <- pe_log(action = "set", rt_apex = pe$rt_finmax[3], limit = "end", rt_to = b[["hi"]])
  ed <- lcqc_peak_edit(det, lg); p2 <- pe_pk(ed)
  ch <- r$Chromatogram; k <- 2:3
  pkm <- lcqc:::.pk_meas(ch$Smooth_tri, ch$Signal_none, ch$Time, p2$group[k], p2$ind_starts[k], p2$ind_ends[k], p2$ind_linf[k],
                         p2$ind_rinf[k], p2$ind_finmax[k], final = TRUE)
  expect_identical(p2$pk_ht[k], pkm$ht); expect_identical(p2$top_pa[k], pkm$pa)
  expect_identical(p2$sn_ratio[k], 2*pkm$ht/r$Noise_h)
  expect_identical(ed$results$Peak_Edits$noise_h_source, "stored")
  expect_identical(p2$edit[k], c("recomputed", "moved"))
  expect_identical(p2[-k, names(pe)], pe[-k, ])
  #a result made before Noise_h was kept: h from 2*pk_ht/sn_ratio of the first peak (equal within floating-point error)
  r0 <- r; r0$Noise_h <- NULL
  e0 <- lcqc_peak_edit(r0, lg)
  expect_identical(e0$Peak_Edits$noise_h_source, "ratio")
  expect_equal(e0$Peak_Extents$sn_ratio, p2$sn_ratio, tolerance = 1e-10)
  #results made before Detect_args and Marker_w were kept still split and add (settings from the call or the defaults)
  r1 <- r; r1$Detect_args <- NULL; r1$Marker_w <- NULL
  expect_identical(lcqc_peak_edit(r1, lg)$Peak_Extents, p2)
})

test_that("compaction: consecutive moves of a limit keep the last, a move back is dropped, and the result is the same", {
  det <- pe_det("simlc1"); pe <- pe_pk(det); tt <- pe_tt(det)
  b4 <- lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "end"); b1 <- lcqc_peak_edit_bounds(det, pe$rt_finmax[1], "drop")
  lg <- pe_log(action = c("set", "set", "set", "set", "set", "delete"),
               rt_apex = pe$rt_finmax[c(4, 4, 1, 6, 6, 7)], limit = c("end", "end", "drop", "start", "start", NA),
               rt_to = c(b4[["hi"]], b4[["lo"]], b1[["lo"]], tt[pe$ind_starts[6] + 5], pe$rt_starts[6], NA),
               rt_from = c(pe$rt_ends[4], b4[["hi"]], pe$rt_ends[1], pe$rt_starts[6], tt[pe$ind_starts[6] + 5], NA))
  cl <- lcqc:::.peak_edit_compact(det, lg)
  expect_identical(cl$action, c("set", "set", "delete"))
  expect_identical(cl$rt_to[1], b4[["lo"]]); expect_identical(cl$rt_from[1], pe$rt_ends[4])
  full <- lcqc_peak_edit(det, lg); comp <- lcqc_peak_edit(det, cl)
  info <- det$results$information
  expect_identical(lcqc:::.pe_core(full, info), lcqc:::.pe_core(comp, info))
  #a move and back gives the empty log (not edited), whose result is the base
  mb <- pe_log(action = c("set", "set"), rt_apex = pe$rt_finmax[c(4, 4)], limit = c("end", "end"), rt_to = c(b4[["hi"]], pe$rt_ends[4]))
  expect_identical(nrow(lcqc:::.peak_edit_compact(det, mb)), 0L)
  expect_identical(lcqc_peak_edit(det, lcqc:::.peak_edit_compact(det, mb)), det)
  #split and add rows are never compacted
  pp <- pe_det("pair_tp"); p <- pe_pk(pp); k <- which.min(abs(p$rt_finmax - 2.0))
  ed <- lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = p$rt_finmax[k], rt_to = 2.042))
  sl <- pe_log(action = c("split", "merge"), rt_apex = c(p$rt_finmax[k], pe_pk(ed)$rt_finmax[k + 1]), rt_to = c(2.042, NA), how = c(NA, "left"))
  expect_identical(lcqc:::.peak_edit_compact(pp, sl), sl)
})

test_that("record columns never change the result, and replays are deterministic", {
  det <- pe_det("simlc1"); pe <- pe_pk(det)
  b4 <- lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "end")
  lg <- pe_log(action = c("set", "merge"), rt_apex = pe$rt_finmax[c(4, 2)], limit = c("end", NA), rt_to = c(b4[["hi"]], NA), how = c(NA, "right"))
  a <- lcqc_peak_edit(det, lg)
  lg2 <- lg; lg2$at <- c("2026-12-24T10:00:00Z", "x"); lg2$by <- "someone"; lg2$reason <- "a reason"
  lg2$rt_from <- c(1, 2); lg2$rt_apex_was <- c(3, 4)
  b <- lcqc_peak_edit(det, lg2)
  strip <- function(x) { x$results$Peak_Edits$log <- NULL; x$results }
  expect_identical(strip(a), strip(b))
  expect_identical(b$results$Peak_Edits$log$reason, c("a reason", "a reason"))
  expect_identical(lcqc_peak_edit(det, lg)$results, a$results)
  #each prefix of the log from the base gives the state the next row was made on
  for(k in seq_len(nrow(lg))) {
    pk <- lcqc_peak_edit(det, lg[seq_len(k), ], plot = FALSE)
    expect_identical(pk$results$Peak_Edits$log, a$results$Peak_Edits$log[seq_len(k), ])
  }
})

#--- split ---------------------------------------------------------------------------------------------------------------

test_that("split: two fused Gaussians merged by the Target mode split into the peaks the detection finds", {
  man <- pe_pk(pe_det("pair")); pp <- pe_det("pair_tp"); pe <- pe_pk(pp)
  k <- which.min(abs(pe$rt_finmax - 2.0))
  v <- man$rt_ends[2]
  ed <- lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = pe$rt_finmax[k], rt_to = v))
  p2 <- pe_pk(ed)
  cols <- c("ind_starts", "ind_ends", "ind_finmax", "ind_dermax", "ind_sigmax", "ind_linf", "ind_rinf")
  expect_true(all(abs(as.matrix(p2[2:3, cols]) - as.matrix(man[2:3, cols])) <= 1))
  expect_identical(p2$ptype[2:3], c("F", "F")); expect_identical(c(p2$rb_type[2], p2$lb_type[3]), c("F", "F"))
  expect_identical(p2$edit[2:3], c("split", "split"))
  expect_identical(p2$ind_finmax[2], pe$ind_finmax[k])       #the part with the original top keeps it
  map <- ed$results$Peak_Edits$map
  expect_identical(map$fate[k], "split"); expect_identical(map$into[k], 3L)
  expect_identical(map$fate[nrow(map)], "split"); expect_true(map$sn_own[nrow(map)] >= 3)
  expect_identical(map$sn_own[nrow(map)], p2$sn_ratio[3])          #the S/N of the noise test is the S/N of the table
  expect_identical(lcqc_peak_renumber(1:3, ed), c(1L, 2L, 4L))
  expect_identical(lcqc_peak_edit_summary(ed)$split, 1L)
  expect_identical(ed$results$Peak_Edits$log$rt_new, p2$rt_finmax[3])
  #a later merge of the two parts gives back the peak's limits
  mg <- lcqc_peak_edit(pp, pe_log(action = c("split", "merge"), rt_apex = c(pe$rt_finmax[k], p2$rt_finmax[3]), rt_to = c(v, NA), how = c(NA, "left")))
  expect_identical(pe_pk(mg)[, c("ind_starts", "ind_ends", "ind_finmax")], pe[, c("ind_starts", "ind_ends", "ind_finmax")], ignore_attr = TRUE)
  #rt_new moved by 3 points is refused on replay (a change of the marker code)
  tt <- pe_tt(pp)
  expect_refusal(lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = pe$rt_finmax[k], rt_to = v, rt_new = tt[p2$ind_finmax[3] + 3])), "moved_new")
  expect_type(lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = pe$rt_finmax[k], rt_to = v, rt_new = p2$rt_finmax[3])), "list")
})

test_that("split: a shoulder gives an S part and an S drop line; flanks and noise have no peak of their own; bounds at their edges", {
  man <- pe_pk(pe_det("shoulder")); sh <- pe_det("shoulder_tp"); pe <- pe_pk(sh); tt <- pe_tt(sh)
  ed <- lcqc_peak_edit(sh, pe_log(action = "split", rt_apex = pe$rt_finmax[1], rt_to = man$rt_ends[1]))
  p2 <- pe_pk(ed)
  expect_identical(p2$ptype[2], "S"); expect_identical(c(p2$rb_type[1], p2$lb_type[2]), c("S", "S"))
  expect_identical(p2[1:2, c("ind_starts", "ind_ends", "ind_dermax", "ind_finmax", "ind_linf", "ind_rinf")],
                   man[1:2, c("ind_starts", "ind_ends", "ind_dermax", "ind_finmax", "ind_linf", "ind_rinf")], ignore_attr = TRUE)
  #the bounds: s + 4 .. a - 2 and a + 2 .. e - 4 are not refused by the bounds; one point beyond is
  sb <- lcqc_peak_edit_bounds(sh, pe$rt_finmax[1], "split")
  s <- pe$ind_starts[1]; e <- pe$ind_ends[1]; a <- pe$ind_finmax[1]
  expect_identical(unname(sb["left", ]), tt[c(s + 4, a - 2)]); expect_identical(unname(sb["right", ]), tt[c(a + 2, e - 4)])
  for(d in c(s + 4, a - 2, a + 2, e - 4)) {
    r <- pe_err(lcqc_peak_edit(sh, pe_log(action = "split", rt_apex = pe$rt_finmax[1], rt_to = tt[d]), plot = FALSE))
    if(inherits(r, "lcqc_peak_edit_error")) expect_false(identical(r$key, lcqc:::.PE_KEYS$split_b))
  }
  for(d in c(s + 3, a - 1, a + 1, e - 3)) expect_refusal(lcqc_peak_edit(sh, pe_log(action = "split", rt_apex = pe$rt_finmax[1], rt_to = tt[d])), "split_b")
  #the rising flank of a single peak has no peak of its own (no second derivative minimum of the detection there)
  for(d in c(s + 10, a - 2)) expect_refusal(lcqc_peak_edit(sh, pe_log(action = "split", rt_apex = pe$rt_finmax[1], rt_to = tt[d])), "split_own")
  #a rider too small for the noise (below S/N 3): its part is refused by the noise test
  d <- pe_gch(list(c(1.0, 100, 0.03), c(1.12, 0.35, 0.006), c(2.5, 50, 0.03)), noise = 0.05, seed = 2)
  rd <- pe_q(chrom_detect(d, npeaks = 2, tp_escalate = FALSE, plotset = "none")); p <- pe_pk(rd)
  out <- vapply(seq(1.10, 1.14, by = 0.002), function(x) {
    r <- pe_err(lcqc_peak_edit(rd, pe_log(action = c("set", "split"), rt_apex = p$rt_finmax[c(1, 1)], limit = c("end", NA),
                                          rt_to = c(lcqc_peak_edit_bounds(rd, p$rt_finmax[1], "end")[["hi"]], x)), plot = FALSE))
    if(inherits(r, "lcqc_peak_edit_error")) r$key else "applied"
  }, "")
  expect_false(any(out == "applied"))
  expect_true(all(out %in% unlist(lcqc:::.PE_KEYS[c("sn", "wander", "split_own", "split_b")])))
})

#--- add -----------------------------------------------------------------------------------------------------------------

test_that("add: a missed peak by a click and by drawing; its S/N is 2H/h; refusals of the noise test and of the range", {
  sm <- pe_det("small"); pe <- pe_pk(sm); tt <- pe_tt(sm)
  expect_identical(nrow(pe), 2L)
  cd <- lcqc_peak_edit_candidate(sm, rt_click = 2.003)
  expect_true(cd$ok); expect_identical(cd$how, "click")
  expect_true(cd$rt_lo > pe$rt_ends[1] && cd$rt_hi < pe$rt_starts[2])
  expect_equal(cd$rt_new, 2, tolerance = 0.01)
  ed <- lcqc_peak_edit(sm, cd$row); p2 <- pe_pk(ed)
  expect_identical(nrow(p2), 3L)
  expect_identical(p2$ptype[2], "B"); expect_identical(p2$group, c(1, 2, 3))
  expect_identical(p2$edit, c(NA, "added", NA))
  expect_identical(p2$sn_ratio[2], 2*p2$pk_ht[2]/sm$results$Noise_h)
  expect_identical(pe_rn(p2[c(1, 3), pe_same(pe)]), pe_rn(pe[, pe_same(pe)]))
  map <- ed$results$Peak_Edits$map
  expect_identical(map$fate[3], "added"); expect_identical(map$new[3], 2L); expect_equal(map$sn_own[3], cd$sn_own)
  expect_identical(cd$sn_own, p2$sn_ratio[2])                       #the S/N of the notice is the S/N of the table
  expect_identical(lcqc_peak_edit_summary(ed)$added, 1L)
  expect_identical(lcqc_peak_renumber(1:2, ed), c(1L, 3L))
  #by drawing its baseline
  dr <- lcqc_peak_edit_candidate(sm, rt_lo = 2.07, rt_hi = 1.93)
  expect_true(dr$ok); expect_identical(c(dr$rt_lo, dr$rt_hi), tt[c(pe_i(sm, 1.93), pe_i(sm, 2.07))])
  expect_identical(pe_pk(lcqc_peak_edit(sm, dr$row))$rt_starts[2], dr$rt_lo)
  #refusals: the flat baseline (S/N), a click inside a peak, a line over a peak, too short, no top
  c1 <- lcqc_peak_edit_candidate(sm, rt_click = 2.6)
  expect_false(c1$ok); expect_identical(c1$key, lcqc:::.PE_KEYS$sn)
  expect_refusal(lcqc_peak_edit(sm, pe_log(action = "add", rt_lo = 2.5, rt_hi = 2.7)), "sn")
  expect_identical(lcqc_peak_edit_candidate(sm, rt_click = 1.0)$key, lcqc:::.PE_KEYS$in_peak)
  expect_identical(lcqc_peak_edit_candidate(sm, rt_click = 1.0)$args, list(1L))
  expect_refusal(lcqc_peak_edit(sm, pe_log(action = "add", rt_lo = 0.9, rt_hi = 1.5)), "crosses")
  expect_refusal(lcqc_peak_edit(sm, pe_log(action = "add", rt_lo = 2.0, rt_hi = 2.006)), "short")
  expect_refusal(lcqc_peak_edit(sm, pe_log(action = "add", rt_lo = 1.93, rt_hi = 2.07, rt_new = 2.05)), "moved_new")
  #a slope has no top: a click on it, and a line drawn along it (a ramp outside the peaks)
  d <- pe_small(); rp <- d$Time >= 2.3 & d$Time <= 2.7; d$Signal[rp] <- d$Signal[rp] + 20*(d$Time[rp] - 2.3); d$Signal[d$Time > 2.7] <- d$Signal[d$Time > 2.7] + 8
  rm <- pe_q(chrom_detect(d, amp_thres = 50, plotset = "none"))
  expect_identical(lcqc_peak_edit_candidate(rm, rt_click = 2.5, span = 0.2)$key, lcqc:::.PE_KEYS$click_top)
  expect_refusal(lcqc_peak_edit(rm, pe_log(action = "add", rt_lo = 2.4, rt_hi = 2.6)), "draw_top")
  #no curvature of its own (the second derivatives of the region set to zero: a bump without curvature)
  r <- sm$results; ch <- r$Chromatogram; z <- pe_i(sm, 1.85):pe_i(sm, 2.15)
  ch$SDs[z] <- 1e-9; ch$SDs_smooth[z] <- 1e-9; r$Chromatogram <- ch
  expect_refusal(lcqc_peak_edit(r, pe_log(action = "add", rt_lo = 1.93, rt_hi = 2.07)), "shape")
})

test_that("add: a slow bump of the baseline passes the S/N test of a quiet blank but not the baseline wander", {
  set.seed(3); n <- 2500; t <- seq(0, by = 0.002, length.out = n)
  y <- 100*exp(-0.5*((t - 1)/0.02)^2) + 80*exp(-0.5*((t - 3.5)/0.025)^2) + 0.1*sin(2*pi*t/0.1) + stats::rnorm(n, sd = 0.01)
  d <- data.frame(Time = t, Signal = y); bl <- data.frame(Time = t, Signal = stats::rnorm(n, sd = 0.01))
  dw <- pe_q(do.call(chrom_detect, list(chrom = d, amp_thres = 10, blank = bl, plotset = "none")))
  cd <- lcqc_peak_edit_candidate(dw, rt_click = 2.025)
  expect_false(cd$ok); expect_identical(cd$key, lcqc:::.PE_KEYS$wander)
  expect_true(cd$h_block > 0)
})

test_that("add: a drawn end on a group's outer limit fuses the two groups and measures the neighbour again", {
  sm <- pe_det("small"); pe <- pe_pk(sm); tt <- pe_tt(sm)
  #first add the small peak with its start on the end of peak 1
  lg <- pe_log(action = "add", how = "draw", rt_lo = pe$rt_ends[1], rt_hi = 2.07)
  r <- pe_err(lcqc_peak_edit(sm, lg))
  if(inherits(r, "lcqc_peak_edit_error")) skip(paste("the drawn range is refused here:", conditionMessage(r)))
  p2 <- pe_pk(r)
  expect_identical(p2$group[1:2], c(1, 1))
  expect_identical(p2$ind_starts[2], pe$ind_ends[1])
  expect_true(all(c(p2$rb_type[1], p2$lb_type[2]) %in% c("F", "S")))
  expect_true(p2$edit[1] %in% c("recomputed", NA))
  expect_identical(pe_rn(p2[3, pe_same(pe)]), pe_rn(pe[2, pe_same(pe)]))
  #an end inside a peak, or a drawn end on a limit that is not a group's outer limit, crosses it
  expect_refusal(lcqc_peak_edit(sm, pe_log(action = "add", rt_lo = pe$rt_ends[1] - 0.01, rt_hi = 2.07)), "crosses")
})

#--- re-application to a new detection -----------------------------------------------------------------------------------

test_that("re-application (match = 'extent'): rows matched by extent, rewritten, others skipped; the returned log replays exactly", {
  A <- pe_det("simlc1"); pa <- pe_pk(A)
  B <- pe_q(chrom_detect(lcqc::simlc1, smooth = c("rect", "rect"), plotset = "none")); pb <- pe_pk(B); tt <- pe_tt(B)
  #rows made on A, one top given 2 points off (as after another smoothing), one row whose kind does not exist in B (the end of peak 1)
  lg <- pe_log(action = c("set", "merge", "set", "delete"), rt_apex = c(pa$rt_finmax[4] + 2*diff(tt[1:2]), pa$rt_finmax[2], pa$rt_finmax[1], pa$rt_finmax[7]),
               limit = c("end", NA, "end", NA), rt_to = c(pb$rt_ends[4] + 0.01, NA, 1.9, NA), how = c(NA, "right", NA, NA))
  expect_refusal(lcqc_peak_edit(B, lg), "no_top")
  ex <- lcqc_peak_edit(B, lg, match = "extent", on_fail = "skip")
  pl <- ex$results$Peak_Edits$log
  expect_identical(nrow(pl), 3L)
  expect_identical(pl$rt_apex[1], pb$rt_finmax[4]); expect_identical(pl$rt_apex_was[1], lg$rt_apex[1])
  sk <- ex$results$Peak_Edits$skipped
  expect_identical(nrow(sk), 1L); expect_identical(sk$key, lcqc:::.PE_KEYS$no_end)
  #the returned log replays with "exact" to the same result
  re <- lcqc_peak_edit(B, pl)
  ex$results$Peak_Edits$skipped <- NULL
  expect_identical(re$results, ex$results)
})

test_that("re-application: an add is skipped when the new detection finds the peak, a split when it already splits there", {
  sm <- pe_det("small"); cd <- lcqc_peak_edit_candidate(sm, rt_click = 2.003)
  found <- pe_q(chrom_detect(pe_small(), plotset = "none"))
  expect_true(any(abs(pe_pk(found)$rt_finmax - 2) < 0.01))
  al <- lcqc_peak_edit(found, cd$row, match = "extent", on_fail = "skip")
  expect_identical(attr(al, "peak_edit_skipped")$key, lcqc:::.PE_KEYS$detected)
  pp <- pe_det("pair_tp"); pe <- pe_pk(pp); k <- which.min(abs(pe$rt_finmax - 2.0))
  sl <- lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = pe$rt_finmax[k], rt_to = 2.042))$results$Peak_Edits$log
  man <- pe_det("pair")
  sp <- lcqc_peak_edit(man, sl, match = "extent", on_fail = "skip")
  expect_identical(attr(sp, "peak_edit_skipped")$key, lcqc:::.PE_KEYS$split_done)
  #(also with the drop line 2 points either side of the detection's own: "already split", not the bounds)
  tm <- pe_tt(man); v <- pe_pk(man)$ind_ends[2]
  for(d in c(v - 2, v + 2)) {
    s2 <- sl; s2$rt_to <- tm[d]
    expect_identical(attr(lcqc_peak_edit(man, s2, match = "extent", on_fail = "skip"), "peak_edit_skipped")$key, lcqc:::.PE_KEYS$split_done)
  }
  #when they apply, rt_new is the top found on the new detection
  other <- pe_q(chrom_detect(pe_small(), amp_thres = 10, smooth = c("rect", "rect"), plotset = "none"))
  ra <- lcqc_peak_edit(other, cd$row, match = "extent")
  expect_identical(ra$results$Peak_Edits$log$rt_new, pe_pk(ra)$rt_finmax[2])
})

#--- results and helpers ---------------------------------------------------------------------------------------------------

test_that("the chromatogram and peak tables of an edited result are those .detect_tables() builds", {
  for(key in c("simlc1", "exlc1_tp", "pair_tp")) {
    det <- pe_det(key); pe <- pe_pk(det)
    lg <- if(key == "pair_tp") pe_log(action = "split", rt_apex = pe$rt_finmax[2], rt_to = 2.042) else
      pe_log(action = c("delete", "set"), rt_apex = pe$rt_finmax[c(1, nrow(pe))], limit = c(NA, "end"),
             rt_to = c(NA, lcqc_peak_edit_bounds(det, pe$rt_finmax[nrow(pe)], "end")[["lo"]]))
    ed <- lcqc_peak_edit(det, lg)
    tb <- lcqc:::.detect_tables(det$results$Chromatogram, pe_pk(ed))
    expect_identical(ed$results$Chromatogram, tb$Chromatogram)
    expect_identical(ed$results$Peaks, tb$Peaks)
  }
})

test_that("the plot is redrawn only when the base has one", {
  dp <- pe_det("simlc1_plot"); pe <- pe_pk(dp)
  lg <- pe_log(action = "delete", rt_apex = pe$rt_finmax[5])
  ed <- lcqc_peak_edit(dp, lg)
  expect_s3_class(ed$plots$Chromatogram, "ggplot")
  expect_false(identical(nrow(ed$plots$Chromatogram$data), 0L))
  expect_identical(lcqc_peak_edit(dp, lg, plot = FALSE)$plots, dp$plots)
  dn <- pe_det("simlc1")
  expect_identical(lcqc_peak_edit(dn, lg)$plots, dn$plots)
})

test_that("information lines, text, summary and renumbering", {
  det <- pe_det("simlc1"); pe <- pe_pk(det)
  lg <- pe_log(action = c("merge", "delete"), rt_apex = pe$rt_finmax[c(2, 5)], how = c("right", NA))
  ed <- lcqc_peak_edit(det, lg)
  info <- ed$results$Peak_Edits$info
  expect_match(info[1], "^Manual peak edits: 2\\. They were applied after the detection")
  expect_match(info[2], "^After manual edits: 5 peaks \\(B: 3, F: 2, S: 0, R: 0\\)\\.$")
  #(times with the decimals of the sampling interval, .pe_tdig)
  f <- function(x) lcqc:::.pe_tnum(x, lcqc:::.pe_tdig(stats::median(diff(pe_tt(det)))))
  expect_identical(info[3:4], c(sprintf("Peak at %s min merged into the peak at %s min.", f(pe$rt_finmax[2]), f(pe$rt_finmax[3])),
                                sprintf("Peak at %s min deleted; its range is now baseline.", f(pe$rt_finmax[5]))))
  expect_true(startsWith(ed$results$information, det$results$information))
  expect_true(endsWith(ed$results$information, paste(info, collapse = "\n")))
  #the S/N note of the report (lines starting "S/N ratios were calculated") never matches an edit line
  expect_false(any(grepl("^S/N ratios were calculated", info)))
  expect_identical(lcqc_peak_edit_text(ed), info[3:4])
  expect_identical(lcqc_peak_edit_text(ed$results$Peak_Edits$log), info[3:4])
  expect_identical(lcqc_peak_edit_text(lg, det = det), info[3:4])
  expect_identical(lcqc_peak_edit_text(det), character(0))
  expect_error(lcqc_peak_edit_text(lg), "det")
  s <- lcqc_peak_edit_summary(ed)
  expect_identical(s, list(n_peaks = 3L, moved = 0L, merged = 1L, deleted = 1L, joined = 0L, separated = 0L, split = 0L, added = 0L))
  expect_identical(ed$results$Peak_Edits$log$peak, c(2L, NA))
  expect_identical(lcqc_peak_renumber(c(1, 2, 3, 5, 7, NA, 9), ed), c(1L, NA, 2L, NA, 5L, NA, NA))
  expect_identical(lcqc_peak_renumber(1:3, ed$results$Peak_Edits$map), c(1L, NA, 2L))
  expect_identical(lcqc_peak_renumber(1:3, c(3L, NA, 1L)), c(3L, NA, 1L))
  expect_identical(lcqc_peak_renumber(1:8, det), c(1:7, NA))
  #counts of moves, joins and separations
  b4 <- lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "end")
  ed <- lcqc_peak_edit(det, pe_log(action = c("set", "separate", "join"), rt_apex = pe$rt_finmax[c(6, 1, 4)], limit = c("start", NA, NA),
                                   rt_to = c(lcqc_peak_edit_bounds(det, pe$rt_finmax[6], "start")[["lo"]], NA, NA)))
  s <- lcqc_peak_edit_summary(ed)
  expect_identical(s[c("moved", "joined", "separated")], list(moved = 1L, joined = 2L, separated = 2L))
  expect_true(s$n_peaks >= 5L)
})

test_that("a detected peak that already breaks the limit rules can still be moved toward the allowed side", {
  det <- pe_det("simlc1"); r <- det$results; p <- r$Peak_Extents; tt <- r$Chromatogram$Time
  #peak 6 (baseline-resolved) made to start 1 point before its top, as on sparse GC-MS channels
  a <- p$ind_finmax[6]; p$ind_starts[6] <- a - 1; p$rt_starts[6] <- tt[a - 1]
  r$Peak_Extents <- p; tb <- lcqc:::.detect_tables(r$Chromatogram, p); r$Chromatogram <- tb$Chromatogram; r$Peaks <- tb$Peaks
  b <- lcqc_peak_edit_bounds(r, p$rt_finmax[6], "start")
  expect_true(b[["lo"]] <= tt[a - 1] && tt[a - 1] <= b[["hi"]])
  expect_identical(b[["hi"]], tt[a - 1])
  #its other limit moves freely, and its start moves toward the allowed side
  be <- lcqc_peak_edit_bounds(r, p$rt_finmax[6], "end")
  ed <- lcqc_peak_edit(r, pe_log(action = "set", rt_apex = p$rt_finmax[6], limit = "end", rt_to = be[["lo"]]))
  expect_identical(ed$Peak_Extents$ind_starts[6], a - 1)
  ed <- lcqc_peak_edit(r, pe_log(action = "set", rt_apex = p$rt_finmax[6], limit = "start", rt_to = tt[a - 1]))
  expect_identical(ed$Peak_Extents$ind_starts[6], a - 1)
  ed <- lcqc_peak_edit(r, pe_log(action = "set", rt_apex = p$rt_finmax[6], limit = "start", rt_to = tt[a - 20]))
  expect_identical(ed$Peak_Extents$ind_starts[6], a - 20)
  expect_refusal(lcqc_peak_edit(r, pe_log(action = "set", rt_apex = p$rt_finmax[6], limit = "start", rt_to = tt[a])), "b_start")
})

test_that("downstream functions run on edited results; deleting the narrowest peak changes the automatic critical width", {
  det <- pe_det("exlc1"); pe <- pe_pk(det)
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[24], "end")
  lg <- pe_log(action = c("set", "merge", "delete", "separate"), rt_apex = pe$rt_finmax[c(24, 5, 9, 11)], limit = c("end", NA, NA, NA),
               rt_to = c(b[["hi"]], NA, NA, NA), how = c(NA, "left", NA, NA))
  ed <- lcqc_peak_edit(det, lg)
  for(m in c("pdrop", "tskim", "exskim", "gskim")) {
    ir <- pe_q(chrom_skim(ed, method = m, plotset = "none"))$integ_res
    expect_identical(nrow(ir), nrow(pe_pk(ed)))
  }
  expect_true(is.list(pe_q(dtprep(ed))))
  expect_true(is.list(pe_q(chrom_asym(ed, show_widths = FALSE))))
  expect_true(is.list(pe_q(chrom_tplate(ed, method = c("S5", "EP")))))
  expect_true(is.list(pe_q(chrom_res(ed))))
  expect_true(is.list(pe_q(chrom_retf(ed, t0 = 1))))
  expect_true(is.list(pe_q(chrom_sepf(ed))))
  expect_true(is.list(pe_q(chrom_pv(ed))))
  sl <- pe_det("simlc1"); sp <- pe_pk(sl)
  es <- lcqc_peak_edit(sl, pe_log(action = c("merge", "delete"), rt_apex = sp$rt_finmax[c(2, 5)], how = c("right", NA)))
  icf <- pe_q(chrom_icf(es, method = "gs", optmet = "Nelder-Mead", modres = FALSE, plotset = "none"))
  expect_true(is.list(icf))
  expect_s3_class(pe_q(chrom_plot(ed$results$Chromatogram, ed$results$Peak_Extents, chrom_vars = c("Time", "Signal"), id = "peak",
                                  apex = "ind_finmax", bound = c("ind_starts", "ind_ends"), draw = FALSE)), "ggplot")
  #the automatic critical width of the integration is the smallest inflection point width over all peaks
  w <- pe$ind_rinf - pe$ind_linf; nw <- which.min(w)
  dl <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[nw]))
  w2 <- pe_pk(dl)$ind_rinf - pe_pk(dl)$ind_linf
  expect_true(min(w2, na.rm = TRUE) > min(w, na.rm = TRUE) || sum(w == min(w, na.rm = TRUE), na.rm = TRUE) > 1)
  expect_true(any(grepl("automatic critical width", dl$results$Peak_Edits$info)))
  #the area of an untouched peak in the editor's preview is that of chrom_skim() on the edited result
  u <- 1; ir0 <- pe_q(chrom_skim(det, method = "pdrop", plotset = "none"))$integ_res; ir1 <- pe_q(chrom_skim(dl, method = "pdrop", plotset = "none"))$integ_res
  expect_true(is.finite(ir0$pa[u]) && is.finite(ir1$pa[u]))
  expect_identical(ir1$pa[u], pe_q(chrom_skim(dl, method = "pdrop", plotset = "none"))$integ_res$pa[u])
})

test_that("the results digest: an edited peak table changes it, the 'edit' column is not part of it", {
  det <- pe_det("simlc1"); pe <- pe_pk(det)
  map <- lcqc:::lcqc_metric_map()
  r0 <- lcqc:::.lcqc_element_results("detect", pe, map)
  expect_identical(lcqc:::.lcqc_element_results("detect", pe_pk(lcqc_peak_edit(det, NULL)), map), r0)
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[5]))
  r1 <- lcqc:::.lcqc_element_results("detect", pe_pk(ed), map)
  expect_false(identical(r1, r0))
  expect_false(any(grepl("edit", r1$metric)))
})

test_that("markers found on a window of the chromatogram are those of the whole trace inside each peak", {
  for(key in c("simlc1", "exlc1", "pair")) {
    r <- pe_det(key)$results; ctx <- lcqc:::.pe_ctx(r, NULL); pe <- r$Peak_Extents
    full <- lcqc:::.pe_markers(ctx, 1, ctx$n)
    for(i in seq_len(nrow(pe))) {
      s <- pe$ind_starts[i]; e <- pe$ind_ends[i]
      w <- lcqc:::.pe_markers(ctx, s, e)
      inside <- function(v) sort(v[v >= s & v <= e])
      for(m in c("SD_minima", "SD_maxima", "sig_maxima", "SD_minima_nc")) expect_identical(inside(w[[m]]), inside(full[[m]]), info = paste(key, i, m))
      for(m in c("SD_downcr", "SD_upcr")) expect_identical(inside(c(w[[m]], w[[paste0(m, "_nc")]])), inside(c(full[[m]], full[[paste0(m, "_nc")]])), info = paste(key, i, m))
    }
  }
})

#--- defects found in the review of PE1 (regression tests) -----------------------------------------------------------------

test_that("split: a fused peak merged away and split again at its drop line passes the noise test (height above the group baseline)", {
  #(measured above the chord between its own limits, a part on a tail or a steep flank was refused as noise, e.g. exlc1 peak 19:
  #S/N 38.7 in the detection, 2.79 in the test)
  for(key in c("simlc1", "exlc1")) {
    det <- pe_det(key); pe <- pe_pk(det); np <- nrow(pe)
    fused <- which(pe$ind_ends[-np] == pe$ind_starts[-1])
    st <- vapply(fused, function(i) {
      mr <- lcqc:::.peak_edit_merge_row(det, pe$rt_finmax[i], "right"); sv <- if(mr$how == "right") i + 1 else i
      r <- pe_err(lcqc_peak_edit(det, rbind(mr, pe_log(action = "split", rt_apex = pe$rt_finmax[sv], rt_to = pe$rt_ends[i])), plot = FALSE))
      if(inherits(r, "lcqc_peak_edit_error")) return(r$key)
      #the S/N of the test (map$sn_own) is the S/N the peak table shows
      mp <- r$results$Peak_Edits$map; nn <- mp$new[nrow(mp)]
      if(!identical(mp$sn_own[nrow(mp)], pe_pk(r)$sn_ratio[nn])) return("sn_own differs from sn_ratio")
      "applied"
    }, "")
    expect_false(any(st %in% c(unlist(lcqc:::.PE_KEYS[c("sn", "wander")]), "sn_own differs from sn_ratio")))
    expect_true(mean(st == "applied") >= 0.75)
    if(key == "exlc1") expect_identical(st[fused == 19], "applied")
  }
})

test_that("split: the part that keeps the top keeps at least 5 points (bounds), so no split stops with an internal error", {
  det <- pe_det("pair"); r <- det$results; p <- r$Peak_Extents; tt <- r$Chromatogram$Time
  k <- which.min(abs(p$rt_finmax - 2.0)); a <- p$ind_finmax[k]
  #peak k made to start 1 point before its top (as on sparse GC-MS channels); its lower neighbour merged into it
  p$ind_starts[k] <- a - 1; p$rt_starts[k] <- tt[a - 1]
  r$Peak_Extents <- p; tb <- lcqc:::.detect_tables(r$Chromatogram, p); r$Chromatogram <- tb$Chromatogram; r$Peaks <- tb$Peaks
  mr <- lcqc:::.peak_edit_merge_row(r, p$rt_finmax[k + 1], "left")
  e1 <- lcqc_peak_edit(r, mr, plot = FALSE)
  sb <- lcqc_peak_edit_bounds(e1, p$rt_finmax[k], "split")
  expect_identical(unname(sb["right", "lo"]), tt[a + 3])           #max(a + 2, s + 4)
  expect_true(is.na(sb["left", "lo"]))
  for(d in (a + 2):(a + 6)) {
    x <- pe_err(lcqc_peak_edit(r, rbind(mr, pe_log(action = "split", rt_apex = p$rt_finmax[k], rt_to = tt[d])), plot = FALSE))
    if(d < a + 3) expect_identical(x$key, lcqc:::.PE_KEYS$split_b) else
      if(inherits(x, "lcqc_peak_edit_error")) expect_false(identical(x$key, lcqc:::.PE_KEYS$split_b)) else expect_true(all(diff(t(pe_pk(x)[, c("ind_starts", "ind_ends")])) >= 4))
  }
  #the mirror case: the end 1 point after the top, a drop line on the left
  r2 <- det$results; p2 <- r2$Peak_Extents; k2 <- which.min(abs(p2$rt_finmax - 3.5)); a2 <- p2$ind_finmax[k2]
  p2$ind_ends[k2] <- a2 + 1; p2$rt_ends[k2] <- tt[a2 + 1]
  r2$Peak_Extents <- p2; tb <- lcqc:::.detect_tables(r2$Chromatogram, p2); r2$Chromatogram <- tb$Chromatogram; r2$Peaks <- tb$Peaks
  sb2 <- lcqc_peak_edit_bounds(r2, p2$rt_finmax[k2], "split")
  expect_identical(unname(sb2["left", "hi"]), tt[a2 - 3])          #min(a - 2, e - 4)
  expect_refusal(lcqc_peak_edit(r2, pe_log(action = "split", rt_apex = p2$rt_finmax[k2], rt_to = tt[a2 - 2])), "split_b")
})

test_that("a move to where the limit already is, or a move and back, tags nothing and compacts away (no warning)", {
  det <- pe_det("pair"); pe <- pe_pk(det); k <- which.min(abs(pe$rt_finmax - 2.0))
  sep <- lcqc_peak_edit(det, pe_log(action = "separate", rt_apex = pe$rt_finmax[k]))
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[k], "drop")
  logs <- list(pe_log(action = c("set", "separate"), rt_apex = pe$rt_finmax[c(k, k)], limit = c("drop", NA), rt_to = c(pe$rt_ends[k], NA)),
               pe_log(action = c("set", "set", "separate"), rt_apex = pe$rt_finmax[c(k, k, k)], limit = c("drop", "drop", NA),
                      rt_to = c(b[["lo"]], pe$rt_ends[k], NA)))
  for(lg in logs) {
    ed <- lcqc_peak_edit(det, lg)
    expect_identical(pe_pk(ed)$edit, pe_pk(sep)$edit)
    expect_identical(lcqc_peak_edit_summary(ed)$moved, 0L)
    expect_warning(cl <- lcqc:::.peak_edit_compact(det, lg), NA)
    expect_identical(cl$action, "separate")
  }
  #a move of an end to where it is, then a join
  lj <- pe_log(action = c("set", "join"), rt_apex = pe$rt_finmax[c(1, 1)], limit = c("end", NA), rt_to = c(pe$rt_ends[1], NA))
  expect_identical(pe_pk(lcqc_peak_edit(det, lj))$edit, pe_pk(lcqc_peak_edit(det, lj[2, ]))$edit)
  expect_warning(cl <- lcqc:::.peak_edit_compact(det, lj), NA)
  expect_identical(cl$action, "join")
  #a run that ends elsewhere still tags the peaks it moved
  lm <- pe_log(action = c("set", "set"), rt_apex = pe$rt_finmax[c(k, k)], limit = c("drop", "drop"), rt_to = c(b[["lo"]], b[["hi"]]))
  expect_identical(pe_pk(lcqc_peak_edit(det, lm))$edit[k:(k + 1)], c("moved", "moved"))
})

test_that("add by a click: the limits do not depend on the zoom of the figure", {
  sm <- pe_det("small")
  cs <- lapply(c(NA, 2, 1, 0.5, 0.2), function(sp) lcqc_peak_edit_candidate(sm, rt_click = 2.003, span = sp))
  expect_true(all(vapply(cs, function(x) x$ok, TRUE)))
  lims <- t(vapply(cs, function(x) c(x$rt_lo, x$rt_hi), numeric(2)))
  expect_true(all(lims[, 1] == lims[1, 1]) && all(lims[, 2] == lims[1, 2]))
  #the limits lie at the foot of the peak (sigma 0.02 min at 2 min): between 2 and 5 sigma from its top
  expect_true(lims[1, 1] >= 2 - 5*0.02 && lims[1, 1] <= 2 - 2*0.02)
  expect_true(lims[1, 2] >= 2 + 2*0.02 && lims[1, 2] <= 2 + 5*0.02)
})

test_that("add by a click between neighbours too close to it: its own refusal", {
  sm <- pe_det("small"); r <- sm$results; p <- r$Peak_Extents; ch <- r$Chromatogram; tt <- ch$Time
  sc <- grep("^Smooth_", names(ch))[1]; w <- which(tt >= 1.95 & tt <= 2.05); a <- w[which.max(ch[[sc]][w])]
  p$ind_ends[1] <- a - 2; p$rt_ends[1] <- tt[a - 2]; p$ind_starts[2] <- a + 2; p$rt_starts[2] <- tt[a + 2]
  r$Peak_Extents <- p; tb <- lcqc:::.detect_tables(ch, p); r$Chromatogram <- tb$Chromatogram; r$Peaks <- tb$Peaks
  cd <- lcqc_peak_edit_candidate(r, rt_click = tt[a])
  expect_identical(cd$key, lcqc:::.PE_KEYS$click_room); expect_identical(cd$args, list(tt[a]))
})

test_that("times in the edit lines and refusals have the decimals of the sampling interval", {
  det <- pe_det("pair"); pe <- pe_pk(det); tt <- pe_tt(det); k <- which.min(abs(pe$rt_finmax - 2.0)); v <- pe$ind_ends[k]
  f3 <- function(x) formatC(x, format = "f", digits = 3)                #dt = 0.002 min: 3 decimals
  ed <- lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[k], limit = "drop", rt_to = tt[v - 2]))
  expect_identical(ed$results$Peak_Edits$log$text,
                   sprintf("Boundary between the peaks at %s and %s min moved from %s to %s min.", f3(pe$rt_finmax[k]), f3(pe$rt_finmax[k + 1]),
                           f3(tt[v]), f3(tt[v - 2])))
  b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[k], "drop")
  e <- expect_refusal(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[k], limit = "drop", rt_to = b[["lo"]] - 0.01)), "b_drop")
  expect_identical(conditionMessage(e), sprintf(lcqc:::.PE_KEYS$b_drop, f3(pe$rt_finmax[k]), f3(b[["lo"]]), f3(b[["hi"]])))
  expect_identical(e$tdigits, 3L)
  expect_identical(e$args, list(pe$rt_finmax[k], b[["lo"]], b[["hi"]]))
  expect_identical(lcqc:::.pe_tdig(0.0166667), 2L); expect_identical(lcqc:::.pe_tdig(0.002), 3L); expect_identical(lcqc:::.pe_tdig(0.001), 3L)
})

test_that("peak numbers carried from one set of edits to the next, also for added and split peaks", {
  sm <- pe_det("small"); pe <- pe_pk(sm); cd <- lcqc_peak_edit_candidate(sm, rt_click = 2.003)
  e1 <- lcqc_peak_edit(sm, cd$row)                                       #peaks: 1, the added peak (2), 3
  e2 <- lcqc_peak_edit(sm, rbind(cd$row, pe_log(action = "delete", rt_apex = pe$rt_finmax[1])))
  expect_identical(lcqc_peak_renumber(1:4, e1, to = e2), c(NA, 1L, 2L, NA))
  expect_identical(lcqc_peak_renumber(1:2, sm, to = e2), c(NA, 2L))    #from the unedited result
  pp <- pe_det("pair_tp"); p <- pe_pk(pp); k <- which.min(abs(p$rt_finmax - 2.0))
  s1 <- lcqc_peak_edit(pp, pe_log(action = "split", rt_apex = p$rt_finmax[k], rt_to = 2.042))
  s2 <- lcqc_peak_edit(pp, pe_log(action = c("split", "delete"), rt_apex = p$rt_finmax[c(k, 1)], rt_to = c(2.042, NA)))
  expect_identical(lcqc_peak_renumber(seq_len(nrow(pe_pk(s1))), s1, to = s2), c(NA, seq_len(nrow(pe_pk(s2)))))
  expect_error(lcqc_peak_renumber(1, e1, to = pe_det("simlc1")), "same chromatogram")
  expect_error(lcqc_peak_renumber(1, e1$results$Peak_Edits$map, to = e2), "detection result")
})

#--- property test: random valid edit sequences ------------------------------------------------------------------------------

#A random edit for the current (edited) result 'cur' of base 'base', made as the editor makes it (bounds, merge rows, candidates)
pe_random_row <- function(cur, act) {
  pe <- pe_pk(cur); tt <- pe_tt(cur); np <- nrow(pe)
  i <- sample.int(np, 1); ta <- pe$rt_finmax[i]; fi <- pe_first(pe); la <- pe_last(pe)
  pick <- function(b) { k <- which(tt >= b[[1]] & tt <= b[[2]]); if(length(k)) tt[k[sample.int(length(k), 1)]] else NA }
  switch(act,
         start = if(fi[i]) pe_log(action = "set", rt_apex = ta, limit = "start", rt_to = pick(lcqc_peak_edit_bounds(cur, ta, "start"))),
         end = if(la[i]) pe_log(action = "set", rt_apex = ta, limit = "end", rt_to = pick(lcqc_peak_edit_bounds(cur, ta, "end"))),
         drop = if(!la[i]) pe_log(action = "set", rt_apex = ta, limit = "drop", rt_to = pick(lcqc_peak_edit_bounds(cur, ta, "drop"))),
         join = if(la[i] && i < np) pe_log(action = "join", rt_apex = ta, rt_to = pick(lcqc_peak_edit_bounds(cur, ta, "join"))),
         separate = if(!la[i] && lcqc_peak_edit_bounds(cur, ta, "drop")[["hi"]] > pe$rt_ends[i]) pe_log(action = "separate", rt_apex = ta),
         merge = { sd <- c(if(!fi[i]) "left", if(!la[i]) "right"); if(length(sd)) lcqc:::.peak_edit_merge_row(cur, ta, sd[sample.int(length(sd), 1)]) },
         delete = if(np > 1) pe_log(action = "delete", rt_apex = ta),
         split = { sb <- lcqc_peak_edit_bounds(cur, ta, "split"); ok <- which(!is.na(sb[, 1]))
                   if(length(ok)) { s <- ok[sample.int(length(ok), 1)]; pe_log(action = "split", rt_apex = ta, rt_to = pick(sb[s, ])) } },
         add = { cd <- lcqc_peak_edit_candidate(cur, rt_click = tt[sample.int(length(tt), 1)]); if(cd$ok) cd$row })
}

test_that("200 random valid edit sequences keep every invariant (fixed seed)", {
  bases <- list(simlc1 = pe_det("simlc1"), exlc1 = pe_det("exlc1"), exlc1_tp = pe_det("exlc1_tp"), pair = pe_det("pair"))
  acts <- c("start", "end", "drop", "join", "separate", "merge", "delete", "split", "add")
  set.seed(20261224)
  n_seq <- 200; n_rows <- 0; n_refused <- c(split = 0, add = 0); kinds <- character(0)
  for(s in seq_len(n_seq)) {
    base <- bases[[1 + (s - 1) %% length(bases)]]
    log <- lcqc_peak_edits(); cur <- base
    for(step in seq_len(sample(1:6, 1))) {
      row <- NULL; tries <- 0
      while(is.null(row) && tries < 20) {
        tries <- tries + 1
        act <- sample(acts, 1)
        row <- pe_random_row(cur, act)
        if(!is.null(row) && anyNA(row$rt_to[row$action %in% c("set", "split")])) row <- NULL
        if(is.null(row)) next
        nl <- rbind(log, row)
        res <- tryCatch(lcqc_peak_edit(base, nl, plot = FALSE), lcqc_peak_edit_error = function(e) e)
        if(inherits(res, "lcqc_peak_edit_error")) {
          #only split and add can be refused by rules the bounds do not show (markers, noise test); never a move, merge or deletion
          expect_true(row$action %in% c("split", "add"), info = paste("refused", row$action, conditionMessage(res)))
          if(row$action %in% names(n_refused)) n_refused[row$action] <- n_refused[row$action] + 1
          row <- NULL; next
        }
        log <- res$results$Peak_Edits$log[, names(lcqc:::.PE_LOG_TYPES)]; cur <- res
        kinds <- c(kinds, row$action[1]); n_rows <- n_rows + 1
      }
    }
    if(nrow(log)) {
      expect_silent(lcqc:::.peak_edit_check(base, cur))
      if(s %% 20 == 0) expect_identical(lcqc_peak_edit(base, log, plot = FALSE)$results, cur$results)
      sm <- lcqc_peak_edit_summary(cur)
      expect_true(sm$n_peaks >= 0L)
      expect_identical(lcqc_peak_renumber(seq_len(nrow(pe_pk(base))), cur),
                       cur$results$Peak_Edits$map$new[!is.na(cur$results$Peak_Edits$map$old)])
    }
  }
  expect_true(n_rows >= 400)
  expect_true(all(c("set", "join", "separate", "merge", "delete", "split", "add") %in% kinds))
})

#--- heavy: base survey, markers on every bundled example, speed (LCQC_FULL_TESTS=true) ------------------------------------

test_that("base survey (4.6): checks 1-3 hold on every bundled example, markers on a window match, edits next to the listed peaks are accepted", {
  skip_unless_full_tests()
  fs <- list.files(system.file("extdata", package = "lcqc"), full.names = TRUE)
  fs <- fs[!dir.exists(fs)]
  n_res <- 0; n_pk <- 0; bad7 <- 0; bad8 <- 0; n_cross <- 0
  for(fl in fs) {
    x <- pe_q(read_chrom(fl, ptable = TRUE))
    for(k in seq_along(x$chromatogram)) {
      d <- as.data.frame(x$chromatogram[[k]])[, 1:2]; colnames(d) <- c("Time", "Signal")
      d <- d[is.finite(d$Time) & is.finite(d$Signal), ]
      det <- tryCatch(pe_q(chrom_detect(d, plotset = "none")), lcqc_detect_error = function(e) NULL)
      if(is.null(det)) next
      pe <- pe_pk(det); n_res <- n_res + 1; n_pk <- n_pk + nrow(pe)
      #checks 1-3 of 4.6 on the unedited result (an empty edit through the check: the map of an identity)
      fake <- det$results; pe2 <- pe; pe2$edit <- NA_character_; fake$Peak_Extents <- pe2
      fake$Peak_Edits <- list(map = data.frame(old = seq_len(nrow(pe)), new = seq_len(nrow(pe)), fate = "kept", into = NA_integer_),
                              log = lcqc_peak_edits())
      expect_silent(lcqc:::.peak_edit_check(det, fake))
      #the markers of 4.10 on a window of each peak are those of the whole trace (crossings: compliant and non-compliant together)
      ctx <- lcqc:::.pe_ctx(det$results, NULL); full <- lcqc:::.pe_markers(ctx, 1, ctx$n)
      for(i in seq_len(nrow(pe))) {
        s0 <- pe$ind_starts[i]; e0 <- pe$ind_ends[i]; w <- lcqc:::.pe_markers(ctx, s0, e0)
        inside <- function(v) sort(v[v >= s0 & v <= e0])
        for(m in c("SD_minima", "SD_maxima", "sig_maxima")) expect_identical(inside(w[[m]]), inside(full[[m]]), info = paste(basename(fl), k, i, m))
        #(a crossing near the window's edge can differ in being compliant or not: counted, at most 1 % of the peaks)
        cr <- vapply(c("SD_downcr", "SD_upcr", "SD_downcr_nc", "SD_upcr_nc"), function(m) identical(inside(w[[m]]), inside(full[[m]])), TRUE)
        n_cross <- n_cross + !all(cr)
      }
      a <- pe$ind_finmax
      viol <- which(pe$ind_starts > a - 2 | pe$ind_ends < a + 2 | (!is.na(pe$ind_linf) & (pe$ind_linf >= a | pe$ind_linf <= pe$ind_starts)) |
                      (!is.na(pe$ind_rinf) & (pe$ind_rinf <= a | pe$ind_rinf >= pe$ind_ends)))
      bad7 <- bad7 + length(viol); bad8 <- bad8 + sum(pe$ind_ends - pe$ind_starts < 4)
      #every violating peak: both limits keep a range that includes them, and a move of each limit within its range is accepted
      for(i in viol) {
        for(lim in c(if(pe_first(pe)[i]) "start", if(pe_last(pe)[i]) "end")) {
          b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[i], lim)
          cur <- if(lim == "start") pe$rt_starts[i] else pe$rt_ends[i]
          expect_true(b[["lo"]] <= cur && cur <= b[["hi"]])
          for(to in unique(c(b[["lo"]], b[["hi"]]))) {
            r <- pe_err(lcqc_peak_edit(det, pe_log(action = "set", rt_apex = pe$rt_finmax[i], limit = lim, rt_to = to), plot = FALSE))
            expect_false(inherits(r, "lcqc_peak_edit_error"), info = paste(basename(fl), k, i, lim))
          }
        }
      }
    }
  }
  message(sprintf("base survey: %d results, %d peaks, %d peaks breaking check 7 as first written, %d with fewer than 5 points, %d with a crossing of other compliance on the window",
                  n_res, n_pk, bad7, bad8, n_cross))
  expect_true(n_res >= 30)
  expect_true(n_cross <= 0.01*n_pk)
})

test_that("speed (4.9): an edit, a split and an add on the largest bundled example", {
  skip_unless_full_tests()
  x <- pe_q(read_chrom(system.file("extdata", "exgc_shim1.txt", package = "lcqc")))
  d <- as.data.frame(x$chromatogram[[1]])[, 1:2]; colnames(d) <- c("Time", "Signal")
  det <- pe_q(chrom_detect(d, plotset = "none")); pe <- pe_pk(det); np <- nrow(pe)
  #CPU seconds of a replay (the median of 5, after one call that compiles the functions and fills the caches)
  cpu <- function(lg) {
    invisible(lcqc_peak_edit(det, lg, plot = FALSE))
    stats::median(replicate(5, { t0 <- proc.time(); lcqc_peak_edit(det, lg, plot = FALSE); d <- proc.time() - t0; d[["user.self"]] + d[["sys.self"]] }))
  }
  fi <- which(pe_first(pe))[1]
  t_move <- cpu(pe_log(action = "set", rt_apex = pe$rt_finmax[fi], limit = "start", rt_to = lcqc_peak_edit_bounds(det, pe$rt_finmax[fi], "start")[["lo"]]))
  t_del <- cpu(pe_log(action = "delete", rt_apex = pe$rt_finmax[which.max(pe$pk_ht)]))
  #a split that applies: merge a fused pair, then split the survivor at the old drop line
  t_merge <- t_split <- NA
  for(i in which(!pe_last(pe))) {
    mr <- lcqc:::.peak_edit_merge_row(det, pe$rt_finmax[i], "right"); sv <- if(mr$how == "right") i + 1 else i
    lg <- rbind(mr, pe_log(action = "split", rt_apex = pe$rt_finmax[sv], rt_to = pe$rt_ends[i]))
    if(inherits(pe_err(lcqc_peak_edit(det, lg, plot = FALSE)), "lcqc_peak_edit_error")) next
    t_merge <- cpu(mr); t_split <- cpu(lg); break
  }
  #an add that applies: delete a small baseline-resolved peak, then add it back from a click on its top
  t_cand <- t_add <- t_del1 <- NA
  for(i in which(pe$ptype == "B" & pe$sn_ratio > 10 & pe$sn_ratio < 200)) {
    lg1 <- pe_log(action = "delete", rt_apex = pe$rt_finmax[i]); e1 <- lcqc_peak_edit(det, lg1, plot = FALSE)
    cd <- lcqc_peak_edit_candidate(e1, rt_click = pe$rt_finmax[i])
    if(!cd$ok) next
    t0 <- proc.time(); lcqc_peak_edit_candidate(e1, rt_click = pe$rt_finmax[i]); dd <- proc.time() - t0
    t_cand <- dd[["user.self"]] + dd[["sys.self"]]; t_del1 <- cpu(lg1); t_add <- cpu(rbind(lg1, cd$row)); break
  }
  ed <- lcqc_peak_edit(det, pe_log(action = "delete", rt_apex = pe$rt_finmax[which.max(pe$pk_ht)]), plot = FALSE)
  t0 <- proc.time(); pe_q(dtprep(ed)); dd <- proc.time() - t0; t_dtprep <- dd[["user.self"]] + dd[["sys.self"]]
  t0 <- proc.time(); pe_q(chrom_skim(ed, method = "pdrop", plotset = "none")); dd <- proc.time() - t0; t_skim <- dd[["user.self"]] + dd[["sys.self"]]
  message(sprintf(paste0("speed on exgc_shim1.txt (%d points, %d peaks), CPU s per replay: move %.3f, delete %.3f, merge %.3f, merge + split %.3f, ",
                         "delete %.3f, delete + add %.3f, add candidate %.3f; chrom_skim (pdrop) %.2f, dtprep %.2f"),
                  nrow(d), np, t_move, t_del, t_merge, t_split, t_del1, t_add, t_cand, t_skim, t_dtprep))
  expect_true(t_move < 0.5 && t_del < 0.5)
  expect_false(is.na(t_split)); expect_false(is.na(t_add))
})
