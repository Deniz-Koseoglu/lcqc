#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: Target Peaks mode of chrom_detect ('npeaks'): argument checks and the escalation of the detection
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: check the Target Peaks arguments of chrom_detect (plain stop() messages)
.tp_check_args <- function(npeaks, tp_minsn, tp_escalate, pnms = NA) {
  if(!(length(npeaks) == 1 && (is.na(npeaks) || (is.numeric(npeaks) && is.finite(npeaks) && npeaks == round(npeaks) && npeaks >= 1 && npeaks <= 100)))) {
    stop("Argument 'npeaks' must be NA or a single whole number from 1 to 100!")
  }
  if(!(length(tp_minsn) == 1 && (is.na(tp_minsn) || (is.numeric(tp_minsn) && is.finite(tp_minsn) && tp_minsn >= 0)))) {
    stop("Argument 'tp_minsn' must be NA or a single number of at least 0!")
  }
  if(!(is.logical(tp_escalate) && length(tp_escalate) == 1 && !is.na(tp_escalate))) stop("Argument 'tp_escalate' must be TRUE or FALSE!")
  if(!is.na(npeaks) && !all(is.na(pnms)) && length(pnms) != npeaks) {
    stop("When a target number of peaks ('npeaks') is set, the peak names ('pnms') must hold exactly 'npeaks' names!")
  }
  invisible(TRUE)
}

#INTERNAL: the Target Peaks information lines of a detection repeated with more permissive settings: 'n0' and 'n1' the candidates
#above the detection floor (the S/N floor, or without a noise estimate 1 % of the tallest candidate's own height) of the first and of
#the repeated run (0 for a run that stopped with an error), 'np' the target, 'sens' the sensitivity values of the repeated run, or NULL
#when only bunching was switched off, and 'repeated' whether the repeated run was used. Both counts are of the same kind, so they agree
#with the "only ... candidate peaks were found" line also when the floor had to be relaxed.
.tp_esc_info <- function(n0, np, sens, n1, repeated) {
  paste0("\nTarget peaks: the detection found only ", n0, " candidate peaks above the detection floor, fewer than the target of ", np,
         ", so detection was repeated with peak bunching switched off",
         if(!is.null(sens)) paste0(" and sensitivity values of ", .info_num(sens[1]), ", ", .info_num(sens[2]), " and ", .info_num(sens[3])), ".",
         if(repeated) paste0("\nTarget peaks: the repeated detection, with ", n1, " candidate peaks above the detection floor, was used.") else
           paste0("\nTarget peaks: the repeated detection found ", n1, " candidate peaks above the detection floor, no more than the first, ",
                  "so the first detection was used."))
}

#INTERNAL: the information line when the peak names do not match the number of peaks kept
.tp_names_info <- function(nn, nk) {
  paste0("\nTarget peaks: ", nn, " peak names were given but ", nk, " peaks were kept, so the names were not added.")
}

#INTERNAL: Target Peaks mode with escalation. When the detection (with the user's settings, level L0) finds fewer candidate peaks
#above the detection floor than the target 'npeaks', it is repeated once with more permissive settings: L2, without peak bunching and
#with more sensitive derivative and z-score thresholds (sens[1] halved, at least 1; sens[2] and sens[3] doubled, at most 10; never less
#sensitive than the user's values), or, when the sensitivity cannot be raised, L1, only without peak bunching (no repeat when bunching
#is already off). (Switching off bunching alone, as a level of its own before L2, never added a candidate in the benchmark of 500
#synthetic test mixtures, and cost a third run.) The amplitude threshold is never lowered. The repeated run is used when it has more
#candidates above the floor, else the first (also on a tie: when neither reaches the floor, more candidates below it are only more
#noise). A level that stops with an
# 'lcqc_detect_error' counts as 0 candidates; other errors are not caught. When both levels stop, the last such error is signalled
#again. 'args' are the evaluated arguments the user gave chrom_detect, 'cl_rec' the user's call (stored as the call of the result).
#Plots are made but not printed by each run, and printed once at the end with plotset = "print".
.tp_escalate <- function(args, cl_rec) {
  pn <- args[["pnms"]]; args[["pnms"]] <- NULL
  ps <- if(is.null(args[["plotset"]])) "make" else args[["plotset"]]
  args[["plotset"]] <- if(identical(ps, "none")) "none" else "make"
  args[["tp_escalate"]] <- FALSE
  np <- args[["npeaks"]]
  db0 <- if(is.null(args[["det_bunch"]])) TRUE else args[["det_bunch"]]
  s0 <- if(is.null(args[["sens"]])) c(2, 1, 3) else args[["sens"]]
  if(is.numeric(s0) && length(s0) != 3) s0 <- rep(s0[1], 3)
  lv <- list(L0 = list())
  s2 <- if(is.numeric(s0) && length(s0) == 3) c(min(s0[1], max(1, s0[1]/2)), max(s0[2], min(10, s0[2]*2)), max(s0[3], min(10, s0[3]*2)))
  #(not repeated when it would be the same run as the first)
  if(!is.null(s2) && !identical(s2, as.numeric(s0))) lv[["L2"]] <- list(det_bunch = FALSE, sens = s2) else
    if(isTRUE(db0)) lv[["L1"]] <- list(det_bunch = FALSE)
  runs <- list(); res_l <- list(); last_err <- NULL
  for(nm in names(lv)) {
    a <- args; a[names(lv[[nm]])] <- lv[[nm]]
    r <- tryCatch(do.call(chrom_detect, a), lcqc_detect_error = function(e) e)
    sens_r <- if(is.null(a[["sens"]])) s0 else a[["sens"]]
    db_r <- if(is.null(a[["det_bunch"]])) db0 else a[["det_bunch"]]
    if(inherits(r, "lcqc_detect_error")) {
      last_err <- r
      runs[[nm]] <- data.frame(level = nm, det_bunch = isTRUE(db_r), sens = paste(.info_num(sens_r), collapse = ", "), n_pool = 0L, n_ranked = 0L,
                               n_kept = NA_integer_, error = conditionMessage(r), stringsAsFactors = FALSE)
      next
    }
    sm <- r[["results"]][["Target_Peaks"]][["summary"]]
    #(the candidates above the S/N floor: when the floor had to be relaxed, none)
    n_ok <- if(isTRUE(sm[["lod_relaxed"]])) 0L else as.integer(sm[["n_pool"]])
    #(and the candidates ranked: all measurable ones when the floor was relaxed)
    runs[[nm]] <- data.frame(level = nm, det_bunch = isTRUE(db_r), sens = paste(.info_num(sens_r), collapse = ", "), n_pool = n_ok,
                             n_ranked = as.integer(sm[["n_pool"]]), n_kept = as.integer(nrow(r[["results"]][["Peak_Extents"]])),
                             error = NA_character_, stringsAsFactors = FALSE)
    res_l[[nm]] <- r
    if(n_ok >= np) break
  }
  runs <- do.call(rbind, unname(runs)); rownames(runs) <- NULL
  if(!length(res_l)) stop(last_err)
  #(the first level that reaches the target, else the most candidates above the floor; on a tie the lower level)
  ok <- runs[["level"]] %in% names(res_l)
  best <- runs[["level"]][ok][which.max(runs[["n_pool"]][ok])]
  res <- res_l[[best]]
  tp <- res[["results"]][["Target_Peaks"]]
  tp[["summary"]][["level"]] <- best
  tp[["runs"]] <- runs
  info <- res[["results"]][["information"]]
  if(nrow(runs) > 1) {
    info <- paste0(info, .tp_esc_info(runs[["n_pool"]][1], np, lv[[runs[["level"]][2]]][["sens"]], runs[["n_pool"]][2], best != "L0"))
  }
  pe <- res[["results"]][["Peak_Extents"]]
  if(!all(is.na(pn))) {
    if(length(pn) == nrow(pe)) {
      res[["results"]][["Peak_Extents"]] <- cbind.data.frame(Compound = pn, pe)
    } else {
      warning("Target peaks: ", length(pn), " peak names were given but ", nrow(pe), " peaks were kept, so the names were not added.", call. = FALSE)
      info <- paste0(info, .tp_names_info(length(pn), nrow(pe)))
    }
  }
  res[["results"]][["information"]] <- info
  res[["results"]][["Target_Peaks"]] <- tp
  res[["results"]][["call"]] <- cl_rec
  if(identical(ps, "print") && is.list(res[["plots"]])) print(res[["plots"]])
  res
}
