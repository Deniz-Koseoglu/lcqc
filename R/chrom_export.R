#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Exporting plots and data to a directory
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Compile and export LCQC data and visualizations
#'
#' @description Compiles all key data and visualizations obtainable via various \pkg{lcqc} functions and exports to disk.
#'
#' @param input_list A \strong{named} \code{list} of data to be exported. Must contain \strong{one or more} of the following elements:
#' \describe{
#' \item{pks}{Peak detection data output from \code{\link{chrom_detect}}.}
#' \item{acctops}{Accurate peak apices and inflection points obtained by running \code{\link{dtprep}} on \code{\link{chrom_detect}} output.}
#' \item{int}{Traditional peak integration data output from \code{\link{chrom_skim}}.}
#' \item{icf}{Iterative Curve Fitting and integration data output from \code{\link{chrom_icf}}.}
#' \item{visc}{Dynamic viscosity data output from \code{\link{chrom_visc}}.}
#' \item{tp}{Theoretical plates and other metrics output from \code{\link{chrom_tplate}}.}
#' \item{asym}{Asymmetry metrics and Total Peak Analysis (TPA) data output from \code{\link{chrom_asym}}.}
#' \item{rf}{Retention factors output from \code{\link{chrom_retf}}.}
#' \item{sf}{Separation factors output from \code{\link{chrom_sepf}}.}
#' \item{res}{Peak resolution data output from \code{\link{chrom_res}}.}
#' \item{cperf}{Additional performance metrics output from \code{\link{chrom_addmets}}.}
#' }
#' @param expath The \code{character} string of the \strong{directory} in which to create a folder and export the results.
#' @param plotpars A \strong{named} \code{numeric} vector of plotting parameters. \strong{Only relevant when \code{plot_format = "png"}}.
#' One or more of \code{"w"} (width, in cm), \code{"h"} (height, in cm), \code{"psize"} (point size), and \code{"res"} (resolution).
#' When set to \code{"default"}, the set of parameters are \code{c(w = 10, h = 12, psize = 12, res = 300)}.
#' @param plot_format A \code{character} specifying which format to export plots in. One of \code{"png"} or \code{"pdf"}.
#' @param expfun A \code{logical} specifying whether function calls should be exported. Defaults to \code{FALSE}.
#'
#' @return A timestamped folder is created inside \code{expath} containing the compiled results in a
#' tab-separated text file \strong{LCQC_Results.tab} (open it in a spreadsheet program as tab-delimited text), and .png/.pdf
#' visualizations contained in a separate \strong{Plots} directory. When the peak detection result \code{pks} was edited by hand
#' (\code{\link{lcqc_peak_edit}}), a section \strong{MANUAL PEAK EDITS} follows its peak table: the edits in words
#' (\code{\link{lcqc_peak_edit_text}}) and the edit log.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' #Export to the working directory (visualisations in .PNG)
#' chrom_export(input_list = list(pks = lcqc:::wf_detpeaks,
#' acctops = dtprep(lcqc:::wf_detpeaks),
#' int = lcqc:::wf_ints,
#' icf = lcqc:::wf_icf,
#' visc = lcqc:::wf_viscs,
#' tp = lcqc:::wf_tplate,
#' asym = lcqc:::wf_asyms,
#' rf = lcqc:::wf_kfs,
#' sf = lcqc:::wf_sfs,
#' res = lcqc:::wf_rs,
#' cperf = lcqc:::wf_perfmets))
#' }
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{chrom_skim}}, \code{\link{chrom_icf}},
#' \code{\link{chrom_tplate}}, \code{\link{chrom_asym}}, \code{\link{chrom_retf}}, \code{\link{chrom_sepf}},
#' \code{\link{chrom_res}}, \code{\link{chrom_addmets}}, \code{\link{read_shim}}, \code{\link{lcqc_render}}
#'
#' @importFrom grDevices png
#' @importFrom grDevices pdf
#' @importFrom grDevices dev.off
#' @importFrom data.table fwrite
chrom_export <- function(input_list, expath = getwd(), plotpars = "default", plot_format = "png", expfun = FALSE) {

  #Set separator value
  fwsep <- "\t"

  #Preliminary checks
  #Check input data structures
  defnms <- c("pks", "acctops", "int", "icf", "visc", "tp", "asym", "rf", "sf", "res", "cperf")
  if(!all(names(input_list) %in% defnms)) stop(paste0("The following 'input_list' names were not recognized: ", paste0(names(input_list)[-which(names(input_list) %in% defnms)], collapse = ", "), "! Accepted names are: ", paste0(defnms, collapse = ", "), "."))

  checknms <- c()
  names_to_check <- setdiff(names(input_list), "pks")
  for(i in names_to_check) {
    if(i=="pks") {
      input_list[[i]] <- chkdt(input_list[["pks"]])
      checknms[i] <- FALSE
    } else {
      #(the elements that are exported must be present; any further elements, e.g. the original peak IDs that the app adds
      #after a calculation with excluded peaks, are ignored)
      curnms <- if(i=="int") c("integ_res", "max_marks", "information")
      else if(i=="acctops") c("acc_tops")
      else if(i=="icf") c("integ_res", "information")
      else c("results", "information")
      checknms[i] <- !is.list(input_list[[i]]) || !all(curnms %in% names(input_list[[i]]))
    }
  }
  if(any(checknms)) stop(paste0("The following input data have incorrect structure: ", paste0("'", names_to_check[checknms], "'", collapse = ", "), "."))

  #Prepare/create export directories
  expath <- paste0(expath, "/", format(Sys.time(), "%Y-%m-%d %Hhr %Mmin %Ssec"))
  invisible(dir.create(expath))

  #Set up plot parameters
  # Use wider aspect ratio (16:10) to avoid cropping chromatogram plots
  defpars <- c(w = 16, h = 10, psize = 12, res = 300)
  plotpars <- supp_pars(pars = plotpars, defpars = defpars, parlb = "plotpars")

  #Export plots
  plotchk <- any(c("pks", "int", "icf", "asym") %in% names(input_list))

  if(plotchk) {

    cat("Exporting Plots...")
    #Define/create output directory
    expath_plots <- paste0(expath, "/Plots")
    invisible(dir.create(expath_plots))

    # Descriptive name mapping for plot files
    plot_name_map <- list(
      # Peak detection plots
      pks = "Peak_Detection_Overview",
      # Integration plot
      int = "Integration_Chromatogram",
      # ICF/Deconvolution plots
      Modeled_Peaks = "Deconvolution_Modeled_Peaks",
      Peak_Models = "Deconvolution_Peak_Models",
      Residuals = "Deconvolution_Residuals"
      # TPA plots keep their Peak_N naming but with prefix
    )

    for(i in names(input_list)[names(input_list) %in% c("pks", "int", "icf", "asym")]) {
      elname <- if(any(c("pks","asym") %in% i)) "plots" else if(i=="icf") "modplot" else if(i=="int") "plot"
      curplots <- input_list[[i]][[elname]]

      # Skip if plots element is NULL or empty (e.g., asym without TPA)
      if(is.null(curplots) || (is.list(curplots) && length(curplots) == 0)) next

      if(!any(class(curplots) %in% "list")) curplots <- setNames(list(curplots), i)

      for(j in seq_along(curplots)) {
        orig_name <- names(curplots)[j]
        # Get descriptive name from map, or generate one for TPA plots
        if(!is.null(plot_name_map[[orig_name]])) {
          plot_filename <- plot_name_map[[orig_name]]
        } else if(i == "asym" && grepl("^Peak_", orig_name)) {
          # TPA plots: Peak_1 -> TPA_Peak_1
          plot_filename <- paste0("TPA_", orig_name)
        } else {
          # Fallback: use original name with module prefix
          plot_filename <- paste0(toupper(i), "_", orig_name)
        }

        if(plot_format=="png") {
          png(filename=paste0(expath_plots, "/", plot_filename, ".png"),
              type="cairo", units="cm",
              height = plotpars["h"], width = plotpars["w"],
              pointsize = plotpars["psize"], res = plotpars["res"])
        } else if(plot_format=="pdf") {
          pdf(file = paste0(expath_plots, "/", plot_filename, ".pdf"),
              height = plotpars["h"], width = plotpars["w"], pointsize = plotpars["psize"], compress = TRUE, onefile = FALSE)
        }
        print(curplots[[j]])
        dev.off()
      }
    }
  }

  #Export data
  cat("\nExporting Data...")
  #Exporting data to a single .TAB
  fpath <- paste0(expath, "/LCQC_Results.tab")

  #BEGIN EXPORTING DATA
  #Create headings
  headings <- c(pks = "PEAK TABLE (FUNCTION 'chrom_detect')",
                acctops = "ACCURATE INFLECTION POINTS AND PEAK APICES (FUNCTION 'dtprep')",
                int = "TRADITIONAL INTEGRATION (FUNCTION 'chrom_skim')",
                icf = "ITERATIVE CURVE FITTING (FUNCTION 'chrom_icf')",
                visc = "DYNAMIC VISCOSITY (FUNCTION 'chrom_visc')",
                tp = "NUMBER OF THEORETICAL PLATES (FUNCTION 'chrom_tplate')",
                asym = "SYMMETRY METRICS (FUNCTION 'chrom_asym')",
                rf = "RETENTION FACTORS (FUNCTION 'chrom_retf')",
                sf = "SEPARATION FACTORS (FUNCTION 'chrom_sepf')",
                res = "RESOLUTION (FUNCTION 'chrom_res')",
                cperf = "COLUMN-SPECIFIC PERFORMANCE METRICS (FUNCTION 'chrom_addmets')")
  #funcnames <- gsub("^.*\\(FUNCTION '(.*)\\')", "\\1", headings)

  for(i in names(input_list)) {
    #Export heading
    cat(headings[i], "\n", file = fpath, append = TRUE)
    #Export information about procedure carried out by function
    if(i!="acctops") cat(ifelse(i=="pks", input_list[[i]][["results"]][["information"]], input_list[[i]][["information"]]), "\n", file = fpath, append = TRUE)
    cat("\n", file = fpath, append = TRUE)

    #Function-specific exports
    if(i=="pks") {
      fwrite(input_list[[i]][["results"]][["Peak_Extents"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      replicate(2, cat("\n", file = fpath, append = TRUE))
      #(a result edited by hand: the edits in words and the edit log, after the peak table; nothing for a result without edits)
      .export_peak_edits(input_list[[i]], fpath, fwsep)
    } else if(i=="acctops") {
      fwrite(input_list[[i]][["acc_tops"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      replicate(2, cat("\n", file = fpath, append = TRUE))
    } else if(i=="int") {
      cat("Peak List with Areas and Boundary Types (Traditional Integration)\n", file = fpath, append = TRUE)
      fwrite(input_list[[i]][["integ_res"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      replicate(2, cat("\n", file = fpath, append = TRUE))
      cat("Accurate and baseline-corrected peak maxima\n", file = fpath, append = TRUE)
      fwrite(input_list[[i]][["max_marks"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      replicate(2, cat("\n", file = fpath, append = TRUE))
    } else if(i=="icf") {
      cat("Peak List with Areas and Model Types (Iterative Curve Fitting)\n", file = fpath, append = TRUE)
      fwrite(input_list[[i]][["integ_res"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      replicate(2, cat("\n", file = fpath, append = TRUE))
    } else if(i=="visc") {
      for(j in names(input_list[[i]][["results"]])) {
        cat(j, "\n", file = fpath, append = TRUE)
        fwrite(as.data.frame(t(input_list[[i]][["results"]][[j]])), file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      }
      replicate(2, cat("\n", file = fpath, append = TRUE))
    } else {
      fwrite(input_list[[i]][["results"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
      replicate(2, cat("\n", file = fpath, append = TRUE))
    }
  }

  #EXPORT FUNCTION CALLS (OPTIONALLY)
  if(expfun) {
    cat("FUNCTION CALLS\n", file = fpath, append = TRUE)
    for(i in names(input_list)[!names(input_list) %in% "acctops"]) {
      #cat(funcnames[i], "\n", file = fpath, append = TRUE)
      curcall <- if(i=="pks") input_list[[i]][["results"]][["call"]] else input_list[[i]][["call"]]
      #Collapse the function call
      curcall <- paste0(format(curcall), "\n", collapse = "") #Can use 'deparse()' in place of 'format()'
      cat(curcall, "\n", file = fpath, append = TRUE)
    }
  }

  #FINALLY, EXPORT CHROMATOGRAM DATA (IF AVAILABLE)
  if("pks" %in% names(input_list)) {
    cat("\nCHROMATOGRAM (PROCESSED FOR PEAK DETECTION)\n", file = fpath, append = TRUE)
    fwrite(input_list[["pks"]][["results"]][["Chromatogram"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
  } else if("int" %in% names(input_list)) {
    cat("\nCHROMATOGRAM (PROCESSED FOR INTEGRATION)\n", file = fpath, append = TRUE)
    fwrite(input_list[["int"]][["orig_data"]], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
  }
}

#INTERNAL: the section of the export file 'fpath' (separator 'fwsep') on the manual peak edits of a detection result 'pks'
#(lcqc_peak_edit; design/peak_editor_spec.md 5.6): a heading, one line per edit (lcqc_peak_edit_text) and the edit log (the row in words
#left out: the lines above give it). Writes nothing for a result without edits, so the export of an unedited analysis is unchanged.
.export_peak_edits <- function(pks, fpath, fwsep = "\t") {
  r <- tryCatch(.pe_results(pks), error = function(e) NULL)
  pe <- if(is.list(r)) r[["Peak_Edits"]] else NULL
  lg <- if(is.list(pe)) pe[["log"]] else NULL
  if(!is.data.frame(lg) || !nrow(lg)) return(invisible(FALSE))
  cat("MANUAL PEAK EDITS (FUNCTION 'lcqc_peak_edit')\n", file = fpath, append = TRUE)
  lines <- tryCatch(lcqc_peak_edit_text(pks), error = function(e) character(0))
  if(length(lines)) cat(paste0(lines, "\n", collapse = ""), file = fpath, append = TRUE)
  cat("\nEdit log\n", file = fpath, append = TRUE)
  fwrite(lg[, setdiff(names(lg), "text"), drop = FALSE], file = fpath, sep = fwsep, row.names = FALSE, col.names = TRUE, append = TRUE)
  replicate(2, cat("\n", file = fpath, append = TRUE))
  invisible(TRUE)
}
