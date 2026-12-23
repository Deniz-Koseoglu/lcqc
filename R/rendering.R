#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Render a .PDF of key data from 'chrom_skim', 'chrom_tplate', and 'chrom_asym'
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION A: Show definitions of text parameters to 'lcqc_render'
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname lcqc_render
#' @export
render_defs <- function() {
  return(setNames(data.frame(list(Parameter = c("sn", "pn", "desc", "bn", "dnum", "oper", "mp", "sp", "bp", "flow", "temp", "inj", "unitc", "tform"),
                                  Name = c("Serial Number", "Part Number", "Description", "Batch Number", "Document Number", "Operator", "Mobile Phase",
                                           "Storage Phase", "Back Pressure", "Flow Rate", "Column Temperature", "Injection Volume", "Concentration Unit", "Time (Formatted)"),
                                  Example = c("C18-2024000001", "L-C182546510", "AC-C18 Column\n(250x4.6 mm, 5 micron, 10 nm)", "20240000001", "LC-C18-20240000001",
                                              "Deniz Can Koseoglu", "70:30 MeOH:Water", "80:20 (volumetric) IPA:Water", "126 bar", "1.0 mL/min", "30 \u00b0C", "20 microL",
                                              "ppm", "Apr 14, 2024 (01:19:04)"))), c("Parameter", "Name", "Example")))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION B: Render a .PDF report of key HPLC column QC results
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Render LCQC data into a concise HPLC column performance report
#'
#' @description Compiles key data obtained from the \pkg{lcqc} workflow into a
#' modular HPLC Column Performance Report in .PDF format. By default the report is drawn
#' directly in R (no other software is needed); the \strong{Quarto} template can be used instead (\code{engine = "quarto"}).
#' The report grows with the number of peaks: the results table continues on the following pages with its
#' header repeated, a long test mix is printed as wrapped text, and the TPA plots fill as many pages as they need.
#' A small note "Generated with LCQC", followed by the version of \pkg{lcqc}, is printed below the footer of each page.
#'
#' @param tpl The output of function \code{\link{chrom_tplate}} containing theoretical plates and other metrics.
#' @param cplot A \code{ggplot} of the chromatogram to be included in the report.
#' Usually obtained via the \code{\link{chrom_skim}} or \code{\link{chrom_icf}} workflows.
#' @param tpars A \strong{named} \code{character} vector specifying various general text to be included in the report.
#' Values may include (also run \code{\link{render_defs}} for examples):
#' \enumerate{
#' \item Column serial number \code{"sn"}
#' \item Column part number \code{"pn"}
#' \item Short column description \code{"desc"}
#' \item Batch number \code{"bn"}
#' \item Document number \code{"dnum"}
#' \item Operator name and surname \code{"oper"}
#' \item Mobile phase specification \code{"mp"}
#' \item Shipment phase \code{"sp"} (which solvent is the column shipped in?)
#' \item Back pressure \code{"bp"}
#' \item Flow rate \code{"flow"}
#' \item Column temperature \code{"temp"}
#' \item Injection volume \code{"inj"}
#' \item Analyte concentration unit \code{"unitc"}
#' \item Timestamp for the report genesis \code{"tform"} (\code{"default"} uses the current date and time)
#' }
#' Values that are not given (or empty) are left blank: a dash is shown in the product and method information,
#' and the operator, shipment phase and document number are left out of the page header and footer.
#' Defaults to an empty \code{list()}.
#' @param clogo A \code{character} filepath to a custom logo (\strong{.png} or \strong{.jpg}) to include in the report header.
#' The LCQC logo is used if no logo is provided (\code{NA}, default). A large picture is scaled down to 800 pixels on its
#' longer side. A logo file that cannot be read gives a warning of class \code{"lcqc_report_bad_logo"}, and the report
#' is made without a logo.
#' @param sym \strong{Optional} asymmetry metrics and Total Peak Analysis output from function \code{\link{chrom_asym}}.
#' @param ext \strong{Optional} additional column-specific metrics output from function \code{\link{chrom_addmets}}.
#' @param spec A \strong{named} \code{list} of QC specifications to display in the report. Names \strong{must match}
#' the elements of \code{mets}. Each element holds either one value (used for every peak) or one value per reported peak.
#' An empty list (default) leaves the specification out. The specification is printed next to the observed values; when
#' the columns do not fit side by side at a readable size (e.g. all seven metrics with a specification), it is printed below
#' them in the same columns: as a last row when every peak has the same specification, otherwise as a table of its own.
#' @param mets A \code{character} vector of theoretical plate (\emph{N}) and asymmetry metrics to display in the report.
#' Possible metrics are: the harmonized USP/EP/JP half-height \emph{N} (\code{"USP"}), the tangent-width \emph{N} of the USP before
#' 2022 (\code{"TAN"}), European Pharmacopoeia \emph{N} (\code{"EP"}, the same equation as \code{"USP"}), Area-Height \emph{N} (\code{"AH"}),
#' sigma-5 \emph{N} (\code{"S5"}), Exponentially-Modified Gaussian \emph{N} (\code{"EMG"}), the asymmetry factor at 10% height
#' (\code{"As"}, \eqn{b/a}), and/or the USP/EP symmetry (tailing) factor at 5% height (\code{"Tf"}), or \code{"all"}. A metric that is missing from \code{tpl} or \code{sym}
#' for every reported peak is left out of the table (\code{"Tf"} and \code{"As"} always when \code{sym} is not given).
#' Three further per-peak metrics can be chosen by name (they are not part of \code{"all"}): the signal-to-noise ratio
#' \code{"SN"} (\eqn{S/N = 2H/h}, column \code{sn_ratio} of the peak table of \code{det}; shown as \emph{S/N}), the plates per metre
#' \code{"NM"} (\eqn{N/L = 1000/HETP} from the USP half-height plate number and the column length, i.e. column \code{HETP_USP}
#' of \code{tpl}; shown as \emph{N}/m (USP)) and the unadjusted relative retention \code{"RRT"} (\eqn{r_G = t_{Ri}/t_{Rst}},
#' column \code{rG} of \code{rrt}). \code{"SN"} and \code{"RRT"} are left out like the other metrics when \code{det} or
#' \code{rrt} is not given; \code{"NM"} without a column length (\code{len} of \code{\link{chrom_tplate}}) is shown empty,
#' with a note under the table. When \code{"SN"} is shown, a note under the table says how the noise \emph{h} was measured
#' (on the blank injection, or on the sample outside the peaks), and with \code{"RRT"} a note names the reference peak.
#' When none of the chosen metrics is available, the function stops with an error of class \code{"lcqc_report_no_metrics"}.
#' @param exmets \strong{Optional} \code{character} vector of \strong{additional} column-specific metrics to display
#' at the bottom of the first page. \strong{Only relevant if} \code{ext} is provided.
#' Possible values are \code{"Linear Velocity"}, \code{"Packing Porosity"}, \code{"Flow Resistance"}, and/or \code{"Permeability"}.
#' @param add_tpa A \code{logical} switch indicating whether to add the TPA plots of the reported peaks after the first page(s)
#' of the report (defaults to \code{FALSE}). They are taken from \code{sym}; when \code{sym} holds no TPA plots for the
#' reported peaks, a warning of class \code{"lcqc_report_no_tpa"} is given and the report is made without them.
#' @param expath A \code{character} directory path into which to export the .PDF report. A relative path is taken from
#' the working directory, except when the working directory lies in the R installation or the LCQC app folder (as when
#' the function is called from the LCQC app or the desktop version): it is then taken from the home folder, so that
#' reports are not saved in (and deleted with) the program folder.
#' @param asprat,asprat_tpa Aspect ratio of the chromatogram plot (\code{0.4} by default) and TPA plots (\code{0.55} by default), respectively.
#' @param pnms Either \code{NA} (default) or a \code{character} vector of peak names to include in the report.
#' Must be equal in length to the number of reported peaks (all peaks of \code{tpl}, or those in \code{which_pks}).
#' Without names, the peaks are labelled "Peak 1", "Peak 2" etc.; so is a peak whose name is empty or \code{NA}.
#' @param pconcs Either \code{NA} (default) or a vector of concentrations, one for each reported peak
#' (all peaks of \code{tpl}, or those in \code{which_pks}). A peak whose concentration is \code{NA} or empty is listed
#' in the test mix without a concentration.
#' @param add_pnums A \code{logical} switch specifying whether to add peak index numbers to the PDF report \strong{when \code{pnms} are given}.
#' Defaults to \code{TRUE}.
#' @param fontsize The font size to use for main text of the report (\code{10} by default).
#' @param which_pks Either \code{"all"} (default) or a \code{numeric} vector of peak indices to include in the report.
#' @param addpars Either \code{"default"} or a named \code{list} of additional report settings. Elements include
#' \code{nametag} (label of the peak name column), \code{replabel} (basename of the Quarto template file, without the .qmd
#' extension; its ending \code{"_en"}, \code{"_ru"} or \code{"_tr"} also sets the language of the report, with either engine),
#' \code{tpa_labs} and \code{chrom_labs} (plot and axis titles for TPA plots and the chromatogram plot, respectively) and,
#' for the default engine, \code{extmets_labels} (translated labels of the \code{exmets}) and \code{sn_note}: the line printed
#' under the results table when \code{"SN"} is shown (by default it is made in the report language from \code{det}: the
#' noise measured on the blank injection over \code{sn_win} widths at half height, or on the sample outside the peaks; an
#' empty text leaves it out). Elements that are not given
#' take their default values.
#' @param engine How the report is made: \code{"grid"} (default) draws it directly in R on a PDF device and needs no other
#' software; \code{"quarto"} renders the Quarto template of the package. The Quarto engine needs the Quarto CLI
#' (\url{https://quarto.org}) with a LaTeX installation, and the suggested R packages \pkg{quarto}, \pkg{flextable},
#' \pkg{tibble}, \pkg{knitr}, \pkg{glue}, \pkg{ggpubr} and \pkg{fs}; it stops with an error naming any of these packages
#' that are missing. Its layout holds a limited number of peaks on its single results page (fewer with long peak names,
#' specifications that differ by peak, or the column-specific metrics). It shows the metrics \code{"SN"}, \code{"NM"} and
#' \code{"RRT"} under their keys, without the notes.
#' @param det \strong{Optional} output of \code{\link{chrom_detect}} for the S/N ratios of the metric \code{"SN"}
#' (\code{NA}, default: none).
#' @param rrt \strong{Optional} output of \code{\link{chrom_retf}} with a reference peak (argument \code{ref}) for the relative
#' retention of the metric \code{"RRT"} (\code{NA}, default: none). A reported peak without a relative retention (e.g. the
#' dead-time peak) shows a dash.
#'
#' @param footer_note \strong{Optional} short text printed at the foot of every page of the report (default engine only),
#' e.g. the database number of the analysis (\code{"A-000124"}), or \code{"Modified from A-000124 (not saved to the
#' database)"} when the results differ from the analysis saved in the LCQC database. \code{NULL} (default): none.
#'
#' @return The column performance report .PDF file (named \code{LC_Col_Report_}, followed by the date and time) is exported to the
#' directory specified in \code{expath}; its full path is returned invisibly.
#'
#' @references
#' Allaire, J.J., Teague, C., Scheidegger, C., Xie, Y., Dervieux, C., (2024), \emph{Quarto, version 1.4}, DOI: \url{https://www.doi.org/10.5281/zenodo.5960048}.
#'
#' @export
#'
#' @examples
#' #View available definitions
#' render_defs()
#'
#' \dontrun{
#' #Results of the workflow for an example chromatogram (peaks 4-7 are resolved)
#' det <- chrom_detect(simlc1, vars = c("Time", "Signal"))
#' ints <- chrom_skim(det)
#' tpl <- chrom_tplate(det, method = c("EP", "AH"), pa = ints[["integ_res"]][["pa"]],
#'                     ph = ints[["integ_res"]][["pk_ht"]], prt = ints[["integ_res"]][["acc_apex_rt"]],
#'                     len = 250, dp = 5, t0 = 1, t0_mode = "manual")
#' asyms <- chrom_asym(det, method = c("As", "Tf", "tpa"), which_peaks = 4:7)
#' perfmets <- chrom_addmets(t0 = 1, len = 250, flow = 1, id = 4.6, deltap = 126, visc = 0.9, dp = 5)
#'
#' #Render .PDF report into the working directory
#' lcqc_render(tpl = tpl,
#' cplot = ints[["plot"]], #its title and legend are removed in the report
#' sym = asyms,
#' ext = perfmets,
#' which_pks = 4:7,
#' pnms = c("Naphthalene", "Anthracene", "Caffeine", "Benzene"),
#' pconcs = c(250, 500, 250, 500),
#' mets = c("EP", "AH", "Tf", "As"),
#' exmets = c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability"),
#' add_tpa = TRUE,
#' spec = list(EP = rep(">4000", 4),
#'            AH = rep(">4000", 4),
#'            Tf = rep("0.8-1.2",4),
#'            As = rep("0.8-1.2",4)),
#' tpars = c(sn = "C18-2024000001",
#'          pn = "L-C182546510",
#'          desc = "AC-C18 Column\n(250x4.6 mm, 5 micron, 10 nm)",
#'          bn = "20240000001",
#'          dnum = "LC-C18-20240000001",
#'          oper = "Deniz Can Koseoglu",
#'          mp = "70:30 MeOH:Water",
#'          sp = "80:20 (volumetric) IPA:Water",
#'          bp = "126",
#'          flow = "1.0",
#'          temp = "30",
#'          inj = "20",
#'          unitc = "ppm",
#'          tform = "default"),
#' expath = getwd(),
#' asprat = 0.4,
#' add_pnums = TRUE,
#' fontsize = 10)
#'}
#'
#' @seealso \code{\link{render_defs}}, \code{\link{chrom_tplate}}, \code{\link{chrom_asym}}, \code{\link{chrom_addmets}},
#' \code{\link{chrom_skim}}
#'
#' @import magick
#'
lcqc_render <- function(tpl, cplot, tpars = list(), spec = list(), clogo = NA, sym = NA, ext = NA,
                        mets = c("EP", "AH", "Tf", "As"), exmets = c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability"),
                        add_tpa = FALSE, expath = getwd(), asprat = 0.4, asprat_tpa = 0.55, pnms = NA, pconcs = NA, add_pnums = TRUE,
                        fontsize = 10, which_pks = "all", addpars = "default", engine = c("grid", "quarto"), det = NA, rrt = NA,
                        footer_note = NULL) {
  engine <- match.arg(engine)

  #Check and compile input data
  if(!is.list(tpl) || !all(c("results", "information", "call") %in% names(tpl)) ||
     (is.list(sym) && !all(c("results", "information", "call") %in% names(sym))) ||
     (is.list(ext) && !all(c("results", "information", "call") %in% names(ext)))) {
    stop("Input data in incorrect format! Arguments 'tpl', 'sym' and 'ext' must be output from 'chrom_tplate', 'chrom_asym', and 'chrom_addmets', respectively.")
  }
  given <- function(x) !(is.null(x) || (length(x) == 1 && !is.list(x) && is.na(x)))
  if(given(det) && !is.list(det)) stop("Argument 'det' must be the output of 'chrom_detect'!")
  if(given(rrt) && !(is.list(rrt) && is.data.frame(rrt[["results"]]))) stop("Argument 'rrt' must be the output of 'chrom_retf'!")
  if(!given(det)) det <- NA
  if(!given(rrt)) rrt <- NA
  #(peak numbers may arrive as text, e.g. from the results table of 'chrom_asym')
  pk_of <- function(x) suppressWarnings(as.numeric(as.character(x[["results"]][,"peak"])))
  which_pks <- if(any(which_pks %in% "all")) pk_of(tpl) else suppressWarnings(as.numeric(as.character(which_pks)))
  if(!length(which_pks) || anyNA(which_pks) || !all(which_pks %in% pk_of(tpl))) {
    stop("Peaks for which data is to be reported ('which_pks') must be within the data range!")
  }
  npk <- length(which_pks)
  if(!inherits(cplot, c("gg", "ggplot", "ggplot2::ggplot"))) stop("The chromatogram plot ('cplot') must originate from ggplot2!")

  #Results of the chosen peaks, one row per peak in the order of 'which_pks' (a peak without symmetry results gets NA)
  has_sym <- is.list(sym) && is.data.frame(sym[["results"]]) && "peak" %in% colnames(sym[["results"]])
  input <- list(tpl = tpl[["results"]][match(which_pks, pk_of(tpl)), , drop = FALSE],
                sym = if(has_sym) sym[["results"]][match(which_pks, pk_of(sym)), , drop = FALSE] else NA,
                ext = if(is.list(ext)) ext[["results"]] else NA)

  #Check text parameters (mobile phase, serial number etc.); those not given are left blank
  parnms <- c("sn", "pn", "desc", "bn", "dnum", "oper", "mp", "sp", "bp", "flow", "temp", "inj", "unitc", "tform")
  defpars <- setNames(c(rep("", 13),"default"), parnms)
  if(is.null(tpars)) tpars <- list()
  misnms <- which(!parnms %in% names(tpars))
  if(length(misnms)>0) tpars[parnms[misnms]] <- defpars[parnms[misnms]]

  #Additional text parameters
  add_parnms <- c("replabel", "nametag", "tpa_labs", "chrom_labs")
  add_defpars <- setNames(list("HPLC_QC_REPORT_1_en",
                               "Name",
                               c(resid = "Absolute Residual Sum",
                                 front = "Fronting",
                                 tail = "Tailing",
                                 gauss = "Gaussian Model",
                                 abs_resid = "Absolute Residuals",
                                 peak = "Baseline-Adjusted Peak",
                                 x = "Time (min)",
                                 y = "Signal"),
                               c(title = "", x = "Time (min)", y = "Signal")),
                          add_parnms)
  if(any(addpars %in% "default")) addpars <- add_defpars
  add_misnms <- which(!add_parnms %in% names(addpars))
  if(length(add_misnms)>0) addpars[add_parnms[add_misnms]] <- add_defpars[add_parnms[add_misnms]]

  #Report language: the last two letters of the template label ('..._en', '..._ru' or '..._tr')
  tmfile <- addpars[["replabel"]]
  lang <- if(is.character(tmfile) && grepl("_(en|ru|tr)$", tmfile)) sub("^.*_", "", tmfile) else "en"
  rlab <- .rpt_labels(lang)

  #Check additional parameters
  if(!is.numeric(fontsize)|length(fontsize)!=1) stop("Argument 'fontsize' must be a single numeric value!")
  #A relative folder is taken from the home folder instead of the working directory when the latter is the program's
  #own folder (the R installation or the LCQC app folder): a report saved there would be deleted with the program
  if(is.character(expath) && length(expath) == 1 && !is.na(expath) && !grepl("^([A-Za-z]:|[/\\\\~])", expath)) {
    under <- function(p, roots) {
      p <- tolower(normalizePath(p, winslash = "/", mustWork = FALSE))
      roots <- tolower(normalizePath(roots[nzchar(roots)], winslash = "/", mustWork = FALSE))
      any(p == roots | startsWith(p, paste0(roots, "/")))
    }
    if(under(getwd(), c(R.home(), system.file("shiny-app", package = "lcqc")))) {
      # a home folder R garbled (non-ASCII user name) must not end the call here: the dir.exists() check below reports it
      home <- tryCatch(normalizePath("~", winslash = "/"), error = function(e) NA_character_)
      if(!is.na(home)) expath <- file.path(home, expath)
    }
  }
  if(!isTRUE(tryCatch(dir.exists(expath), error = function(e) FALSE))) stop("The export directory ('expath') does not exist!")
  expath <- normalizePath(expath, winslash = "/")
  if(any(tpars["tform"] %in% "default")) tpars["tform"] <- format(Sys.time(), "%d-%m-%Y (%H:%M:%S)")

  #Peak names (for the tables) and the titles of the TPA plots; a peak without a name is labelled 'Peak n'
  noname <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  named <- !all(noname(pnms))
  if(!named) {
    pnms <- ptpa <- paste(rlab[["peak"]], which_pks)
  } else {
    if(length(pnms) != npk) stop("The number of peak names ('pnms') must be equal to the number of reported peaks ('which_pks')!")
    unnamed <- noname(pnms)
    pnms <- trimws(as.character(pnms))
    ptpa <- if(add_pnums) paste0(pnms, " (", which_pks, ")") else pnms
    if(add_pnums) pnms <- paste(which_pks, ":", pnms)
    pnms[unnamed] <- ptpa[unnamed] <- paste(rlab[["peak"]], which_pks[unnamed])
  }
  conc_given <- !all(noname(pconcs))
  if(!conc_given) pconcs <- rep(NA, npk) else if(length(pconcs) != npk) {
    stop("The number of peak concentrations ('pconcs') must be equal to the number of reported peaks ('which_pks')!")
  }
  #Test mix: 'name (concentration unit)', or the name alone when the concentration is not given
  unitc <- if(.rpt_blank(tpars[["unitc"]])) "" else paste0(" ", trimws(tpars[["unitc"]]))
  tmix_all <- ifelse(noname(pconcs), pnms, paste0(pnms, " (", trimws(as.character(pconcs)), unitc, ")"))
  metnms <- c("USP", "TAN", "EP", "AH", "S5", "EMG", "Tf", "As")
  exmetnms <- c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability")
  if(any(mets %in% "all")) mets <- c(metnms, mets[mets %in% c("SN", "NM", "RRT")])
  #(the signal-to-noise ratio, plates per metre and relative retention are chosen by name: they are not part of "all")
  metnms <- c(metnms, "SN", "NM", "RRT")
  if(any(exmets %in% "all")) exmets <- exmetnms
  if(!all(mets %in% metnms)) stop(paste0("Argument 'mets' must be one or more of: ", paste0("'", metnms, "'", collapse = ", "), "!"))
  if(!all(exmets %in% exmetnms)) stop(paste0("Argument 'exmets' must be one or more of: ", paste0("'", exmetnms, "'", collapse = ", "), "!"))
  if(!is.data.frame(input[["sym"]])) mets <- mets[!mets %in% c("Tf","As")]
  #(spaces around a specification are dropped, so that e.g. ">5000" and " >5000" count as the same specification)
  spec <- lapply(spec, function(x) {
    x <- trimws(as.character(x))
    if(!any(length(x) %in% c(1,npk))) {
      stop("Argument 'spec' must be a list of character vectors containing QC specification limits, with each element possessing length of either 1 or equal to that of 'which_pks'!")
    } else if(length(x)==1) rep(x, npk) else x
  })

  #Custom logo (a placeholder is used when none is given). A logo that cannot be read is left out, with a warning.
  logo_ok <- TRUE
  if(is.na(clogo)) {
    cat("No custom logo was provided; the LCQC logo is used.\n")
  } else if(!file.exists(clogo)) stop("The chosen custom logo file path is invalid!") else {
    logo_ext <- tolower(strsplit(basename(clogo), split="\\.")[[1]][-1])
    if(!any(c("png", "jpg", "jpeg") %in% logo_ext)) stop("Currently only .png and .jpg formats are supported for custom logo!")
    logo_ok <- tryCatch({ magick::image_info(magick::image_read(clogo)); TRUE }, error = function(e) FALSE)
    if(!logo_ok) warning(structure(class = c("lcqc_report_bad_logo", "warning", "condition"),
                                   list(message = "The logo file could not be read (it may be damaged or not a real .png/.jpg picture), so the report was made without a logo.",
                                        call = NULL)))
  }

  #Chromatogram plot
  qcplot <- cplot +
    labs(title = addpars[["chrom_labs"]][["title"]],
         x = addpars[["chrom_labs"]][["x"]],
         y = addpars[["chrom_labs"]][["y"]]) +
    theme(aspect.ratio = asprat,
          plot.margin = margin(0, 0, 0, 0, "cm"),
          plot.title = element_blank(),
          legend.position = "none")
  #(a plot object saved with another version of ggplot2 cannot be modified)
  if(!inherits(qcplot, c("gg", "ggplot", "ggplot2::ggplot"))) {
    stop("The chromatogram plot ('cplot') was made with another version of ggplot2 and cannot be used. Create the plot again.")
  }

  #TPA plots of the chosen peaks, in the order of 'which_pks' (only when the TPA was calculated for them)
  tpa_cols <- c("one" = "green", "two" = "darkblue", "three" = "red")
  tpa_leglabs <- c("one" = addpars[["tpa_labs"]][["gauss"]], "two" = addpars[["tpa_labs"]][["peak"]],
                   "three" = addpars[["tpa_labs"]][["abs_resid"]])
  tplt <- list()
  if(isTRUE(add_tpa)) {
    allp <- if(is.list(sym)) sym[["plots"]] else NULL
    tnum <- suppressWarnings(as.numeric(gsub("\\D", "", names(allp))))
    idx <- match(which_pks, tnum)
    if(all(is.na(idx))) {
      warning(structure(class = c("lcqc_report_no_tpa", "warning", "condition"),
                        list(message = "No Total Peak Analysis (TPA) plots are available for the chosen peaks, so the report was made without them. Calculate the TPA with 'chrom_asym' (method 'tpa') first.",
                             call = NULL)))
    } else {
      tplt <- allp[idx[!is.na(idx)]]
      ptpa_sel <- ptpa[!is.na(idx)]
      tsize <- if(engine == "grid") 9 else 20
      for(i in seq_along(tplt)) {
        #Rebuild the subtitle with the (translated) labels and the numbers of the original subtitle
        original_subtitle <- tplt[[i]]$labels$subtitle
        resid_sum <- sub(".*Absolute Residual Sum: ([0-9.]+).*", "\\1", original_subtitle)
        fronting <- sub(".*Fronting: ([0-9.]+).*", "\\1", original_subtitle)
        tailing <- sub(".*Tailing: ([0-9.]+).*", "\\1", original_subtitle)
        translated_subtitle <- paste0(
          addpars[["tpa_labs"]][["resid"]], ": ", resid_sum, "; ",
          addpars[["tpa_labs"]][["front"]], ": ", fronting, " %; ",
          addpars[["tpa_labs"]][["tail"]], ": ", tailing, " %"
        )
        tplt[[i]] <- tplt[[i]] +
          labs(title = ptpa_sel[i],
               subtitle = translated_subtitle,
               x = addpars[["tpa_labs"]][["x"]],
               y = addpars[["tpa_labs"]][["y"]]) +
          scale_colour_manual(name = NULL, values = tpa_cols, labels = tpa_leglabs) +
          theme(legend.position = "none",
                plot.margin = margin(0,0,0,0,"cm"),
                text = element_text(size = tsize),
                axis.text = element_text(size = tsize),
                axis.title = element_text(size = tsize))
        if(!is.na(asprat_tpa)) tplt[[i]] <- tplt[[i]] + theme(aspect.ratio = asprat_tpa)
      }
    }
  }

  #Compile data for the results table: the peak names and one vector per metric
  #(S/N from the peak table of 'det', plates per metre from the USP plate height of 'tpl', RRT from the results of 'rrt')
  num_of <- function(x) suppressWarnings(as.numeric(as.character(x)))
  pe <- if(is.list(det)) (if(is.list(det[["results"]])) det[["results"]][["Peak_Extents"]] else det[["Peak_Extents"]]) else NULL
  rrt_res <- if(is.list(rrt) && is.data.frame(rrt[["results"]]) && all(c("id", "rG") %in% colnames(rrt[["results"]]))) rrt[["results"]] else NULL
  mainres <- c(list(pnms), lapply(mets, function(x) {
    if(x == "SN") return(if(is.data.frame(pe) && all(c("peak", "sn_ratio") %in% colnames(pe))) num_of(pe[match(which_pks, num_of(pe[,"peak"])), "sn_ratio"]) else rep(NA_real_, npk))
    if(x == "NM") return(if("HETP_USP" %in% colnames(input[["tpl"]])) 1000/num_of(input[["tpl"]][,"HETP_USP"]) else rep(NA_real_, npk))
    if(x == "RRT") return(if(!is.null(rrt_res)) num_of(rrt_res[match(which_pks, num_of(rrt_res[,"id"])), "rG"]) else rep(NA_real_, npk))
    cn <- if(x %in% c("USP", "TAN", "EP", "AH", "S5", "EMG")) paste0("N_", x) else x
    src <- if(x %in% c("USP", "TAN", "EP", "AH", "S5", "EMG")) input[["tpl"]] else input[["sym"]]
    if(is.data.frame(src) && cn %in% colnames(src)) suppressWarnings(as.numeric(as.character(src[,cn]))) else rep(NA_real_, npk)
  }))
  names(mainres) <- c(addpars[["nametag"]], mets)
  new_mets <- which(names(mainres) %in% c("SN", "NM", "RRT") & seq_along(mainres) > 1)
  mainres[new_mets] <- lapply(mainres[new_mets], function(x) { x[!is.finite(x)] <- NA_real_; x })

  #Remove metrics which are missing for every peak; a report needs at least one. The plates per metre stay (empty, with a
  #note) when they could not be calculated, unless no other metric is left
  allna <- vapply(mainres[-1], function(x) all(is.na(x)), logical(1))
  nm_empty <- "NM" %in% mets && allna[["NM"]] && !all(allna)
  mainres_rm <- which(allna & !(mets %in% "NM" & nm_empty)) + 1
  if(length(mainres_rm)>0) {
    mainres <- mainres[-mainres_rm]
    mets <- mets[-(mainres_rm - 1)]
  }
  if(!length(mets)) {
    stop(structure(class = c("lcqc_report_no_metrics", "error", "condition"),
                   list(message = "None of the chosen metrics ('mets') were calculated for the reported peaks, so there are no results to report. Choose metrics that were calculated with 'chrom_tplate' (plate numbers) or 'chrom_asym' (As, Tf).",
                        call = NULL)))
  }

  #Optionally also compile extra column-specific parameters
  if(is.data.frame(input[["ext"]])) {
    exmetchk <- which(input[["ext"]][,"metric"] %in% exmets)
    exres <- as.list(input[["ext"]][exmetchk,"value"])
    names(exres) <- input[["ext"]][exmetchk,"metric"]
  } else exres <- "false"

  render_fname <- paste0("LC_Col_Report_", format(Sys.time(), "%Y-%m-%d %Hhr %Mmin %Ssec"), ".pdf")

  #ENGINE 1 (default): the report is drawn directly in R, no other software is needed
  if(engine == "grid") {
    dash <- "\u2013"
    fmt <- function(x, m) {
      out <- if(m %in% c("USP", "TAN", "EP", "AH", "S5", "EMG", "NM")) format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)
      else if(m == "SN") formatC(x, format = "f", digits = 1) else if(m == "RRT") formatC(x, format = "f", digits = 3)
      else formatC(x, format = "f", digits = 2)
      out[is.na(x) | !is.finite(x)] <- dash
      out
    }
    obs <- setNames(lapply(mets, function(m) fmt(as.numeric(mainres[[m]]), m)), mets)
    spec_show <- spec[intersect(mets, names(spec))]
    spec_show <- lapply(spec_show, as.character)
    #Column-specific metrics: their (translated) labels and units
    ext_show <- NULL
    if(is.list(exres) && length(exres)) {
      exl <- addpars[["extmets_labels"]]
      ext_lab <- vapply(names(exres), function(nm) as.character(if(!is.null(exl) && nm %in% names(exl)) exl[[nm]] else nm), character(1), USE.NAMES = FALSE)
      ext_unit <- lapply(names(exres), function(nm) {
        if(nm == "Linear Velocity") quote("(mm"~s^-1*")")
        else if(nm == "Permeability") quote("(mm"^2~s^-1~bar^-1*")")
        else if(nm == "Specific Permeability") quote("(mm"^2*")")
        else NULL
      })
      ext_show <- list(labels = ext_lab, units = ext_unit, values = format(round(unlist(exres), 3), trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
    }
    #Test mix: listed only when names or concentrations were given, or when there are few peaks
    tmix <- if(named || conc_given || npk <= 8) tmix_all else NULL
    logo_path <- if(is.na(clogo)) system.file("qmd_temp", "img", "lcqc_report_logo.png", package = "lcqc") else clogo
    #Notes under the results table: how the noise of the S/N ratios was measured (given in addpars$sn_note, or made from
    #the information of 'det'), the reference peak of the RRT, and plates per metre that could not be calculated
    sn_note <- NULL
    if("SN" %in% mets) {
      sn_note <- addpars[["sn_note"]]
      if(is.null(sn_note) || length(sn_note) != 1 || is.na(sn_note)) {
        dinf <- if(is.list(det[["results"]])) det[["results"]][["information"]] else det[["information"]]
        dinf <- if(is.character(dinf)) paste(dinf, collapse = "\n") else ""
        win <- regmatches(dinf, regexec("range of the blank injection over ([^ ]+) widths at half height", dinf))[[1]]
        sn_note <- if(length(win) == 2) sprintf(rlab[["sn_blank"]], win[2]) else rlab[["sn_sample"]]
      }
    }
    notes <- NULL
    if("RRT" %in% mets) {
      rref <- suppressWarnings(as.numeric(rrt[["ref"]]))
      if(length(rref) != 1 || is.na(rref)) rref <- num_of(rrt_res[which(num_of(rrt_res[,"rG"]) == 1)[1], "id"])
      if(length(rref) == 1 && !is.na(rref)) notes <- c(notes, sprintf(rlab[["rrt_ref"]], if(rref %in% which_pks) pnms[match(rref, which_pks)] else paste(rlab[["peak"]], rref)))
    }
    if("NM" %in% mets && all(is.na(mainres[["NM"]]))) notes <- c(notes, rlab[["nm_nolen"]])
    out <- file.path(expath, render_fname)
    .rpt_render(file = out, lang = lang, tpars = as.list(tpars), logo = if(logo_ok) .rpt_logo(logo_path) else NULL, cplot = qcplot, asprat = asprat,
                res = list(names = pnms, obs = obs, spec = spec_show), ext = ext_show,
                tpa = if(length(tplt)) list(plots = tplt, legend = unname(tpa_leglabs), cols = unname(tpa_cols), ltys = c("dashed", "solid", "dotted"),
                                            asp = if(is.na(asprat_tpa)) 0.55 else asprat_tpa) else NULL,
                fontsize = fontsize, nametag = addpars[["nametag"]], tmix = tmix, sn_note = sn_note, notes = notes,
                footer_note = footer_note)
    return(invisible(out))
  }

  #ENGINE 2: the Quarto template (needs Quarto and LaTeX; kept for those who use a customised template)
  tmpath <- list.files(system.file("qmd_temp", package = "lcqc"), full.names = TRUE, pattern = if(is.na(tmfile)) "\\.qmd$" else paste0(tmfile, ".qmd"))
  if(length(tmpath) != 1 || !file.exists(tmpath)) stop("The Quarto template .QMD file does not exist! Check the filepath...")
  #The Quarto engine needs packages that the default engine does not (listed in Suggests), and the Quarto program
  qpkgs <- c("quarto", "flextable", "tibble", "knitr", "glue", "ggpubr", "fs")
  qmiss <- qpkgs[!vapply(qpkgs, requireNamespace, logical(1), quietly = TRUE)]
  if(length(qmiss)) stop("The 'quarto' report engine needs the R package(s) ", paste0("'", qmiss, "'", collapse = ", "),
                         ". Install them (install.packages()), or use the default engine (engine = \"grid\").", call. = FALSE)
  #The template is rendered from a temporary copy, so nothing is written into the (possibly read-only) package
  #folder; the copy is removed when the function ends, whether or not the render succeeds
  workdir <- tempfile("lcqc_qmd_")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE), add = TRUE)
  file.copy(dirname(tmpath), workdir, recursive = TRUE)
  tmpath <- file.path(workdir, basename(dirname(tmpath)), basename(tmpath))
  imgpath <- paste0(dirname(tmpath), "/img")
  #The template shows img/custom_logo.jpg: the chosen logo (or the LCQC logo) is converted to JPEG on a white background
  #(a large picture is scaled down; a logo that cannot be read is replaced by a blank picture)
  logo_src <- if(is.na(clogo)) file.path(imgpath, "lcqc_report_logo.png") else clogo
  logo_img <- if(logo_ok) magick::image_scale(magick::image_read(logo_src)[1], "800x800>") else magick::image_blank(10, 10, "white")
  magick::image_write(magick::image_background(logo_img, "white"),
                      file.path(imgpath, "custom_logo.jpg"), format = "jpeg", quality = 95)
  clogo <- "true"
  tpars["lcqc_ver"] <- tryCatch(as.character(utils::packageVersion("lcqc")), error = function(e) "")
  plst <- list(qcplot = qcplot)
  if(length(tplt)) {
    #Extract and export plot legend with translated labels
    tpa_expl <- tplt[[1]] +
      theme(legend.position = "right",
            legend.box.background = element_blank(),
            legend.key.width = unit(1.2, "cm"),
            legend.key.height = unit(0.5, "cm"),
            legend.text = element_text(size = 12, margin = margin(r = 15)),
            legend.spacing.y = unit(0.3, "cm"),
            legend.direction = "vertical",
            legend.box.margin = margin(5, 5, 5, 5)) +
      guides(colour = guide_legend(ncol = 1, byrow = TRUE))
    tpa_leg <- ggpubr::as_ggplot(ggpubr::get_legend(tpa_expl))
    #Dimensions based on the longest legend label
    ggsave(filename = "tpa_leg.png", plot = tpa_leg, path = imgpath,
           width = max(4, 1.5 + max(nchar(tpa_leglabs)) * 0.12), height = 1.8, units = "in", dpi = 300)
    knitr::plot_crop(paste0(imgpath, "/tpa_leg.png"))
    for(i in seq_along(tplt)) plst[[paste0("tpa_",i)]] <- tplt[[i]]
  }
  pltdims <- c(8.02, 8.02)
  tpafnms <- c()
  for(i in seq_along(plst)) {
    pltnm <- paste0(names(plst)[i], ".png")
    ggsave(filename = pltnm,
           plot = plst[[i]],
           path = imgpath,
           height = if(names(plst)[i]=="qcplot") pltdims[2]*asprat else pltdims[2],
           width = pltdims[1],
           units = "in",
           dpi = 300)
    #Crop the white space from the plot via ImageMagick
    knitr::plot_crop(paste0(imgpath, "/", pltnm))
    if(grepl("tpa_", names(plst)[i])) tpafnms <- append(tpafnms, pltnm)
  }
  tpars["tmix"] <- paste(tmix_all, collapse = "\n")
  #Missing values cannot be passed to the template as such: they are passed as the text "NA" (shown as an empty cell)
  mainres[-1] <- lapply(mainres[-1], function(x) ifelse(is.na(x), "NA", format(x, digits = 15, trim = TRUE)))
  #A text field given as NA is passed as empty text (the template shows a dash, as the default engine does)
  tpars <- lapply(as.list(tpars), function(x) if(length(x) == 1 && is.na(x)) "" else x)
  quarto::quarto_render(input = tmpath,
                        output_format = "pdf",
                        output_file = render_fname,
                        execute_params = list(clogo = clogo,
                                              tpath = if(length(tpafnms)==0) "false" else as.list(tpafnms),
                                              tpars = as.list(tpars),
                                              mainmets = mainres, spec = spec, extmets = exres, metfont = fontsize,
                                              addpars = addpars),
                        quiet = "default")

  #Move the output file to a custom directory (file is also removed from working directory)
  outdir <- file.path(dirname(tmpath), render_fname)
  fs::file_move(outdir, expath)
  invisible(file.path(expath, render_fname))
}
