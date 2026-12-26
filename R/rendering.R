#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Render a .PDF of key data from 'chrom_skim', 'chrom_tplate', and 'chrom_asym'
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION A: Show definitions of text parameters to 'lcqc_render'
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @rdname lcqc_render
#' @export
render_defs <- function() {
  return(setNames(data.frame(list(Parameter = c("sn", "pn", "desc", "bn", "dnum", "oper", "mp", "sp", "bp", "flow", "temp", "inj", "detect", "instr", "unitc", "tform"),
                                  Name = c("Serial Number", "Part Number", "Description", "Batch Number", "Document Number", "Operator", "Mobile Phase",
                                           "Storage Phase", "Back Pressure", "Flow Rate", "Column Temperature", "Injection Volume", "Detection", "Instrument",
                                           "Concentration Unit", "Time (Formatted)"),
                                  Example = c("C18-2024000001", "L-C182546510", "AC-C18 Column\n(250x4.6 mm, 5 micron, 10 nm)", "20240000001", "LC-C18-20240000001",
                                              "Deniz Can Koseoglu", "70:30 MeOH:Water", "80:20 (volumetric) IPA:Water", "126 bar", "1.0 mL/min", "30 \u00b0C", "20 microL",
                                              "UV 254 nm", "HPLC-01", "ppm", "Apr 14, 2024 (01:19:04)"))), c("Parameter", "Name", "Example")))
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
#' header repeated, a long test mix is printed as wrapped text, and the TPA plots fill as many pages as they need (a page
#' that continues them starts with the section heading, marked as continued, and the legend).
#' Numbers are printed in the number format of the report language: 1,234.5 in English, 1 234,5 in Russian and
#' 1.234,5 in Turkish (the results, the limits, the column-specific metrics, the axes of the plots and the TPA subtitles;
#' decimal points typed in the back pressure, flow rate, temperature and injection volume, and in the concentrations, are
#' written as decimal commas in Russian and Turkish).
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
#' \item Detection, e.g. the wavelength \code{"detect"} (optional: listed only when given)
#' \item Instrument \code{"instr"} (optional: listed only when given)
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
#' An empty list (default) leaves the specification out. The results are one table, the limits in a muted blue: when all
#' its columns fit the page at the font size, each metric with limits has a "Value" and a "Limit" column; otherwise
#' each limit is on a second line of the cell of its value, in a smaller font, marked by "limit" under the peak name.
#' The fit is judged with room for the usual widest results of each metric, so that the same metrics and limits keep
#' one layout from column to column.
#' A value outside its specification is printed in dark red (bold). A limit is written \code{">5000"}, \code{">= 5000"} (or with the sign \eqn{\ge}, or \code{"NLT 5000"}),
#' \code{"<"}, \code{"<="} (\code{"NMT"}), or as a range \code{"0.8-1.2"}; it is printed with a space after its sign, a
#' range with an en dash, and its numbers in the number format of the report language. The numbers of a limit are read
#' in the number format of the report language: one comma is a decimal comma in Russian and Turkish (\code{"0,950"}), a
#' dot followed by exactly three digits is a thousands separator in Turkish (\code{"10.000"}), and a comma followed by
#' exactly three digits is one in English (\code{"10,000"}); for the plate numbers and plates per metre (whole numbers)
#' one comma or dot followed by exactly three digits is a thousands separator in every language. An empty limit
#' (\code{""} or \code{"-"}) leaves the value of that peak without one. A value is judged as it is
#' printed: it is rounded (halves away from zero) to the decimals it is printed with, or to those of its limit when the
#' limit has more (the value is then printed with them), before it is compared with the limit; so a value printed equal to
#' an inclusive limit passes, and 1.60 is below \code{"<2"}. A limit that cannot be read (e.g. a text) is printed as typed
#' and not evaluated. The report has no pass/fail column, overall
#' verdict or notes under the table.
#' @param mets A \code{character} vector of theoretical plate (\emph{N}) and asymmetry metrics to display in the report.
#' Possible metrics are: the harmonized USP/EP/JP half-height \emph{N} (\code{"USP"}), the tangent-width \emph{N} of the USP before
#' 2022 (\code{"TAN"}), European Pharmacopoeia \emph{N} (\code{"EP"}, the same equation as \code{"USP"}), Area-Height \emph{N} (\code{"AH"}),
#' sigma-5 \emph{N} (\code{"S5"}), Exponentially-Modified Gaussian \emph{N} (\code{"EMG"}), the asymmetry factor at 10% height
#' (\code{"As"}, \eqn{b/a}), and/or the USP/EP symmetry (tailing) factor at 5% height (\code{"Tf"}), or \code{"all"} (all of these
#' except \code{"EP"}, the same equation as \code{"USP"}). A metric that is missing from \code{tpl} or \code{sym}
#' for every reported peak is left out of the table (\code{"Tf"} and \code{"As"} always when \code{sym} is not given).
#' Five further per-peak metrics can be chosen by name (they are not part of \code{"all"}): the signal-to-noise ratio
#' \code{"SN"} (\eqn{S/N = 2H/h}, column \code{sn_ratio} of the peak table of \code{det}; shown as \emph{S/N}), the plates per metre
#' \code{"NM"} (\eqn{N/L = 1000/HETP} from the USP half-height plate number and the column length, i.e. column \code{HETP_USP}
#' of \code{tpl}; shown as \emph{N}/m (USP)), the unadjusted relative retention \code{"RRT"} (\eqn{r_G = t_{Ri}/t_{Rst}},
#' column \code{rG} of \code{rrt}), the retention factor \code{"K"} (\eqn{k = (t_R - t_0)/t_0}, column \code{k} of \code{rrt};
#' shown as \emph{k}) and the resolution \code{"RS"} to the previous peak (the harmonized half-height resolution of USP <621>,
#' Ph. Eur. 2.2.46 and JP, \eqn{R_s = 1.18 (t_{R2} - t_{R1})/(W_{0.5,1} + W_{0.5,2})}, column \code{res_W50_1} of \code{rs}, from the
#' pair that ends with the peak and starts with the nearest earlier peak; shown as \emph{R}s). They are left out like the other
#' metrics when \code{det}, \code{rrt} or \code{rs} is not given, or \code{"NM"} without a column length (\code{len} of
#' \code{\link{chrom_tplate}}). A peak without a value (e.g. the first peak for \code{"RS"}, or the dead-time peak) shows a dash.
#' The plate number from statistical moments \code{"MOM"} (column \code{N_MOM} of \code{tpl}) and the plate numbers corrected
#' for the instrument's extra-column volume and variance \code{"NC_USP"}, \code{"NC_TAN"}, \code{"NC_EP"}, \code{"NC_AH"},
#' \code{"NC_S5"}, \code{"NC_EMG"} and \code{"NC_MOM"} (columns \code{Nc_USP} etc. of \code{tpl}; shown as \emph{N}c) are
#' also chosen by name (LCQC 1.5.0); they are left out when \code{\link{chrom_tplate}} did not calculate them (method
#' \code{"MOM"}; \code{ec_var} and \code{flow} for the corrected plate numbers).
#' At most 7 metrics fit in the table (\code{.rpt_max_mets}, from the page width at the default font size, with room for the
#' peak names): more metrics with results give an error of class \code{"lcqc_report_too_many_metrics"}.
#' When none of the chosen metrics is available, the function stops with an error of class \code{"lcqc_report_no_metrics"}.
#' @param exmets \strong{Optional} \code{character} vector of \strong{additional} column-specific metrics to display
#' at the bottom of the first page. \strong{Only relevant if} \code{ext} is provided (except \code{"Peak Capacity"}).
#' Possible values are \code{"Linear Velocity"}, \code{"Packing Porosity"}, \code{"Flow Resistance"}, \code{"Permeability"}
#' and/or \code{"Specific Permeability"}, or \code{"all"}. They are printed with 2 decimals (linear velocity in mm/s, packing
#' porosity, permeability in mm\eqn{^2} s\eqn{^{-1}} bar\eqn{^{-1}}), the flow resistance as a whole number and the specific
#' permeability in units of \eqn{10^{-8}} mm\eqn{^2} with 2 decimals; the units are written in Cyrillic in Russian.
#' \code{"Peak Capacity"} (LCQC 1.5.0) is the gradient peak capacity of \code{tpl} (\code{\link{chrom_tplate}} with a gradient
#' time \code{tg}), printed as a whole number; it needs no \code{ext}, and is left out when it was not calculated.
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
#' for the default engine, \code{extmets_labels} (translated labels of the \code{exmets}). The y axis title of
#' \code{chrom_labs} and \code{tpa_labs} may name the detector unit, e.g. \code{"Signal (mAU)"}. (\code{sn_note}, the note
#' under the results table of earlier versions, is no longer printed.) Elements that are not given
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
#' @param rrt \strong{Optional} output of \code{\link{chrom_retf}} for the retention factors of the metric \code{"K"} and, when
#' it was calculated with a reference peak (argument \code{ref}), the relative retention of the metric \code{"RRT"}
#' (\code{NA}, default: none). A reported peak without a value (e.g. the dead-time peak) shows a dash.
#' @param rs \strong{Optional} output of \code{\link{chrom_res}} for the resolution of the metric \code{"RS"} (\code{NA},
#' default: none); it needs the harmonized half-height resolution (\code{res_W50_1}, method \code{"all"} or \code{"W50_1"}).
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
                        footer_note = NULL, rs = NA) {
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
  if(given(rs) && !(is.list(rs) && is.data.frame(rs[["results"]]))) stop("Argument 'rs' must be the output of 'chrom_res'!")
  if(!given(det)) det <- NA
  if(!given(rrt)) rrt <- NA
  if(!given(rs)) rs <- NA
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
  parnms <- c("sn", "pn", "desc", "bn", "dnum", "oper", "mp", "sp", "bp", "flow", "temp", "inj", "detect", "instr", "unitc", "tform")
  defpars <- setNames(c(rep("", 15),"default"), parnms)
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
    if(add_pnums) pnms <- paste0(which_pks, ": ", pnms)
    pnms[unnamed] <- ptpa[unnamed] <- paste(rlab[["peak"]], which_pks[unnamed])
  }
  conc_given <- !all(noname(pconcs))
  if(!conc_given) pconcs <- rep(NA, npk) else if(length(pconcs) != npk) {
    stop("The number of peak concentrations ('pconcs') must be equal to the number of reported peaks ('which_pks')!")
  }
  #Test mix: 'name (concentration unit)', or the name alone when the concentration is not given
  unitc <- if(.rpt_blank(tpars[["unitc"]])) "" else paste0(" ", trimws(tpars[["unitc"]]))
  #(a concentration typed as a number, read in the number format of the report language (.rpt_read_num), is written in
  #it with its decimals; numeric concentrations, as R writes them, have a decimal point)
  conc_lang <- if(is.numeric(pconcs)) "en" else lang
  conc_txt <- vapply(pconcs, function(x) {
    x <- trimws(as.character(x)); v <- if(engine == "grid" && !is.na(x)) .rpt_read_num(sub("^-", "", x), conc_lang) else NULL
    if(is.null(v) || startsWith(x, "-")) x else .rpt_num(v$value, v$digits, lang, group = FALSE)
  }, character(1), USE.NAMES = FALSE)
  tmix_all <- ifelse(noname(pconcs), pnms, paste0(pnms, " (", conc_txt, unitc, ")"))
  metnms <- c("USP", "TAN", "EP", "AH", "S5", "EMG", "Tf", "As")
  exmetnms <- c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability", "Specific Permeability",
                "Peak Capacity")
  #("all": every plate and asymmetry metric except EP, the same equation as USP since LCQC 1.2.0)
  if(any(mets %in% "all")) mets <- c(setdiff(metnms, "EP"), mets[mets %in% c("SN", "NM", "RRT", "K", "RS", .rpt_new_plate_mets)])
  mets <- unique(mets)
  #(the signal-to-noise ratio, plates per metre, relative retention, retention factor and resolution, the plate number
  #from statistical moments and the plate numbers corrected for the instrument are chosen by name: they are not part
  #of "all")
  metnms <- c(metnms, "SN", "NM", "RRT", "K", "RS", .rpt_new_plate_mets)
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
  tplt <- list(); tsubs <- list()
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
      #(a percentage written as in the report language: 14% in English, 14 % in Russian, %14 in Turkish)
      pct <- function(v) if(engine != "grid") paste(v, "%") else switch(lang, tr = paste0("%", v), ru = paste0(v, "\u00a0%"), paste0(v, "%"))
      #(a number of the original subtitle, written by R with a decimal point, in the number format of the report language,
      #with its decimals)
      loc <- function(v) { r <- if(engine == "grid") .rpt_read_num(v) else NULL; if(is.null(r)) v else .rpt_num(r$value, r$digits, lang) }
      for(i in seq_along(tplt)) {
        #Rebuild the subtitle with the (translated) labels and the numbers of the original subtitle
        original_subtitle <- tplt[[i]]$labels$subtitle
        resid_sum <- sub(".*Absolute Residual Sum: ([0-9.]+).*", "\\1", original_subtitle)
        fronting <- sub(".*Fronting: ([0-9.]+).*", "\\1", original_subtitle)
        tailing <- sub(".*Tailing: ([0-9.]+).*", "\\1", original_subtitle)
        tsubs[[i]] <- c(paste0(addpars[["tpa_labs"]][["resid"]], ": ", loc(resid_sum)),
                        paste0(addpars[["tpa_labs"]][["front"]], ": ", pct(loc(fronting))),
                        paste0(addpars[["tpa_labs"]][["tail"]], ": ", pct(loc(tailing))))
        translated_subtitle <- paste(tsubs[[i]], collapse = "; ")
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
  rrt_res <- if(is.list(rrt) && is.data.frame(rrt[["results"]]) && "id" %in% colnames(rrt[["results"]])) rrt[["results"]] else NULL
  retf_col <- function(cn) if(!is.null(rrt_res) && cn %in% colnames(rrt_res)) num_of(rrt_res[match(which_pks, num_of(rrt_res[,"id"])), cn]) else rep(NA_real_, npk)
  #(the resolution of a peak to the previous one: the pair that ends with the peak and starts with the nearest earlier peak)
  rs_res <- if(is.list(rs) && is.data.frame(rs[["results"]]) && all(c("id1", "id2", "res_W50_1") %in% colnames(rs[["results"]]))) rs[["results"]] else NULL
  rs_of <- function(p) {
    if(is.null(rs_res)) return(NA_real_)
    id1 <- num_of(rs_res[,"id1"]); id2 <- num_of(rs_res[,"id2"])
    k <- which(id2 == p & id1 < p)
    if(!length(k)) return(NA_real_)
    num_of(rs_res[k[which.max(id1[k])], "res_W50_1"])
  }
  mainres <- c(list(pnms), lapply(mets, function(x) {
    if(x == "SN") return(if(is.data.frame(pe) && all(c("peak", "sn_ratio") %in% colnames(pe))) num_of(pe[match(which_pks, num_of(pe[,"peak"])), "sn_ratio"]) else rep(NA_real_, npk))
    if(x == "NM") return(if("HETP_USP" %in% colnames(input[["tpl"]])) 1000/num_of(input[["tpl"]][,"HETP_USP"]) else rep(NA_real_, npk))
    if(x == "RRT") return(retf_col("rG"))
    if(x == "K") return(retf_col("k"))
    if(x == "RS") return(vapply(which_pks, rs_of, numeric(1)))
    plate <- x %in% c("USP", "TAN", "EP", "AH", "S5", "EMG", "MOM")
    cn <- if(plate) paste0("N_", x) else if(startsWith(x, "NC_")) paste0("Nc_", substring(x, 4)) else x
    src <- if(plate || startsWith(x, "NC_")) input[["tpl"]] else input[["sym"]]
    if(is.data.frame(src) && cn %in% colnames(src)) suppressWarnings(as.numeric(as.character(src[,cn]))) else rep(NA_real_, npk)
  }))
  names(mainres) <- c(addpars[["nametag"]], mets)
  new_mets <- which(names(mainres) %in% c("SN", "NM", "RRT", "K", "RS") & seq_along(mainres) > 1)
  mainres[new_mets] <- lapply(mainres[new_mets], function(x) { x[!is.finite(x)] <- NA_real_; x })

  #Remove metrics which are missing for every peak; a report needs at least one
  allna <- vapply(mainres[-1], function(x) all(is.na(x)), logical(1))
  mainres_rm <- which(allna) + 1
  if(length(mainres_rm)>0) {
    mainres <- mainres[-mainres_rm]
    mets <- mets[-(mainres_rm - 1)]
  }
  if(!length(mets)) {
    stop(structure(class = c("lcqc_report_no_metrics", "error", "condition"),
                   list(message = "None of the chosen metrics ('mets') were calculated for the reported peaks, so there are no results to report. Choose metrics that were calculated with 'chrom_tplate' (plate numbers) or 'chrom_asym' (As, Tf).",
                        call = NULL)))
  }
  #The results table holds at most .rpt_max_mets metrics besides the peak names (see report_pdf.R)
  if(length(mets) > .rpt_max_mets) {
    stop(structure(class = c("lcqc_report_too_many_metrics", "error", "condition"),
                   list(message = paste0("At most ", .rpt_max_mets, " metrics fit in the results table of the report, but ", length(mets),
                                         " of the chosen metrics ('mets') have results (", paste(mets, collapse = ", "), "). Choose at most ",
                                         .rpt_max_mets, " metrics."),
                        max = .rpt_max_mets, n = length(mets), call = NULL)))
  }

  #Optionally also compile extra column-specific parameters (those of 'ext', and the gradient peak capacity of 'tpl'
  #when it was calculated)
  exres <- list()
  if(is.data.frame(input[["ext"]])) {
    exmetchk <- which(input[["ext"]][,"metric"] %in% exmets)
    exres <- as.list(input[["ext"]][exmetchk,"value"])
    names(exres) <- input[["ext"]][exmetchk,"metric"]
  }
  pcap <- if(is.data.frame(tpl[["pcap"]]) && "pcap" %in% colnames(tpl[["pcap"]])) num_of(tpl[["pcap"]][1, "pcap"]) else NA_real_
  if("Peak Capacity" %in% exmets && isTRUE(is.finite(pcap))) exres[["Peak Capacity"]] <- if(engine == "grid") pcap else round(pcap)
  if(!length(exres)) exres <- "false"

  render_fname <- paste0("LC_Col_Report_", format(Sys.time(), "%Y-%m-%d %Hhr %Mmin %Ssec"), ".pdf")

  #ENGINE 1 (default): the report is drawn directly in R, no other software is needed
  if(engine == "grid") {
    dash <- "\u2013"
    #Results in the number format of the report language: plate numbers and plates per metre as whole numbers, S/N with
    #1 decimal, RRT with 3, the others (As, Tf, k, Rs) with 2
    digits_of <- function(m) if(m %in% .rpt_int_mets) 0L else if(m == "SN") 1L else if(m == "RRT") 3L else 2L
    #Specifications: the limits as printed, and the values outside them. A value is judged as it is printed: a value
    #whose limit has more decimals than the metric is printed with those of the limit (.rpt_spec_fail).
    lim <- fail <- list(); cell_digits <- setNames(lapply(mets, function(m) rep(digits_of(m), npk)), mets)
    for(m in intersect(mets, names(spec))) {
      sp <- lapply(as.character(spec[[m]]), .rpt_spec, lang = lang, int = m %in% .rpt_int_mets)
      lim[[m]] <- vapply(sp, function(z) z$text, character(1))
      cell_digits[[m]] <- vapply(sp, function(z) if(z$type %in% c("gt", "ge", "lt", "le", "range")) max(digits_of(m), z$digits) else digits_of(m), numeric(1))
      fail[[m]] <- vapply(seq_len(npk), function(i) isTRUE(.rpt_spec_fail(as.numeric(mainres[[m]][i]), sp[[i]], digits_of(m))), logical(1))
    }
    obs <- setNames(lapply(mets, function(m) { o <- .rpt_num(as.numeric(mainres[[m]]), cell_digits[[m]], lang); o[is.na(o)] <- dash; o }), mets)
    #Column-specific metrics: their (translated) labels, units (in Cyrillic in Russian) and values (2 decimals; the flow
    #resistance and the peak capacity as whole numbers; the specific permeability in units of 1e-8 mm^2)
    ext_show <- NULL
    if(is.list(exres) && length(exres)) {
      exl <- addpars[["extmets_labels"]]
      mm <- rlab[["u_mm"]]; sec <- rlab[["u_s"]]; bar <- rlab[["u_bar"]]
      ext_lab <- vapply(names(exres), function(nm) as.character(if(!is.null(exl) && nm %in% names(exl)) exl[[nm]] else nm), character(1), USE.NAMES = FALSE)
      ext_unit <- lapply(names(exres), function(nm) {
        if(nm == "Linear Velocity") bquote("("*.(mm)~.(sec)^-1*")")
        else if(nm == "Permeability") bquote("("*.(mm)^2~.(sec)^-1~.(bar)^-1*")")
        else if(nm == "Specific Permeability") bquote("("*10^-8~.(mm)^2*")")
        else NULL
      })
      ext_val <- vapply(names(exres), function(nm) {
        v <- as.numeric(exres[[nm]])
        if(nm == "Specific Permeability") v <- v/1e-8
        o <- .rpt_num(v, if(nm %in% c("Flow Resistance", "Peak Capacity")) 0L else 2L, lang)
        if(is.na(o)) dash else o
      }, character(1), USE.NAMES = FALSE)
      ext_show <- list(labels = ext_lab, units = ext_unit, values = ext_val)
    }
    #Test mix: listed only when names or concentrations were given, or when there are few peaks
    tmix <- if(named || conc_given || npk <= 8) tmix_all else NULL
    logo_path <- if(is.na(clogo)) system.file("qmd_temp", "img", "lcqc_report_logo.png", package = "lcqc") else clogo
    #Numbers of the method block typed with a decimal point (1.0 mL/min) are written with a decimal comma in Russian and
    #Turkish
    tp <- as.list(tpars)
    if(lang %in% c("ru", "tr")) {
      for(k in c("bp", "flow", "temp", "inj")) if(!.rpt_blank(tp[[k]])) tp[[k]] <- gsub("([0-9])\\.([0-9])", "\\1,\\2", as.character(tp[[k]]))
    }
    out <- file.path(expath, render_fname)
    .rpt_render(file = out, lang = lang, tpars = tp, logo = if(logo_ok) .rpt_logo(logo_path) else NULL,
                cplot = .rpt_local_axes(qcplot, lang), asprat = asprat,
                res = list(names = pnms, obs = obs, lim = lim, fail = fail), ext = ext_show,
                tpa = if(length(tplt)) list(plots = lapply(tplt, .rpt_local_axes, lang = lang), subs = tsubs, legend = unname(tpa_leglabs),
                                            cols = unname(tpa_cols), ltys = c("dashed", "solid", "dotted"),
                                            asp = if(is.na(asprat_tpa)) 0.55 else asprat_tpa) else NULL,
                fontsize = fontsize, nametag = addpars[["nametag"]], tmix = tmix, footer_note = footer_note)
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
