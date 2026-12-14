# ORD output files -------------------------------------------------------------
# From OasisPlatform 2.5.x only ORD outputs are produced (#339). Their file names (e.g. gul_S1_ept.csv) and
# columns (SummaryId, EPCalc, EPType, ...) differ from the ktools-style files the dashboard was written for
# (gul_S1_leccalc_full_uncertainty_aep.csv with summary_id, type, return_period, loss). The functions here
# describe ORD files with the dashboard's report names and convert their content to the ktools-style columns,
# so the plots and summaries work unchanged for both.

#' ord_reports
#' @description ORD output tables and the dashboard reports they hold. An `ept` file holds several EP curves,
#'   told apart by its `EPType` (1 OEP, 3 AEP) and `EPCalc` (1 mean damage ratio, 2 full uncertainty,
#'   3 per sample mean, 4 sample mean) columns. `flag` is the `ord_output` setting that turns the report on.
#' @format \code{data.frame} with one row per report.
#' @export
ord_reports <- data.frame(
  table = c(rep("ept", 6), "psept", "psept", "palt", "altmeanonly", "alct",
            "selt", "qelt", "melt", "splt", "qplt", "mplt"),
  report = c("EPT Full Uncertainty AEP", "EPT Full Uncertainty OEP",
             "EPT Mean Sample AEP", "EPT Mean Sample OEP",
             "EPT per Sample Mean AEP", "EPT per Sample Mean OEP",
             "Psept AEP", "Psept OEP", "ALT Period", "ALT Mean Only", "ALCT Convergence",
             "ELT Sample", "ELT Quantile", "ELT Moment", "PLT Sample", "PLT Quantile", "PLT Moment"),
  flag = c("ept_full_uncertainty_aep", "ept_full_uncertainty_oep",
           "ept_mean_sample_aep", "ept_mean_sample_oep",
           "ept_per_sample_mean_aep", "ept_per_sample_mean_oep",
           "psept_aep", "psept_oep", "alt_period", "alt_meanonly", "alct_convergence",
           "elt_sample", "elt_quantile", "elt_moment", "plt_sample", "plt_quantile", "plt_moment"),
  ep_type = c(3, 1, 3, 1, 3, 1, 3, 1, rep(NA, 9)),
  ep_calc = c(2, 2, 4, 4, 3, 3, rep(NA, 11)),
  stringsAsFactors = FALSE
)

# EPCalc of the mean damage ratio rows, the analytical (type 1) curve that goes with each EPT report
ORD_EPCALC_MEANDR <- 1

#' parse_output_filename
#' @description Split an output file name such as \code{gul_S1_ept.csv} or \code{rl_IP1_S2_palt.parquet}
#'   into its perspective, summary set and table.
#' @param x File name.
#' @return \code{list} with \code{perspective}, \code{summary_set} (integer, \code{NA} if there is none) and
#'   \code{table}.
#' @export
parse_output_filename <- function(x) {
  stem <- sub("\\.[^.]*$", "", basename(as.character(x)))
  tokens <- unlist(strsplit(stem, split = "_"))
  s_idx <- which(grepl("^S[0-9]+$", tokens))[1]
  if (is.na(s_idx) || s_idx == length(tokens)) {
    return(list(perspective = tokens[1], summary_set = NA_integer_, table = NA_character_))
  }
  list(perspective = tokens[1],
       summary_set = as.integer(sub("^S", "", tokens[s_idx])),
       table = paste(tokens[(s_idx + 1):length(tokens)], collapse = "_"))
}

#' ord_file_reports
#' @description Dashboard reports held by an ORD output table.
#' @param table ORD table, e.g. "ept".
#' @param ord_output The summary's \code{ord_output} settings. For tables holding several reports (ept, psept)
#'   only the reports turned on are returned, or all of them if the settings don't say.
#' @return Character vector of report names, empty if \code{table} isn't an ORD table.
#' @export
ord_file_reports <- function(table, ord_output = NULL) {
  rows <- ord_reports[ord_reports$table == table, ]
  if (nrow(rows) > 1 && length(ord_output) > 0) {
    on <- vapply(rows$flag, function(f) isTRUE(ord_output[[f]]), logical(1))
    if (any(on)) rows <- rows[on, ]
  }
  rows$report
}

#' ord_as_legacy
#' @description Convert the content of an ORD output file to the ktools-style columns the dashboard uses,
#'   keeping only the rows of \code{report} (an EPT file holds several reports).
#'   Files without ORD columns are returned unchanged.
#' @param df Content of the output file.
#' @param report Dashboard report name, e.g. "EPT Full Uncertainty AEP".
#' @return \code{data.frame}.
#' @export
ord_as_legacy <- function(df, report = NULL) {
  if (is.null(df) || is.null(report) || !("SummaryId" %in% names(df))) {
    return(df)
  }
  spec <- ord_reports[ord_reports$report == report, ]
  if (nrow(spec) == 0) {
    return(df)
  }
  df <- as.data.frame(df)
  if (spec$table == "ept") {
    # each report is the sample-based curve of its EPCalc (type 2) with the mean damage ratio curve (type 1)
    df <- df[df$EPType == spec$ep_type & df$EPCalc %in% c(ORD_EPCALC_MEANDR, spec$ep_calc), ]
    out <- data.frame(summary_id = df$SummaryId,
                      type = ifelse(df$EPCalc == ORD_EPCALC_MEANDR, 1L, 2L),
                      return_period = df$ReturnPeriod,
                      loss = df$Loss)
  } else if (spec$table == "psept") {
    df <- df[df$EPType == spec$ep_type, ]
    out <- data.frame(summary_id = df$SummaryId, sidx = df$SampleId,
                      return_period = df$ReturnPeriod, loss = df$Loss)
  } else if (spec$table %in% c("palt", "altmeanonly")) {
    out <- data.frame(summary_id = df$SummaryId, type = df$SampleType, mean = df$MeanLoss)
    if ("SDLoss" %in% names(df)) out$standard_deviation <- df$SDLoss
  } else {
    # other tables: same columns, ktools-style names (SummaryId -> summary_id, ...)
    out <- df
    names(out) <- tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", names(out)))
  }
  rownames(out) <- NULL
  out
}
