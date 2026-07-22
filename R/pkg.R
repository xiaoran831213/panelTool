#' Panel Data Tool
#'
#' @description
#' The \pkg{panelTool} package aligns irregularly timed longitudinal visits into
#' panels of pre-specified intervals, provides diagnostic summary of the panels,
#' and re-organize longitudinal data into wide-format panel data.
#' 
#' @details
#' Key functions:
#' \itemize{
#'   \item\code{\link{panel_scan}}: align longitudinal assessments to panels.
#'   \item\code{\link{panel_wide_meta}}: show panel metadata in wide-format.
#'   \item\code{\link{panel_wide_data}}: save variables as panels in wide-format.
#'   \item\code{\link{panel_summary}}: summarize panels.
#' }
#'
#' @references
#' For methodological background on pseudo-panels, see:
#' \itemize{
#'   \item Deaton, A. (1985). Panel data from time series of cross-sections.
#'         Journal of Econometrics, 30(1-2), 109-126.
#'   \item Verbeek, M. (2008). Pseudo-panels and repeated cross-sections.
#'         In The Econometrics of Panel Data (pp. 369-383). Springer.
#' }
#'
#' @docType package
#' @name panelTool
#' @keywords internal
"_PACKAGE"
