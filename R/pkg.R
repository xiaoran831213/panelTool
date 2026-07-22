#' Panel Data Tool
#'
#' @description
#' The \pkg{paneltool} package aligns irregularly timed longitudinal visits into
#' panels of pre-specified intervals, provides diagnostic summary of the panels,
#' and re-organize longitudinal data into wide-format panel data.
#' 
#' @details
#' Key functions:
#' \itemize{
#'   \item\code{\link{psp_new}}: align longitudinal data to a catalog of panels.
#'   \item\code{\link{psp_sum}}: summary statistics for panels in a catalog.
#'   \item\code{\link{psp_exc}}: extract panel stats as wide-formatted matrices.
#'   \item\code{\link{psp_lag}}: wide-format the lags between panels as columns.
#'   \item\code{\link{psp_org}}: wide-format longitudinal data as panel columns.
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
#' @name paneltool
#' @keywords internal
"_PACKAGE"
