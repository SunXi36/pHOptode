# ===========================================================================
# pHOptode - Package Entry Point
# Launch the interactive Shiny GUI
# Author: Xi Sun, Yunnan Academy of Agricultural Sciences (sunxi_36@163.com)
# ===========================================================================

#' Launch pHOptode Shiny Application
#'
#' Starts the interactive graphical user interface for planar optode
#' pH image processing. The GUI provides a step-by-step workflow:
#' \enumerate{
#'   \item Load fluorescence image and set resolution
#'   \item Build calibration curve via interactive point-clicking
#'   \item Compute and adjust pH distribution map
#'   \item Extract point values from the pH map
#'   \item Extract line transect profiles
#' }
#'
#' @return Launches a Shiny application in the default browser.
#' @export
#'
#' @examples
#' \dontrun{
#' library(pHOptode)
#' run_pHOptode()
#' }
run_pHOptode <- function() {
  # Load the UI and server from package internals
  ui     <- pHOptode_ui()
  server <- pHOptode_server

  cat("\n============================================\n")
  cat("  pHOptode v1.0 - \u5E73\u9762\u5149\u6781pH\u9AD8\u5206\u8FA8\u7387\u6210\u50CF\u5904\u7406\u7CFB\u7EDF\n")
  cat("  \u4F5C\u8005: \u5B59\u66E6 (Xi Sun), \u4E91\u5357\u7701\u519C\u4E1A\u79D1\u5B66\u9662\n")
  cat("  \u90AE\u7BB1: sunxi_36@163.com\n")
  cat("============================================\n\n")

  shiny::shinyApp(ui = ui, server = server)
}
