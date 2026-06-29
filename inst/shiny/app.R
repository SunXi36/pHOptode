# ===========================================================================
# pHOptode - Standalone Shiny Application
# Can be launched directly with: shiny::runApp('path/to/inst/shiny')
# Author: Xi Sun, Yunnan Academy of Agricultural Sciences (sunxi_36@163.com)
# ===========================================================================

# Source package functions if running standalone (not as installed package)
if (!requireNamespace("pHOptode", quietly = TRUE)) {
  # Running from source - source the R files
  r_dir <- file.path(dirname(getwd()), "R")
  r_files <- list.files(r_dir, pattern = "\\.R$", full.names = TRUE)
  for (f in r_files) source(f, local = FALSE)
}

cat("\n============================================\n")
cat("  pHOptode v1.0\n")
cat("  \u5E73\u9762\u5149\u6781pH\u9AD8\u5206\u8FA8\u7387\u6210\u50CF\u5904\u7406\u7CFB\u7EDF\n")
cat("============================================\n\n")

# Launch the app
shiny::shinyApp(ui = pHOptode_ui(), server = pHOptode_server)
