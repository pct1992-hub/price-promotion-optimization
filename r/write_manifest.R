# Lists the files and R packages that the hosted Shiny app needs, in manifest.json. Posit Connect Cloud installs them.
# Author: Peter Thompson
# Run from the project folder after changing the app or its packages: Rscript r/write_manifest.R
used <- c("app.R", "r/_disable_autoload.R", "r/app.R", "r/app_functions.R", "r/plan_functions.R",
          paste0("shared/", c("plan_inputs", "promotion_depths", "share_estimates", "category_estimates", "draws"), ".csv"))
stopifnot(file.exists(used))
rsconnect::writeManifest(appDir = ".", appFiles = used)
