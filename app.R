# Starts the Shiny app when it is hosted online. The app itself is r/app.R.
# Author: Peter Thompson
# Posit Connect Cloud needs app.R and manifest.json together in the project folder, because the app also reads shared/.
source(file.path("r", "app.R"))$value
