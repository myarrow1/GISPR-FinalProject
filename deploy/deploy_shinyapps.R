#===========================================================
# Deploy the dashboard (app/) to shinyapps.io.
#
# One-time setup:
#   1. Create a free account at https://www.shinyapps.io
#   2. In shinyapps.io: Account > Tokens > Show, and copy the rsconnect::setAccountInfo()
#      command it shows. Run it once in the R console (it holds your secret token, so
#      do not save it in this file or commit it).
#   3. install.packages("rsconnect")
#
# Then run this script whenever the app or its data change. The app data in app/data/
# must be up to date first: run scripts/13_app_data.R.
#
# Afterwards, put the app's address (https://<account>.shinyapps.io/night-transit/) in
# dashboard_url at the top of index.qmd and render the notebook again.
#===========================================================
library(rsconnect)
library(here)
i_am("deploy/deploy_shinyapps.R")

deployApp(
  appDir   = here("app"),
  appName  = "night-transit",
  appTitle = "Night Transit Service Dashboard",
  forceUpdate = TRUE
)
