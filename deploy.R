################################################################################
# deploy.R — Deploy Sugar Land Operational Surveillance to shinyapps.io
#
# STEPS:
# 1. Create a free account at https://www.shinyapps.io/
# 2. Go to Account → Tokens → Show → Copy the rsconnect::setAccountInfo() line
# 3. Paste it below (replacing the placeholder)
# 4. Run this entire script in RStudio (Ctrl+Shift+Enter)
################################################################################

# Install rsconnect if needed
if (!requireNamespace("rsconnect", quietly = TRUE)) {
  install.packages("rsconnect")
}
library(rsconnect)

# ---- STEP 1: Paste your token info here ------------------------------------
# Go to shinyapps.io → Account → Tokens → Show → Show Secret → Copy
# It will look like this:
#
# rsconnect::setAccountInfo(
#   name   = "your-username",
#   token  = "ABCDEF1234567890",
#   secret = "xyzXYZ1234567890abcdefg"
# )
#
# Uncomment and paste yours below:

# rsconnect::setAccountInfo(
#   name   = "YOUR_USERNAME",
#   token  = "YOUR_TOKEN",
#   secret = "YOUR_SECRET"
# )

# ---- STEP 2: Deploy --------------------------------------------------------
# Make sure your working directory is the project folder
setwd("C:/Users/matth/Documents/sugar-land-usi-dashboard")

rsconnect::deployApp(
  appDir   = ".",
  appName  = "sugar-land-surveillance",
  appTitle = "Sugar Land Operational Surveillance Dashboard",
  forceUpdate = TRUE,
  launch.browser = TRUE
)

# After deployment, your app will be live at:
# https://YOUR_USERNAME.shinyapps.io/sugar-land-surveillance/
#
# The free tier gives you 25 active hours/month and puts the app
# to sleep after 15 minutes of inactivity. It wakes up automatically
# when someone visits the URL.
