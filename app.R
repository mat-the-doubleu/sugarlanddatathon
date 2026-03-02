################################################################################
# Municipal Operational Surveillance Dashboard
# "If wastewater surveillance detects viral signals, what municipal datasets
#  can act as complementary early-warning signals of community strain?"
#
# Inspired by: Houston Wastewater Epidemiology Dashboard
#              (City of Houston x Rice University x Houston Health Dept.)
#
# Data: Sugar Land, TX Open Data Portal
# Framework: R Shiny + shinydashboard + plotly + leaflet
################################################################################

# -- Libraries ---------------------------------------------------------------
library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(DT)
library(scales)
library(stringr)
library(zoo)
library(leaflet)
library(readxl)

# -- Configuration -----------------------------------------------------------
DATA_DIR <- "data"   # relative path for shinyapps.io deployment

# USI Component Weights (inspired by epidemiological signal weighting)
W_EMS_LOAD      <- 0.40   # Volume of community demand (total viral copies)
W_RESPONSE_TIME <- 0.35   # System processing delay   (capacity saturation)
W_OFFLOAD_DELAY <- 0.25   # Downstream processing     (hospital absorption)

# Risk thresholds (sigma-based, like outbreak detection)
THRESH_ELEVATED <- 0.00
THRESH_HIGH     <- 0.75
THRESH_CRITICAL <- 1.50

# Surge detection parameters
ROLLING_WINDOW  <- 4      # weeks for baseline
SURGE_SIGMA     <- 2      # sigma threshold for surge flag

# -- Helper Functions --------------------------------------------------------
zscore <- function(x) {
  mu <- mean(x, na.rm = TRUE)
  s  <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  (x - mu) / s
}

classify_risk <- function(usi) {
  case_when(
    usi >  THRESH_CRITICAL ~ "Critical",
    usi >  THRESH_HIGH     ~ "High",
    usi >  THRESH_ELEVATED ~ "Elevated",
    TRUE                   ~ "Normal"
  )
}

risk_colors <- c(
  "Critical" = "#e74c3c",
  "High"     = "#e67e22",
  "Elevated" = "#f1c40f",
  "Normal"   = "#27ae60"
)

risk_box_color <- function(level) {
  switch(level,
         "Critical" = "red", "High" = "orange",
         "Elevated" = "yellow", "Normal" = "green", "blue")
}

# -- Geospatial Reference Data -----------------------------------------------
# Sugar Land Fire Station locations (City of Sugar Land public records)
station_geo <- data.frame(
  station_label = paste("Station", 1:8),
  name = c(
    "Sugar Land Fire Station 1",
    "Sugar Land Fire Station 2",
    "Sugar Land Fire Station 3",
    "Sugar Land Fire Station 4",
    "Sugar Land Fire Station 5",
    "Sugar Land Fire Station 6",
    "Sugar Land Fire Station 7",
    "Sugar Land Fire Station 8"
  ),
  address = c(
    "1100 Hwy 6 S",
    "13838 Southwest Fwy",
    "3950 Settlement Way",
    "4630 Sweetwater Blvd",
    "6420 Elkins Rd",
    "345 Pavilion Blvd",
    "16555 Lexington Blvd",
    "4543 Hwy 6 N"
  ),
  lat = c(29.6058, 29.5877, 29.5733, 29.5502, 29.5416, 29.5984, 29.5685, 29.6242),
  lng = c(-95.6190, -95.6088, -95.6343, -95.6368, -95.5987, -95.6530, -95.6582, -95.6107),
  stringsAsFactors = FALSE
)

# Sugar Land Hospitals receiving EMS transports
hospital_geo <- data.frame(
  name = c(
    "Houston Methodist Sugar Land",
    "St. Luke's Hospital Sugar Land",
    "Memorial Hermann Sugar Land",
    "OakBend Medical Center"
  ),
  lat = c(29.5818, 29.6098, 29.5733, 29.5945),
  lng = c(-95.6350, -95.6196, -95.6082, -95.6185),
  stringsAsFactors = FALSE
)

# ZIP Code centroids for Sugar Land
zip_geo <- data.frame(
  zip   = c("77478", "77479", "77498"),
  label = c("77478 (Central)", "77479 (South/SW)", "77498 (NW)"),
  lat   = c(29.5970, 29.5620, 29.6110),
  lng   = c(-95.6200, -95.6350, -95.5900),
  stringsAsFactors = FALSE
)

# -- Data Loading & Cleaning -------------------------------------------------

# 1. EMS Average Response Times (monthly, Jan 2023 - Nov 2025)
ems_response <- read.csv(file.path(DATA_DIR, "ems_average_response.csv"),
                         stringsAsFactors = FALSE) %>%
  mutate(
    date = as.Date(parse_date_time(paste0("01-", Date), orders = "d-y-b")),
    parts = strsplit(Avg.Response, ":"),
    response_min = as.numeric(sapply(parts, `[`, 1)),
    response_sec = as.numeric(sapply(parts, `[`, 2)),
    response_total_sec = response_min * 60 + response_sec,
    response_decimal   = response_total_sec / 60
  ) %>%
  select(date, Avg.Response, response_total_sec, response_decimal) %>%
  arrange(date)

# 2. Emergency Services Incident Calls (~25K rows, Jan 2023 - Sep 2024)
incidents <- read.csv(file.path(DATA_DIR, "emergency_services_incident_calls.csv"),
                      stringsAsFactors = FALSE) %>%
  mutate(
    datetime = ymd_hms(str_extract(Incident.Date,
                                   "\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}")),
    date     = as.Date(datetime),
    month    = floor_date(date, "month"),
    week     = floor_date(date, "week"),
    hour     = hour(datetime),
    station_num   = str_extract(Station, "\\d+"),
    station_label = paste("Station", station_num)
  )

# 3. Hospital Offload Times (~4,500 rows, 2023)
offload <- read.csv(file.path(DATA_DIR, "2023-hospital-offload-time.csv"),
                    stringsAsFactors = FALSE) %>%
  mutate(
    date     = mdy(Incident.Date),
    month    = floor_date(date, "month"),
    arrival  = mdy_hm(At.Destination.Time),
    transfer = mdy_hm(Transfer.of.Patient.Care.Time),
    offload_minutes = as.numeric(difftime(transfer, arrival, units = "mins")),
    zip      = as.character(ZIP.Postal),
    hospital = Transported.To...Destination
  ) %>%
  filter(!is.na(offload_minutes), offload_minutes >= 0, offload_minutes < 180)

# 4. Calls for Service (~4,200 rows, Dec 2023)
cfs <- read.csv(file.path(DATA_DIR, "cfs-december.csv"),
                stringsAsFactors = FALSE) %>%
  mutate(
    datetime = ymd_hms(calltime, quiet = TRUE),
    date     = as.Date(datetime),
    month    = floor_date(date, "month"),
    hour     = hour(datetime)
  ) %>%
  filter(!is.na(date))

# 5. Water Utility Service Requests (~1,500 rows, Oct 2023)
water <- read.csv(file.path(DATA_DIR, "water-utl-srs.csv"),
                  stringsAsFactors = FALSE) %>%
  mutate(
    datetime = parse_date_time(Date.Initiated, orders = c("ymd IMp", "ymd HM")),
    date     = as.Date(datetime),
    month    = floor_date(date, "month"),
    zip      = str_extract(Formatted.Address, "\\d{5}$"),
    category = Description
  )

# 6. NAC/RAC Activity Center Boundaries (14 zones)
nac_rac <- read.csv(file.path(DATA_DIR, "nac_rac_boundaries_csv.csv"),
                    stringsAsFactors = FALSE)

# 7. Fire Services Incident Calls (fire-specific incidents)
fire_incidents <- read.csv(file.path(DATA_DIR, "fire_services_incident_calls.csv"),
                           stringsAsFactors = FALSE) %>%
  mutate(
    datetime = ymd_hms(str_extract(Incident.Date, "\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}"), quiet = TRUE),
    date  = as.Date(datetime),
    month = floor_date(date, "month"),
    week  = floor_date(date, "week"),
    hour  = hour(datetime)
  ) %>%
  filter(!is.na(date)) %>%
  arrange(date)

# 8. Fire/EMS Services Average Turnout Time (monthly)
turnout_time <- read.csv(file.path(DATA_DIR, "fire_ems_services_average_turnout_time.csv"),
                         stringsAsFactors = FALSE) %>%
  mutate(
    month = as.Date(paste0("01 ", Month), format = "%d %B %Y")
  ) %>%
  filter(!is.na(month))

# 9. Fire Station Coverage (coverage areas and boundaries)
fire_coverage <- read.csv(file.path(DATA_DIR, "FIRE_STATION_COVERAGE.csv"),
                          stringsAsFactors = FALSE)

# 10. Mutual Aid Response (when outside agencies responded)
mutual_aid <- read.csv(file.path(DATA_DIR, "mutual_aid_response.csv"),
                       stringsAsFactors = FALSE) %>%
  mutate(
    datetime = ymd_hms(str_extract(Incident.Date, "\\d{4}-\\d{2}-\\d{2}.\\d{2}:\\d{2}:\\d{2}"), quiet = TRUE),
    date  = as.Date(datetime),
    month = floor_date(date, "month"),
    week  = floor_date(date, "week")
  ) %>%
  filter(!is.na(date)) %>%
  arrange(date)

# 11. Dispatch Data (call processing time)
dispatch <- read.csv(file.path(DATA_DIR, "dispatch.csv"),
                     stringsAsFactors = FALSE) %>%
  mutate(
    date  = ymd(Date),
    month = floor_date(date, "month"),
    total_calls = as.numeric(Total.Number.of.Phone.Calls.Processed)
  ) %>%
  select(date, month, total_calls) %>%
  filter(!is.na(date)) %>%
  arrange(date)

# 12. City Buildings (building data, potential fire risk)
buildings <- tryCatch({
  read_excel(file.path(DATA_DIR, "city-buildings.xlsx"), sheet = 1) %>%
    as.data.frame() %>%
    mutate_all(as.character)
}, error = function(e) {
  data.frame(note = "Could not load buildings data")
})

# 13. Traffic Box Master File (traffic light/congestion data)
traffic <- tryCatch({
  read_excel(file.path(DATA_DIR, "traffic-box-master-file-locations-and-artists-1.xlsx"), sheet = 1) %>%
    as.data.frame() %>%
    mutate_all(as.character)
}, error = function(e) {
  data.frame(note = "Could not load traffic data")
})

# -- Aggregations ------------------------------------------------------------

# Monthly EMS incident counts (deduplicated at incident level)
monthly_ems <- incidents %>%
  mutate(incident_id = paste(Incident.Date, District)) %>%
  group_by(month) %>%
  summarise(
    ems_unique_incidents = n_distinct(incident_id),
    ems_dispatches       = n(),
    emergent_pct = mean(Priority == "Emergent", na.rm = TRUE),
    .groups = "drop"
  )

# Monthly hospital offload statistics
monthly_offload <- offload %>%
  group_by(month) %>%
  summarise(
    avg_offload  = mean(offload_minutes, na.rm = TRUE),
    med_offload  = median(offload_minutes, na.rm = TRUE),
    p90_offload  = quantile(offload_minutes, 0.9, na.rm = TRUE),
    transports   = n(),
    .groups = "drop"
  )

# Monthly station-level
monthly_station <- incidents %>%
  group_by(month, station_label) %>%
  summarise(
    incidents = n(),
    emergent  = sum(Priority == "Emergent", na.rm = TRUE),
    .groups   = "drop"
  )

# Monthly ZIP-level offload
monthly_zip_offload <- offload %>%
  group_by(month, zip) %>%
  summarise(avg_offload = mean(offload_minutes, na.rm = TRUE),
            count = n(), .groups = "drop")

# Station totals for map
station_totals <- incidents %>%
  group_by(station_label) %>%
  summarise(
    total_incidents = n(),
    emergent = sum(Priority == "Emergent", na.rm = TRUE),
    emergent_pct = round(100 * mean(Priority == "Emergent", na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  left_join(station_geo, by = "station_label")

# Hospital transport counts
hospital_totals <- offload %>%
  group_by(hospital) %>%
  summarise(
    transports = n(),
    avg_offload = round(mean(offload_minutes, na.rm = TRUE), 1),
    .groups = "drop"
  )

# ZIP incident density for map
zip_incident_density <- offload %>%
  group_by(zip) %>%
  summarise(
    transports      = n(),
    avg_offload     = round(mean(offload_minutes, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  left_join(zip_geo, by = "zip")

# -- Fire Services Aggregations -----------------------------------------------

# Monthly fire incident counts
monthly_fire <- fire_incidents %>%
  group_by(month) %>%
  summarise(
    fire_incidents = n(),
    .groups = "drop"
  )

# Daily fire incidents (for epi curve style visualization)
daily_fire <- fire_incidents %>%
  group_by(date) %>%
  summarise(
    fire_count = n(),
    .groups = "drop"
  ) %>%
  mutate(fire_roll7 = rollmean(fire_count, k = 7, fill = NA, align = "center"))

# Average turnout time trends
monthly_turnout <- turnout_time %>%
  filter(!is.na(month)) %>%
  mutate(
    avg_turnout = as.numeric(Average.Response.Minutes)
  ) %>%
  select(month, avg_turnout)

# -- Mutual Aid & Dispatch Aggregations ----------------------------------------

# Monthly mutual aid requests
monthly_mutual_aid <- mutual_aid %>%
  group_by(month) %>%
  summarise(
    mutual_aid_calls = n(),
    .groups = "drop"
  )

# Dispatch performance by month
monthly_dispatch <- dispatch %>%
  group_by(month) %>%
  summarise(
    dispatch_count = sum(total_calls, na.rm = TRUE),
    .groups = "drop"
  )

# -- Composite Urban Strain Index (enhanced with new data) --------------------

usi_data <- ems_response %>%
  mutate(month = floor_date(date, "month")) %>%
  left_join(monthly_ems, by = "month") %>%
  left_join(monthly_offload, by = "month") %>%
  mutate(
    z_ems_load      = zscore(ems_dispatches),
    z_response_time = zscore(response_decimal),
    z_offload_delay = zscore(avg_offload),
    across(starts_with("z_"), ~ ifelse(is.na(.x), 0, .x)),
    USI = W_EMS_LOAD      * z_ems_load +
          W_RESPONSE_TIME * z_response_time +
          W_OFFLOAD_DELAY * z_offload_delay,
    risk_level = factor(classify_risk(USI),
                        levels = c("Normal", "Elevated", "High", "Critical"))
  )

# -- Station-Level Strain ----------------------------------------------------

station_strain <- monthly_station %>%
  group_by(station_label) %>%
  mutate(
    z_incidents = zscore(incidents),
    z_emergent  = zscore(emergent),
    strain      = 0.6 * z_incidents + 0.4 * z_emergent,
    risk_level  = classify_risk(strain)
  ) %>%
  ungroup()

# Latest-month station strain for the map
latest_month <- max(station_strain$month, na.rm = TRUE)
station_strain_latest <- station_strain %>%
  filter(month == latest_month) %>%
  left_join(station_geo, by = "station_label")

# -- Surge Detection (weekly) ------------------------------------------------

weekly_incidents <- incidents %>%
  group_by(week) %>%
  summarise(count = n(), .groups = "drop") %>%
  arrange(week) %>%
  mutate(
    roll_mean = rollmean(count, k = ROLLING_WINDOW, fill = NA, align = "right"),
    roll_sd   = rollapply(count, width = ROLLING_WINDOW, FUN = sd,
                          fill = NA, align = "right"),

    z_score   = (count - roll_mean) / roll_sd,
    surge     = !is.na(z_score) & z_score > SURGE_SIGMA
  )

# -- Epidemic Curve (daily) --------------------------------------------------

epi_curve <- incidents %>%
  group_by(date) %>%
  summarise(
    total        = n(),
    ems_calls    = sum(str_detect(Incident.Type, "EMS"), na.rm = TRUE),
    mva          = sum(str_detect(Incident.Type, "Motor vehicle|vehicle accident"), na.rm = TRUE),
    medical      = sum(str_detect(Incident.Type, "Medical"), na.rm = TRUE),
    other        = total - ems_calls - mva - medical,
    .groups = "drop"
  ) %>%
  mutate(
    roll7 = rollmean(total, k = 7, fill = NA, align = "center")
  )

# -- Growth Rate (Rt analog) -------------------------------------------------
# Week-over-week growth rate = this_week / last_week, analogous to Rt
weekly_growth <- weekly_incidents %>%
  mutate(
    prev_count = lag(count),
    growth_rate = count / prev_count,
    growth_rate = ifelse(is.infinite(growth_rate) | is.na(growth_rate),
                         NA, growth_rate)
  )

# -- Incident type by month --------------------------------------------------
type_monthly <- incidents %>%
  group_by(month, Incident.Type) %>%
  summarise(count = n(), .groups = "drop")

# -- Pre-computed Impact Statistics ------------------------------------------
# These drive the "Why This Matters" panel on the USI tab
impact_total_incidents  <- nrow(incidents)
impact_total_transports <- nrow(offload)

impact_top_station <- station_totals %>%
  filter(!is.na(station_label)) %>%
  arrange(desc(total_incidents)) %>%
  slice(1)

impact_avg_response  <- round(mean(ems_response$response_decimal, na.rm = TRUE), 1)
impact_peak_response <- round(max(ems_response$response_decimal, na.rm = TRUE), 1)

impact_avg_offload <- round(mean(offload$offload_minutes, na.rm = TRUE), 1)
impact_worst_hospital <- offload %>%
  filter(!is.na(hospital)) %>%
  group_by(hospital) %>%
  summarise(avg = round(mean(offload_minutes, na.rm = TRUE), 1), .groups = "drop") %>%
  slice_max(avg, n = 1)

impact_surge_weeks <- sum(weekly_incidents$surge, na.rm = TRUE)
impact_total_weeks  <- nrow(weekly_incidents)

# Pct of time above baseline
impact_pct_elevated <- round(
  100 * sum(usi_data$USI > 0, na.rm = TRUE) / sum(!is.na(usi_data$USI))
)

# Ambulance tie-up estimate: every offload minute over 20 min "locks" the unit
# NAEMSP benchmark is 20 min; excess time = capacity lost
impact_excess_offload_hrs <- round(
  sum(pmax(offload$offload_minutes - 20, 0), na.rm = TRUE) / 60
)

# -- 30-Day USI Forecast (linear trend on last 6 months) ---------------------
usi_for_forecast <- usi_data %>%
  filter(!is.na(USI)) %>%
  tail(6) %>%
  mutate(t = as.numeric(month))

forecast_fit <- lm(USI ~ t, data = usi_for_forecast)

forecast_future <- data.frame(
  t = as.numeric(max(usi_for_forecast$month) + months(1:2))
) %>%
  mutate(
    month     = as.Date(t, origin = "1970-01-01"),
    USI       = predict(forecast_fit, newdata = .),
    risk_level = classify_risk(USI),
    forecast  = TRUE
  )

usi_with_forecast <- usi_for_forecast %>%
  mutate(forecast = FALSE) %>%
  select(month, USI, risk_level, forecast) %>%
  bind_rows(forecast_future %>% select(month, USI, risk_level, forecast))

forecast_direction <- if (coef(forecast_fit)["t"] > 0.00001) "Rising" else
                      if (coef(forecast_fit)["t"] < -0.00001) "Declining" else "Stable"

forecast_next_usi  <- round(forecast_future$USI[1], 2)
forecast_next_risk <- as.character(forecast_future$risk_level[1])

# ZIP-level transport counts from offload data
zip_transport <- offload %>%
  filter(!is.na(zip)) %>%
  group_by(zip_code = zip) %>%
  summarise(
    transports   = n(),
    avg_offload  = round(mean(offload_minutes, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(transports))


# ============================================================================
# UI
# ============================================================================

ui <- dashboardPage(
  skin = "black",

  # -- Header ----------------------------------------------------------------
  dashboardHeader(
    title = span(
      style = "font-size: 16px;",
      "Sugar Land City Operations Dashboard"
    ),
    titleWidth = 450
  ),

  # -- Sidebar ---------------------------------------------------------------
  dashboardSidebar(
    width = 270,

    # Audience selector -- the key UX innovation
    div(
      style = "padding: 14px 14px 4px; border-bottom: 1px solid #34495e;",
      p(style = "color:#8fa8b8; font-size: 11px; margin: 0 0 8px; text-transform:uppercase;",
        "I am looking at this as a..."),
      radioButtons(
        "audience",
        label   = NULL,
        choices = c(
          "Resident"         = "resident",
          "Business Owner"   = "business",
          "City Staff / Emergency Mgmt"  = "staff"
        ),
        selected = "staff",
        width    = "100%"
      )
    ),

    sidebarMenu(
      id = "tabs",
      # -- Core view
      menuItem("Dashboard (Summary)",          tabName = "usi"),
      menuItem("EMS & Hospital Map",        tabName = "map"),
      menuItem("Trends: Daily & Weekly Volume",    tabName = "epicurve"),
      menuItem("Surge Detection (Weekly)",     tabName = "surge"),
      menuItem("Hospital Offload Delays",    tabName = "hospital"),
      menuItem("Infrastructure Requests", tabName = "infra"),
      menuItem("Station & ZIP Hotspots",    tabName = "spatial"),
      menuItem("Signal Correlation Analysis",     tabName = "correlation"),
      menuItem("Fire Services Analysis", tabName = "fire"),
      menuItem("Mutual Aid & Dispatch", tabName = "mutual_aid"),
      menuItem("Raw Data Explorer",       tabName = "explorer"),
      menuItem("About & Data Sources",     tabName = "about")
    ),

    hr(),
    div(
      style = "padding: 8px 14px; color: #c5d2db; font-size: 11.5px; line-height: 1.6;",
      HTML(paste0(
        "<b style='color:#48cae4;'>LIVE SNAPSHOT</b><br>",
        "Trend: <b>", forecast_direction, "</b> &rarr; ",
        "next month forecast <b>USI ", forecast_next_usi, 
        " (", forecast_next_risk, ")</b><br><br>",
        format(impact_total_incidents, big.mark = ','),
        " incidents &bull; ",
        impact_surge_weeks, " surge weeks &bull; ",
        impact_avg_offload, " min avg offload"
      ))
    )
  ),


  # -- Body ------------------------------------------------------------------
  dashboardBody(

    tags$head(tags$style(HTML("
      /* ---- Floating summary panel ---- */
      #floating-summary {
        position: fixed;
        top: 70px;
        right: 30px;
        z-index: 9999;
        background: #f8f9fa;
        border: 2px solid #bfc9d1;
        border-radius: 12px;
        box-shadow: 0 2px 8px rgba(0,0,0,0.08);
        padding: 18px 22px 12px 22px;
        min-width: 320px;
        max-width: 370px;
        font-size: 13.5px;
        color: #1a2530;
      }
      #floating-summary h4 {
        margin-top: 0; font-size: 15px; font-weight: 700; color: #2c3e50;
      }
      #floating-summary ul { margin: 8px 0 0 0; padding-left: 18px; }
      #floating-summary li { margin-bottom: 3px; }
      /* ---- Accessibility: base font size & body ---- */
      body, .content-wrapper, .box, .small-box {
        font-size: 14px;
      }
      .content-wrapper    { background: #eef1f5; }
      .small-box          { border-radius: 8px; }
      .box                { border-radius: 8px; border-top-width: 3px; }

      /* ---- Concept callout panel ---- */
      .epi-note {
        background: #0d1b2a;
        color: #e8e8e8; padding: 18px 22px; border-radius: 10px;
        border-left: 5px solid #00b4d8; margin: 0 15px 15px 15px; width: 100%;
      }
      .epi-note h4  { color: #48cae4; margin-top: 0; font-weight: 700;
                      font-size: 16px; }
      .epi-note p   { margin-bottom: 8px; line-height: 1.7; font-size: 13.5px; }
      .epi-note code { color: #90e0ef; background: rgba(72,202,228,0.15);
                       padding: 2px 6px; border-radius: 3px; font-size: 13px; }

      /* ---- Impact stat cards ---- */
      .impact-card {
        background: #fff;
        border: 1px solid #dce3ea;
        border-radius: 10px;
        padding: 18px 20px;
        margin: 4px 0;
        min-height: 110px;
      }
      .impact-card .ic-number {
        font-size: 36px;
        font-weight: 800;
        line-height: 1.1;
        color: #1a2e45;
        word-break: break-word;
        white-space: normal;
        max-width: 100%;
      }
      .impact-card .ic-label {
        font-size: 13px;
        color: #5a6a7a;
        margin-top: 4px;
        line-height: 1.4;
      }
      .impact-card .ic-context {
        font-size: 11.5px;
        color: #8a9bab;
        margin-top: 6px;
        font-style: italic;
      }
      .impact-card.ic-warning .ic-number { color: #e67e22; }
      .impact-card.ic-danger  .ic-number { color: #c0392b; }
      .impact-card.ic-ok      .ic-number { color: #27ae60; }

      /* ---- Recommendation box ---- */
      .recommend-box {
        border-radius: 10px;
        padding: 16px 22px;
        margin: 0 15px 15px 15px;
        font-size: 14px;
        line-height: 1.7;
        width: 100%;
      }
      .recommend-box h4 { margin-top: 0; font-weight: 700; font-size: 15px; }
      .recommend-box ul { margin: 8px 0 0 0; padding-left: 22px; }
      .recommend-box li { margin-bottom: 5px; }
      .rb-normal   { background: #eafaf1; border-left: 5px solid #27ae60;
                     color: #1a5c35; }
      .rb-elevated { background: #fefde7; border-left: 5px solid #d4ac0d;
                     color: #5a4a00; }
      .rb-high     { background: #fef5ec; border-left: 5px solid #e67e22;
                     color: #6e3300; }
      .rb-critical { background: #fdf0ef; border-left: 5px solid #c0392b;
                     color: #5c0a0a; }

      /* ---- Chart & table accessibility ---- */
      .dataTables_wrapper { font-size: 13px; }
      .box-title { font-size: 15px !important; font-weight: 700; }

      /* ---- Force readable yellow value boxes ---- */
      .bg-yellow, .small-box.bg-yellow { background-color: #d4ac0d !important; }
      .small-box.bg-yellow .inner p,
      .small-box.bg-yellow .inner h3 { color: #fff !important; }

      /* ---- Audience persona panels ---- */
      .persona-card {
        border-radius: 12px; padding: 20px 24px;
        margin: 0 15px 15px 15px; width: 100%;
      }
      .persona-resident { background: #eaf4fb;
        border-left: 6px solid #2980b9; color: #1a3a52; }
      .persona-business { background: #fdf6ec;
        border-left: 6px solid #d68910; color: #5a3a00; }
      .persona-staff    { background: #f0f3f4;
        border-left: 6px solid #2c3e50; color: #1a2530; }
      .persona-card h3  { margin-top:0; font-size:18px; font-weight:800; }
      .persona-card .pq { font-size:15px; font-weight:600; margin-bottom:10px; }
      .persona-card p   { font-size:13.5px; margin-bottom: 6px; line-height:1.65; }
      .persona-card .tag {
        display: inline-block; border-radius: 20px;
        padding: 2px 11px; font-size: 12px; font-weight: 700;
        margin: 2px 4px 2px 0;
      }
      .tag-green  { background:#d5f5e3; color:#1d6e3a; }
      .tag-yellow { background:#fef9e7; color:#7d6608; border:1px solid #d4ac0d; }
      .tag-red    { background:#fdedec; color:#922b21; }

      /* ---- Forecast box ---- */
      .forecast-box {
        border-radius: 10px; padding: 14px 20px;
        margin: 4px 0; background: #fafbfc;
        border: 1.5px dashed #aab8c2;
      }
      .forecast-box .fc-label {
        font-size: 11px; text-transform: uppercase;
        color: #8a9bab; letter-spacing: 0.5px; margin-bottom: 2px;
      }
      .forecast-box .fc-value {
        font-size: 28px; font-weight: 800; line-height: 1.1;
      }
      .forecast-box .fc-note {
        font-size: 11.5px; color: #7a8d9c; margin-top: 4px; font-style: italic;
      }

      /* ---- Sidebar radio tweaks for audience selector ---- */
      .shiny-input-container label { color: #c5d2db !important; }
      .radio label { font-size: 13px !important; }
    "))),

    tabItems(

      # ====================================================================
      # TAB 1 -- Urban Strain Index
      # ====================================================================
      tabItem(
        tabName = "usi",

        # Audience-specific intro panel
        fluidRow(
          column(12, div(id = "floating-summary", uiOutput("summary_status")))
        ),
        fluidRow(uiOutput("audience_view")),

        fluidRow(
          valueBoxOutput("vb_current_usi",     width = 3),
          valueBoxOutput("vb_trend",           width = 3),
          valueBoxOutput("vb_peak_month",      width = 3),
          valueBoxOutput("vb_months_elevated", width = 3)
        ),

        # -- Impact stat cards (real numbers from the data) --
        fluidRow(
          column(12,
            div(style = "margin: 0 0 15px 0;",
                h4(style = "margin: 5px 15px 10px; color: #2c3e50; font-weight:700;",
                  "Key City Operations Metrics"),
              fluidRow(
                column(3, uiOutput("ic_incidents")),
                column(3, uiOutput("ic_offload")),
                column(3, uiOutput("ic_response")),
                column(3, uiOutput("ic_surge"))
              )
            )
          )
        ),

        # -- Recommended action based on current risk level --
        fluidRow(
          div(uiOutput("recommended_action"))
        ),

        fluidRow(
          box(
            title = "Urban Strain Index Timeline",
            status = "primary", solidHeader = TRUE, width = 12,
            plotlyOutput("plt_usi_timeline", height = "420px"),
            hr(),
            HTML("<small><b>Reading the chart:</b> Values above 0 =
              above-average strain. Background color bands indicate
              risk zones: <span style='color:#27ae60'>Normal</span> |
              <span style='color:#f1c40f'>Elevated</span> |
              <span style='color:#e67e22'>High</span> |
              <span style='color:#e74c3c'>Critical</span>.</small>")
          )
        ),

        fluidRow(
          box(title = "Component Contribution (Stacked)",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_usi_decomp", height = "360px")),
          box(title = "Risk Heat-Calendar",
              status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_risk_calendar", height = "360px"))
        ),

        # 30-day forecast strip
        fluidRow(
          box(
            title = "30-Day Strain Forecast (Linear Trend Projection)",
            status = "primary", solidHeader = FALSE, width = 12,
            plotlyOutput("plt_forecast", height = "220px"),
            HTML("<small>Dashed line = model projection based on last 6 months.
              Shaded band = \u00b11 standard error. For planning only &mdash;
              actual conditions depend on weather, events, and staffing.</small>")
          )
        )
      ),

      # ====================================================================
      # TAB 2 -- Epidemic Curve
      # ====================================================================
      tabItem(
        tabName = "epicurve",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Daily EMS Incident Volume and Trends</h4>
              <p>This chart shows the number of EMS incidents per day in Sugar Land. Use it to spot spikes, trends, and seasonal patterns in emergency demand. The 7-day average smooths out daily noise. The lower chart shows the week-over-week growth rate: values above 1.0 mean demand is increasing, below 1.0 means it's falling.</p>")
        )),

        fluidRow(
          box(title = "Operational Epi Curve (Daily Incidents by Type)",
              status = "danger", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_epicurve", height = "400px"))
        ),

        fluidRow(
          box(title = "Operational Ro (Week-over-Week Growth Rate)",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_growth_rate", height = "320px"),
              HTML("<small>Red line = Ro &gt; 1.0 threshold. Sustained
              periods above 1.0 signal compounding demand growth.</small>")),
          box(title = "Day-of-Week Demand Pattern",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_dow_pattern", height = "320px"),
              HTML("<small>Like tracking weekday vs. weekend case
              reporting patterns in disease surveillance.</small>"))
        )
      ),

      # ====================================================================
      # TAB 3 -- Operational Map
      # ====================================================================
      tabItem(
        tabName = "map",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>EMS and Hospital Activity Map</h4>
              <p>This map shows the locations and activity levels of Sugar Land fire stations and hospitals. Circle size = incident volume. Color = strain level. Click a station for details. Use this to identify which areas are experiencing the most emergency activity and where resources may be needed.</p>")
        )),

        fluidRow(
          box(title = "Sugar Land Operational Surveillance Map",
              status = "primary", solidHeader = TRUE, width = 12,
              leafletOutput("map_stations", height = "550px"))
        ),

        fluidRow(
          box(title = "Station Incident Volume (Ranked)",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_station_ranked", height = "300px")),
          box(title = "Hospital Transport Volume & Avg Offload",
              status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_hospital_volume", height = "300px"))
        )
      ),

      # ====================================================================
      # TAB 4 -- Component Signals
      # ====================================================================
      tabItem(
        tabName = "components",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Component Signals Breakdown</h4>
              <p>See how each component (incident volume, response time, hospital offload) contributes to overall system strain. Divergence between signals can reveal bottlenecks or capacity issues.</p>")
        )),

        fluidRow(
          box(title = "EMS Incident Load (Weight: 0.40)",
              status = "danger", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_ems_load", height = "300px"),
              HTML("<small>Monthly dispatch count. Analogous to <b>total
                   viral copies detected</b> in a sewershed.</small>")),
          box(title = "Response Time Strain (Weight: 0.35)",
              status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_response", height = "300px"),
              HTML("<small>Avg EMS response time. Analogous to <b>system
                   processing delay</b>&mdash;when the pipeline is
                   overloaded, throughput degrades.</small>"))
        ),

        fluidRow(
          box(title = "Hospital Offload Delay (Weight: 0.25)",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_offload_comp", height = "300px"),
              HTML("<small>Time between ambulance arrival and patient
                   handoff. Analogous to <b>downstream hospital
                   absorption capacity</b>.</small>")),
          box(title = "All Signals Overlay (Normalized Z-Scores)",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_overlay", height = "300px"),
              HTML("<small>Overlaid z-scores. Synchronized spikes =
                   system-wide strain. Divergence = localized
                   bottleneck.</small>"))
        )
      ),

      # ====================================================================
      # TAB 5 -- Spatial Hotspots
      # ====================================================================
      tabItem(
        tabName = "spatial",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Station and ZIP Hotspot Analysis</h4>
              <p>This heatmap shows which fire stations and ZIP codes have the highest operational strain and when. Use it to identify persistent hotspots and target interventions.</p>")
        )),

        fluidRow(
          box(title = "Station-Level Strain Heatmap (Monthly)",
              status = "danger", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_station_heatmap", height = "380px"))
        ),
        fluidRow(
          box(title = "Cumulative Incident Volume by Station",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_station_bar", height = "350px")),
          box(title = "ZIP-Code Offload Analysis",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_zip_offload", height = "350px"))
        ),
        fluidRow(
          box(title = "Shift-Level Workload Distribution",
              status = "warning", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_shift", height = "320px"))
        )
      ),

      # ====================================================================
      # TAB 6 -- Surge Detection
      # ====================================================================
      tabItem(
        tabName = "surge",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Surge Detection (Weekly)</h4>
              <p>This tool flags weeks where incident volume is unusually high compared to the recent baseline. Use it to spot operational surges that may require immediate action.</p>")
        )),

        fluidRow(
          valueBoxOutput("vb_total_surges", width = 4),
          valueBoxOutput("vb_last_surge",   width = 4),
          valueBoxOutput("vb_max_zscore",   width = 4)
        ),

        fluidRow(
          box(title = "Weekly Incident Volume with Surge Flags",
              status = "danger", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_surge_timeline", height = "400px"))
        ),

        fluidRow(
          box(title = "Hourly Demand Curve (All Incidents)",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_hourly", height = "300px")),
          box(title = "Top 10 Incident Types",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_incident_types", height = "300px"))
        )
      ),

      # ====================================================================
      # TAB 7 -- Hospital Offload
      # ====================================================================
      tabItem(
        tabName = "hospital",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Hospital Offload Delays</h4>
              <p>Shows how long ambulances are waiting at hospitals before they can return to service. Prolonged offloads reduce EMS availability citywide. Use this to monitor and address bottlenecks at specific hospitals.</p>")
        )),

        fluidRow(
          box(title = "Offload Time Distribution",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_offload_hist", height = "350px")),
          box(title = "Average Offload by Hospital",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_offload_hospital", height = "350px"))
        ),
        fluidRow(
          box(title = "Monthly Offload Trend by Hospital",
              status = "warning", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_offload_trend", height = "360px"))
        ),
        fluidRow(
          box(title = "Offload by Disposition Type",
              status = "danger", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_offload_disposition", height = "300px")),
          box(title = "Offload by ZIP & Hospital (Bubble)",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_offload_bubble", height = "300px"))
        )
      ),

      # ====================================================================
      # TAB 8 -- Infrastructure Load
      # ====================================================================
      tabItem(
        tabName = "infra",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Infrastructure Requests and Service Calls</h4>
              <p>Shows patterns in water utility requests and calls for service. Use this to monitor infrastructure stress and coordinate with emergency response.</p>")
        )),

        fluidRow(
          box(title = "Water Utility Requests by Type",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_water_types", height = "350px")),
          box(title = "Calls for Service by Nature (Dec 2023)",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_cfs_nature", height = "350px"))
        ),
        fluidRow(
          box(title = "Water Requests by ZIP Code",
              status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_water_zip", height = "300px")),
          box(title = "CFS Hourly Pattern (Dec 2023)",
              status = "danger", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_cfs_hourly", height = "300px"))
        ),
        fluidRow(
          box(title = "Daily Water Utility Request Volume",
              status = "primary", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_water_daily", height = "280px"))
        )
      ),

      # ====================================================================
      # TAB 9 -- Correlation Lab
      # ====================================================================
      tabItem(
        tabName = "correlation",

        fluidRow(
          div(class = "epi-note",
            HTML("<h4>Signal Correlation Analysis</h4>
              <p>Explore how different operational signals (EMS load, response time, offload delay) relate to each other. Use this to identify leading indicators and build predictive models for early warning.</p>")
        )),

        fluidRow(
          box(title = "Monthly Signal Correlation Matrix",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_corr_matrix", height = "400px")),
          box(title = "EMS Load vs Response Time",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_scatter_load_response", height = "400px"))
        ),
        fluidRow(
          box(title = "Emergent % vs Offload Delay",
              status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_scatter_emergent_offload", height = "350px")),
          box(title = "Dual-Axis: USI vs Response Time",
              status = "danger", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_dual_axis", height = "350px"))
        )
      ),

      # ====================================================================
      # TAB 10 -- Fire Services Analysis
      # ====================================================================
      tabItem(
        tabName = "fire",

        fluidRow(
          box(title = "Daily Fire Incident Volume",
              status = "danger", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_fire_daily", height = "350px"))
        ),

        fluidRow(
          box(title = "Monthly Fire vs EMS Incidents",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_fire_vs_ems", height = "300px")),
          box(title = "Fire/EMS Average Turnout Time Trend",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_turnout_time", height = "300px"))
        ),

        fluidRow(
          box(title = "Fire Incident Types",
              status = "warning", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_fire_types", height = "300px")),
          box(title = "Fire Station Coverage Summary",
              status = "success", solidHeader = TRUE, width = 6,
              DTOutput("dt_fire_coverage"))
        )
      ),

      # ====================================================================
      # TAB 11 -- Mutual Aid & Dispatch
      # ====================================================================
      tabItem(
        tabName = "mutual_aid",

        fluidRow(
          box(title = "Monthly Mutual Aid Requests",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_mutual_aid_trend", height = "300px")),
          box(title = "Multi-Agency Response Pattern",
              status = "info", solidHeader = TRUE, width = 6,
              plotlyOutput("plt_mutual_aid_monthly", height = "300px"))
        ),

        fluidRow(
          box(title = "Dispatch Performance Over Time",
              status = "danger", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_dispatch_trend", height = "350px"))
        ),

        fluidRow(
          box(title = "EMS + Fire + Mutual Aid Composite View",
              status = "warning", solidHeader = TRUE, width = 12,
              plotlyOutput("plt_all_services_overlay", height = "350px"))
        )
      ),

      # ====================================================================
      # TAB 12 -- Data Explorer
      # ====================================================================
      tabItem(
        tabName = "explorer",

        fluidRow(
          box(
            title = "Interactive Data Explorer", width = 12,
            status = "primary", solidHeader = TRUE,
            selectInput("ds_select", "Choose Dataset:",
                        choices = c(
                          "USI Monthly Summary"    = "usi",
                          "EMS Incidents (sample)" = "incidents",
                          "Hospital Offload"       = "offload",
                          "Calls for Service"      = "cfs",
                          "Water Utility Requests" = "water",
                          "Station-Level Strain"   = "station",
                          "Weekly Surge Data"      = "weekly",
                          "Fire Services Incidents" = "fire",
                          "Fire Turnout Time"      = "turnout",
                          "Mutual Aid Responses"   = "mutual",
                          "Dispatch Data"          = "dispatch"
                        ), selected = "usi"),
            DTOutput("dt_explorer")
          )
        )
      ),

      # ====================================================================
      # TAB 11 -- About / Methodology
      # ====================================================================
      tabItem(
        tabName = "about",

        fluidRow(
          box(
            title = "About This Dashboard & Data Sources", width = 12,
            status = "primary", solidHeader = TRUE,
            HTML("<h3>About the Sugar Land City Operations Dashboard</h3>
              <hr>
              <h4>Purpose</h4>
              <p>This dashboard provides a unified, data-driven view of operational strain on Sugar Land's emergency and infrastructure services. It is designed for residents, business owners, and city staff to monitor system status, spot trends, and support resource planning.</p>
              <h4>Data Sources Used</h4>
              <ul>
                <li><b>EMS Average Response Times</b> (ems_average_response.csv)</li>
                <li><b>Emergency Services Incident Calls</b> (emergency_services_incident_calls.csv)</li>
                <li><b>Hospital Offload Times</b> (2023-hospital-offload-time.csv)</li>
                <li><b>Calls for Service</b> (cfs-december.csv)</li>
                <li><b>Water Utility Service Requests</b> (water-utl-srs.csv)</li>
                <li><b>NAC/RAC Activity Center Boundaries</b> (nac_rac_boundaries_csv.csv)</li>
                <li><b>City Buildings</b> (city-buildings.xlsx)</li>
                <li><b>Fire/EMS Services Average Turnout Time</b> (fire_ems_services_average_turnout_time.csv)</li>
                <li><b>Fire Services Incident Calls</b> (fire_services_incident_calls.csv)</li>
                <li><b>Fire Station Coverage</b> (FIRE_STATION_COVERAGE.csv)</li>
                <li><b>Mutual Aid Response</b> (mutual_aid_response.csv)</li>
                <li><b>Dispatch</b> (dispatch.csv)</li>
                <li><b>Traffic Box Master File</b> (traffic-box-master-file-locations-and-artists-1.xlsx)</li>
              </ul>
              <h4>How Real-Time Data Could Work</h4>
              <p>Real-time data access would require direct API integration with city, hospital, or state systems. This is feasible for weather, traffic, and some health feeds, but most city operational data is only available monthly or quarterly. If real-time feeds become available, this dashboard can be extended to poll APIs and update live.</p>
              <h4>Non-Real-Time Datasets That Add Value</h4>
              <ul>
                <li>Multi-year police incident reports</li>
                <li>Building permits and code enforcement</li>
                <li>Census/ACS population for normalization</li>
                <li>School absenteeism (if available)</li>
                <li>311 non-emergency requests</li>
              </ul>
              <hr>
              <p><em>Built with R Shiny. Data from Sugar Land, TX Open Data Portal.</em></p>")
          )
        )
      )

    ) # end tabItems
  )   # end dashboardBody
)     # end dashboardPage


# ============================================================================
# SERVER
# ============================================================================

server <- function(input, output, session) {

  # -- Audience View Panel ---------------------------------------------------

  output$audience_view <- renderUI({
    aud    <- input$audience
    latest <- tail(usi_data %>% filter(!is.na(USI)), 1)
    level  <- as.character(latest$risk_level)
    usi_v  <- round(latest$USI, 2)
    if (aud == "resident") {
      div(class = "persona-card persona-resident",
        HTML(paste0(
          "<h3>Resident View</h3>",
          "<p class='pq'>How fast is emergency help arriving in Sugar Land?</p>",
          "<p>Current system status: <b>", level, "</b> (USI = ", usi_v, "). Average EMS response time: <b>",
          impact_avg_response, " minutes</b>. Busiest month: ", impact_peak_response, " min.</p>",
          "<p>What you can do: Know your nearest fire station. If 911 is delayed, consider alternate transport in a life-threatening emergency.</p>"
        ))
      )
    } else if (aud == "business") {
      top_zip <- if (nrow(zip_transport) > 0) zip_transport$zip_code[1] else "N/A"
      top_zip_n <- if (nrow(zip_transport) > 0)
        format(zip_transport$transports[1], big.mark = ",") else "N/A"
      div(class = "persona-card persona-business",
        HTML(paste0(
          "<h3>Business Owner View</h3>",
          "<p class='pq'>How does city strain affect my operations?</p>",
          "<p>Current status: <b>", level, "</b> (USI = ", usi_v, "). Most transports: ZIP ", top_zip, " (", top_zip_n, ").</p>",
          "<p>Plan critical operations outside high-strain months. See Infrastructure tab for patterns.</p>"
        ))
      )
    } else {
      div(class = "persona-card persona-staff",
        HTML(paste0(
          "<h3>City Staff / Emergency Management View</h3>",
          "<p class='pq'>Where are the bottlenecks and when is a surge likely?</p>",
          "<p>Current USI: <b>", usi_v, "</b> (", level, "). Next-month forecast: ", forecast_next_usi, " (", forecast_next_risk, ").</p>",
          "<p>Ambulance-hours lost to offload delays: <b>", impact_excess_offload_hrs, "</b>. Surge weeks: <b>", impact_surge_weeks, "</b>. Busiest station: <b>", impact_top_station$station_label[1], "</b> (", format(impact_top_station$total_incidents[1], big.mark = ','), ").</p>"
        ))
      )
    }
  })

  # Floating summary status panel
  # Floating summary status panel (closable)
  output$summary_status <- renderUI({
    latest <- tail(usi_data %>% filter(!is.na(USI)), 1)
    level  <- as.character(latest$risk_level)
    usi_v  <- round(latest$USI, 2)
    HTML(paste0(
      "<div style='position:relative;'>",
      "<button id='close-summary' style='position:absolute;top:2px;right:2px;border:none;background:transparent;font-size:18px;line-height:1;color:#888;cursor:pointer;' onclick=\"document.getElementById('floating-summary').style.display='none'\">&times;</button>",
      "<h4>System Status Summary</h4>",
      "<ul>",
      "<li><b>Current USI:</b> ", usi_v, " (", level, ")</li>",
      "<li><b>Avg EMS response time:</b> ", impact_avg_response, " min</li>",
      "<li><b>Avg hospital offload:</b> ", impact_avg_offload, " min</li>",
      "<li><b>Surge weeks this year:</b> ", impact_surge_weeks, "</li>",
      "<li><b>30-day forecast:</b> ", forecast_direction, " (USI ", forecast_next_usi, ")</li>",
      "<li><b>Busiest station:</b> ", impact_top_station$station_label[1], "</li>",
      "<li><b>Most transports ZIP:</b> ", if (nrow(zip_transport) > 0) zip_transport$zip_code[1] else "N/A", "</li>",
      "</ul>",
      "<hr style='margin:8px 0'>",
      "<b>Data sources:</b> EMS, incident calls, hospital offload, CFS, water utility, NAC/RAC boundaries.",
      "</div>"
    ))
  })
# To run this dashboard on another laptop, copy the entire project folder including the data/ directory and all CSV files. The folder structure must be:
#   sugar-land-usi-dashboard/
#     app.R
#     data/
#       2023-hospital-offload-time.csv
#       cfs-december.csv
#       city-buildings.xlsx
#       dispatch.csv
#       emergency_services_incident_calls.csv
#       ems_average_response.csv
#       fire_ems_services_average_turnout_time.csv
#       fire_services_incident_calls.csv
#       FIRE_STATION_COVERAGE.csv
#       mutual_aid_response.csv
#       nac_rac_boundaries_csv.csv
#       traffic-box-master-file-locations-and-artists-1.xlsx
#       water-utl-srs.csv

  # -- 30-Day Forecast Plot --------------------------------------------------

  output$plt_forecast <- renderPlotly({
    df_hist <- usi_with_forecast %>% filter(!forecast)
    df_pred <- usi_with_forecast %>% filter(forecast)

    # 1-SE band from lm
    pred_se <- predict(forecast_fit,
      newdata = data.frame(t = as.numeric(df_pred$month)),
      se.fit  = TRUE)
    df_pred$upper <- pmin(pred_se$fit + pred_se$se.fit, 3)
    df_pred$lower <- pred_se$fit - pred_se$se.fit

    p <- plot_ly() %>%
      add_ribbons(
        data = df_pred,
        x = ~month, ymin = ~lower, ymax = ~upper,
        fillcolor = "rgba(52,152,219,0.15)",
        line = list(color = "transparent"),
        name = "Forecast range", showlegend = FALSE
      ) %>%
      add_lines(
        data = df_hist,
        x = ~month, y = ~USI,
        line = list(color = "#2c3e50", width = 2.5),
        name = "Actual USI"
      ) %>%
      add_lines(
        data = df_pred,
        x = ~month, y = ~USI,
        line = list(color = "#3498db", width = 2, dash = "dot"),
        name = "Forecast"
      ) %>%
      add_segments(
        x = min(df_hist$month), xend = max(df_pred$month),
        y = THRESH_CRITICAL, yend = THRESH_CRITICAL,
        line = list(color = "#e74c3c", width = 1, dash = "dash"),
        name = "Critical", showlegend = FALSE
      ) %>%
      add_segments(
        x = min(df_hist$month), xend = max(df_pred$month),
        y = THRESH_HIGH, yend = THRESH_HIGH,
        line = list(color = "#e67e22", width = 1, dash = "dash"),
        name = "High", showlegend = FALSE
      ) %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(title = "USI", zeroline = TRUE,
                     zerolinecolor = "#27ae60", zerolinewidth = 1.5),
        legend = list(orientation = "h"),
        margin = list(t = 10, b = 30)
      ) %>%
      config(displayModeBar = FALSE)
    p
  })

  # -- Impact Stat Cards -------------------------------------------------------

  output$ic_incidents <- renderUI({
    div(class = "impact-card ic-warning",
      div(class = "ic-number",
          format(impact_total_incidents, big.mark = ",")),
      div(class = "ic-label", "EMS incidents in dataset"),
      div(class = "ic-context",
          paste0("Busiest station: ",
                 impact_top_station$station_label[1], " (",
                 format(impact_top_station$total_incidents[1], big.mark = ","),
                 " calls, ",
                 impact_top_station$emergent_pct[1], "% emergent)"))
    )
  })

  output$ic_offload <- renderUI({
    div(class = "impact-card ic-danger",
      div(class = "ic-number",
          paste0(impact_avg_offload, " min")),
      div(class = "ic-label", "Average hospital offload time"),
      div(class = "ic-context",
          paste0(
            format(impact_excess_offload_hrs, big.mark = ","),
            " ambulance-hours lost above the 20-min benchmark &mdash; ",
            "units unavailable for other calls during that time"
          ) |> HTML())
    )
  })

  output$ic_response <- renderUI({
    delta <- impact_peak_response - impact_avg_response
    div(class = "impact-card",
      div(class = "ic-number",
          paste0(impact_avg_response, " min")),
      div(class = "ic-label", "Average EMS response time"),
      div(class = "ic-context",
          paste0("Worst recorded month: ", impact_peak_response,
                 " min (+", round(delta, 1),
                 " min above average). Every extra minute delays treatment."))
    )
  })

  output$ic_surge <- renderUI({
    pct <- round(100 * impact_surge_weeks / impact_total_weeks)
    div(class = "impact-card ic-danger",
      div(class = "ic-number",
          paste0(impact_surge_weeks, " weeks")),
      div(class = "ic-label", "Detected surge periods"),
      div(class = "ic-context",
          paste0(pct, "% of all tracked weeks exceeded the 2-sigma threshold &mdash; ",
                 "spikes the system had no early warning of") |> HTML())
    )
  })

  output$recommended_action <- renderUI({
    latest    <- tail(usi_data %>% filter(!is.na(USI)), 1)
    level     <- as.character(latest$risk_level)
    usi_val   <- round(latest$USI, 2)

    cfg <- switch(level,
      "Normal" = list(
        cls   = "rb-normal",
        icon  = "&#x2705;",
        title = "System Status: Normal",
        body  = paste0(
          "USI = ", usi_val, " (below baseline). Operations are running within expected parameters. ",
          "No immediate action required."
        ),
        actions = c(
          "Continue routine monitoring and staffing levels",
          "Review upcoming events (holidays, heat waves) that could drive demand",
          "Use this period to train on surge protocols"
        )
      ),
      "Elevated" = list(
        cls   = "rb-elevated",
        icon  = "&#x26A0;&#xFE0F;",
        title = "System Status: Elevated &mdash; Monitor Closely",
        body  = paste0(
          "USI = ", usi_val, " (above baseline). One or more operational signals are trending up. ",
          "This is an early warning window &mdash; action now prevents a crisis later."
        ),
        actions = c(
          "Alert shift supervisors to heightened demand patterns",
          "Confirm apparatus readiness and staffing coverage for peak hours (10am&ndash;8pm)",
          "Review hospital offload times &mdash; early delays cascade into response failures",
          "Pre-position mutual-aid agreements with adjacent departments"
        )
      ),
      "High" = list(
        cls   = "rb-high",
        icon  = "&#x1F7E0;",
        title = "System Status: High Strain &mdash; Prepare Resources",
        body  = paste0(
          "USI = ", usi_val, " (significantly above baseline). The system is under measurable stress. ",
          "Past high-strain months saw response times increase by up to ",
          round(impact_peak_response - impact_avg_response, 1),
          " minutes &mdash; directly impacting patient outcomes."
        ),
        actions = c(
          "Activate additional units or voluntary overtime for peak windows",
          "Notify hospital partners to prepare for elevated transport volume",
          "Consider dynamic deployment: move units to highest-strain station districts",
          "Brief Emergency Management on conditions; document in shift log"
        )
      ),
      list(
        cls   = "rb-critical",
        icon  = "&#x1F534;",
        title = "System Status: CRITICAL &mdash; Surge Conditions",
        body  = paste0(
          "USI = ", usi_val, " (critical threshold exceeded). The system is in surge. ",
          "Ambulance availability is compromised. Every additional offload delay removes ",
          "a unit from the field."
        ),
        actions = c(
          "Immediately activate contingency staffing plan",
          "Declare operational surge to hospital network &mdash; diversion protocols apply",
          "Request mutual aid from Fort Bend County EMS",
          "Open Emergency Operations Center (EOC) if sustained &gt; 48 hours",
          "Document for after-action review and budget justification"
        )
      )
    )

    action_items <- paste0(
      "<li>", cfg$actions, "</li>", collapse = "\n"
    )

    div(class = paste("recommend-box", cfg$cls),
      HTML(paste0(
        "<h4>", cfg$icon, " ", cfg$title, "</h4>",
        "<p>", cfg$body, "</p>",
        "<ul>", action_items, "</ul>"
      ))
    )
  })

  # -- Value Boxes -----------------------------------------------------------

  output$vb_current_usi <- renderValueBox({
    latest <- tail(usi_data %>% filter(!is.na(USI)), 1)
    valueBox(
      round(latest$USI, 2),
      paste("Current USI -", latest$risk_level),
      icon  = icon("heartbeat"),
      color = risk_box_color(as.character(latest$risk_level))
    )
  })

  output$vb_trend <- renderValueBox({
    recent <- tail(usi_data %>% filter(!is.na(USI)), 3)
    if (nrow(recent) >= 2) {
      delta     <- recent$USI[nrow(recent)] - recent$USI[1]
      direction <- ifelse(delta > 0, "Rising", "Declining")
      clr       <- ifelse(delta > 0, "red", "green")
    } else {
      direction <- "-"; delta <- 0; clr <- "blue"
    }
    valueBox(
      paste(direction, sprintf("(%+.2f)", delta)),
      "3-Month Trend",
      icon  = icon("chart-line"),
      color = clr
    )
  })

  output$vb_peak_month <- renderValueBox({
    peak <- usi_data %>% filter(!is.na(USI)) %>% slice_max(USI, n = 1)
    valueBox(
      format(peak$month, "%b %Y"),
      paste0("Peak Strain (USI ", round(peak$USI, 2), ")"),
      icon  = icon("fire"),
      color = "red"
    )
  })

  output$vb_months_elevated <- renderValueBox({
    n_elev <- sum(usi_data$USI > 0, na.rm = TRUE)
    total  <- sum(!is.na(usi_data$USI))
    valueBox(
      paste0(n_elev, " / ", total),
      "Months Above Baseline",
      icon  = icon("calendar-check"),
      color = "yellow"
    )
  })

  output$vb_total_surges <- renderValueBox({
    n <- sum(weekly_incidents$surge, na.rm = TRUE)
    valueBox(n, "Detected Surge Weeks", icon = icon("bolt"), color = "red")
  })

  output$vb_last_surge <- renderValueBox({
    surges <- weekly_incidents %>% filter(surge == TRUE)
    last   <- if (nrow(surges) > 0) format(max(surges$week), "%b %d, %Y") else "None"
    valueBox(last, "Most Recent Surge", icon = icon("calendar"), color = "orange")
  })

  output$vb_max_zscore <- renderValueBox({
    maxz <- max(weekly_incidents$z_score, na.rm = TRUE)
    valueBox(round(maxz, 2), "Peak Z-Score", icon = icon("chart-bar"), color = "yellow")
  })

  # -- TAB 1: USI plots -----------------------------------------------------

  output$plt_usi_timeline <- renderPlotly({
    df <- usi_data %>% filter(!is.na(USI))
    p <- ggplot(df, aes(x = month, y = USI)) +
      annotate("rect", xmin = min(df$month), xmax = max(df$month),
               ymin = THRESH_CRITICAL, ymax = Inf,
               fill = "#e74c3c", alpha = 0.08) +
      annotate("rect", xmin = min(df$month), xmax = max(df$month),
               ymin = THRESH_HIGH, ymax = THRESH_CRITICAL,
               fill = "#e67e22", alpha = 0.08) +
      annotate("rect", xmin = min(df$month), xmax = max(df$month),
               ymin = THRESH_ELEVATED, ymax = THRESH_HIGH,
               fill = "#f1c40f", alpha = 0.08) +
      annotate("rect", xmin = min(df$month), xmax = max(df$month),
               ymin = -Inf, ymax = THRESH_ELEVATED,
               fill = "#27ae60", alpha = 0.08) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
      geom_line(color = "#2c3e50", linewidth = 1.1) +
      geom_point(aes(color = risk_level), size = 3) +
      scale_color_manual(values = risk_colors, name = "Risk Level",
                         drop = FALSE) +
      labs(x = NULL, y = "Urban Strain Index (USI)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")

    ggplotly(p, tooltip = c("x", "y", "colour")) %>%
      layout(legend = list(orientation = "h", y = -0.15))
  })

  output$plt_usi_decomp <- renderPlotly({
    df <- usi_data %>%
      filter(!is.na(USI)) %>%
      transmute(
        month,
        `EMS Load (x0.40)`      = z_ems_load * W_EMS_LOAD,
        `Response Time (x0.35)` = z_response_time * W_RESPONSE_TIME,
        `Offload Delay (x0.25)` = z_offload_delay * W_OFFLOAD_DELAY
      ) %>%
      pivot_longer(-month, names_to = "component", values_to = "contribution")

    p <- ggplot(df, aes(x = month, y = contribution, fill = component)) +
      geom_area(alpha = 0.75, position = "stack") +
      geom_hline(yintercept = 0, linetype = "dashed") +
      scale_fill_manual(values = c("#e74c3c", "#f39c12", "#3498db")) +
      labs(x = NULL, y = "Weighted Z-Score Contribution", fill = NULL) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")

    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.22))
  })

  output$plt_risk_calendar <- renderPlotly({
    df <- usi_data %>%
      filter(!is.na(USI)) %>%
      mutate(yr = factor(year(month)),
             mo = month(month, label = TRUE))

    p <- ggplot(df, aes(x = mo, y = yr, fill = USI)) +
      geom_tile(color = "white", linewidth = 1) +
      geom_text(aes(label = round(USI, 1)), color = "white", size = 3.5) +
      scale_fill_gradient2(
        low = "#27ae60", mid = "#f39c12", high = "#e74c3c",
        midpoint = THRESH_HIGH, name = "USI"
      ) +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 12) +
      theme(panel.grid = element_blank())

    ggplotly(p)
  })

  # -- TAB 2: Epidemic Curve plots -------------------------------------------

  output$plt_epicurve <- renderPlotly({
    df_long <- epi_curve %>%
      select(date, `EMS Calls` = ems_calls, `Motor Vehicle` = mva,
             `Medical Assist` = medical, Other = other) %>%
      pivot_longer(-date, names_to = "type", values_to = "count")

    p <- ggplot() +
      geom_col(data = df_long, aes(x = date, y = count, fill = type),
               position = "stack", width = 1) +
      geom_line(data = epi_curve, aes(x = date, y = roll7),
                color = "#2c3e50", linewidth = 1, linetype = "solid") +
      scale_fill_manual(
        values = c("EMS Calls" = "#e74c3c", "Motor Vehicle" = "#e67e22",
                   "Medical Assist" = "#3498db", "Other" = "#95a5a6")
      ) +
      labs(x = NULL, y = "Daily Incidents", fill = NULL,
           caption = "Black line = 7-day rolling average") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")

    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.15))
  })

  output$plt_growth_rate <- renderPlotly({
    df <- weekly_growth %>% filter(!is.na(growth_rate))
    p <- ggplot(df, aes(x = week, y = growth_rate)) +
      geom_hline(yintercept = 1.0, color = "#e74c3c", linewidth = 1,
                 linetype = "dashed") +
      geom_line(color = "#2c3e50", linewidth = 0.8) +
      geom_point(aes(color = growth_rate > 1), size = 2) +
      scale_color_manual(values = c("TRUE" = "#e74c3c", "FALSE" = "#27ae60"),
                         guide = "none") +
      annotate("text", x = min(df$week), y = 1.05,
               label = "Ro = 1.0 (stable)", hjust = 0, size = 3,
               color = "#e74c3c") +
      labs(x = NULL, y = "Operational Ro (growth ratio)") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_dow_pattern <- renderPlotly({
    df <- incidents %>%
      filter(!is.na(date)) %>%
      mutate(dow = wday(date, label = TRUE, abbr = TRUE)) %>%
      group_by(dow) %>%
      summarise(
        avg = n() / n_distinct(date),
        emergent_pct = round(100 * mean(Priority == "Emergent", na.rm = TRUE), 1),
        .groups = "drop"
      )

    p <- ggplot(df, aes(x = dow, y = avg, fill = emergent_pct)) +
      geom_col(alpha = 0.85) +
      scale_fill_gradient(low = "#3498db", high = "#e74c3c",
                          name = "% Emergent") +
      labs(x = NULL, y = "Avg Incidents / Day") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  # -- TAB 3: Map ------------------------------------------------------------

  output$map_stations <- renderLeaflet({

    # Merge strain data with station geo
    map_data <- station_totals %>% filter(!is.na(lat))

    # Determine color based on latest strain if available
    map_data <- map_data %>%
      left_join(
        station_strain_latest %>%
          select(station_label, strain, risk_level),
        by = "station_label"
      ) %>%
      mutate(
        risk_level = ifelse(is.na(risk_level), "Normal", risk_level),
        marker_color = case_when(
          risk_level == "Critical" ~ "red",
          risk_level == "High"     ~ "orange",
          risk_level == "Elevated" ~ "cadetblue",
          TRUE                     ~ "green"
        ),
        popup_text = paste0(
          "<b>", name, "</b><br>",
          address, "<br><hr>",
          "<b>Total Incidents:</b> ", format(total_incidents, big.mark = ","), "<br>",
          "<b>Emergent:</b> ", format(emergent, big.mark = ","),
          " (", emergent_pct, "%)<br>",
          "<b>Latest Strain Score:</b> ", round(strain, 2), "<br>",
          "<b>Risk Level:</b> <span style='color:",
          risk_colors[risk_level], ";font-weight:bold'>",
          risk_level, "</span>"
        )
      )

    # Hospital popup data
    hosp_data <- hospital_geo %>%
      left_join(hospital_totals, by = c("name" = "hospital"))

    hosp_data$popup_text <- paste0(
      "<b>", hosp_data$name, "</b><br>",
      "<b>Transports:</b> ",
      ifelse(is.na(hosp_data$transports), "N/A",
             format(hosp_data$transports, big.mark = ",")), "<br>",
      "<b>Avg Offload:</b> ",
      ifelse(is.na(hosp_data$avg_offload), "N/A",
             paste0(hosp_data$avg_offload, " min"))
    )

    # Build map
    leaflet() %>%
      addProviderTiles(providers$CartoDB.DarkMatter,
                       options = providerTileOptions(opacity = 0.9)) %>%
      setView(lng = -95.625, lat = 29.585, zoom = 13) %>%

      # ZIP code circles (background)
      addCircles(
        data = zip_incident_density %>% filter(!is.na(lat)),
        lng = ~lng, lat = ~lat,
        radius = ~sqrt(transports) * 50,
        color = "#48cae4", fillColor = "#48cae4",
        fillOpacity = 0.15, weight = 1,
        popup = ~paste0("<b>ZIP ", zip, "</b><br>Transports: ", transports,
                        "<br>Avg Offload: ", avg_offload, " min"),
        group = "ZIP Zones"
      ) %>%

      # Fire stations (sized by volume, colored by risk)
      addCircleMarkers(
        data = map_data,
        lng = ~lng, lat = ~lat,
        radius = ~pmax(sqrt(total_incidents / 50), 8),
        color = ~marker_color,
        fillColor = ~marker_color,
        fillOpacity = 0.7,
        weight = 2,
        popup = ~popup_text,
        label = ~station_label,
        group = "Fire Stations"
      ) %>%

      # Hospitals
      addAwesomeMarkers(
        data = hosp_data %>% filter(!is.na(lat)),
        lng = ~lng, lat = ~lat,
        popup = ~popup_text,
        label = ~name,
        icon = awesomeIcons(
          icon = "plus-sign",
          markerColor = "blue",
          library = "glyphicon"
        ),
        group = "Hospitals"
      ) %>%

      # Legend
      addLegend(
        position = "bottomright",
        colors   = c("#27ae60", "#48cae4", "#e67e22", "#e74c3c", "#2b83ba"),
        labels   = c("Normal Strain", "Elevated Strain",
                      "High Strain", "Critical Strain", "Hospital"),
        title    = "Operational Status",
        opacity  = 0.8
      ) %>%

      addLayersControl(
        overlayGroups = c("Fire Stations", "Hospitals", "ZIP Zones"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })

  output$plt_station_ranked <- renderPlotly({
    df <- station_totals %>%
      filter(!is.na(station_label)) %>%
      arrange(desc(total_incidents))

    p <- ggplot(df, aes(x = reorder(station_label, total_incidents),
                        y = total_incidents)) +
      geom_col(aes(fill = emergent_pct), alpha = 0.85) +
      scale_fill_gradient(low = "#3498db", high = "#e74c3c",
                          name = "% Emergent") +
      coord_flip() +
      labs(x = NULL, y = "Total Incidents (Jan 2023 - Sep 2024)") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_hospital_volume <- renderPlotly({
    df <- hospital_totals %>% filter(!is.na(hospital))

    p <- ggplot(df, aes(x = reorder(hospital, transports),
                        y = transports, fill = avg_offload)) +
      geom_col(alpha = 0.85) +
      scale_fill_gradient(low = "#2ecc71", high = "#e74c3c",
                          name = "Avg Offload\n(min)") +
      coord_flip() +
      labs(x = NULL, y = "Total Transports") +
      theme_minimal(base_size = 11)
    ggplotly(p)
  })

  # -- TAB 4: Component plots ------------------------------------------------

  output$plt_ems_load <- renderPlotly({
    df <- usi_data %>% filter(!is.na(ems_dispatches))
    p <- ggplot(df, aes(x = month, y = ems_dispatches)) +
      geom_col(fill = "#e74c3c", alpha = 0.7) +
      geom_smooth(method = "loess", se = FALSE, color = "#2c3e50",
                  span = 0.5, linewidth = 1) +
      labs(x = NULL, y = "Dispatches") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_response <- renderPlotly({
    avg_resp <- mean(ems_response$response_decimal, na.rm = TRUE)
    p <- ggplot(ems_response, aes(x = date, y = response_decimal)) +
      geom_line(color = "#e67e22", linewidth = 1) +
      geom_point(color = "#e67e22", size = 2) +
      geom_hline(yintercept = avg_resp, linetype = "dashed", color = "gray50") +
      annotate("text", x = min(ems_response$date), y = avg_resp + 0.12,
               label = paste0("Avg: ", round(avg_resp, 1), " min"),
               hjust = 0, size = 3, color = "gray50") +
      labs(x = NULL, y = "Minutes") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_offload_comp <- renderPlotly({
    df <- monthly_offload
    p <- ggplot(df, aes(x = month)) +
      geom_ribbon(aes(ymin = med_offload, ymax = p90_offload),
                  fill = "#3498db", alpha = 0.2) +
      geom_line(aes(y = avg_offload), color = "#3498db", linewidth = 1) +
      geom_line(aes(y = med_offload), color = "#2ecc71", linetype = "dashed") +
      labs(x = NULL, y = "Minutes",
           caption = "Blue = Mean, Green dashed = Median, Shaded = Median to P90") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_overlay <- renderPlotly({
    df <- usi_data %>%
      filter(!is.na(USI)) %>%
      transmute(month,
                `EMS Load`      = z_ems_load,
                `Response Time` = z_response_time,
                `Offload Delay` = z_offload_delay) %>%
      pivot_longer(-month, names_to = "signal", values_to = "zscore")

    p <- ggplot(df, aes(x = month, y = zscore, color = signal)) +
      geom_line(linewidth = 1) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray70") +
      scale_color_manual(values = c("#e74c3c", "#f39c12", "#3498db")) +
      labs(x = NULL, y = "Z-Score", color = NULL) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.22))
  })

  # -- TAB 5: Spatial --------------------------------------------------------

  output$plt_station_heatmap <- renderPlotly({
    df <- station_strain %>%
      mutate(yr_mo = format(month, "%Y-%m"),
             stn   = str_extract(station_label, "Station \\d+")) %>%
      filter(!is.na(stn))

    p <- ggplot(df, aes(x = yr_mo, y = stn, fill = strain)) +
      geom_tile(color = "white") +
      scale_fill_gradient2(
        low = "#27ae60", mid = "#f39c12", high = "#e74c3c",
        midpoint = 0, name = "Strain"
      ) +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 11) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            panel.grid = element_blank())
    ggplotly(p)
  })

  output$plt_station_bar <- renderPlotly({
    df <- incidents %>%
      filter(!is.na(station_label)) %>%
      group_by(station_label) %>%
      summarise(Total = n(),
                Emergent = sum(Priority == "Emergent", na.rm = TRUE),
                .groups = "drop") %>%
      arrange(desc(Total))

    p <- ggplot(df, aes(x = reorder(station_label, Total), y = Total)) +
      geom_col(fill = "#3498db", alpha = 0.75) +
      geom_col(aes(y = Emergent), fill = "#e74c3c", alpha = 0.70) +
      coord_flip() +
      labs(x = NULL, y = "Incidents (red = Emergent)") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_zip_offload <- renderPlotly({
    df <- offload %>%
      filter(!is.na(zip)) %>%
      group_by(zip) %>%
      summarise(avg = mean(offload_minutes, na.rm = TRUE),
                n = n(), .groups = "drop")

    p <- ggplot(df, aes(x = reorder(zip, avg), y = avg, size = n)) +
      geom_point(color = "#e74c3c", alpha = 0.7) +
      coord_flip() +
      labs(x = "ZIP Code", y = "Avg Offload (min)", size = "Transports") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_shift <- renderPlotly({
    df <- incidents %>%
      filter(!is.na(station_label), !is.na(Shift)) %>%
      group_by(station_label, Shift) %>%
      summarise(n = n(), .groups = "drop")

    p <- ggplot(df, aes(x = station_label, y = n, fill = Shift)) +
      geom_col(position = "dodge") +
      scale_fill_brewer(palette = "Set2") +
      labs(x = NULL, y = "Incidents") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
    ggplotly(p)
  })

  # -- TAB 6: Surge ----------------------------------------------------------

  output$plt_surge_timeline <- renderPlotly({
    df <- weekly_incidents %>% filter(!is.na(z_score))

    p <- ggplot(df, aes(x = week, y = count)) +
      geom_ribbon(aes(ymin = pmax(roll_mean - SURGE_SIGMA * roll_sd, 0),
                      ymax = roll_mean + SURGE_SIGMA * roll_sd),
                  fill = "gray80", alpha = 0.4) +
      geom_line(aes(y = roll_mean), color = "gray50", linetype = "dashed") +
      geom_line(color = "#2c3e50", linewidth = 0.8) +
      geom_point(data = df %>% filter(surge),
                 color = "#e74c3c", size = 4, shape = 18) +
      labs(x = NULL, y = "Weekly Incidents",
           subtitle = "Red diamonds = surge weeks (>2sd). Gray band = expected range.") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })

  output$plt_hourly <- renderPlotly({
    df <- incidents %>%
      filter(!is.na(hour)) %>%
      group_by(hour) %>%
      summarise(avg = n() / n_distinct(date), .groups = "drop")

    p <- ggplot(df, aes(x = hour, y = avg)) +
      geom_area(fill = "#3498db", alpha = 0.25) +
      geom_line(color = "#3498db", linewidth = 1) +
      scale_x_continuous(breaks = seq(0, 23, 3)) +
      labs(x = "Hour of Day", y = "Avg Incidents / Day") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_incident_types <- renderPlotly({
    df <- incidents %>%
      group_by(Incident.Type) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(desc(n)) %>%
      head(10) %>%
      mutate(Incident.Type = str_trunc(Incident.Type, 42))

    p <- ggplot(df, aes(x = reorder(Incident.Type, n), y = n)) +
      geom_col(fill = "#9b59b6", alpha = 0.8) +
      coord_flip() +
      labs(x = NULL, y = "Count") +
      theme_minimal(base_size = 11)
    ggplotly(p)
  })

  # -- TAB 7: Hospital -------------------------------------------------------

  output$plt_offload_hist <- renderPlotly({
    med_val <- median(offload$offload_minutes, na.rm = TRUE)
    p <- ggplot(offload, aes(x = offload_minutes)) +
      geom_histogram(bins = 40, fill = "#3498db", alpha = 0.7, color = "white") +
      geom_vline(xintercept = med_val, color = "#e74c3c",
                 linetype = "dashed", linewidth = 1) +
      annotate("text", x = med_val + 3, y = Inf,
               label = paste0("Median: ", round(med_val, 1), " min"),
               vjust = 2, hjust = 0, color = "#e74c3c", size = 3.5) +
      labs(x = "Offload Time (min)", y = "Count") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_offload_hospital <- renderPlotly({
    df <- offload %>%
      filter(!is.na(hospital)) %>%
      group_by(hospital) %>%
      summarise(avg = mean(offload_minutes, na.rm = TRUE),
                med = median(offload_minutes, na.rm = TRUE),
                n = n(), .groups = "drop")

    p <- ggplot(df, aes(x = reorder(hospital, avg), y = avg)) +
      geom_col(fill = "#e67e22", alpha = 0.8) +
      geom_point(aes(y = med), color = "#2c3e50", size = 3, shape = 18) +
      coord_flip() +
      labs(x = NULL, y = "Minutes (bar=mean, diamond=median)") +
      theme_minimal(base_size = 11)
    ggplotly(p)
  })

  output$plt_offload_trend <- renderPlotly({
    df <- offload %>%
      filter(!is.na(hospital)) %>%
      group_by(month, hospital) %>%
      summarise(avg = mean(offload_minutes, na.rm = TRUE), .groups = "drop")

    p <- ggplot(df, aes(x = month, y = avg, color = hospital)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      labs(x = NULL, y = "Avg Offload (min)", color = "Hospital") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.22))
  })

  output$plt_offload_disposition <- renderPlotly({
    df <- offload %>%
      group_by(Disposition) %>%
      summarise(avg = mean(offload_minutes, na.rm = TRUE),
                n = n(), .groups = "drop") %>%
      filter(!is.na(Disposition))

    p <- ggplot(df, aes(x = reorder(Disposition, avg), y = avg, size = n)) +
      geom_point(color = "#8e44ad", alpha = 0.7) +
      coord_flip() +
      labs(x = NULL, y = "Avg Offload (min)", size = "Count") +
      theme_minimal(base_size = 11)
    ggplotly(p)
  })

  output$plt_offload_bubble <- renderPlotly({
    df <- offload %>%
      filter(!is.na(hospital), !is.na(zip)) %>%
      group_by(zip, hospital) %>%
      summarise(avg = mean(offload_minutes, na.rm = TRUE),
                n = n(), .groups = "drop")

    p <- ggplot(df, aes(x = zip, y = hospital, size = n, color = avg)) +
      geom_point(alpha = 0.7) +
      scale_color_gradient(low = "#2ecc71", high = "#e74c3c", name = "Avg min") +
      labs(x = "ZIP Code", y = NULL, size = "Transports") +
      theme_minimal(base_size = 11) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    ggplotly(p)
  })

  # -- TAB 8: Infrastructure -------------------------------------------------

  output$plt_water_types <- renderPlotly({
    df <- water %>%
      group_by(category) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(desc(n))

    p <- ggplot(df, aes(x = reorder(category, n), y = n)) +
      geom_col(fill = "#1abc9c", alpha = 0.8) +
      coord_flip() +
      labs(x = NULL, y = "Requests") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_cfs_nature <- renderPlotly({
    df <- cfs %>%
      filter(!is.na(nature)) %>%
      group_by(nature) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(desc(n)) %>%
      head(15)

    p <- ggplot(df, aes(x = reorder(nature, n), y = n)) +
      geom_col(fill = "#8e44ad", alpha = 0.8) +
      coord_flip() +
      labs(x = NULL, y = "Count") +
      theme_minimal(base_size = 11)
    ggplotly(p)
  })

  output$plt_water_zip <- renderPlotly({
    df <- water %>%
      filter(!is.na(zip)) %>%
      group_by(zip) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(desc(n))

    p <- ggplot(df, aes(x = reorder(zip, n), y = n)) +
      geom_col(fill = "#2980b9", alpha = 0.8) +
      coord_flip() +
      labs(x = "ZIP Code", y = "Requests") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_cfs_hourly <- renderPlotly({
    df <- cfs %>%
      filter(!is.na(hour)) %>%
      group_by(hour) %>%
      summarise(n = n(), .groups = "drop")

    p <- ggplot(df, aes(x = hour, y = n)) +
      geom_area(fill = "#8e44ad", alpha = 0.25) +
      geom_line(color = "#8e44ad", linewidth = 1) +
      scale_x_continuous(breaks = seq(0, 23, 3)) +
      labs(x = "Hour of Day", y = "CFS Count") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_water_daily <- renderPlotly({
    df <- water %>%
      filter(!is.na(date)) %>%
      group_by(date) %>%
      summarise(n = n(), .groups = "drop")

    p <- ggplot(df, aes(x = date, y = n)) +
      geom_col(fill = "#1abc9c", alpha = 0.7) +
      geom_smooth(method = "loess", se = FALSE, color = "#2c3e50",
                  span = 0.3, linewidth = 1) +
      labs(x = NULL, y = "Daily Requests") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  # -- TAB 9: Correlation ---------------------------------------------------

  output$plt_corr_matrix <- renderPlotly({
    corr_df <- usi_data %>%
      filter(!is.na(USI)) %>%
      select(
        `EMS Dispatches`  = ems_dispatches,
        `Response Time`   = response_decimal,
        `Offload Delay`   = avg_offload,
        `Emergent %`      = emergent_pct,
        USI
      ) %>%
      drop_na()

    if (nrow(corr_df) < 3) {
      plot_ly() %>% add_annotations(text = "Insufficient data",
                                    showarrow = FALSE)
    } else {
      cm <- cor(corr_df, use = "pairwise.complete.obs")
      plot_ly(
        x = colnames(cm), y = colnames(cm), z = cm,
        type = "heatmap",
        colorscale = list(c(0, "#3498db"), c(0.5, "#ecf0f1"), c(1, "#e74c3c")),
        zmin = -1, zmax = 1
      ) %>%
        layout(
          xaxis = list(tickangle = 45),
          yaxis = list(autorange = "reversed")
        )
    }
  })

  output$plt_scatter_load_response <- renderPlotly({
    df <- usi_data %>% filter(!is.na(ems_dispatches), !is.na(response_decimal))

    p <- ggplot(df, aes(x = ems_dispatches, y = response_decimal,
                        color = risk_level)) +
      geom_point(size = 3, alpha = 0.7) +
      geom_smooth(method = "lm", se = TRUE, color = "gray40",
                  linetype = "dashed") +
      scale_color_manual(values = risk_colors) +
      labs(x = "EMS Dispatches", y = "Avg Response (min)", color = "Risk") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_scatter_emergent_offload <- renderPlotly({
    df <- usi_data %>% filter(!is.na(emergent_pct), !is.na(avg_offload))

    p <- ggplot(df, aes(x = emergent_pct, y = avg_offload)) +
      geom_point(size = 3, color = "#e67e22", alpha = 0.7) +
      geom_smooth(method = "lm", se = TRUE, color = "#2c3e50",
                  linetype = "dashed") +
      scale_x_continuous(labels = percent_format()) +
      labs(x = "% Emergent Incidents", y = "Avg Offload (min)") +
      theme_minimal(base_size = 12)
    ggplotly(p)
  })

  output$plt_dual_axis <- renderPlotly({
    df <- usi_data %>% filter(!is.na(USI))

    plot_ly(df, x = ~month) %>%
      add_lines(y = ~USI, name = "USI",
                line = list(color = "#e74c3c", width = 2.5)) %>%
      add_lines(y = ~response_decimal, name = "Response (min)",
                yaxis = "y2",
                line = list(color = "#3498db", width = 2, dash = "dot")) %>%
      layout(
        yaxis  = list(title = "USI", side = "left", color = "#e74c3c"),
        yaxis2 = list(title = "Response Time (min)", side = "right",
                      overlaying = "y", color = "#3498db"),
        legend = list(orientation = "h", y = -0.15),
        hovermode = "x unified"
      )
  })

  # -- TAB 10: Fire Services Analysis ----------------------------------------

  output$plt_fire_daily <- renderPlotly({
    p <- ggplot(daily_fire, aes(x = date, y = fire_count)) +
      geom_col(fill = "#e74c3c", alpha = 0.7) +
      geom_line(aes(y = fire_roll7), color = "#c0392b", size = 1) +
      labs(title = "Daily Fire Incidents (7-day rolling average)",
           x = NULL, y = "Fire Incidents") +
      theme_minimal() +
      theme(plot.title = element_text(size = 13, face = "bold"))
    ggplotly(p, tooltip = c("x", "y")) %>% config(displayModeBar = FALSE)
  })

  output$plt_fire_vs_ems <- renderPlotly({
    comp <- monthly_fire %>%
      left_join(monthly_ems %>% select(month, ems = ems_dispatches), by = "month") %>%
      pivot_longer(cols = c(fire_incidents, ems), names_to = "Service", values_to = "Count") %>%
      filter(!is.na(Count))
    p <- ggplot(comp, aes(x = month, y = Count, fill = Service)) +
      geom_col(position = "dodge", alpha = 0.8) +
      scale_fill_manual(values = c(fire_incidents = "#e74c3c", ems = "#3498db")) +
      labs(title = "Fire vs EMS Incident Volume (Monthly)",
           x = NULL, y = "Incidents", fill = NULL) +
      theme_minimal() +
      theme(plot.title = element_text(size = 13, face = "bold"))
    ggplotly(p, tooltip = c("x", "y", "fill")) %>% config(displayModeBar = FALSE)
  })

  output$plt_turnout_time <- renderPlotly({
    if (nrow(monthly_turnout) > 0 && !is.na(monthly_turnout$avg_turnout[1])) {
      p <- ggplot(monthly_turnout %>% filter(!is.na(avg_turnout)), aes(x = month, y = avg_turnout)) +
        geom_line(color = "#2980b9", size = 1) +
        geom_point(color = "#2980b9", size = 2) +
        labs(title = "Fire/EMS Average Turnout Time Trend",
             x = NULL, y = "Minutes") +
        theme_minimal() +
        theme(plot.title = element_text(size = 13, face = "bold"))
      ggplotly(p, tooltip = c("x", "y")) %>% config(displayModeBar = FALSE)
    } else {
      ggplot() + annotate("text", x = 0.5, y = 0.5, label = "No turnout time data") +
        theme_void()
    }
  })

  output$plt_fire_types <- renderPlotly({
    if (nrow(fire_incidents) > 0) {
      types <- fire_incidents %>%
        group_by(Incident.Type) %>%
        summarise(count = n(), .groups = "drop") %>%
        arrange(desc(count)) %>%
        slice_head(n = 10)
      p <- ggplot(types, aes(x = reorder(Incident.Type, count), y = count)) +
        geom_col(fill = "#e67e22", alpha = 0.8) +
        coord_flip() +
        labs(title = "Top 10 Fire Incident Types", x = NULL, y = "Count") +
        theme_minimal() +
        theme(plot.title = element_text(size = 13, face = "bold"))
      ggplotly(p, tooltip = c("x", "y")) %>% config(displayModeBar = FALSE)
    } else {
      ggplot() + annotate("text", x = 0.5, y = 0.5, label = "No fire incident data") +
        theme_void()
    }
  })

  output$dt_fire_coverage <- renderDT({
    if (nrow(fire_coverage) > 0) {
      datatable(fire_coverage %>% head(10), options = list(pageLength = 5, scrollX = TRUE))
    } else {
      datatable(data.frame(message = "No fire station coverage data loaded"))
    }
  })

  # -- TAB 11: Mutual Aid & Dispatch ----------------------------------------

  output$plt_mutual_aid_trend <- renderPlotly({
    if (nrow(monthly_mutual_aid) > 0) {
      p <- ggplot(monthly_mutual_aid, aes(x = month, y = mutual_aid_calls)) +
        geom_col(fill = "#9b59b6", alpha = 0.8) +
        labs(title = "Mutual Aid Requests Over Time",
             x = NULL, y = "Mutual Aid Calls") +
        theme_minimal() +
        theme(plot.title = element_text(size = 13, face = "bold"))
      ggplotly(p, tooltip = c("x", "y")) %>% config(displayModeBar = FALSE)
    } else {
      plotly_empty() %>% layout(title = "No mutual aid data")
    }
  })

  output$plt_mutual_aid_monthly <- renderPlotly({
    if (nrow(monthly_mutual_aid) > 0) {
      p <- ggplot(monthly_mutual_aid, aes(x = month, y = mutual_aid_calls)) +
        geom_line(color = "#e74c3c", linewidth = 1) +
        geom_point(color = "#e74c3c", size = 2) +
        labs(title = "Monthly Mutual Aid Requests",
             x = NULL, y = "Count") +
        theme_minimal() +
        theme(plot.title = element_text(size = 13, face = "bold"))
      ggplotly(p, tooltip = c("x", "y")) %>% config(displayModeBar = FALSE)
    } else {
      plotly_empty() %>% layout(title = "No mutual aid data")
    }
  })

  output$plt_dispatch_trend <- renderPlotly({
    if (nrow(monthly_dispatch) > 0) {
      p <- ggplot(monthly_dispatch, aes(x = month, y = dispatch_count)) +
        geom_area(fill = "#3498db", alpha = 0.6) +
        geom_line(color = "#2980b9", linewidth = 1) +
        labs(title = "Dispatch Call Volume Over Time",
             x = NULL, y = "Dispatches") +
        theme_minimal() +
        theme(plot.title = element_text(size = 13, face = "bold"))
      ggplotly(p, tooltip = c("x", "y")) %>% config(displayModeBar = FALSE)
    } else {
      plotly_empty() %>% layout(title = "No dispatch data")
    }
  })

  output$plt_all_services_overlay <- renderPlotly({
    comp <- monthly_ems %>%
      select(month, EMS = ems_dispatches) %>%
      left_join(monthly_fire %>% select(month, Fire = fire_incidents), by = "month") %>%
      left_join(monthly_mutual_aid %>% select(month, `Mutual Aid` = mutual_aid_calls), by = "month") %>%
      left_join(monthly_dispatch %>% select(month, Dispatch = dispatch_count), by = "month") %>%
      pivot_longer(cols = -month, names_to = "Service", values_to = "Count") %>%
      filter(!is.na(Count))
    
    p <- plot_ly() %>%
      add_lines(data = comp %>% filter(Service == "EMS"), x = ~month, y = ~Count, name = "EMS", line = list(color = "#3498db")) %>%
      add_lines(data = comp %>% filter(Service == "Fire"), x = ~month, y = ~Count, name = "Fire", line = list(color = "#e74c3c")) %>%
      add_lines(data = comp %>% filter(Service == "Mutual Aid"), x = ~month, y = ~Count, name = "Mutual Aid", line = list(color = "#9b59b6")) %>%
      add_lines(data = comp %>% filter(Service == "Dispatch"), x = ~month, y = ~Count, name = "Dispatch", line = list(color = "#f39c12")) %>%
      layout(
        title = "All Services Activity Overlay",
        xaxis = list(title = ""),
        yaxis = list(title = "Count"),
        hovermode = "x unified"
      ) %>% config(displayModeBar = FALSE)
    p
  })

  # -- TAB 12: Data Explorer -------------------------------------------------

  output$dt_explorer <- renderDT({
    df <- switch(input$ds_select,
      "usi" = usi_data %>%
        select(Month = month, USI, Risk = risk_level,
               `Z: EMS` = z_ems_load, `Z: Response` = z_response_time,
               `Z: Offload` = z_offload_delay,
               Dispatches = ems_dispatches,
               `Resp (min)` = response_decimal,
               `Offload (min)` = avg_offload),

      "incidents" = incidents %>%
        select(Date = date, Type = Incident.Type, Priority,
               Station = station_label, District, Shift, City) %>%
        head(2000),

      "offload" = offload %>%
        select(Date = date, Hospital = hospital, ZIP = zip,
               `Offload (min)` = offload_minutes,
               Disposition, Gender, Priority) %>%
        head(2000),

      "cfs" = cfs %>%
        select(DateTime = datetime, Nature = nature,
               Source = callsource, Beat = beat,
               Street = streetonly) %>%
        head(2000),

      "water" = water %>%
        select(Date = date, Category = category, ZIP = zip,
               Address = Formatted.Address) %>%
        head(2000),

      "station" = station_strain %>%
        select(Month = month, Station = station_label,
               Incidents = incidents, Emergent = emergent,
               Strain = strain, Risk = risk_level),

      "weekly" = weekly_incidents %>%
        select(Week = week, Count = count,
               `Roll Mean` = roll_mean, `Roll SD` = roll_sd,
               `Z-Score` = z_score, Surge = surge),

      "fire" = fire_incidents %>%
        select(Date = date, Type = Incident.Type, Station = Station,
               District = District.Name, Shift = Shift) %>%
        head(2000),

      "turnout" = turnout_time %>%
        select(Month = month, `Turnout (min)` = Average.Response.Minutes) %>%
        head(2000),

      "mutual" = mutual_aid %>%
        select(Date = date, Type = Incident.Type, District = District.Name) %>%
        head(2000),

      "dispatch" = dispatch %>%
        select(Date = date, `Total Calls` = total_calls) %>%
        head(2000)
    )

    datatable(df,
              options = list(pageLength = 15, scrollX = TRUE),
              filter = "top", rownames = FALSE) %>%
      formatRound(intersect(
        names(df),
        c("USI","Z: EMS","Z: Response","Z: Offload","Strain",
          "Resp (min)","Offload (min)","Roll Mean","Roll SD","Z-Score")
      ), digits = 2)
  })

}

# ============================================================================
# Launch
# ============================================================================
shinyApp(ui, server)
