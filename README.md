# 🏙️ Sugar Land Operational Surveillance Dashboard

**Live Demo:** https://matthewchen3241.shinyapps.io/sugar-land-surveillance/

> *"If wastewater surveillance detects viral signals before clinical cases spike, what municipal datasets can act as complementary early-warning signals of community strain?"*

---

## 🎯 The Concept

This project applies **epidemiological surveillance logic** — specifically the methodology behind the [Houston Wastewater Epidemiology Dashboard](https://houstonwastewater.org/) (City of Houston × Rice University × Houston Health Department) — to Sugar Land's open operational data.

Instead of measuring viral RNA concentrations, we measure **operational loads**:

| Epidemiology | This Dashboard |
|---|---|
| Viral copies in wastewater | EMS call volume |
| Viral RNA processing time | EMS response time |
| Hospital absorption rate | Hospital offload delay |
| Sewershed catchment area | Fire station district |
| Outbreak detection (EARS) | Weekly surge detection (SPC) |
| Epidemic curve | Daily incident histogram |
| Reproduction number (R) | Operational Ro (week-over-week growth) |

---

## 📊 Urban Strain Index (USI)

A composite risk score inspired by wastewater epidemiology's multi-marker approach:

```
USI = 0.40 × EMS-load(z) + 0.35 × response-time(z) + 0.25 × offload-delay(z)
```

| Level | USI | Action |
|---|---|---|
| 🟢 Normal | < 0 | Routine operations |
| 🟡 Elevated | 0 – 0.75 | Monitor trends |
| 🟠 High | 0.75 – 1.5 | Prepare surge resources |
| 🔴 Critical | > 1.5 | Activate contingency plan |

---

## 🗺️ Map Feature

Fire stations are treated as **"sewershed sampling sites"** — the geographic anchors of operational surveillance. The interactive Leaflet map shows:
- Circle **size** = incident volume
- Circle **color** = latest strain level (green → red)  
- Blue markers = hospitals (with transport counts + avg offload time)
- ZIP code circles = transport density

---

## 📈 Key Features

| Tab | What it does |
|---|---|
| **Strain Index (USI)** | Composite risk timeline with colored risk zones + heat calendar |
| **Epidemic Curve** | Daily incident histogram by call type + 7-day rolling average |
| **Operational Ro** | Week-over-week growth ratio (R > 1 = demand growing) |
| **Operational Map** | Interactive Leaflet map of stations, hospitals, ZIP zones |
| **Spatial Hotspots** | Station-by-month strain heatmap + shift workload |
| **Surge Detection** | Rolling z-score aberration detection (SPC, inspired by CDC EARS) |
| **Hospital Offload** | Distribution + by-hospital averages + monthly trends |
| **Infrastructure Load** | Water utility requests + calls for service patterns |
| **Correlation Lab** | Cross-signal correlation matrix + scatter plots |
| **Data Explorer** | Filterable DT tables for all 7 datasets |
| **About** | Full methodology, data sources, recommendations |

---

## 🗂️ Data Sources (Sugar Land Open Data)

All data from [data.sugarlandtx.gov](https://data.sugarlandtx.gov):

| Dataset | Records | Period |
|---|---|---|
| Emergency Services Incident Calls | ~25,000 | Jan 2023 – Sep 2024 |
| EMS Average Response Times | Monthly | Jan 2023 – Nov 2025 |
| Hospital Offload Times | ~4,500 | 2023 |
| Calls for Service | ~4,200 | Dec 2023 |
| Water Utility Service Requests | ~1,500 | Oct 2023 |
| NAC/RAC Activity Center Boundaries | 14 zones | — |

---

## 🚀 Recommended Real-Time / Additional Datasets

### Real-Time Feeds Available Now
- **[Texas DSHS Flu Surveillance](https://www.dshs.texas.gov/IDCU/disease/influenza/surveillance/)** — weekly ILI rates for Sugar Land's region
- **[Weather API (OpenWeatherMap)](https://openweathermap.org/api)** — real-time temp/heat index (EMS calls spike on extreme heat days)
- **[TxDOT Traffic Counts](https://www.txdot.gov/data-maps/roadway-inventory.html)** — hourly traffic volume on key Sugar Land corridors

### High-Impact Additional Datasets
1. **Crime / Police Reports (multi-year)** — extend CFS beyond one month for trend analysis
2. **Building Permits & Development Activity** — population-growth pressure on emergency services
3. **Code Enforcement Complaints** — infrastructure decay proxy signal
4. **Census Tract Population (ACS)** — per-capita normalization
5. **311 Non-Emergency Service Requests** — broad community demand signal
6. **TX DSHS COVID/Flu Active Surveillance** — direct health signal for cross-correlation

---

## 🛠️ Tech Stack

- **R Shiny** + **shinydashboard** — UI framework
- **plotly** — interactive charts
- **leaflet** — interactive map
- **DT** — searchable data tables
- **dplyr / tidyr / lubridate / zoo** — data pipeline
- **Deployed on**: shinyapps.io (free tier)

---

## 📁 Project Structure

```
sugar-land-usi-dashboard/
├── app.R           ← Main Shiny dashboard (11 tabs, ~1,000 lines)
├── deploy.R        ← One-click shinyapps.io deployment script
└── data/           ← All 6 Sugar Land open datasets
```

---

## 🏆 Judging Criteria Alignment

| Criterion | How This Addresses It |
|---|---|
| **Impact** | Shifts Sugar Land from reactive to proactive emergency management by detecting strain surges before they become crises |
| **Creativity** | Applies wastewater epidemiology's viral-load surveillance framework to operational city data — including an Epidemic Curve and operational R-number |
| **Validity** | Z-score normalization, SPC-based surge detection, and weighted composite index are statistically rigorous; mirrors peer-reviewed surveillance methods |
| **Relevance** | Exclusively uses Sugar Land's own open data; map anchored to Sugar Land fire stations + hospitals |
| **Presentation** | Live public URL, 11-tab interactive dashboard, epidemiological framing explained throughout |

---

*Inspired by the [Houston Wastewater Epidemiology Dashboard](https://houstonwastewater.org/) — City of Houston × Rice University × Houston Health Department*
