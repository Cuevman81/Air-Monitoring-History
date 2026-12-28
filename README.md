# Air Monitoring Network History Explorer 🌍🔬

A professional, state-agnostic R-Shiny dashboard designed for technical auditing and visualization of the US Air Monitoring Network. Developed to provide air quality agencies with a high-resolution view of historical network growth, instrumentation evolution, and regulatory compliance.

### 🚀 [Live Demo (shinyapps.io)](https://rcuevas.shinyapps.io/Air_Monitoring_History/)

![Air Monitoring Network History: coverage, record-holder and county boxes above the interactive map of Mississippi's monitoring sites](images/screenshot.png)

---

## 🔬 Core Features

- **Universal State Architecture**: Dynamically scales to any US state, plus DC, Guam, Puerto Rico and the US Virgin Islands, fetching official county denominators and monitor metadata via the EPA AQS API.
- **National Program Intelligence**: Automatically classifies and audits monitors by regulatory program, including **NCore** (Flagship Multipollutant), **PAMS** (Photochemical), **NATTS** (Air Toxics), **CSN/Speciation**, and **CASTNET** networks.
- **NAAQS Primary Designation**: Surfaces the official AQS `naaqs_primary_monitor` flag (the design-value monitor) and 40 CFR Part 58 Appendix D monitoring objectives in popups and the data table. Special Purpose Monitors carrying the NAAQS-primary flag are treated as regulatory, consistent with 40 CFR 58.20(c) (FRM/FEM SPM data from more than 24 months of operation are NAAQS-comparable).
- **Full Historical Recovery**: Includes Pb-TSP LC (14129, the 2008 Pb NAAQS design-value parameter), historical **TSP (11101)** for pre-1987 particulate site histories, NCore parameters (NOy, NO, PM10-2.5), and core meteorology (wind speed and direction, temperature, relative humidity).
- **Reporting Audit**: On-demand cross-check of AQS monitor metadata against submitted annual summary data — flags open monitor records that reported zero observations in the most recent year whose May 1 certification date (40 CFR 58.15) has passed. It covers the 22 parameter codes the app tracks, not all of AQS (about 1,380 codes). A flag can mean a phantom record or just late data, so check before closing anything in AQS.
- **Design Values vs. the NAAQS**: EPA's own published design values for every criteria pollutant, compared with the primary NAAQS (40 CFR Part 50), with EPA's validity flag and a trend by site. They are read from EPA's [design value](https://www.epa.gov/air-trends/air-quality-design-values) map service, not recalculated, and are informational only: not an attainment finding.
- **Minimum Monitors**: A screening check of open SLAMS sites against 40 CFR Part 58 Appendix D: Tables D-2 (ozone), D-4 (PM10) and D-5 (PM2.5), plus near-road and area-wide NO2 and near-road CO. Metropolitan areas that cross a state line are counted whole. It does not check NCore, PAMS, the SO2 emissions index, source-oriented lead or collocation, and it cannot see EPA-approved deviations or regional agreements.
- **Completeness and Certification**: Each monitor's data percentage, AQS completeness indicator and certification status for the audit year, filled in by the Reporting Audit.
- **Background Downloads**: AQS, EPA and Census downloads run in helper R processes (`mirai`), so one visitor's download does not hold up the others.
- **Hardware-First Technical Audit**: Utilizes a sophisticated parsing engine to identify specific manufacturer hardware (e.g., **Teledyne T640**, **Met One BAM**, **Thermo TEOM**).
- **Specialized Network Auditing**: Integrated indicators for **VOC chemistry** (Benzene) and **Air Toxics** (Formaldehyde) trends.
- **Gaseous Hardware Decoder**: Maps generic EPA "Instrumental" labels to categories such as **UV Photometric** and **Chemiluminescence**, and keeps the make and model whenever AQS names one.
- **FRM/FEM Tags**: Taken from the Method Type column of EPA's [AQS method code table](https://aqs.epa.gov/aqsweb/documents/codetables/methods_all.html) (read December 2026).
- **Regulatory Filter**: NAAQS-primary monitors, plus AQS types SLAMS, TRIBAL, EPA and NON-EPA FEDERAL. SPM, INDUSTRIAL and OTHER are excluded unless NAAQS primary, as is AQI-only PM2.5 (88502). Records with no type in AQS (mostly closed, historical) are kept.
- **High-Resolution Interactive Charts**: Features "X-Unified" hover tracking for synchronized temporal analysis of network growth and technical methods.

## 🛠️ Installation (Local Run)

To run this dashboard on your local machine, follow these steps:

### 1. Clone the Repository
```bash
git clone https://github.com/Cuevman81/Air-Monitoring-History.git
cd Air-Monitoring-History
```

### 2. Configure API Credentials
The dashboard requires an **EPA AQS API** account. Create a file named `.Renviron` in the root directory (or put the same lines in `~/.Renviron`) and add your credentials:

```text
AQS_EMAIL="your_email@example.com"
AQS_KEY="your_epa_aqs_key"
```

No Census API key is needed: population comes from the Census Bureau's public
newest estimates file (Vintage 2025, falling back to 2024 and 2023), and
metropolitan areas and their counties from the matching metro file.

### 3. Install Dependencies
Open R and run:
```r
install.packages(c("shiny", "bslib", "dplyr", "purrr", "lubridate", "ggplot2", 
                   "plotly", "leaflet", "leaflet.extras", "DT", "RAQSAPI", 
                   "bsicons", "shinycssloaders", "tidyr", "jsonlite",
                   "htmltools", "htmlwidgets", "mirai", "promises"))
```

### 4. Run the App
```r
shiny::runApp()
```

### 5. Deploying (shinyapps.io)
shinyapps.io does not support server-side environment variables, so the AQS
credentials must ship inside the deployment bundle (it is visible only to your
shinyapps.io account and is never served to visitors). `deploy.R` copies only
`AQS_EMAIL` and `AQS_KEY` from `~/.Renviron` into a temporary, git-ignored
`aqs.env`, bundles it with `app.R` and the `cache/` files, and deletes it when the
deploy ends. The app logs `[startup] AQS credentials present: TRUE` when it
loads them (see `rsconnect::showLogs()`). Deploy from the R console:

```r
source("deploy.R")
```

`deploy.R` handles a known issue: terra 1.9-34 (a transitive dependency via
leaflet → raster) fails to compile against the GDAL 3.4.1 on shinyapps.io's
build image, so the script pins terra to 1.8-86 in the deployment manifest.
Once a fixed terra release ships, the pin (`TERRA_PIN` and step 3 of
`deploy.R`) can be removed.

If you migrate to Posit Connect, drop `aqs.env` from the bundle and pass
credentials with `deployApp(envVars = c("AQS_EMAIL", "AQS_KEY"))` instead.

### 6. Tests
From the repository root (no network or real credentials needed):

```bash
R_ENVIRON_USER=/dev/null Rscript --vanilla tests/test-server.R
R_ENVIRON_USER=/dev/null Rscript --vanilla tests/test-background.R
```

---

## 📊 Methodology & Data Sources

This project leverages the following technical resources:
- **EPA AQS API**: Source for all historical monitor metadata and measurement methods.
- **EPA Air Quality Design Values**: The Office of Air and Radiation map service, refreshed every two weeks.
- **US Census Bureau**: Population estimates, metropolitan areas and geographic reference data.
- **Hardware Parsing Engine**: Custom regex-based logic to extract technical equipment models from scientific method descriptions.

**Maintained by**: Rodney Cuevas, Meteorologist (RCuevas@mdeq.ms.gov)
**Last Updated**: December 2026 (v2.5)
