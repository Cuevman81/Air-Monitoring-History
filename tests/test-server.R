# ==============================================================================
# Server tests for app.R: the real server() under shiny::testServer, with EPA
# AQS and the Census mocked (no network) and FAKE credentials only.
#
# Run from the repo root (keeps your real ~/.Renviron out of the process):
#   R_ENVIRON_USER=/dev/null Rscript --vanilla tests/test-server.R [app_dir]
#
# Each check prints PASS or FAIL; the exit status is the number of failures.
# Mocked AQS errors carry the fake email and key in their text, like
# RAQSAPI's real errors (which embed the request URL), so the leak checks at
# the end prove no credential reaches an output, notification, log or cache.
# ==============================================================================

suppressPackageStartupMessages({ library(shiny); library(jsonlite) })

args    <- commandArgs(trailingOnly = TRUE)
# With no --part, run the scenarios as PARTS separate R processes side by side
# and add up the results. --part=2 runs one of them.
PARTS   <- 8
part    <- as.integer(sub("--part=", "", grep("^--part=", args, value = TRUE)))
args    <- args[!grepl("^--part=", args)]
if (length(part) == 0) {
  me   <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  runs <- parallel::mclapply(seq_len(PARTS), mc.cores = PARTS, function(i) suppressWarnings(
    system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(me), shQuote(args), paste0("--part=", i)),
            stdout = TRUE, stderr = TRUE)))
  txt <- unlist(runs)
  cat(grep("^(PASS|FAIL) ", txt, value = TRUE), sep = "\n")
  # A part that crashed never prints its last line
  crashed <- PARTS - sum(grepl("^[0-9]+ passed, [0-9]+ failed", txt))
  n_fail  <- sum(grepl("^FAIL ", txt)) + crashed
  cat(sprintf("\n%d passed, %d failed%s\n", sum(grepl("^PASS ", txt)), n_fail,
              if (crashed > 0) paste0(" (", crashed, " part(s) stopped early)") else ""))
  if (crashed > 0) cat(tail(runs[[which(!sapply(runs, function(r) any(grepl("^[0-9]+ passed", r))))[1]]], 15), sep = "\n")
  quit(status = min(n_fail, 100))
}
app_src <- normalizePath(if (length(args) > 0) args[1] else ".")
stopifnot(file.exists(file.path(app_src, "app.R")))
home_wd <- getwd()
Sys.setenv(AMH_SYNC = "1") # downloads run in this process, so the mocks apply

FAKE_EMAIL <- "fake.tester@example.com"
FAKE_KEY   <- "FAKEkey9x2"
THIS_YEAR  <- as.integer(format(Sys.Date(), "%Y"))
# Same rule as the app: last year only once its May 1 certification date is past
AUDIT_YEAR <- THIS_YEAR - if (as.integer(format(Sys.Date(), "%m")) >= 5) 1 else 2

# --- Results -----------------------------------------------------------------
results <- data.frame(id = character(0), ok = logical(0), note = character(0))
check <- function(id, ok, note = "") {
  ok <- isTRUE(ok)
  results[nrow(results) + 1, ] <<- list(id, ok, note)
  cat(sprintf("%s  %-58s %s\n", if (ok) "PASS" else "FAIL", id, note))
}
# Run one scenario; an error inside it fails that scenario, not the script
N_SCENARIO <- 0
scenario <- function(id, code) {
  N_SCENARIO <<- N_SCENARIO + 1
  if (N_SCENARIO %% PARTS != part %% PARTS) return(invisible())
  tryCatch(code, error = function(e) check(id, FALSE, paste("error:", conditionMessage(e))))
}

# --- Mock AQS data -------------------------------------------------------------
mon <- function(county, site, name, param, type = "SLAMS", primary = NA,
                open = "2000-01-01", close = NA, poc = "1",
                method = "INSTRUMENTAL - ULTRA VIOLET ABSORPTION", state = "28",
                county_name = "Hinds", lat = "32.3", lon = "-90.2",
                mcode = NA, mbegin = NA) {
  data.frame(
    state_code = state, county_code = county, site_number = site, parameter_code = param,
    poc = poc, open_date = open, close_date = close, measurement_scale = "NEIGHBORHOOD",
    monitoring_objective = "POPULATION EXPOSURE", last_method_description = method,
    last_method_code = mcode, last_method_begin_date = mbegin,
    naaqs_primary_monitor = primary, monitor_type = type, networks = NA,
    monitoring_agency = "Test Agency", latitude = lat, longitude = lon, elevation = "90",
    local_site_name = name, address = "1 Test St", county_name = county_name,
    city_name = "Testville", cbsa_name = "Test CBSA", tribe_name = NA,
    stringsAsFactors = FALSE
  )
}
BAD_NAME   <- "<img src=x onerror=alert(document.domain)>Refinery"
BAD_METHOD <- "<b>UV</b> Photometric Analyzer"
MOCK_MONITORS <- rbind(
  mon("049", "0020", "Jackson NCore", "44201", primary = "Y", open = "2005-01-01"),
  mon("049", "0020", "Jackson NCore", "88101", primary = "Y", open = "1999-01-01", mcode = "145", mbegin = "2005-01-01",
      method = "R & P Model 2025 PM-2.5 Sequential Air Sampler w/VSCC - Gravimetric"),
  mon("049", "0020", "Jackson NCore", "86101", open = "2020-01-01",   # the one true phantom
      method = "Teledyne T640X at 16.67 LPM - Broadband spectroscopy"),
  mon("033", "0002", "Hernando", "44201", open = "1998-01-01", method = BAD_METHOD),
  mon("081", "0005", "Tupelo SPM ozone", "44201", type = "SPM", open = "2015-01-01"),
  mon("059", "0006", BAD_NAME, "44201", type = "INDUSTRIAL", open = "1960-01-01"),
  mon("047", "0008", "Gulfport SPM", "88101", type = "SPM", open = "2019-01-01",
      method = "Met One BAM-1022 Mass Monitor w/ VSCC - Beta Attenuation"),
  mon("059", "0007", "Pascagoula primary SPM", "88101", type = "SPM", primary = "Y",
      open = "2016-01-01", method = "Met One BAM-1022 Mass Monitor w/ VSCC - Beta Attenuation"),
  mon("075", "0003", "Meridian (closed)", "42401", open = "1980-01-01", close = "1995-12-31",
      method = "INSTRUMENTAL - PULSED FLUORESCENT")
)
MOCK_MONITORS_AL <- mon("073", "0023", "Birmingham", "44201", state = "01", county_name = "Jefferson")
MOCK_MONITORS_TN <- rbind(
  mon("157", "0075", "Memphis NCORE", "44201", state = "47"), mon("157", "0021", "Frayser", "44201", state = "47"),
  mon("157", "0021", "Frayser", "44201", state = "47", poc = "2"),
  mon("157", "0999", "Memphis SPM", "44201", type = "SPM", state = "47"),
  mon("001", "0101", "Oak Ridge", "44201", state = "47"))
mock_monitors <- function(state) switch(state, "28" = MOCK_MONITORS, "47" = MOCK_MONITORS_TN, MOCK_MONITORS_AL)
N_COUNTIES <- c("28" = 82, "01" = 67)

MOCK <- new.env()
reset_mock <- function() {
  MOCK$fail_monitors <- character(0)   # parameter codes whose monitors call errors
  MOCK$fail_annual   <- character(0)   # parameter codes whose annualData call errors
  MOCK$fail_vintage  <- numeric(0)     # Census vintages that error
  MOCK$closed        <- character(0)   # parameter codes AQS now shows as closed
  MOCK$fail_counties <- FALSE          # the county list call errors
  MOCK$fail_dv       <- FALSE          # EPA's design value service is down
  MOCK$calls <- list(monitors = 0, annual = 0, counties = 0, dv = 0)
  MOCK$notes <- character(0)           # every notification shown to the visitor
}
reset_mock()
LOG <- character(0)                    # every message() written to the log
ALL_NOTES <- character(0)              # notifications across all scenarios

aqs_error <- function(service) {
  # Same content as RAQSAPI_error_msg(): the request URL, with email and key
  stop(errorCondition(paste0(
    "RAQSAPI experienced an error while processing the following url: https://aqs.epa.gov/data/api/",
    service, "/byState?email=", FAKE_EMAIL, "&key=", FAKE_KEY, " with status_code: 429"),
    class = c("httr2_http_429", "httr2_http", "httr2_error")))
}

# Mocks live in the global environment, which app.R's server closures search
# before the attached packages
aqs_monitors_by_state <- function(stateFIPS, parameter, bdate, edate, ...) {
  MOCK$calls$monitors <- MOCK$calls$monitors + 1
  if (parameter %in% MOCK$fail_monitors) aqs_error("monitors")
  src <- mock_monitors(stateFIPS)
  src <- src[src$parameter_code == parameter, , drop = FALSE]
  if (parameter %in% MOCK$closed) src$close_date <- "2020-06-30"
  src
}
aqs_annualsummary_by_state <- function(parameter, bdate, edate, stateFIPS, ...) {
  MOCK$calls$annual <- MOCK$calls$annual + 1
  if (parameter %in% MOCK$fail_annual) aqs_error("annualData")
  src <- mock_monitors(stateFIPS)
  rep <- src[src$parameter_code == parameter & is.na(src$close_date) &
               !(src$parameter_code == "86101"), , drop = FALSE]
  data.frame(county_code = rep$county_code, site_number = rep$site_number,
             parameter_code = rep$parameter_code, poc = rep$poc,
             pollutant_standard = rep("Ozone 8-hour 2015", nrow(rep)), event_type = rep("No Events", nrow(rep)),
             observation_count = rep(300, nrow(rep)), observation_percent = ifelse(rep$site_number == "0005", 60, 98),
             valid_day_count = rep(240, nrow(rep)), required_day_count = rep(245, nrow(rep)),
             validity_indicator = rep("Y", nrow(rep)), certification_indicator = rep("Certified", nrow(rep)))
}
aqs_counties_by_state <- function(stateFIPS, ...) {
  MOCK$calls$counties <- MOCK$calls$counties + 1
  if (MOCK$fail_counties) aqs_error("list/countiesByState")
  data.frame(county_code = sprintf("%03d", seq_len(N_COUNTIES[[stateFIPS]])))
}
# Census files (state totals and metropolitan areas), named by vintage
mock_census_csv <- function(url) {
  v <- as.integer(sub(".*(NST-EST|cbsa-est)([0-9]{4}).*", "\\2", url))
  if (v %in% MOCK$fail_vintage) stop("no such vintage")
  col <- paste0("POPESTIMATE", v)
  if (grepl("NST-EST", url)) return(setNames(data.frame(c(28, 1), c(2939690, 5100000)), c("STATE", col)))
  setNames(data.frame(
    CBSA = c(27140, 27140, 32820, 32820, 32820, 46180, 46180),
    STCOU = c(NA, 28049, NA, 28033, 47157, NA, 28081),
    NAME = c("Jackson, MS", "Hinds County, MS", "Memphis, TN-MS-AR", "DeSoto County, MS", "Shelby County, TN", "Tupelo, MS", "Lee County, MS"),
    LSAD = c("Metropolitan Statistical Area", "County or equivalent", "Metropolitan Statistical Area", "County or equivalent",
             "County or equivalent", "Micropolitan Statistical Area", "County or equivalent"),
    pop = c(609847, 220000, 1341412, 197918, 910226, 133167, 83000)), c("CBSA", "STCOU", "NAME", "LSAD", col))
}
mock_design_values <- function(state_codes, specs, service) {
  MOCK$calls$dv <- MOCK$calls$dv + 1
  if (MOCK$fail_dv) stop("service down")
  d <- data.frame(
    standard = c("Ozone 8-hour", "Ozone 8-hour", "Ozone 8-hour", "PM2.5 annual", "PM2.5 annual", "PM2.5 annual", "Ozone 8-hour"),
    site_id = c("280490020", "280490020", "280330002", "280490020", "280470008", "280330002", "471570075"),
    site = c("Jackson NCore", "Jackson NCore", "Hernando", "Jackson NCore", BAD_NAME, "Hernando", "Memphis"),
    county = "X", cbsa = "Y", year = c(2024L, 2025L, 2025L, 2025L, 2025L, 2025L, 2025L),
    dv = c(65, 64, 69, 9.3, 8.0, 9.0, 71), valid = c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE))
  list(data = d[substr(d$site_id, 1, 2) %in% state_codes, ], edited = as.POSIXct("2026-12-01", tz = "UTC"))
}
showNotification <- function(ui, action = NULL, duration = 5, closeButton = TRUE,
                             id = NULL, type = "default", session = NULL) {
  note <- paste0("[", type, "] ", paste(as.character(ui), collapse = " "))
  MOCK$notes <- c(MOCK$notes, note); ALL_NOTES <<- c(ALL_NOTES, note)
  invisible(id %||% "note")
}
removeNotification <- function(...) invisible()
# MockShinySession has no progress, custom-message or data-object channel, so
# stub the UI-only calls that need them
updateSelectizeInput <- function(...) invisible()
updateSelectInput <- function(...) invisible()
leafletProxy <- function(...) structure(list(), class = "mock_proxy")
for (.f in c("clearMarkers", "clearMarkerClusters", "removeControl", "addLegend", "fitBounds"))
  assign(.f, function(map, ...) map)
POPUPS <- character(0)                 # every map popup the server built
addCircleMarkers <- function(map, ..., popup = NULL) { POPUPS <<- c(POPUPS, seen(popup)); map }

# --- Harness helpers -----------------------------------------------------------
# Copy app.R to a fresh temp dir (optionally with cache files and aqs.env) and
# load it the way shiny::runApp does: into its own environment whose parent
# is the global environment (so the mocks above are still found first).
# Fresh app globals each time; APPENV holds the latest one.
load_app <- function(cache = list(), env_file = TRUE) {
  dir <- tempfile("amh-"); dir.create(file.path(dir, "cache"), recursive = TRUE)
  file.copy(file.path(app_src, "app.R"), dir)
  if (env_file) writeLines(c(sprintf('AQS_EMAIL="%s"', FAKE_EMAIL), sprintf('AQS_KEY="%s"', FAKE_KEY)),
                           file.path(dir, "aqs.env"))
  for (f in names(cache)) saveRDS(cache[[f]], file.path(dir, "cache", f))
  setwd(dir)
  Sys.unsetenv(c("AQS_EMAIL", "AQS_KEY"))
  appenv <- new.env(parent = globalenv())
  withCallingHandlers(sys.source("app.R", envir = appenv),
                      message = function(m) { LOG <<- c(LOG, conditionMessage(m)); invokeRestart("muffleMessage") })
  appenv$read_census_csv <- mock_census_csv
  appenv$download_design_values <- mock_design_values
  APPENV <<- appenv
  list(dir = dir, app = shinyApp(appenv$ui, appenv$server))
}
# A pre-seeded cache in the app's format (all character, grouped by pollutant)
as_cache <- function(df) {
  lut <- c("44201" = "Ozone", "88101" = "PM2.5", "86101" = "PM10-2.5 (NCore)", "42401" = "SO2")
  df$pollutant_type <- unname(lut[df$parameter_code])
  df[] <- lapply(df, as.character)
  df
}
SEEDED <- list("state_28_v4.rds" = as_cache(MOCK_MONITORS))

POLLS <- c("Ozone", "PM2.5", "PM10", "SO2", "NO2", "CO", "PM10-2.5 (NCore)")
start_inputs <- function(session, state = "28")
  session$setInputs(state = state, pollutants = POLLS, only_active = TRUE, reg_only = FALSE,
                    programs = "All", year_range = c(1950, THIS_YEAR))

# Everything a visitor could see, for the leak checks
SEEN <- character(0)
seen <- function(x) { SEEN <<- c(SEEN, paste(as.character(x), collapse = " ")); x }
# An output as the text the browser receives (renderUI outputs are lists)
out <- function(output, name) {
  v <- get("session", parent.frame())$getOutput(name)
  seen(if (is.list(v) && !is.null(v$html)) as.character(v$html) else paste(as.character(unlist(v)), collapse = " "))
}
quietly <- function(expr) withCallingHandlers(expr, message = function(m) {
  LOG <<- c(LOG, conditionMessage(m)); invokeRestart("muffleMessage") })
cache_rows <- function(dir, code = NULL) {
  p <- file.path(dir, "cache", "state_28_v4.rds")
  if (!file.exists(p)) return(NA)
  d <- readRDS(p); if (is.null(code)) nrow(d) else sum(d$parameter_code == code)
}

cat("Testing app.R in", app_src, "\n\n")

# --- 1. Credentials load from aqs.env and only their presence is logged ---------
scenario("creds: aqs.env loaded, startup line TRUE", {
  LOG <- character(0); a <- load_app(SEEDED, env_file = TRUE)
  check("creds: aqs.env loaded, startup line TRUE",
        any(trimws(LOG) == "[startup] AQS credentials present: TRUE") && identical(getOption("aqs_key"), FAKE_KEY))
})
scenario("creds: no aqs.env, startup line FALSE", {
  LOG <- character(0); a <- load_app(SEEDED, env_file = FALSE)
  check("creds: no aqs.env, startup line FALSE", any(trimws(LOG) == "[startup] AQS credentials present: FALSE"))
})

# --- 2. #1 Audit: a failed AQS call must not flag or save anything --------------
scenario("#1 audit, all answered: 1 true phantom saved", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(audit = 1)
    f <- data_store$audit_flags
    saved <- Sys.glob(file.path(a$dir, "cache", "audit_28_*.rds"))
    check("#1 audit, all answered: 1 true phantom saved",
          !is.null(f) && nrow(f) == 1 && f$parameter_code == "86101" && length(saved) == 1,
          paste("flags:", if (is.null(f)) "NULL" else nrow(f)))
    out(output, "audit_summary"); out(output, "audit_table")
    check("#7 audit summary shows its run time", grepl("Audit run 20", out(output, "audit_summary")))
  }))
})
scenario("#1 audit, ozone call fails: nothing flagged/saved", {
  reset_mock(); MOCK$fail_annual <- "44201"; a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(audit = 1)
    f <- data_store$audit_flags
    saved <- Sys.glob(file.path(a$dir, "cache", "audit_28_*.rds"))
    check("#1 audit, ozone call fails: nothing flagged/saved",
          is.null(f) && length(saved) == 0 && any(grepl("Audit incomplete.*44201", MOCK$notes)),
          paste("flags:", if (is.null(f)) "NULL" else nrow(f), "| saved:", length(saved)))
  }))
})
scenario("#7 legacy audit file: run date not recorded", {
  reset_mock()
  legacy <- as_cache(MOCK_MONITORS[3, ]); legacy$audit_year <- AUDIT_YEAR
  a <- load_app(c(SEEDED, setNames(list(legacy), paste0("audit_28_", AUDIT_YEAR, ".rds"))))
  testServer(a$app, quietly({
    start_inputs(session)
    check("#7 legacy audit file: run date not recorded", grepl("run date not recorded", out(output, "audit_summary")))
  }))
})

# --- 2b. December 2026 fixes ------------------------------------------------------
scenario("Dec: audit year waits for May 1 certification", {
  a <- load_app(SEEDED); f <- function(d) APPENV$default_audit_year(as.Date(d))
  check("Dec: audit year waits for May 1 certification",
        f("2026-12-31") == 2025 && f("2027-01-02") == 2025 && f("2027-04-30") == 2025 && f("2027-05-01") == 2026)
})
saved_audit <- function(run) {
  x <- as_cache(MOCK_MONITORS[3, ]); x$audit_year <- AUDIT_YEAR
  attr(x, "run") <- run; attr(x, "n_codes") <- 22
  setNames(list(x), paste0("audit_28_", AUDIT_YEAR, ".rds"))
}
saved_complete <- function() {
  x <- data.frame(county_code = "049", site_number = "0020", parameter_code = "44201", poc = "1", observation_percent = 98,
                  valid_day_count = 240, required_day_count = 245, certification_indicator = "Certified", result = "Complete")
  attr(x, "run") <- Sys.time() - 3600; attr(x, "year") <- AUDIT_YEAR
  setNames(list(x), paste0("complete_28_", AUDIT_YEAR, ".rds"))
}
scenario("Dec: failed Sync keeps the saved audit", {
  reset_mock(); a <- load_app(c(SEEDED, saved_audit(Sys.time() - 3 * 86400)))
  testServer(a$app, quietly({
    start_inputs(session); MOCK$fail_monitors <- "88101"; session$setInputs(refresh = 1)
    check("Dec: failed Sync keeps the saved audit",
          identical(nrow(data_store$audit_flags), 1L) && length(Sys.glob(file.path(a$dir, "cache", "audit_28_*.rds"))) == 1)
  }))
})
scenario("Dec: record closed in AQS is no longer flagged after Sync", {
  reset_mock(); a <- load_app(c(SEEDED, saved_audit(Sys.time() - 3 * 86400)))
  testServer(a$app, quietly({
    start_inputs(session); MOCK$closed <- "86101"; session$setInputs(refresh = 1)
    txt <- out(output, "audit_summary")
    check("Dec: record closed in AQS is no longer flagged after Sync",
          identical(nrow(data_store$audit_flags), 0L) && grepl("1 flagged record", txt))
    check("Dec: clean result states its scope", grepl("record checked", txt) && grepl("Checked 22 of about 1,380", txt))
  }))
})
scenario("Dec: recent audit reused, older one re-run", {
  reset_mock(); a <- load_app(c(SEEDED, saved_audit(Sys.time() - 3600), saved_complete()))
  testServer(a$app, quietly({ start_inputs(session); session$setInputs(audit = 1) }))
  n_recent <- MOCK$calls$annual
  # A recent audit from before v2.5 has no completeness table, so it runs again
  reset_mock(); a <- load_app(c(SEEDED, saved_audit(Sys.time() - 3600)))
  testServer(a$app, quietly({ start_inputs(session); session$setInputs(audit = 1) }))
  check("v2.5: audit without a completeness table is re-run", MOCK$calls$annual > 0)
  reset_mock(); a <- load_app(c(SEEDED, saved_audit(Sys.time() - 3 * 86400)))
  testServer(a$app, quietly({ start_inputs(session); session$setInputs(audit = 1) }))
  check("Dec: recent audit reused, older one re-run", n_recent == 0 && MOCK$calls$annual > 0,
        paste(n_recent, "then", MOCK$calls$annual, "calls"))
})
scenario("Dec: method labels and FRM/FEM", {
  a <- load_app(SEEDED); L <- APPENV$instrument_label; M <- APPENV$method_class
  check("Dec: AQS make and model are kept",
        L("42101", "INSTRUMENTAL - Gas Filter Correlation Teledyne API 300 EU / T300U") == "Gas Filter Correlation Teledyne API 300 EU / T300U" &&
        L("42401", "Instrumental - Ultraviolet Fluorescence API 100 EU") == "Ultraviolet Fluorescence API 100 EU" &&
        L("88101", "Teledyne T640 at 5.0 LPM w/Network Data Alignment enabled - Broadband spectroscopy") == "Teledyne T640 at 5.0 LPM w/Network Data Alignment enabled")
  check("Dec: generic and blank descriptions",
        grepl("^UV Photometric \\(e.g.", L("44201", "INSTRUMENTAL - ULTRA VIOLET ABSORPTION")) &&
        L("44201", "INSTRUMENTAL - CHEMILUMINESCENCE") == "Chemiluminescence" &&
        L("88502", "PM2.5 SCC w/Correction Factor - TEOM Gravimetric 50 deg C") == "TEOM Gravimetric 50 deg C" &&
        L("44201", " - ") == "" && L("44201", NA) == "")
  # Expected values are what AQS sampleData reports for Jackson NCore, June 2026
  check("Dec: FRM/FEM by code matches AQS for Jackson NCore",
        identical(M(c("88101", "88101", "81102", "42101", "44201", "42401", "62101"),
                    c("145", "638", "239", "593", "087", "600", NA)),
                  c("FRM", "FEM", "FEM", "FRM", "FEM", "FEM", "")))
})
scenario("Dec: regulatory test", {
  a <- load_app(SEEDED); R <- APPENV$is_regulatory
  check("Dec: OTHER is non-regulatory unless primary; blank, EPA, TRIBAL kept",
        identical(R(c("42602", "42602", "44201", "44201", "88101", "88502"),
                    c("OTHER", "OTHER", NA, "EPA", "TRIBAL", "SLAMS"), c(NA, "Y", NA, NA, NA, NA)),
                  c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE)))
})
scenario("Dec: population falls back a vintage", {
  reset_mock(); MOCK$fail_vintage <- 2025; a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); ac <- out(output, "active_coverage")
    check("Dec: population falls back a vintage", grepl("2,939,690 (2024)", ac, fixed = TRUE), "")
    check("Dec: coverage box shows the agency count", grepl("sites, 1 agency", ac))
    h <- processed_history()
    check("Dec: popup tag shows FRM and method year",
          any(grepl("w/VSCC (method since 2005) - FRM", h$Active_Pollutants, fixed = TRUE)))
  }))
})

# --- 2c. v2.5: design values, minimum monitors, completeness ---------------------
scenario("v2.5: design values vs NAAQS", {
  a <- load_app(SEEDED); f <- APPENV$compare_dv
  d <- data.frame(standard = c("PM2.5 annual", "PM2.5 annual", "PM2.5 24-hour", "Ozone 8-hour", "Ozone 8-hour", "CO 8-hour",
                               "NO2 annual", "PM10 24-hour", "PM10 24-hour", "Lead 3-month", "SO2 1-hour", "Ozone 8-hour"),
                  site_id = sprintf("%09d", 1:12), site = "s", county = "c", cbsa = "b", year = c(rep(2025L, 11), 2024L),
                  dv = c(9.0, 9.05, 35.4, 70, 71, 9.4, 53.4, 1.04, 1.1, 0.16, 80, 90), valid = c(rep(TRUE, 10), FALSE, TRUE))
  r <- f(d); r <- r[order(r$site_id), ]
  check("v2.5: rounding and comparison follow each standard",
        identical(r$result, c("At or below NAAQS", "Above NAAQS", "At or below NAAQS", "At or below NAAQS", "Above NAAQS",
                              "At or below NAAQS", "At or below NAAQS", "At or below NAAQS", "Above NAAQS", "Above NAAQS", "Not valid")),
        paste(r$result, collapse = ","))
  check("v2.5: an older year is not shown as current", !"000000012" %in% r$site_id)
  check("v2.5: periods", identical(r$period[c(1, 6, 7)], c("2023-2025", "2024-2025", "2025")), paste(r$period[c(1, 6, 7)], collapse = " "))
})
scenario("v2.5: Appendix D tables", {
  a <- load_app(SEEDED); fo <- APPENV$min_ozone; fp <- APPENV$min_pm25; m <- APPENV$min_pm10
  pops <- c(49999, 50000, 349999, 350000, 3999999, 4e6, 1e7, 10000001)
  check("v2.5: Table D-2 (ozone)", identical(sapply(pops, fo, near = TRUE), c(0, 1, 1, 2, 2, 3, 3, 4)) &&
                                   identical(sapply(pops, fo, near = FALSE), c(0, 0, 0, 1, 1, 1, 1, 2)))
  pops <- c(49999, 50000, 499999, 500000, 1e6, 1000001)
  check("v2.5: Table D-5 (PM2.5)", identical(sapply(pops, fp, near = TRUE), c(0, 1, 1, 2, 2, 3)) &&
                                   identical(sapply(pops, fp, near = FALSE), c(0, 0, 0, 1, 1, 2)))
  check("v2.5: Table D-4 (PM10)", identical(m(99999)[1], "0") && identical(m(1e5), c("0", "0-1", "1-2")) &&
          identical(m(250000), c("0-1", "1-2", "3-4")) && identical(m(5e5), c("1-2", "2-4", "4-8")) && identical(m(1000001), c("2-4", "4-8", "6-10")))
})
scenario("v2.5: design value tab", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session)
    check("v2.5: nothing is fetched until the tab opens", MOCK$calls$dv == 0)
    session$setInputs(main_tab = "Design Values", dv_standard = "Ozone 8-hour", dv_site = "280490020")
    s <- out(output, "dv_summary")
    check("v2.5: summary names the site above the NAAQS", grepl("1 valid design value", s) && grepl("Jackson NCore \\(PM2.5 annual 9.3\\)", s), s)
    out(output, "dv_table"); tr <- out(output, "dv_trend")
    check("v2.5: trend draws the site and the NAAQS", grepl("Current NAAQS \\(70\\)", tr) && grepl("2022-2024: 65 ppb", tr, fixed = TRUE))
    check("v2.5: saved for the next visit", file.exists(file.path(a$dir, "cache", "dv_28_v1.rds")))
    session$setInputs(counties = "Desoto-none")
    check("v2.5: filter with no match gives a message, not an error",
grepl("No current design values", attr(try(output$dv_summary, silent = TRUE), "condition")$message))
  }))
})
scenario("v2.5: filters that leave no monitors keep the session open", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(pollutants = character(0)); none <- !session$isClosed()
    session$setInputs(pollutants = POLLS, counties = "nowhere"); nowhere <- !session$isClosed()
    session$setInputs(counties = NULL)
    check("v2.5: filters that leave no monitors keep the session open", none && nowhere && nrow(processed_history()) > 0)
  }))
})
scenario("v2.5: design value service down, then back", {
  reset_mock(); MOCK$fail_dv <- TRUE; a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(main_tab = "Design Values")
    msg <- attr(try(output$dv_summary, silent = TRUE), "condition")$message
    MOCK$fail_dv <- FALSE; session$setInputs(main_tab = "Interactive Map"); session$setInputs(main_tab = "Design Values")
    check("v2.5: service down says so; reopening the tab retries", grepl("did not answer", msg) && nrow(data_store$dv$data) > 0, msg)
    session$setInputs(state = "01")
    check("v2.5: a new state never shows the old state's values", identical(data_store$dv$state, "01") && !any(grepl("^28", data_store$dv$data$site_id)))
  }))
})
scenario("v2.5: minimum monitors", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(main_tab = "Minimum Monitors")
    m <- minimums(); g <- function(ar, n) m[grepl(ar, m$area) & m$need == n, ]
    check("v2.5: metro areas only, not micropolitan", identical(sort(unique(m$area)), c("Jackson, MS", "Memphis, TN-MS-AR")))
    x <- g("Memphis", "Ozone")
    check("v2.5: Memphis counts SLAMS sites in both states, once each",
          x$counted == 3 && x$in_state == 1 && x$not_counted == 1 && x$required == "2" && x$result == "Meets minimum",
          paste(x$counted, x$in_state, x$not_counted, x$required))
    check("v2.5: highest design value may be in the other state", grepl("71 ppb at Memphis", x$basis), x$basis)
    check("v2.5: Jackson ozone 1 of 2 is below the table", g("Jackson", "Ozone")$result == "Below table minimum" && g("Jackson", "PM2.5")$required == "2")
    check("v2.5: PM10 is only tested against the low range", g("Jackson", "PM10")$required == "1-2 (low), 2-4 (medium), 4-8 (high)" &&
            g("Jackson", "PM10")$result == "Below table minimum" && g("Jackson", "PM10")$counted == 0)
    check("v2.5: near-road rows only at 1,000,000 or more", nrow(g("Memphis", "NO2 near-road")) == 1 && nrow(g("Jackson", "NO2 near-road")) == 0)
    out(output, "min_summary"); out(output, "min_table")
    check("v2.5: metro inputs saved", file.exists(file.path(a$dir, "cache", "metro_28_v1.rds")))
  }))
})
scenario("v2.5: neighbor state not answering", {
  reset_mock(); MOCK$fail_monitors <- "81102"; a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(main_tab = "Minimum Monitors")
    check("v2.5: neighbor not answering: warned, not saved", grepl("Incomplete", out(output, "min_summary")) &&
            !file.exists(file.path(a$dir, "cache", "metro_28_v1.rds")))
  }))
})
scenario("v2.5: failed downloads wait before trying again", {
  reset_mock(); MOCK$fail_monitors <- "81102"; a <- load_app(SEEDED)
  flip <- function(session) for (i in 1:3) { session$setInputs(main_tab = "Interactive Map"); session$setInputs(main_tab = "Minimum Monitors") }
  testServer(a$app, quietly({ start_inputs(session); flip(session) }))
  n1 <- MOCK$calls$monitors
  testServer(a$app, quietly({ start_inputs(session); flip(session)
    check("v2.5: tab flips and a second visitor do not repeat a failed download",
          MOCK$calls$monitors == n1 && n1 == 5 && grepl("Incomplete", out(output, "min_summary")), paste(n1, "then", MOCK$calls$monitors)) }))
  MOCK$fail_monitors <- character(0); APPENV$INCOMPLETE$metro_28$at <- Sys.time() - 700
  testServer(a$app, quietly({ start_inputs(session); flip(session)
    check("v2.5: it is tried again after 10 minutes", MOCK$calls$monitors == 2 * n1 && !grepl("Incomplete", out(output, "min_summary"))) }))
})
scenario("v2.5: a partial state download is not repeated on every visit", {
  reset_mock(); MOCK$fail_monitors <- "88101"; a <- load_app()
  testServer(a$app, quietly(start_inputs(session))); n1 <- MOCK$calls$monitors
  testServer(a$app, quietly({
    start_inputs(session)
    check("v2.5: a partial state download is not repeated on every visit",
          MOCK$calls$monitors == n1 && nrow(data_store$raw) > 0 && any(grepl("a few minutes ago", MOCK$notes)))
    MOCK$fail_monitors <- character(0); session$setInputs(refresh = 1)
    check("v2.5: Sync still retries it", MOCK$calls$monitors > n1 && file.exists(file.path(a$dir, "cache", "state_28_v4.rds")))
  }))
})
scenario("v2.5: completeness", {
  a <- load_app(SEEDED); S <- APPENV$summarize_completeness
  row <- function(std, ev, pct, valid, poc = "3") data.frame(county_code = "049", site_number = "0020", parameter_code = "88101", poc = poc,
    pollutant_standard = std, event_type = ev, observation_count = "357", observation_percent = pct, valid_day_count = "357",
    required_day_count = "365", validity_indicator = valid, certification_indicator = "Certified")
  r <- S(rbind(row("PM25 Annual 1997", "Events Included", "10", "N"), row("PM25 Annual 2024", "Events Excluded", "20", "N"),
               row("PM25 Annual 2024", "Events Included", "98", "Y"), row(NA, "Events Included", "30", "N"),
               row("PM25 Annual 2024", "No Events", "90", "N", poc = "1"), row("PM25 Annual 2024", "No Events", "74", "N", poc = "2")))
  check("v2.5: one row per monitor, current standard, events counted",
        identical(r$observation_percent, c(90, 74, 98)) && identical(r$result, c("Incomplete per AQS", "Below 75%", "Complete")),
        paste(r$observation_percent, r$result, collapse = "; "))
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); session$setInputs(audit = 1)
    d <- completeness_view()
    check("v2.5: the audit fills the completeness tab", nrow(d) == 7 && d$result[1] == "Below 75%" && d$local_site_name[1] == "Tupelo SPM ozone", nrow(d))
    check("v2.5: completeness summary", grepl("6 of 7 monitors", out(output, "complete_summary"))); out(output, "complete_table")
    session$setInputs(state = "01")
    check("v2.5: completeness clears on a state change", is.null(data_store$completeness))
  }))
})

# Both arrival orders: whatever is saved for Alabama must hold only Alabama
for (first in c("state", "audit")) local({
  id <- paste0("Audit with a state change (", first, " first): no mixed-up states")
  scenario(id, {
    reset_mock(); a <- load_app(SEEDED)
    testServer(a$app, quietly({
      start_inputs(session)
      if (first == "state") session$setInputs(state = "01", audit = 1) else session$setInputs(audit = 1, state = "01")
      saved <- Sys.glob(file.path(a$dir, "cache", "audit_*.rds"))
      ok <- all(vapply(saved, function(f) all(readRDS(f)$state_code == substr(basename(f), 7, 8)), NA))
      check(id, ok, paste(length(saved), "saved"))
      if (length(saved) == 0) session$setInputs(audit = 2)
      check(paste0("Audit then runs for the new state (", first, " first)"),
            length(Sys.glob(file.path(a$dir, "cache", "audit_01_*.rds"))) == 1)
    }))
  })
})

# --- 3. #3 Download: a partial answer is never cached ---------------------------
scenario("#3 download, PM2.5 fails: not cached, visitor warned", {
  reset_mock(); MOCK$fail_monitors <- "88101"; a <- load_app()
  testServer(a$app, quietly({
    start_inputs(session)
    check("#3 download, PM2.5 fails: not cached, visitor warned",
          is.na(cache_rows(a$dir)) && any(grepl("88101", MOCK$notes)) && nrow(data_store$raw) > 0,
          paste("cache rows:", cache_rows(a$dir), "| notes:", length(MOCK$notes)))
  }))
})
scenario("#3 download, all answered: full cache written", {
  reset_mock(); a <- load_app()
  testServer(a$app, quietly({
    start_inputs(session)
    check("#3 download, all answered: full cache written",
          identical(cache_rows(a$dir), nrow(MOCK_MONITORS)), paste("cache rows:", cache_rows(a$dir)))
    check("#7 fresh download shows its time", grepl("AQS metadata downloaded 20", out(output, "data_age")))
  }))
})
scenario("#3 Sync with PM2.5 failing keeps the saved cache", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session)
    MOCK$fail_monitors <- "88101"; session$setInputs(refresh = 1)
    check("#3 Sync with PM2.5 failing keeps the saved cache",
          identical(cache_rows(a$dir, "88101"), 3L) && sum(data_store$raw$parameter_code == "88101") == 3 &&
            any(grepl("Sync incomplete.*88101", MOCK$notes)),
          paste("88101 rows on disk:", cache_rows(a$dir, "88101")))
  }))
})
scenario("#3 Sync, all answered: cache replaced", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); calls0 <- MOCK$calls$monitors
    session$setInputs(refresh = 1)
    d <- readRDS(file.path(a$dir, "cache", "state_28_v4.rds"))
    check("#3 Sync, all answered: cache replaced",
          MOCK$calls$monitors > calls0 && nrow(d) == nrow(MOCK_MONITORS) && !is.null(attr(d, "fetched")))
  }))
})
scenario("#7 legacy cache: date not recorded", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session)
    check("#7 legacy cache: date not recorded", grepl("date not recorded", out(output, "data_age")))
  }))
})

# --- 4. #2 Regulatory filter, #4 escaping, #9 labels, all outputs render --------
scenario("#2/#4/#9 main view", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session)
    for (o in c("active_coverage", "site_records", "county_coverage", "map", "trend_plot",
                "pollutant_plot", "table", "audit_summary")) out(output, o)
    check("all outputs render (8)", TRUE)

    # CARTO raster basemaps now need an API key (tiles carry an "API KEY
    # REQUIRED" watermark), so every basemap must be a keyless Esri service
    mp <- out(output, "map")
    canvas <- c("World_Light_Gray_Base", "World_Light_Gray_Reference",
                "World_Dark_Gray_Base", "World_Dark_Gray_Reference")
    check("map basemaps are keyless Esri tiles, no CARTO",
          all(sapply(canvas, grepl, x = mp, fixed = TRUE)) &&
            grepl("Esri.WorldImagery", mp, fixed = TRUE) && grepl("Esri.WorldGrayCanvas", mp, fixed = TRUE) &&
            !grepl("carto", mp, ignore.case = TRUE) && grepl('"maxNativeZoom":16', mp, fixed = TRUE))
    # Esri's terms: every Esri layer credits "Powered by Esri" plus its sources
    tiles <- Filter(function(cl) cl$method %in% c("addTiles", "addProviderTiles"),
                    fromJSON(mp, simplifyVector = FALSE)$x$calls)
    attrs <- vapply(tiles, function(cl) cl$args[[4]]$attribution %||% "", "")
    check("map: every Esri layer credits \"Powered by Esri\"",
          length(tiles) == 5 && all(startsWith(attrs, "Powered by Esri | ")), paste(length(tiles), "tile layers"))

    h <- processed_history()
    gp <- h$Active_Pollutants[h$local_site_name == "Gulfport SPM"]
    pp <- h$Active_Pollutants[h$local_site_name == "Pascagoula primary SPM"]
    check("#2 non-primary SPM tagged Non-Reg", grepl("Non-Reg", gp), gp)
    check("#2 NAAQS-primary SPM not tagged Non-Reg", !grepl("Non-Reg", pp))
    check("#2 chart counts non-primary SPM as non-regulatory",
          grepl("Non-Regulatory (SPM/88502)", out(output, "pollutant_plot"), fixed = TRUE))

    session$setInputs(reg_only = TRUE)
    kept <- unique(filtered_raw()$local_site_name)
    check("#2 'Regulatory Only' drops non-primary SPMs and INDUSTRIAL",
          !any(c("Gulfport SPM", "Tupelo SPM ozone", BAD_NAME) %in% kept) &&
            all(c("Pascagoula primary SPM", "Jackson NCore", "Hernando") %in% kept),
          paste("kept:", paste(sort(kept), collapse = "; ")))
    session$setInputs(reg_only = FALSE)

    sr <- out(output, "site_records")
    check("#4 record-holder box escapes site name", !grepl("<img", sr) && grepl("&lt;img", sr))
    hp <- h$Active_Pollutants[h$local_site_name == "Hernando"]
    tb <- out(output, "table")
    check("#4 pollutant tag escapes AQS method (popup + table)",
          !grepl("<b>UV", hp, fixed = TRUE) && grepl("&lt;b&gt;UV", hp, fixed = TRUE) &&
            !grepl("<b>UV", tb, fixed = TRUE) && !grepl("\\u003cb>UV", tb, fixed = TRUE))
    pop <- POPUPS[grepl("Hernando|Refinery", POPUPS)]
    check("#4 map popups escape site name and method",
          length(pop) >= 2 && !any(grepl("<img|<b>UV", pop)) && any(grepl("&lt;b&gt;UV", pop, fixed = TRUE)),
          paste(length(pop), "popups"))
    check("#4 R & P method still reads correctly", any(grepl("R &amp; P Model 2025", h$Active_Pollutants, fixed = TRUE)))

    ac <- out(output, "active_coverage"); tp <- out(output, "trend_plot"); pp <- out(output, "pollutant_plot")
    check("#9 coverage tile says sites, not monitors",
          grepl("Active Sites / 100k", ac) && !grepl("Monitors / 100k", ac))
    check("#9 chart labels say sites",
          grepl("Active Sites per Year", tp) && grepl("Active Sites", pp) && !grepl("Active Monitors", paste(tp, pp)))
    cc <- out(output, "county_coverage")
    check("county coverage uses the AQS count (82)", grepl("/82 Counties", cc), cc)
    data_store$total_counties_in_state <- NULL; session$flushReact()
    cc <- out(output, "county_coverage")
    check("county coverage shows no stand-in total while loading", identical(as.character(cc), "Loading..."), cc)
  }))
})
scenario("county list unavailable", {
  reset_mock(); MOCK$fail_counties <- TRUE; a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session); cc <- out(output, "county_coverage")
    check("county list down: a count, but no total or percentage",
          grepl("^[0-9]+ Counties \\(state total unavailable\\)$", cc) && !session$isClosed(), cc)
  }))
})

# --- 5. #5 Year range sent by the client is clamped ------------------------------
scenario("#5 year clamp", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session)
    # outputs re-render during the flush that setInputs() triggers, so time that
    t <- system.time({ session$setInputs(year_range = c(-3000, THIS_YEAR))
                       tp <- out(output, "trend_plot"); pp <- out(output, "pollutant_plot") })[["elapsed"]]
    n <- length(fromJSON(tp, simplifyVector = FALSE)$x$data[[1]]$x)
    check("#5 [-3000, now]: renders fast, only 1950-now",
          t < 10 && n == THIS_YEAR - 1950 + 1, sprintf("%.1f s, %d years", t, n))
    session$setInputs(year_range = c(1990, 2010))
    n2 <- length(fromJSON(out(output, "trend_plot"), simplifyVector = FALSE)$x$data[[1]]$x)
    check("#5 normal range 1990-2010 still renders 21 years", n2 == 21, paste(n2, "years"))
  }))
})

# --- 6. #6 County count is fetched once per state per process --------------------
scenario("#6 county cache", {
  reset_mock(); a <- load_app(SEEDED)
  for (i in 1:5) testServer(a$app, quietly(start_inputs(session)))
  check("#6 five cached visits: 1 county call", MOCK$calls$counties == 1, paste(MOCK$calls$counties, "calls"))
})
scenario("#6 county cache, two states", {
  reset_mock(); a <- load_app(SEEDED)
  testServer(a$app, quietly({
    start_inputs(session)
    for (s in c("01", "28", "01", "28")) session$setInputs(state = s)
  }))
  check("#6 MS/AL toggled 5 times: 2 county calls", MOCK$calls$counties == 2, paste(MOCK$calls$counties, "calls"))
})

# --- 7. #8 About footer renders as a real card footer ---------------------------
scenario("#8 footer", {
  a <- load_app(SEEDED)
  html <- seen(htmltools::renderTags(APPENV$ui)$html)
  check("#8 About footer is a card-footer, not an attribute",
        grepl("card-footer", html) && !grepl('footer="list(', html, fixed = TRUE) &&
          grepl("Developed &amp; Maintained by", html))
  check("version shows in the header and on the About page",
        grepl(paste0(">v", APPENV$APP_VERSION, "<"), html, fixed = TRUE) && grepl(paste0("Project Version: ", APPENV$APP_VERSION), html, fixed = TRUE))
  check("#2 About page cites 40 CFR 58.20(c)", grepl("58.20(c)", html, fixed = TRUE) && !grepl("58.20(e)", html, fixed = TRUE))
})

# --- 8. No credential reaches a visitor, the log or a cache file -----------------
setwd(home_wd)
leaks <- function(x) sum(grepl(FAKE_KEY, x, fixed = TRUE) | grepl(FAKE_EMAIL, x, fixed = TRUE))
cache_text <- unlist(lapply(Sys.glob(file.path(tempdir(), "amh-*", "cache", "*.rds")),
                            function(f) paste(capture.output(str(readRDS(f), list.len = 999, vec.len = 999)), collapse = " ")))
check("leak control: collector finds a planted key", leaks(c("x", paste("planted", FAKE_KEY))) == 1)
check("no key/email in any output or page", leaks(SEEN) == 0, paste(length(SEEN), "items"))
check("no key/email in any notification", leaks(ALL_NOTES) == 0, paste(length(ALL_NOTES), "shown"))
check("no key/email in the log", leaks(LOG) == 0, paste(length(LOG), "lines"))
check("no key/email in any cache file", leaks(cache_text) == 0, paste(length(cache_text), "files"))

cat(sprintf("\n%d passed, %d failed\n", sum(results$ok), sum(!results$ok)))
quit(status = min(sum(!results$ok), 100), save = "no")
