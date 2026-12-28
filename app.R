# ==============================================================================
# Air Monitoring History Explorer (Multi-State Shiny Dashboard)
# ==============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(purrr)
library(lubridate)
library(ggplot2)
library(plotly)
library(leaflet)
library(leaflet.extras)
library(DT)
library(RAQSAPI)
library(bsicons) # For modern icons in value boxes
library(shinycssloaders) # For non-blocking loading spinners
library(htmltools)
library(htmlwidgets)

# 1. GLOBAL CONFIGURATION
# ------------------------------------------------------------------------------
# Shown in the page header, the browser tab and the About page
APP_VERSION <- "2.5"
APP_DATE    <- "December 2026"

# Load local environment variables. shinyapps.io has no server-side env vars,
# so deploy.R ships the AQS credentials in the bundle as 'aqs.env' (.Renviron
# format, git-ignored, written from ~/.Renviron at deploy time and deleted
# afterwards). readRenviron() accepts any path. A project .Renviron still
# works for local runs.
for (.env_file in c(".Renviron", "aqs.env")) {
  if (file.exists(.env_file)) readRenviron(.env_file)
}

# EPA AQS Credentials (only their presence is ever logged)
my_email <- Sys.getenv("AQS_EMAIL")
my_key   <- Sys.getenv("AQS_KEY")
message("[startup] AQS credentials present: ", nzchar(my_email) && nzchar(my_key))

# Rotate or set these in .Renviron for security
if (my_email == "" || my_key == "") {
  # Fallback for manual run if .Renviron isn't loaded
  message("Hint: Set AQS_EMAIL and AQS_KEY in .Renviron for security.")
}
aqs_credentials(username = my_email, key = my_key)

# Census population and metropolitan areas come from public Census CSV files (see
# POP_VINTAGES); no Census key is needed.

# Ensure cache directory exists
if (!dir.exists("cache")) dir.create("cache")

# Configuration: Criteria Pollutants with multi-code recovery
pollutants_default <- list(
  "Ozone" = "44201",
  "PM2.5" = c("88101", "88502"),
  "PM10"  = "81102",
  "SO2"   = "42401",
  "NO2"   = "42602",
  "CO"    = "42101",
  "Lead"  = c("14129", "12128", "85129"), # 14129 = Pb TSP LC (2008 NAAQS design-value parameter)
  "TSP (Historical)" = "11101", # Pre-1987 particulate NAAQS; recovers 1950s-70s site history
  "NOy (NCore)" = "42600",      # Required NCore trace-level reactive nitrogen
  "NO / NOx" = c("42601", "42603"), # NO is an NCore requirement alongside NOy
  "PM10-2.5 (NCore)" = "86101", # Required NCore coarse fraction
  "Meteorology" = c("61103", "61104", "62101", "62201"), # Wind speed / wind direction / temperature / RH (NCore, PAMS)
  "PAMS VOCs" = "45201",    # Using Benzene as PAMS indicator
  "Air Toxics" = "43502",   # Using Formaldehyde as Toxics indicator
  "PM Speciation" = "88403" # PM2.5 Speciation (Sulfate/etc)
)

# Bump when pollutants_default or the cache schema changes so previously
# downloaded state caches are re-fetched instead of silently missing parameters.
CACHE_VERSION <- "v4"
state_cache_path <- function(state_code) {
  file.path("cache", paste0("state_", state_code, "_", CACHE_VERSION, ".rds"))
}

# Reporting-audit cache (metadata vs. submitted AQS annual data)
audit_cache_path <- function(state_code, audit_year) {
  file.path("cache", paste0("audit_", state_code, "_", audit_year, ".rds"))
}

# Newest data year it is fair to hold monitors to. Annual data certification is
# due May 1 (40 CFR 58.15), so until then last year's data may still be on its
# way and the audit stays on the year before it.
default_audit_year <- function(today = Sys.Date()) {
  year(today) - if (month(today) >= 5) 1 else 2
}

# Parameter codes the app downloads and audits (a small part of AQS)
AUDIT_CODES <- unique(unlist(pollutants_default, use.names = FALSE))
N_AQS_CODES <- "about 1,380"

# A saved audit younger than this is shown again instead of re-run
AUDIT_REUSE_HOURS <- 24

# Census estimate vintages, newest first; older ones are used only if the
# newer file cannot be read
POP_VINTAGES <- c(2025, 2024, 2023)

# AQS monitor types (AQS "Monitor Types" code table): EPA, INDUSTRIAL,
# NON-EPA FEDERAL, OTHER, SLAMS, SPM, TRIBAL. Types that are not regulatory
# unless AQS flags the monitor as NAAQS primary. AQS writes SPM, not
# "SPECIAL PURPOSE" (kept for older records). A blank type (most closed,
# historical records) is kept as regulatory because AQS does not say otherwise.
NON_REG_MONITOR_TYPES <- "\\bSPM\\b|SPECIAL PURPOSE|NON-REGULATORY|INDUSTRIAL|\\bOTHER\\b"

# The one regulatory test, shared by the filter, the tags and the chart.
# AQS's NAAQS-primary flag wins (see 40 CFR 58.20(c) for SPM comparability);
# 88502 is AQI-only PM2.5.
is_regulatory <- function(parameter_code, monitor_type, naaqs_primary_monitor) {
  primary <- !is.na(naaqs_primary_monitor) & naaqs_primary_monitor == "Y"
  primary | (parameter_code != "88502" & !grepl(NON_REG_MONITOR_TYPES, monitor_type, ignore.case = TRUE))
}

# Parameters with a NAAQS (or, for TSP, a former one). "Non-Reg" says nothing
# useful about a temperature sensor, so only these carry the tag.
NAAQS_CODES <- c("44201", "88101", "88502", "81102", "42401", "42602", "42101",
                 "14129", "12128", "85129", "11101")

# FRM / FEM method codes by parameter, from the "Method Type" column of EPA's
# AQS table "Sampling Methods for All Parameters", read 2026-12-28:
#   https://aqs.epa.gov/aqsweb/documents/codetables/methods_all.html
# AQS method descriptions rarely contain the words FRM or FEM. A code EPA adds
# later simply shows no tag until it is added here.
METHOD_TYPE_CODES <- list(
  FRM = list(
    "44201" = "003 004 007 014 015 016 017 020 036",
    "88101" = "116 117 118 119 120 123 128 129 135 136 142 143 144 145 153 154 155 219 221 245 521 545",
    "81102" = "062 063 064 065 071 073 098 124 125 126 127 130 131 132 141 162 216 231 246",
    "42401" = "237",
    "42602" = "021 022 025 031 034 035 037 038 040 042 074 082 083 089 090 099 104 111 121 146 152 157 163 171 186 574 590 599",
    "42101" = "008 012 018 033 041 048 050 051 054 066 067 088 093 106 108 147 158 167 172 174 548 554 588 593 594",
    "14129" = "813",
    "85129" = "804 805 806 807 808 809 810 811",
    "11101" = "091 802",
    "86101" = "173 175 176 220 232 247"
  ),
  FEM = list(
    "44201" = "019 023 047 053 055 056 078 087 091 103 105 112 134 137 148 160 161 164 165 169 187 190 199 214 215 218 222 225 227",
    "88101" = "170 177 179 181 182 183 184 195 203 204 209 235 236 238 273 581 636 638 736 738",
    "81102" = "076 079 081 122 150 151 156 184 193 197 198 205 208 226 239 274 639",
    "42401" = "005 006 009 010 024 029 030 032 039 046 049 060 061 075 077 084 092 100 101 114 115 133 138 149 159 166 168 188 194 511 513 560 592 600",
    "42602" = "102 139 200 210 212 241 243 256",
    "14129" = "043 044 045 052 057 058 059 068 069 070 072 080 085 086 094 096 107 109 110 113 140 189 191 192 193 196 213 261 803",
    "12128" = "043 044 045 052 057 058 059 068 069 070 072 080 085 086 094 096 107 109 110 113 140",
    "85129" = "202 907",
    "86101" = "178 180 185 206 207 240 275 640"
  )
)
METHOD_TYPE_KEYS <- lapply(METHOD_TYPE_CODES, function(x)
  unlist(Map(function(p, codes) paste(p, strsplit(codes, " ")[[1]]), names(x), x), use.names = FALSE))

method_class <- function(parameter_code, method_code) {
  key <- paste(parameter_code, method_code)
  ifelse(key %in% METHOD_TYPE_KEYS$FRM, "FRM", ifelse(key %in% METHOD_TYPE_KEYS$FEM, "FEM", ""))
}

# Readable instrument name from an AQS method description, which is
# "<sampler> - <analysis>", or "INSTRUMENTAL - <analyzer>" for gases. A make or
# model that AQS names is always kept; the "e.g." names are only for generic
# descriptions such as "INSTRUMENTAL - ULTRA VIOLET ABSORPTION".
instrument_label <- function(parameter_code, description) {
  desc <- trimws(ifelse(is.na(description), "", description))
  desc[desc == "-"] <- ""
  desc <- sub("^R - P ", "R & P ", desc)
  desc <- sub("^INSTRUMENTAL-", "", desc, ignore.case = TRUE)
  sampler  <- sub(" [-;] .*", "", desc)
  analysis <- ifelse(grepl(" - ", desc, fixed = TRUE), sub("^.*? - ", "", desc, perl = TRUE), "")
  gas    <- grepl("^instrumental$", sampler, ignore.case = TRUE)
  named  <- grepl("\\b(teledyne|t?api|thermo|2b|met one|ecotech|horiba|dasibi|monitor labs|bendix|beckman|model)\\b",
                  analysis, ignore.case = TRUE)
  has <- function(pattern) grepl(pattern, analysis, ignore.case = TRUE)
  tidy <- ifelse(analysis == toupper(analysis),
                 paste0(substr(analysis, 1, 1), tolower(substring(analysis, 2))), analysis)
  case_when(
    desc == "" ~ "",
    gas & analysis == "" ~ "Automated Analyzer",
    gas & named ~ analysis,
    gas & parameter_code == "44201" & has("ULTRA ?VIOLET|\\bUV\\b") ~ "UV Photometric (e.g., Thermo 49, API 400)",
    gas & parameter_code == "42401" & has("FLUORESC") ~ "UV Fluorescence (e.g., Thermo 43, API 100)",
    gas & parameter_code %in% c("42600", "42601", "42602", "42603") & has("CHEMILUMINESC") ~
      "Chemiluminescence (e.g., Thermo 42, API 200)",
    gas & parameter_code == "42101" & has("GAS FILTER CORRELATION") ~ "Gas Filter Correlation (e.g., Thermo 48, API 300)",
    gas & parameter_code == "42101" & has("INFRARED|NDIR") ~ "Nondispersive Infrared (NDIR)",
    gas ~ tidy,
    # The part before the dash is only a size-cut inlet, so the analyzer follows it
    grepl("^PM2\\.5 (V?SCC|WINS)", sampler, ignore.case = TRUE) & analysis != "" ~ analysis,
    TRUE ~ sampler
  )
}

# History charts loop once per year, so clamp the client-sent slider range to
# the slider's own bounds (inputs are client-controlled)
safe_year_seq <- function(yr) {
  yr <- suppressWarnings(as.numeric(yr))
  req(length(yr) == 2, !anyNA(yr))
  lo <- max(1950, floor(min(yr)))
  hi <- min(year(Sys.Date()), ceiling(max(yr)))
  req(lo <= hi)
  seq(lo, hi)
}

# One row per monitor and year it operated in, within the charts' year range
# (needs Date columns `open` and `close`; an unknown opening date is left out)
monitor_years <- function(raw, years_seq) {
  raw %>%
    as_tibble() %>%
    mutate(.from = pmax(year(open), min(years_seq)),
           .to   = pmin(coalesce(year(close), max(years_seq)), max(years_seq))) %>%
    filter(!is.na(.from), .from <= .to) %>%
    tidyr::uncount(.to - .from + 1, .id = ".n") %>%
    mutate(Year = as.integer(.from + .n - 1)) %>%
    select(-.from, -.to, -.n)
}

# Visitor-facing time stamps (shinyapps.io runs in UTC)
format_stamp <- function(x) format(x, "%Y-%m-%d %H:%M UTC", tz = "UTC")

# Fetch States list (Static Reference for high-reliability startup)
state_df <- data.frame(
  state = c("Alabama", "Alaska", "Arizona", "Arkansas", "California", "Colorado", "Connecticut", 
            "Delaware", "District Of Columbia", "Florida", "Georgia", "Guam", "Hawaii", "Idaho", "Illinois", 
            "Indiana", "Iowa", "Kansas", "Kentucky", "Louisiana", "Maine", "Maryland", "Massachusetts", 
            "Michigan", "Minnesota", "Mississippi", "Missouri", "Montana", "Nebraska", "Nevada", 
            "New Hampshire", "New Jersey", "New Mexico", "New York", "North Carolina", "North Dakota", 
            "Ohio", "Oklahoma", "Oregon", "Pennsylvania", "Puerto Rico", "Rhode Island", 
            "South Carolina", "South Dakota", "Tennessee", "Texas", "Utah", "Vermont", "Virgin Islands", 
            "Virginia", "Washington", "West Virginia", "Wisconsin", "Wyoming"),
  stateFIPS = c("01", "02", "04", "05", "06", "08", "09", "10", "11", "12", "13", "66", "15", "16", "17", 
                "18", "19", "20", "21", "22", "23", "24", "25", "26", "27", "28", "29", "30", "31", 
                "32", "33", "34", "35", "36", "37", "38", "39", "40", "41", "42", "72", "44", "45", 
                "46", "47", "48", "49", "50", "78", "51", "53", "54", "55", "56"),
  stringsAsFactors = FALSE
)

state_choices <- setNames(state_df$stateFIPS, state_df$state)

# App-lifetime caches shared across all sessions in this R process
pop_cache_env    <- new.env(parent = emptyenv()) # Census population by state FIPS
county_cache_env <- new.env(parent = emptyenv()) # AQS county count by state FIPS
refresh_log      <- new.env(parent = emptyenv()) # Last "Sync Latest Data" time by state FIPS

# Vectorized network-program classification (runs once per data load, not per filter change)
classify_programs <- function(df) {
  networks <- ifelse(is.na(df$networks), "", df$networks)
  mtype    <- ifelse(is.na(df$monitor_type), "", df$monitor_type)
  tags <- cbind(
    ifelse(grepl("NCORE",   networks, ignore.case = TRUE), "NCORE",   NA_character_),
    ifelse(grepl("PAM",     networks, ignore.case = TRUE), "PAMS",    NA_character_),
    ifelse(grepl("NATTS",   networks, ignore.case = TRUE), "NATTS",   NA_character_),
    ifelse(grepl("CSN|STN", networks, ignore.case = TRUE), "CSN",     NA_character_),
    ifelse(grepl("CASTNET", networks, ignore.case = TRUE), "CASTNET", NA_character_),
    ifelse(grepl("SLAMS",   mtype, ignore.case = TRUE), "SLAMS", NA_character_),
    ifelse(grepl("SPM|SPECIAL PURPOSE", mtype, ignore.case = TRUE), "SPM", NA_character_),
    ifelse(grepl("TRIBAL",     mtype, ignore.case = TRUE), "Tribal",     NA_character_),
    ifelse(grepl("INDUSTRIAL", mtype, ignore.case = TRUE), "Industrial", NA_character_)
  )
  df$network_program <- apply(tags, 1, function(x) paste(na.omit(x), collapse = ", "))
  df$network_program[df$network_program == ""] <- "Other"
  df
}

# One-time type conversion after load: caches store all-character for schema
# stability, but coordinates must be numeric (character min/max sorts
# alphabetically, which inverted map bounds) and dates must be Date.
prepare_raw <- function(df) {
  for (col in c("last_method_code", "last_method_begin_date")) {
    if (!col %in% names(df)) df[[col]] <- NA_character_
  }
  df %>%
    mutate(
      last_method_begin_date = as_date(last_method_begin_date),
      method_type = method_class(parameter_code, last_method_code),
      instrument_name = instrument_label(parameter_code, last_method_description),
      latitude   = suppressWarnings(as.numeric(latitude)),
      longitude  = suppressWarnings(as.numeric(longitude)),
      open_date  = as_date(open_date),
      close_date = as_date(close_date)
    ) %>%
    classify_programs()
}

# Saved reporting audit for a state, limited to records still open in the
# metadata on screen, so a record closed in AQS after the audit is not still
# flagged. attr "closed_since" counts the ones dropped.
load_audit <- function(state_code, raw) {
  path <- audit_cache_path(state_code, default_audit_year())
  if (is.null(raw) || !file.exists(path)) return(NULL)
  saved <- readRDS(path)
  open  <- raw %>% filter(is.na(close_date)) %>% mutate(poc = as.character(poc))
  flags <- saved %>%
    mutate(poc = as.character(poc)) %>%
    semi_join(open, by = c("state_code", "county_code", "site_number", "parameter_code", "poc"))
  attr(flags, "run")     <- attr(saved, "run")
  attr(flags, "n_codes") <- attr(saved, "n_codes")
  attr(flags, "closed_since") <- nrow(saved) - nrow(flags)
  flags
}

load_completeness <- function(state_code) {
  path <- complete_cache_path(state_code, default_audit_year())
  if (file.exists(path)) readRDS(path) else NULL
}

# Save a finished state download. A partial one is never saved, so it can't
# replace good data.
save_state <- function(state_code, res) {
  path <- state_cache_path(state_code)
  if (is.null(res)) res <- list(data = NULL, failed = "all")
  has_rows <- !is.null(res$data) && nrow(res$data) > 0
  if (has_rows) attr(res$data, "fetched") <- Sys.time()
  if (length(res$failed) > 0) {
    message("[aqs] state ", state_code, ": no answer for parameter(s) ", paste(res$failed, collapse = ", "))
    if (file.exists(path)) return(list(status = "kept", failed = res$failed, data = readRDS(path)))
    return(list(status = "partial", failed = res$failed, data = if (has_rows) res$data))
  }
  if (!has_rows) return(list(status = "empty", data = NULL))
  saveRDS(res$data, path)
  list(status = "ok", data = res$data)
}

# Compare a finished annual download with the state's monitors, and save the
# audit and the completeness table. Any unanswered parameter would flag every
# open monitor of that pollutant as phantom, so then nothing is saved.
save_audit <- function(state_code, audit_year, raw, res) {
  if (is.null(res)) res <- list(data = NULL, failed = "all")
  if (length(res$failed) > 0) {
    message("[aqs] audit: no answer for parameter(s) ", paste(res$failed, collapse = ", "))
    return(list(status = "incomplete", failed = res$failed))
  }
  complete <- summarize_completeness(res$data)
  # Nothing at all is an API failure, not a whole network of phantoms
  if (is.null(complete) || nrow(complete) == 0) return(list(status = "empty"))

  # Open monitors that existed during the audit year but submitted nothing
  flags <- raw %>%
    filter(is.na(close_date), !is.na(open_date), open_date <= as.Date(paste0(audit_year, "-12-31"))) %>%
    mutate(poc = as.character(poc)) %>%
    anti_join(complete, by = c("county_code", "site_number", "parameter_code", "poc")) %>%
    transmute(
      state_code, county_code, site_number, parameter_code, poc,
      local_site_name, county_name, pollutant_type,
      open_date, last_method_description, monitor_type, network_program,
      audit_year = .env$audit_year
    )
  attr(flags, "run") <- Sys.time()
  attr(flags, "n_codes") <- length(AUDIT_CODES)
  saveRDS(flags, audit_cache_path(state_code, audit_year))
  attr(complete, "run") <- Sys.time()
  attr(complete, "year") <- audit_year
  saveRDS(complete, complete_cache_path(state_code, audit_year))
  list(status = "ok", n = nrow(flags))
}

# 1b. BACKGROUND JOBS
# ------------------------------------------------------------------------------
# One R process serves every visitor, so a two-minute AQS download used to freeze
# the app for all of them. Downloads now run in two helper R processes: "aqs"
# (one at a time, to go easy on the shared EPA API quota) and "web" (Census and
# EPA map services, quick and no key needed). AMH_SYNC=1 runs everything in this
# process instead; the tests use it.
RUN_SYNC <- identical(Sys.getenv("AMH_SYNC"), "1")
JOBS     <- new.env(parent = emptyenv()) # downloads under way, shared by all visitors
WORKERS  <- new.env(parent = emptyenv()) # when each helper process was started

start_worker <- function(profile) {
  started <- WORKERS[[profile]]
  # A helper that died (e.g., out of memory) is replaced
  if (!is.null(started) && (difftime(Sys.time(), started, units = "secs") < 60 ||
                            isTRUE(mirai::status(.compute = profile)$connections > 0))) return(invisible())
  mirai::daemons(0, .compute = profile)
  mirai::daemons(1, .compute = profile)
  if (profile == "aqs") {
    # The credentials come from the inherited environment, never from the call
    mirai::everywhere(suppressMessages({
      library(RAQSAPI)
      aqs_credentials(username = Sys.getenv("AQS_EMAIL"), key = Sys.getenv("AQS_KEY"))
    }), .compute = profile)
  }
  WORKERS[[profile]] <- Sys.time()
  invisible()
}
worker_ready <- function(profile) tryCatch({ start_worker(profile); TRUE }, error = function(e) {
  message("[job] the ", profile, " helper process could not start; downloading in the app itself")
  FALSE
})
# Started with the app, because starting one takes a moment
if (!RUN_SYNC) {
  for (p in c("web", "aqs")) worker_ready(p)
  onStop(function() for (p in ls(WORKERS)) {
    mirai::daemons(0, .compute = p)
    rm(list = p, envir = WORKERS)
  })
}

# Run fn(args) in a helper process. `finish` runs once per download, whoever
# asked for it (it saves the result); `then` runs for every visitor waiting on
# it. A visitor asking for a download already under way joins it. fn must stand
# alone: it sees its arguments and attached packages, nothing else in this file.
# Error text is never shown or logged: RAQSAPI puts the AQS key in it.
job_running <- function(key) exists(key, envir = JOBS, inherits = FALSE)
with_job <- function(key, profile, fn, args, finish = identity, then = identity,
                     session = getDefaultReactiveDomain()) {
  if (RUN_SYNC || (!job_running(key) && !worker_ready(profile))) {
    isolate(then(finish(tryCatch(do.call(fn, args), error = function(e) NULL))))
    return(invisible())
  }
  if (!job_running(key)) {
    bare <- function(x) { if (is.function(x)) environment(x) <- globalenv(); x }
    m <- mirai::mirai(do.call(fn, args), fn = bare(fn), args = lapply(args, bare),
                      .timeout = 20 * 60 * 1000, .compute = profile)
    done <- function(result) {
      if (job_running(key)) rm(list = key, envir = JOBS)
      isolate(finish(result))
    }
    JOBS[[key]] <- promises::then(m, onFulfilled = done, onRejected = function(e) {
      message("[job] ", key, " did not finish")
      done(NULL)
    })
  }
  promises::then(JOBS[[key]],
    onFulfilled = function(result) if (!session$isClosed()) isolate(then(result)),
    onRejected  = function(e) message("[job] ", key, ": result could not be used"))
  invisible() # not the promise: returning it would freeze this visitor's page
}

# An incomplete AQS download is never saved to disk, so without a limit every
# state or tab switch would start it again and spend the shared API quota. It is
# kept here instead and shown to everyone until it is RETRY_MINS old.
INCOMPLETE <- new.env(parent = emptyenv())
RETRY_MINS <- 10
keep_incomplete <- function(key, result) {
  INCOMPLETE[[key]] <- list(at = Sys.time(), result = result)
  result
}
recent_incomplete <- function(key) {
  x <- INCOMPLETE[[key]]
  if (!is.null(x) && difftime(Sys.time(), x$at, units = "mins") < RETRY_MINS) x else NULL
}

# --- Download functions (run in a helper process) -----------------------------

# Every monitor record since 1950 for a state. A code AQS did not answer for is
# unknown, not empty, so it is listed in `failed`.
download_monitors <- function(groups, state_code) {
  failed <- character(0)
  rows <- list()
  for (p_name in names(groups)) for (p_code in groups[[p_name]]) {
    d <- tryCatch(aqs_monitors_by_state(stateFIPS = state_code, parameter = p_code,
                                        bdate = as.Date("1950-01-01"), edate = Sys.Date()),
                  error = function(e) { failed <<- c(failed, p_code); NULL })
    if (!is.null(d) && nrow(d) > 0) {
      d <- dplyr::mutate(d, pollutant_type = p_name) # group under display name
      rows[[length(rows) + 1]] <- dplyr::mutate(d, dplyr::across(dplyr::everything(), as.character))
      Sys.sleep(0.1) # Respect API throttling
    }
  }
  list(data = dplyr::bind_rows(rows), failed = failed)
}

# Official annual summaries: one statewide call per parameter code
download_annual <- function(codes, state_code, audit_year) {
  keep <- c("county_code", "site_number", "parameter_code", "poc", "pollutant_standard", "event_type",
            "observation_count", "observation_percent", "valid_day_count", "required_day_count",
            "validity_indicator", "certification_indicator")
  failed <- character(0)
  rows <- list()
  for (p_code in codes) {
    d <- tryCatch(aqs_annualsummary_by_state(
      parameter = p_code, bdate = as.Date(paste0(audit_year, "-01-01")),
      edate = as.Date(paste0(audit_year, "-12-31")), stateFIPS = state_code),
      error = function(e) { failed <<- c(failed, p_code); NULL })
    if (!is.null(d) && nrow(d) > 0) {
      d <- dplyr::select(d, dplyr::any_of(keep))
      rows[[length(rows) + 1]] <- dplyr::mutate(d, dplyr::across(dplyr::everything(), as.character))
    }
  }
  list(data = dplyr::bind_rows(rows), failed = failed)
}

download_county_count <- function(state_code) {
  d <- aqs_counties_by_state(stateFIPS = state_code)
  if (is.null(d) || nrow(d) == 0) NULL else nrow(d)
}

read_census_csv <- function(url) utils::read.csv(url, fileEncoding = "latin1")

# State population for the newest Census vintage that can be read. value 0 means
# Census publishes no estimate (Guam, Virgin Islands); NULL means no file could
# be read.
download_population <- function(state_code, vintages, read_csv) {
  for (v in vintages) {
    d <- tryCatch(suppressWarnings(read_csv(sprintf(
      "https://www2.census.gov/programs-surveys/popest/datasets/2020-%d/state/totals/NST-EST%d-ALLDATA.csv", v, v))),
      error = function(e) NULL)
    if (is.null(d)) next
    val <- d[[paste0("POPESTIMATE", v)]][d$STATE == as.integer(state_code)]
    return(list(value = if (length(val) > 0) val[1] else 0, vintage = v))
  }
  NULL
}

# EPA's published design values for some states, from the map service behind
# https://www.epa.gov/air-trends/air-quality-design-values. One row per site,
# standard and year; a site with several monitors keeps its valid, highest value.
download_design_values <- function(state_codes, specs, service) {
  read_json <- function(url) {
    r <- jsonlite::fromJSON(url)
    if (!is.null(r$error)) stop("map service error")
    r
  }
  where <- utils::URLencode(paste0("state_code IN ('", paste(state_codes, collapse = "','"), "')"), reserved = TRUE)
  rows <- lapply(seq_len(nrow(specs)), function(i) {
    s <- specs[i, ]
    pages <- list()
    offset <- 0
    repeat {
      r <- read_json(paste0(service, "/", s$layer, "/query?where=", where,
                            "&outFields=AQSID,county_name,cbsa_name,dv_year,", s$name_field, ",", s$dv_field, ",", s$valid_field,
                            "&returnGeometry=false&orderByFields=OBJECTID&resultOffset=", offset, "&f=json"))
      a <- r$features$attributes
      n <- if (is.null(a)) 0 else nrow(a)
      if (n > 0) pages[[length(pages) + 1]] <- data.frame(
        standard = s$standard, site_id = as.character(a$AQSID),
        site = as.character(a[[s$name_field]]), county = as.character(a$county_name),
        cbsa = as.character(a$cbsa_name),
        # The service stores the year as a date
        year = as.integer(format(as.POSIXct(a$dv_year / 1000, origin = "1970-01-01", tz = "UTC"), "%Y")),
        dv = as.numeric(a[[s$dv_field]]), valid = a[[s$valid_field]] %in% "Y")
      if (!isTRUE(r$exceededTransferLimit) || n == 0) break
      offset <- offset + n
    }
    dplyr::bind_rows(pages)
  })
  d <- dplyr::bind_rows(rows)
  if (nrow(d) > 0) {
    d <- d[!is.na(d$dv), ]
    d <- d[order(d$standard, d$site_id, d$year, !d$valid, -d$dv), ]
    d <- d[!duplicated(d[c("standard", "site_id", "year")]), ]
  }
  edited <- tryCatch(read_json(paste0(service, "/1?f=json"))$editingInfo$dataLastEditDate, error = function(e) NULL)
  list(data = d, edited = if (is.null(edited)) NULL else as.POSIXct(edited / 1000, origin = "1970-01-01", tz = "UTC"))
}

# What Appendix D needs beyond the state itself: Census metropolitan areas that
# touch the state and, where one crosses a state line, the other states' open
# monitors and design values.
download_metro_inputs <- function(state_code, vintages, specs, service, read_csv, fetch_dv) {
  areas <- NULL
  for (v in vintages) {
    areas <- tryCatch(suppressWarnings(read_csv(sprintf(
      "https://www2.census.gov/programs-surveys/popest/datasets/2020-%d/metro/totals/cbsa-est%d-alldata.csv", v, v))),
      error = function(e) NULL)
    if (!is.null(areas)) break
  }
  if (is.null(areas)) return(NULL)
  msa <- areas[areas$LSAD == "Metropolitan Statistical Area", ]
  cty <- areas[areas$LSAD == "County or equivalent" & areas$CBSA %in% msa$CBSA, ]
  cty$fips <- sprintf("%05d", as.integer(cty$STCOU))
  here <- unique(cty$CBSA[substr(cty$fips, 1, 2) == state_code])
  metros <- data.frame(cbsa = msa$CBSA, name = msa$NAME, pop = msa[[paste0("POPESTIMATE", v)]])
  metros <- metros[metros$cbsa %in% here, ]
  counties <- cty[cty$CBSA %in% here, c("CBSA", "fips")]
  names(counties)[1] <- "cbsa"
  others <- setdiff(unique(substr(counties$fips, 1, 2)), state_code)

  failed <- character(0)
  rows <- list()
  dv <- NULL
  if (length(others) > 0) {
    codes <- c("44201", "88101", "81102", if (any(metros$pop >= 1e6)) c("42602", "42101"))
    for (s in others) for (p in codes) {
      d <- tryCatch(aqs_monitors_by_state(stateFIPS = s, parameter = p, bdate = Sys.Date(), edate = Sys.Date()),
                    error = function(e) { failed <<- c(failed, paste0(s, "/", p)); NULL })
      if (!is.null(d) && nrow(d) > 0) {
        d <- dplyr::select(d, state_code, county_code, site_number, parameter_code, poc, close_date,
                           monitor_type, networks, local_site_name)
        rows[[length(rows) + 1]] <- dplyr::mutate(d, dplyr::across(dplyr::everything(), as.character))
      }
    }
    dv <- tryCatch(fetch_dv(others, specs, service)$data,
                   error = function(e) { failed <<- c(failed, "design values"); NULL })
  }
  monitors <- dplyr::bind_rows(rows)
  if (nrow(monitors) > 0) monitors <- monitors[paste0(monitors$state_code, monitors$county_code) %in% counties$fips, ]
  list(metros = metros, counties = counties, vintage = v, monitors = monitors, dv = dv, failed = failed)
}

# 1c. NAAQS, DESIGN VALUES, COMPLETENESS, MINIMUM MONITORS
# ------------------------------------------------------------------------------
DV_SERVICE <- "https://services.arcgis.com/cJ9YHowT8TU7DUyn/arcgis/rest/services/Air_Quality_Design_Values_for_Criteria_Pollutants/FeatureServer"
DV_PAGE    <- "https://www.epa.gov/air-trends/air-quality-design-values"

# Primary NAAQS, in the units EPA publishes design values in. `digits`: decimals
# the design value is rounded to before the comparison; `shown`: decimals on
# screen. `years`: how many years a design value covers.
NAAQS <- data.frame(
  standard = c("Ozone 8-hour", "PM2.5 annual", "PM2.5 24-hour", "PM10 24-hour", "SO2 1-hour",
               "NO2 1-hour", "NO2 annual", "CO 8-hour", "CO 1-hour", "Lead 3-month"),
  level    = c(70, 9.0, 35, 1.0, 75, 100, 53, 9, 35, 0.15),
  digits   = c(0, 1, 0, 1, 0, 0, 0, 0, 0, 2),
  shown    = c(0, 1, 0, 1, 0, 0, 1, 1, 1, 2),
  units    = c("ppb", "µg/m³", "µg/m³", "expected exceedances/yr", "ppb", "ppb", "ppb", "ppm", "ppm", "µg/m³"),
  years    = c(3, 3, 3, 3, 3, 3, 1, 2, 2, 3),
  cite     = c("40 CFR 50.19", "40 CFR 50.20", "40 CFR 50.20", "40 CFR 50.6", "40 CFR 50.17",
               "40 CFR 50.11", "40 CFR 50.11", "40 CFR 50.8", "40 CFR 50.8", "40 CFR 50.16"),
  # Where EPA's map service keeps it
  layer       = c(1, 4, 3, 2, 6, 10, 9, 8, 7, 5),
  name_field  = c("site_name", rep("local_site_name", 9)),
  dv_field    = c("dv", "design_value", "daily_design_value", "dv_estimated_exceedances", "design_value",
                  "design_value", "design_value", "co_8hr_2nd_max_value", "co_1hr_2nd_max_value", "design_value"),
  valid_field = c("valid", "dv_validity_ind", "dv_validity_ind", "dv_validity_indicator", "dv_validity_indicator",
                  "dv_validity_indicator", "dv_validity_indicator", "dv_validity_ind", "dv_validity_ind", "dv_validity_ind"),
  stringsAsFactors = FALSE
)

# EPA rounds halves up; R's round() does not
round_up <- function(x, digits) floor(x * 10^digits + 0.5 + 1e-9) / 10^digits

# The newest design value for each site and standard, compared with the NAAQS.
# "Newest" is EPA's latest published year, so a closed site's old value is not
# shown as current.
compare_dv <- function(dv) {
  if (is.null(dv) || nrow(dv) == 0) return(NULL)
  dv %>%
    filter(year == max(year)) %>%
    inner_join(select(NAAQS, standard, level, digits, shown, units, years, cite), by = "standard") %>%
    mutate(
      dv_round = round_up(dv, digits),
      dv_shown = round_up(dv, shown),
      # PM10's design value counts exceedances, so a share of the level means nothing
      pct = if_else(standard == "PM10 24-hour", NA_real_, round(100 * dv_shown / level)),
      period = if_else(years == 1, as.character(year), paste0(year - years + 1, "-", year)),
      result = case_when(!valid ~ "Not valid", dv_round > level ~ "Above NAAQS", TRUE ~ "At or below NAAQS")
    ) %>%
    arrange(match(standard, NAAQS$standard), desc(dv_round), site_id)
}

# Files kept between visits. Design values and metro inputs are fetched again
# after this many days; if that fails, the saved copy is still used.
WEB_REUSE_DAYS <- 14
dv_cache_path       <- function(state_code) file.path("cache", paste0("dv_", state_code, "_v1.rds"))
metro_cache_path    <- function(state_code) file.path("cache", paste0("metro_", state_code, "_v1.rds"))
complete_cache_path <- function(state_code, audit_year) file.path("cache", paste0("complete_", state_code, "_", audit_year, ".rds"))
is_fresh <- function(x) !is.null(x$fetched) && difftime(Sys.time(), x$fetched, units = "days") < WEB_REUSE_DAYS

# AQS gives one annual row per monitor, standard and event type. Keep one per
# monitor: the current standard, with exceptional-event days counted as collected.
CURRENT_STANDARD <- c("44201" = "Ozone 8-hour 2015", "88101" = "PM25 Annual 2024", "81102" = "PM10 24-hour 2006",
                      "42401" = "SO2 1-hour 2010", "42602" = "NO2 1-hour 2010", "42101" = "CO 8-hour 1971",
                      "14129" = "Lead 3-Month 2009")
COMPLETE_PCT <- 75
summarize_completeness <- function(annual) {
  need <- c("pollutant_standard", "event_type", "observation_count", "observation_percent", "valid_day_count",
            "required_day_count", "validity_indicator", "certification_indicator")
  if (is.null(annual) || nrow(annual) == 0) return(NULL)
  for (col in setdiff(need, names(annual))) annual[[col]] <- NA_character_
  annual %>%
    mutate(across(c(observation_count, observation_percent, valid_day_count, required_day_count),
                  ~ suppressWarnings(as.numeric(.x)))) %>%
    filter(observation_count > 0) %>%
    arrange(county_code, site_number, parameter_code, poc,
            !(pollutant_standard %in% CURRENT_STANDARD & pollutant_standard == CURRENT_STANDARD[parameter_code]),
            match(event_type, c("Events Included", "No Events", "Concurred Events Excluded")),
            desc(observation_count)) %>%
    distinct(county_code, site_number, parameter_code, poc, .keep_all = TRUE) %>%
    mutate(result = case_when(
      is.na(observation_percent) ~ "Not reported",
      observation_percent < COMPLETE_PCT ~ "Below 75%",
      validity_indicator %in% "N" ~ "Incomplete per AQS",
      TRUE ~ "Complete"))
}

# 40 CFR Part 58 Appendix D minimums for one metropolitan area (Tables D-2, D-4
# and D-5; sections 4.2.1, 4.3.2 and 4.3.3). `near`: a design value at 85% or
# more of the NAAQS. No design value counts as below 85% (the tables' footnotes).
min_ozone <- function(pop, near) if (pop > 1e7) c(2, 4)[near + 1] else if (pop >= 4e6) c(1, 3)[near + 1] else
  if (pop >= 350000) c(1, 2)[near + 1] else if (pop >= 50000) c(0, 1)[near + 1] else 0
min_pm25 <- function(pop, near) if (pop > 1e6) c(2, 3)[near + 1] else if (pop >= 500000) c(1, 2)[near + 1] else
  if (pop >= 50000) c(0, 1)[near + 1] else 0
min_pm10 <- function(pop) if (pop > 1e6) c("2-4", "4-8", "6-10") else if (pop >= 500000) c("1-2", "2-4", "4-8") else
  if (pop >= 250000) c("0-1", "1-2", "3-4") else if (pop >= 100000) c("0", "0-1", "1-2") else c("0", "0", "0")

NEAR_NAAQS <- 0.85

# One row per metropolitan area and requirement. `monitors`: open monitors here
# and in the other states of the area; `dv`: compare_dv() rows for the same.
# Only SLAMS count (NCore monitors are SLAMS): 40 CFR 58.20(a) leaves SPMs out.
# Sites are counted, so collocated monitors count once.
minimum_monitors <- function(metros, counties, monitors, dv, state_code) {
  monitors <- monitors %>%
    mutate(fips = paste0(state_code, county_code), site_id = paste0(fips, site_number),
           slams = grepl("SLAMS", monitor_type), near_road = grepl("NEAR ROAD", networks),
           label = if_else(is.na(local_site_name) | local_site_name == "", site_id, local_site_name))
  map_dfr(seq_len(nrow(metros)), function(i) {
    m <- metros[i, ]
    fips <- counties$fips[counties$cbsa == m$cbsa]
    open <- monitors %>% filter(fips %in% .env$fips)
    top <- function(stds) {
      d <- dv %>% filter(standard %in% stds, valid, substr(site_id, 1, 5) %in% .env$fips) %>%
        mutate(share = dv_round / level) %>% arrange(desc(share))
      if (nrow(d) == 0) list(near = FALSE, text = "No valid design value") else
        list(near = d$share[1] >= NEAR_NAAQS,
             text = paste0(d$standard[1], " ", format(d$dv_round[1]), " ", d$units[1], " at ", d$site[1],
                           " (", round(100 * d$share[1]), "% of NAAQS)"))
    }
    row <- function(need, required, sites, basis, cite) {
      used  <- sites %>% filter(slams) %>% distinct(site_id, .keep_all = TRUE)
      extra <- sites %>% filter(!site_id %in% used$site_id) %>% distinct(site_id)
      low <- as.numeric(sub("-.*", "", required[1]))
      is_range <- length(required) > 1
      verdict <- if (nrow(used) < low) "Below table minimum" else
        if (low == 0) (if (is_range) "None required if low" else "None required") else
        if (is_range) "Meets low range" else "Meets minimum"
      tibble(area = m$name, pop = m$pop, need = need,
             required = if (!is_range) as.character(required) else
               paste0(required[1], " (low), ", required[2], " (medium), ", required[3], " (high)"),
             counted = nrow(used), in_state = sum(substr(used$site_id, 1, 2) == state_code),
             not_counted = nrow(extra),
             result = verdict,
             sites = paste(sort(used$label), collapse = "; "), basis = basis, cite = cite)
    }
    oz <- top("Ozone 8-hour")
    pm <- top(c("PM2.5 annual", "PM2.5 24-hour"))
    p  <- function(code) open %>% filter(parameter_code == code)
    bind_rows(
      row("Ozone", min_ozone(m$pop, oz$near), p("44201"), oz$text, "App. D 4.1, Table D-2"),
      row("PM2.5", min_pm25(m$pop, pm$near), p("88101"), pm$text, "App. D 4.7.1, Table D-5"),
      if (m$pop >= 100000) row("PM10", min_pm10(m$pop), p("81102"),
                               "Depends on measured PM10: low is under 80% of the NAAQS, high is 20% or more over it",
                               "App. D 4.6, Table D-4"),
      if (m$pop >= 1e6) row("NO2 near-road", if (m$pop >= 2.5e6) 2 else 1, p("42602") %>% filter(near_road),
                            "Population of 1,000,000 or more (two from 2,500,000, or with a road of 250,000 or more vehicles a day)",
                            "App. D 4.3.2"),
      if (m$pop >= 1e6) row("NO2 area-wide", 1, p("42602") %>% filter(!near_road),
                            "Population of 1,000,000 or more", "App. D 4.3.3"),
      if (m$pop >= 1e6) row("CO near-road", 1, p("42101") %>% filter(near_road),
                            "Population of 1,000,000 or more", "App. D 4.2.1")
    )
  })
}

# 2. UI DEFINITION
# ------------------------------------------------------------------------------
ui <- page_sidebar(
  # Same markup bslib gives a plain-text title, plus the version
  title = h1(class = "bslib-page-title navbar-brand", "Air Monitoring Network History",
             span(paste0("v", APP_VERSION), style = "font-size: 0.75em; opacity: 0.85; margin-left: 0.3em;")),
  window_title = paste0("Air Monitoring Network History v", APP_VERSION),
  # The page scrolls as a whole; filling the window squeezed long tabs into a
  # small scrolling box
  fillable = FALSE,
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#2c3e50"),

  # Three boxes side by side leave little room on a laptop-width window, where
  # they grew tall enough to hide the map: drop the icons and shrink the text
  tags$head(tags$style(HTML("
    @media (min-width: 576px) and (max-width: 1399px) {
      .bslib-value-box .value-box-showcase { display: none !important; }
      .bslib-value-box .value-box-grid { display: block !important; }
      .bslib-value-box .value-box-area { padding: 0.75rem 1rem !important; }
      .bslib-value-box .value-box-value { font-size: 1.35rem !important; }
      .bslib-value-box .value-box-value .box-note { font-size: 0.8rem !important; }
    }
    .bslib-grid + .bslib-card { margin-top: 1rem; }
    .nav-pills .nav-link { padding: 0.4rem 0.8rem; }"))),
  
  sidebar = sidebar(
    title = "Controls",
    width = 300,
    selectInput("state", "Select US State:", choices = state_choices, selected = "28"), # Default to MS
    selectizeInput("counties", "Filter by County:", choices = NULL, multiple = TRUE, options = list(placeholder = 'All Counties')),
    selectizeInput("cbsas", "Filter by CBSA:", choices = NULL, multiple = TRUE, options = list(placeholder = 'All CBSAs')),
    selectizeInput("agencies", "Filter by Agency:", choices = NULL, multiple = TRUE, options = list(placeholder = 'All Agencies')),
    helpText("Counts include every agency that runs monitors in the state (state, local, tribal, EPA, contractors). Pick one to see only its sites."),
    selectizeInput("programs", "Network Program Level:",
                   choices = c("All", "SLAMS", "NCORE", "PAMS", "NATTS", "CSN", "CASTNET", "SPM", "Tribal", "Industrial", "Other"),
                   selected = "All", multiple = TRUE, options = list(placeholder = 'All Programs')),
    checkboxGroupInput("pollutants", "Pollutants to Include:", 
                       choices = names(pollutants_default), 
                       selected = c("Ozone", "PM2.5", "PM10", "SO2", "NO2", "CO", "TSP (Historical)")),
    checkboxInput("only_active", "Only Show Active Sites", value = TRUE),
    checkboxInput("reg_only", "Regulatory Monitors Only", value = FALSE),
    hr(),
    sliderInput("year_range", "Historical View (Year):", 
                min = 1950, max = year(Sys.Date()), 
                value = c(1950, year(Sys.Date())), 
                sep = ""),
    hr(),
    actionButton("refresh", "Sync Latest Data", class = "btn-secondary btn-sm"),
    uiOutput("data_age"),
    helpText("Switching states may trigger a download if no local cache is found. Sync is limited to once per state every 10 minutes to conserve EPA API quota."),
    actionButton("audit", "Audit AQS Data Reporting", class = "btn-warning btn-sm"),
    helpText("Cross-checks open monitors for the listed pollutants against submitted AQS annual data and flags records that reported nothing (takes about 2 minutes, in the background). It also fills the Completeness tab. An audit less than a day old is shown again instead of re-run."),
    hr(),
    # Attribution Section
    div(style = "font-size: 0.8em; color: #7f8c8d; line-height: 1.4;",
        tags$p(HTML("<b>Developed by:</b><br>Rodney Cuevas, Meteorologist<br>Mississippi Department of Environmental Quality")),
        tags$p(HTML("For bugs, comments or questions, contact:<br>"),
               tags$a(href = "mailto:RCuevas@mdeq.ms.gov", "RCuevas@mdeq.ms.gov"))
    )
  ),
  
  # Dashboard Layout
  # Sized to the content (min_height, fill = FALSE) rather than a fixed 120px,
  # which clipped the two-line values at ordinary window widths.
  layout_column_wrap(
    width = 1/3, min_height = "120px", fill = FALSE, heights_equal = "row",
    value_box(
      title = "Active Coverage",
      value = uiOutput("active_coverage"),
      showcase = bsicons::bs_icon("people-fill"),
      theme = "primary"
    ),
    value_box(
      title = "Network Record Holders",
      value = htmlOutput("site_records"),
      showcase = bsicons::bs_icon("trophy-fill"),
      theme = "success"
    ),
    value_box(
      title = "County Coverage",
      value = textOutput("county_coverage"),
      showcase = bsicons::bs_icon("map-fill"),
      theme = "info"
    )
  ),
  
  navset_card_pill(
    id = "main_tab",
    nav_panel("Interactive Map", 
              shinycssloaders::withSpinner(leafletOutput("map", height = "600px"))
    ),
    nav_panel("Network History", 
              shinycssloaders::withSpinner(plotlyOutput("trend_plot", height = "400px")),
              hr(),
              shinycssloaders::withSpinner(plotlyOutput("pollutant_plot", height = "400px"))
    ),
    nav_panel("Detailed Data",
              p(tags$small(class = "text-muted", "Note: CSV/Excel exports reflect your currently selected sidebar filters.")),
              shinycssloaders::withSpinner(DTOutput("table"))
    ),
    nav_panel("Design Values",
              card(
                fill = FALSE, wrapper = function(...) card_body(..., fillable = FALSE),
                card_header("EPA-Published Design Values vs. the Primary NAAQS"),
                p("These are EPA's own numbers, not calculated here. They already reflect the exceptional events EPA had concurred with when it last updated them. ",
                  tags$a(href = DV_PAGE, target = "_blank", "EPA's design value page"),
                  " has the full reports."),
                uiOutput("dv_summary"),
                DTOutput("dv_table", fill = FALSE),
                hr(),
                h5("Trend"),
                div(style = "display: flex; flex-wrap: wrap; gap: 1rem;",
                    selectInput("dv_standard", "Standard:", choices = NULL),
                    selectInput("dv_site", "Highlighted site:", choices = NULL, width = "340px")),
                plotlyOutput("dv_trend", height = "380px"),
                p(class = "text-muted small", "The dashed line is today's NAAQS, drawn across all years even where an older standard applied. Open circles are values EPA marks as not valid."),
                p(class = "text-muted small", "For information only: this is not an attainment finding, and values can change after publication (late data, corrections, new exceptional-event concurrences). 'Not valid' means EPA marks the period's data as incomplete. PM10 is shown as expected exceedances per year (the standard allows 1.0). The County, CBSA and Agency filters apply here; the pollutant list does not. The 2024 secondary SO2 standard (annual, 10 ppb, 40 CFR 50.21) is not in EPA's map service.")
              )
    ),
    nav_panel("Minimum Monitors",
              card(
                fill = FALSE, wrapper = function(...) card_body(..., fillable = FALSE),
                card_header("Appendix D Minimum Monitoring Check"),
                p("Compares open SLAMS sites in each metropolitan statistical area with the minimums in 40 CFR Part 58, Appendix D. Areas that cross a state line are counted whole, including the other states' sites."),
                uiOutput("min_summary"),
                DTOutput("min_table", fill = FALSE),
                p(class = "text-muted small", "A screening check, not a compliance finding. EPA can approve deviations, and agencies can share a requirement by agreement (Appendix D 2(e)). SPM, industrial and non-EPA federal sites are not counted (see 40 CFR 58.20(a)) and appear under 'Other Open Sites'. PM10 minimums are ranges that depend on concentration, so only the low range is tested. Not checked: NCore, PAMS, the SO2 population-weighted emissions index (4.4.2), source-oriented lead, collocation, or anything EPA has required case by case.")
              )
    ),
    nav_panel("Completeness",
              card(
                fill = FALSE, wrapper = function(...) card_body(..., fillable = FALSE),
                card_header("Annual Data Completeness and Certification"),
                p("How much of its scheduled data each monitor reported in the audit year, from the official AQS annual summaries. It comes from the same download as the Data Audit."),
                uiOutput("complete_summary"),
                DTOutput("complete_table", fill = FALSE),
                p(class = "text-muted small", "'Below 75%' is the year's data percentage. 'Incomplete per AQS' means the year is at 75% or more but AQS still marks it incomplete, often because one quarter fell short. Exceptional-event days count as collected. This is one year's data; a design value has its own completeness test over its full period (40 CFR Part 50 appendices). Monitors that reported nothing are in the Data Audit tab.")
              )
    ),
    nav_panel("Data Audit",
              card(
                fill = FALSE, wrapper = function(...) card_body(..., fillable = FALSE),
                card_header("Metadata vs. Reported Data Audit"),
                p("AQS monitor metadata and actual submitted data can drift apart: a monitor record may remain open in AQS even though no data has ever been reported for it (e.g., a channel created during instrument setup that was never intended to submit). This audit pulls the official AQS annual summaries for every parameter this app tracks and flags open monitors that reported no data in the most recent year past its May 1 certification date. Flagged monitors are also marked with 'NO DATA' in map popups and the Detailed Data table."),
                p(class = "text-muted small", paste0(
                  "Scope: ", length(AUDIT_CODES), " of ", N_AQS_CODES, " AQS parameter codes (",
                  paste(AUDIT_CODES, collapse = ", "),
                  "). Open records for any other code, such as individual PAHs or speciation species, are not checked.")),
                uiOutput("audit_summary"),
                shinycssloaders::withSpinner(DTOutput("audit_table", fill = FALSE))
              )
    ),
    nav_panel("About & Methodology", 
              card(
                card_header("Technical Methodology & Data Integrity"),
                p("This dashboard provides a high-resolution technical audit of the US Air Monitoring Network, combining historical EPA metadata with real-time operational metrics for professional air quality analysis."),
                
                h5("1. Universal State Architecture"),
                p("The dashboard is fully state-agnostic and scales to any US region. Upon selecting a state, the system dynamically fetches official county counts via the EPA AQS API (e.g., 82 for Mississippi) to provide accurate network coverage metrics. All technical hardware and regulatory audits are applied universally across the selected region."),

                h5("2. Regulatory Hierarchy & Compliance"),
                p("To ensure cross-state accuracy, monitors are identified using national EPA-standard metadata. A monitor is treated as 'Regulatory' if AQS flags it as the NAAQS primary monitor, or if its AQS monitor type is SLAMS, TRIBAL, EPA or NON-EPA FEDERAL. Types SPM, INDUSTRIAL and OTHER are non-regulatory unless flagged NAAQS primary, and so is AQI-only PM2.5 (code 88502). AQS leaves the type blank on many closed, historical records; those are kept as regulatory and shown as 'Not recorded'. FRM and FEM tags come from EPA's AQS method code table. The system also distinguishes between standard regulatory parameters (e.g., PM2.5 Code 88101) and AQI-only parameters (e.g., PM2.5 Code 88502/TEOMs) used primarily for public health reporting."),
                
                h5("3. Hardware-First Instrumentation Parsing"),
                p("Utilizing a smart-parsing engine, the dashboard identifies specific instrument models. For particulate matter, the system strips redundant EPA metadata to reveal core manufacturing hardware (e.g., Teledyne T640, Met One BAM, Thermo TEOM). For gaseous pollutants (Ozone, SO2, NO2), the system includes a technical decoder that maps generic 'Instrumental' labels to instrumentation categories like UV Photometric and Chemiluminescence Analyzers. When AQS names the make and model, that name is shown as is. AQS supplies only each monitor's most recent method: popups give the year it began when that is later than the monitor's opening, and the charts apply it to all of the monitor's years."),
                
                h5("4. Multi-Parameter History Recovery"),
                p("The database uses an expanded search algorithm to recover a network's history, handling 'Parameter Splits' such as Lead (matching the 2008 NAAQS design-value parameter Pb-TSP LC 14129 alongside legacy TSP STP 12128 and PM10 LC 85129) and PM2.5 (matching both Standard LC and Acceptable codes). Historical TSP (11101) is included and ticked by default so pre-1987 particulate sites report their true establishment dates; a site's dates reflect only the pollutants ticked in the sidebar. NCore obligations (NOy 42600, NO 42601, PM10-2.5 86101) plus core meteorology (wind speed 61103, wind direction 61104, temperature 62101, relative humidity 62201) are tracked for program audits."),

                h5("4b. NAAQS Primary Designation"),
                p("Each site is flagged with its official AQS 'NAAQS Primary Monitor' designation — the monitor whose data feeds design-value calculations. Consistent with 40 CFR 58.20(c), a Special Purpose Monitor carrying this designation is treated as regulatory rather than blanket-excluded. Site monitoring objectives (population exposure, highest concentration, source oriented, etc.) from 40 CFR Part 58 Appendix D are surfaced in popups and the data table."),
                
                h5("5. Network Program Intelligence"),
                p("The dashboard intelligently classifies sites into their primary regulatory programs. By parsing the 'networks' and 'monitor_type' metadata, it distinguishes between SLAMS (State/Local), NCore (National Core), PAMS (Photochemical), NATTS (Air Toxics), and Tribal stations. This allows for professional auditing of the specific mission and funding stream of any monitor in the US."),

                h5("6. Specialized National Audits (VOCs & Toxics)"),
                p("To support specialized air quality missions, the system incorporates 'Indicator Parameters' for high-level auditing. The 'PAMS VOC' suite leverages Benzene (45201) to identify active photochemical networks, while 'Air Toxics' uses Formaldehyde (43502) as the primary indicator for NATTS and Toxics trends stations across all 50 states."),

                h5("7. Reporting Audit (Metadata vs. Submitted Data)"),
                p("The 'Audit AQS Data Reporting' tool cross-references open monitor records, for the parameter codes this app tracks, against the official AQS annual summary service. It uses the most recent year whose May 1 certification date (40 CFR 58.15) has passed. Records that submitted zero observations are flagged and marked 'NO DATA' throughout the dashboard. A flag can mean a phantom record (e.g., an instrument channel registered during deployment that never reports), but it can also mean late data, so check with the reporting agency before closing anything in AQS."),

                h5("8. Design Values, Minimum Monitors and Completeness"),
                p("Design values are EPA's published figures, read from its Air Quality Design Values map service and refreshed every two weeks; the app rounds them as each standard requires and compares them with the primary NAAQS (40 CFR Part 50). The Minimum Monitors tab applies Tables D-2, D-4 and D-5 and sections 4.2.1, 4.3.2 and 4.3.3 of 40 CFR Part 58, Appendix D to Census metropolitan areas, using the highest valid design value in each area. The Completeness tab reports each monitor's data percentage, AQS completeness indicator and certification status for the audit year."),

                h5("Data Sources"),
                tags$ul(
                  tags$li("EPA Air Quality System (AQS) API"),
                  tags$li("EPA Air Quality Design Values (Office of Air and Radiation map service)"),
                  tags$li("US Census Bureau (Population & Geographic Reference)"),
                  tags$li("Historical AQS Metadata Archive (1950 - Present)")
                ),
                card_footer(
                  p("Developed & Maintained by: Rodney Cuevas, Meteorologist (MDEQ)"),
                  p(tags$small(paste0("Project Version: ", APP_VERSION, " - ", APP_DATE)))
                )
              )
    )
  )
)

server <- function(input, output, session) {

  # Shared Constants
  status_pal <- colorFactor(c("#27ae60", "#c0392b"), domain = c("Active", "Closed"))
  
  # Helper: Vectorized Site Popup HTML (High-Performance)
  render_site_popup <- function(sites) {
    status_colors <- if_else(sites$Status == "Active", "#27ae60", "#c0392b")
    op_text <- if_else(
      sites$Status == "Active", 
      paste(sites$Site_Established, "to Present"), 
      paste(sites$Site_Established, "to", sites$Site_Closed)
    )
    
    # Clean up address display (Handle NA/Empty), escaping AQS strings before
    # interpolation into raw HTML
    clean_addr <- if_else(is.na(sites$address) | sites$address == "", "", paste0(htmlEscape(sites$address), ", "))
    
    # Construct Clean EPA Search Link (bare landing page)
    epa_url <- "https://www.epa.gov/outdoor-air-quality-data/interactive-map-air-quality-monitors"
    
    # Construct Force-Satellite Google Maps Link
    # Uses the @lat,lng,zoomz/data=!3m1!1e3 structure for instant satellite layer
    gmaps_url <- paste0("https://www.google.com/maps/@", sites$latitude, ",", sites$longitude, ",18z/data=!3m1!1e3")
    # Create popup content
    paste0(
      "<div style='font-family: sans-serif; min-width: 250px;'>",
      "<h4 style='margin:0; color:", status_colors, ";'>", htmlEscape(sites$local_site_name), "</h4>",
      "<small style='color: #666;'>", clean_addr, htmlEscape(sites$city_name), "</small><hr style='margin: 10px 0;'>",
      "<table style='width: 100%; font-size: 12px; border-collapse: collapse;'>",
      "<tr><td><b>AQS ID:</b></td><td style='text-align: right;'>", sites$state_code, "-", sites$county_code, "-", sites$site_number, "</td></tr>",
      "<tr><td><b>Status:</b></td><td style='text-align: right;'>", sites$Status, "</td></tr>",
      "<tr><td><b>Type:</b></td><td style='text-align: right;'>", htmlEscape(if_else(sites$monitor_type == "", "Not recorded", sites$monitor_type)), "</td></tr>",
      "<tr><td><b>NAAQS Primary:</b></td><td style='text-align: right;'>", sites$naaqs_primary, "</td></tr>",
      "<tr><td><b>Objective:</b></td><td style='text-align: right;'>", htmlEscape(sites$objectives), "</td></tr>",
      "<tr><td><b>Scale:</b></td><td style='text-align: right;'>", htmlEscape(sites$measurement_scale), "</td></tr>",
      "<tr><td><b>Operated:</b></td><td style='text-align: right;'>", op_text, "</td></tr>",
      "<tr><td><b>Agency:</b></td><td style='text-align: right;'>", htmlEscape(sites$monitoring_agency), "</td></tr>",
      "<tr><td><b>Tribal:</b></td><td style='text-align: right;'>", sites$Tribal, "</td></tr>",
      "</table><hr style='margin: 10px 0;'>",
      if_else(!is.na(sites$Active_Pollutants) & sites$Active_Pollutants != "", 
             paste0("<b style='color:#27ae60;'>Current Monitors:</b><br><small style='color: #444;'>", sites$Active_Pollutants, "</small><br>"), ""),
      if_else(!is.na(sites$Past_Pollutants) & sites$Past_Pollutants != "", 
             paste0("<b style='color:#666;'>Historical Monitors:</b><br><small style='color: #666;'>", sites$Past_Pollutants, "</small><br>"), ""),
      "<div style='margin-top:10px; text-align:center;'>",
      "<a href='", epa_url, "' target='_blank' style='font-size: 10px; color: #3498db;'>Search EPA AirData</a>",
      "<br><a href='", gmaps_url, "' target='_blank' style='font-size: 10px; color: #e67e22;'>View in Google Maps Satellite</a>",
      "</div>",
      "</div>"
    )
  }
  
  # Reactive values to hold the current raw data and population
  data_store <- reactiveValues(raw = NULL, raw_state = NULL, history = NULL, pop = NA, pop_vintage = NULL, trigger = 0,
                               total_counties_in_state = NULL, audit_flags = NULL,
                               completeness = NULL, dv = NULL, metro = NULL,
                               fetched = NULL, sync_pending = NULL)

  # Action: Refresh Cache
  observeEvent(input$refresh, {
    state_code <- input$state
    # Shiny inputs are client-controlled; never build file paths from
    # unvalidated input
    req(state_code %in% state_df$stateFIPS)

    # Rate-limit: full re-downloads burn shared EPA API quota
    last_sync <- get0(state_code, envir = refresh_log, ifnotfound = NULL)
    if (!is.null(last_sync) && difftime(Sys.time(), last_sync, units = "mins") < 10) {
      showNotification("This state was synced less than 10 minutes ago. Using existing data.", type = "warning")
      return()
    }
    assign(state_code, Sys.time(), envir = refresh_log)

    # 1. Look the population up again too. The state on screen stays until the
    # new download replaces it.
    if (exists(state_code, envir = pop_cache_env, inherits = FALSE)) {
      rm(list = state_code, envir = pop_cache_env)
    }

    # 2. Force a fresh download. The saved monitor cache stays on disk until a
    # complete download replaces it, so a partial AQS answer can't wipe good
    # data. The saved reporting audit is kept too: load_audit() drops any
    # flagged record the new metadata shows as closed.
    data_store$sync_pending <- state_code

    # 3. Trigger Invalidation
    data_store$trigger <- data_store$trigger + 1
  })
  
  # Action: Audit AQS Data Reporting (metadata vs. submitted annual data)
  observeEvent(input$audit, {
    state_code <- input$state
    req(state_code %in% state_df$stateFIPS)
    # A state change and an audit click can arrive together, before the new
    # state's data is loaded. Auditing then would save one state's monitors as
    # another state's audit, for every visitor.
    if (!identical(data_store$raw_state, state_code)) {
      showNotification("This state's data is still loading. Try the audit again in a moment.", type = "warning")
      return()
    }
    req(data_store$raw)

    audit_year <- default_audit_year()
    audit_path <- audit_cache_path(state_code, audit_year)

    # Re-running costs one AQS call per parameter code, so reuse a recent audit.
    # An older one stays on screen until a complete new one replaces it.
    saved <- load_audit(state_code, data_store$raw)
    run <- attr(saved, "run")
    if (!is.null(run) && difftime(Sys.time(), run, units = "hours") < AUDIT_REUSE_HOURS &&
        file.exists(complete_cache_path(state_code, audit_year))) {
      data_store$audit_flags <- saved
      data_store$completeness <- load_completeness(state_code)
      showNotification(paste0("Showing the ", audit_year, " audit run ", format_stamp(run),
                              ". It can be re-run a day after that."), type = "message")
      return()
    }

    # Rate-limit audits the same way as full syncs; joining one already under
    # way costs nothing
    job_key   <- paste0("audit_", state_code)
    audit_key <- paste0(state_code, "_audit")
    if (!job_running(job_key)) {
      last_audit <- get0(audit_key, envir = refresh_log, ifnotfound = NULL)
      if (!is.null(last_audit) && difftime(Sys.time(), last_audit, units = "mins") < 10) {
        showNotification("An audit for this state ran less than 10 minutes ago. Please wait.", type = "warning")
        return()
      }
      assign(audit_key, Sys.time(), envir = refresh_log)
    }

    raw <- data_store$raw
    showNotification(paste0("Auditing ", audit_year, " AQS submissions. This takes a minute or two; the page stays usable."),
                     type = "message", duration = NULL, id = "audit_job")
    with_job(job_key, "aqs", download_annual,
             list(codes = AUDIT_CODES, state_code = state_code, audit_year = audit_year),
             finish = function(res) save_audit(state_code, audit_year, raw, res),
             then = function(res) {
               removeNotification("audit_job")
               if (res$status == "incomplete") {
                 showNotification(paste0("Audit incomplete: AQS did not answer for parameter(s) ",
                                         paste(res$failed, collapse = ", "),
                                         ". Nothing was flagged or saved; try again later."),
                                  type = "error", duration = NULL)
               } else if (res$status == "empty") {
                 showNotification("Audit failed: no annual data returned from the AQS API. Try again later.", type = "error")
               } else if (identical(data_store$raw_state, state_code)) {
                 data_store$audit_flags  <- load_audit(state_code, data_store$raw)
                 data_store$completeness <- load_completeness(state_code)
                 showNotification(
                   paste0("Audit complete: ", res$n, " open monitor record(s) reported no ", audit_year, " data."),
                   type = if (res$n > 0) "warning" else "message", duration = 10)
               }
             })
  })

  # Audit summary line
  output$audit_summary <- renderUI({
    flags <- data_store$audit_flags
    if (is.null(flags)) {
      return(p(class = "text-muted", "No audit has been run for this state yet. Click 'Audit AQS Data Reporting' in the sidebar."))
    }
    yr <- if (nrow(flags) > 0) flags$audit_year[1] else default_audit_year()
    run <- attr(flags, "run")
    n_codes <- attr(flags, "n_codes")
    closed_since <- attr(flags, "closed_since") %||% 0
    run_note <- p(class = "text-muted small", paste0(
      if (is.null(run)) "Saved audit (run date not recorded). Click 'Audit AQS Data Reporting' to run a new one."
      else paste0("Audit run ", format_stamp(run), "."),
      if (!is.null(n_codes)) paste0(" Checked ", n_codes, " of ", N_AQS_CODES, " AQS parameter codes."),
      if (closed_since > 0) paste0(" ", closed_since, " flagged record(s) no longer shown: closed in AQS since the audit.")))
    if (nrow(flags) == 0) {
      tagList(p(class = "text-success", HTML(paste0(
        "<b>&#10003; Clean:</b> every open monitor record checked has ", yr, " data in AQS."))),
              run_note)
    } else {
      tagList(p(class = "text-danger", HTML(paste0(
        "<b>&#9888; ", nrow(flags), " open monitor record(s)</b> exist in AQS metadata but had <b>no ", yr,
        " data</b> when the audit ran. Check for late or missing submissions first. If a record never should have ",
        "reported, it is a candidate for closure via AQS monitor maintenance."
      ))), run_note)
    }
  })

  # Audit detail table
  output$audit_table <- renderDT({
    flags <- data_store$audit_flags
    shiny::validate(need(!is.null(flags), "Run the audit to see results."))
    shiny::validate(need(nrow(flags) > 0, "No discrepancies found."))

    datatable(
      flags %>%
        mutate(AQS_ID = paste0(state_code, "-", county_code, "-", site_number)) %>%
        select(AQS_ID, local_site_name, county_name, pollutant_type, parameter_code,
               poc, open_date, last_method_description, monitor_type, network_program) %>%
        rename(Site = local_site_name, County = county_name, Pollutant = pollutant_type,
               Parameter = parameter_code, POC = poc, `Open Since` = open_date,
               Method = last_method_description, Type = monitor_type, Program = network_program),
      rownames = FALSE,
      extensions = 'Buttons',
      options = list(pageLength = 15, scrollX = TRUE, dom = 'Bfrtip',
                     buttons = c('copy', 'csv', 'excel'))
    )
  }, server = FALSE)

  # Age of the monitor metadata on screen (shinyapps.io restores the deployed
  # cache on every restart, so this can be much older than the visit)
  output$data_age <- renderUI({
    req(data_store$raw)
    fetched <- data_store$fetched
    helpText(if (is.null(fetched)) "AQS metadata: saved snapshot (download date not recorded)."
             else paste0("AQS metadata downloaded ", format_stamp(fetched), "."))
  })

  # Put a state's monitors on screen (from the saved file or a finished download)
  show_state <- function(state_code, raw_data) {
    data_store$fetched <- attr(raw_data, "fetched")

    # Convert types and classify network programs once per load
    if (!is.null(raw_data) && nrow(raw_data) > 0) raw_data <- prepare_raw(raw_data)
    data_store$audit_flags <- load_audit(state_code, raw_data)
    data_store$completeness <- load_completeness(state_code)

    # Update Sidebar Filters & Slider. A Sync of the state already on screen
    # keeps whatever the visitor has filtered.
    if (!is.null(raw_data) && nrow(raw_data) > 0) {
      same <- identical(data_store$raw_state, state_code)
      fill <- function(id, values) updateSelectizeInput(session, id, choices = values, server = TRUE,
                                                        selected = if (same) intersect(input[[id]], values))
      fill("counties", sort(unique(raw_data$county_name)))
      fill("cbsas", sort(unique(na.omit(raw_data$cbsa_name))))
      fill("agencies", sort(unique(na.omit(raw_data$monitoring_agency))))

      # Calculate Bounds
      years <- year(raw_data$open_date)
      min_yr <- max(1950, min(years, na.rm=TRUE))
      if (is.infinite(min_yr) || is.na(min_yr)) min_yr <- 1950
      max_yr <- year(Sys.Date())
      
      # Preserve existing slider value if it's still valid
      current_val <- input$year_range
      new_val <- c(max(min_yr, current_val[1]), min(max_yr, current_val[2]))
      
      updateSliderInput(session, "year_range", min = min_yr, max = max_yr, value = new_val)
    }
    data_store$raw_state <- state_code
    data_store$raw <- raw_data
  }

  # A visitor may have moved to another state while a download ran
  still_on <- function(state_code) identical(input$state, state_code)

  # Synchronized Data Loading: saved data shows at once, downloads run in the
  # background (see with_job) and fill in when they finish
  observeEvent(list(input$state, data_store$trigger), {
    req(input$state)

    state_code <- input$state
    # Shiny inputs are client-controlled; never build file paths from
    # unvalidated input
    req(state_code %in% state_df$stateFIPS)
    state_name <- state_df$state[state_df$stateFIPS == state_code]
    cache_path <- state_cache_path(state_code)

    # Leaving a state: clear everything that belongs to it, so nothing of it
    # can show (or be audited) under the new one
    if (!identical(data_store$raw_state, state_code)) {
      for (x in c("raw", "raw_state", "audit_flags", "completeness", "fetched",
                  "total_counties_in_state", "pop_vintage")) data_store[[x]] <- NULL
      for (x in c("dv", "metro")) if (!identical(data_store[[x]]$state, state_code)) data_store[[x]] <- NULL
      data_store$pop <- NA
      removeNotification("state_download")
    }

    # 1. Population and official county count (each kept for the app's lifetime)
    pop <- get0(state_code, envir = pop_cache_env, inherits = FALSE)
    show_pop <- function(pop) {
      if (!still_on(state_code)) return()
      if (is.null(pop)) {
        # Not kept, so the next visit tries again
        showNotification("Census population lookup failed. Showing site counts only.", type = "warning")
        pop <- list(value = 0, vintage = NULL)
      }
      data_store$pop <- pop$value
      data_store$pop_vintage <- pop$vintage
    }
    if (!is.null(pop)) show_pop(pop) else
      with_job(paste0("pop_", state_code), "web", download_population,
               list(state_code = state_code, vintages = POP_VINTAGES, read_csv = read_census_csv),
               finish = function(pop) { if (!is.null(pop)) assign(state_code, pop, envir = pop_cache_env); pop },
               then = show_pop)

    # 2. Monitoring data ('Sync Latest Data' forces a download)
    forced <- identical(data_store$sync_pending, state_code)
    data_store$sync_pending <- NULL
    job_key <- paste0("state_", state_code)
    recent  <- if (!forced) recent_incomplete(job_key)
    if (file.exists(cache_path) && !forced) {
      show_state(state_code, readRDS(cache_path))
    } else if (!is.null(recent)) {
      showNotification(paste0("AQS did not fully answer for ", state_name, " a few minutes ago. Showing what it sent; ",
                              "use 'Sync Latest Data' to try again."), type = "warning", duration = NULL)
      show_state(state_code, recent$result$data)
    } else {
      message(paste("Downloading data for state:", state_code))
      showNotification(paste0("Downloading ", state_name, " from AQS. This can take a minute or two; ",
                              "the page stays usable and fills in when it is done."),
                       type = "message", duration = NULL, id = "state_download")
      with_job(job_key, "aqs", download_monitors,
               list(groups = pollutants_default, state_code = state_code),
               finish = function(res) {
                 out <- save_state(state_code, res)
                 if (out$status == "partial") keep_incomplete(job_key, out) else out
               },
               then = function(res) {
                 if (!still_on(state_code)) return()
                 removeNotification("state_download")
                 codes <- paste(res$failed, collapse = ", ")
                 if (res$status == "kept") {
                   showNotification(paste0("Sync incomplete: AQS did not answer for parameter(s) ", codes,
                                           ". Keeping the previously saved data; try 'Sync Latest Data' later."),
                                    type = "warning", duration = NULL)
                 } else if (res$status == "partial") {
                   showNotification(paste0("AQS did not answer for parameter(s) ", codes,
                                           ". Showing partial data (not saved); try 'Sync Latest Data' later."),
                                    type = "warning", duration = NULL)
                 } else if (res$status == "empty") {
                   showNotification(paste("No monitoring data found for", state_name), type = "warning")
                 }
                 show_state(state_code, res$data)
               })
    }

    # 3. Official county count (True Denominator). Asked for after the monitors,
    # which matter more, because AQS downloads run one at a time.
    n_cty <- get0(state_code, envir = county_cache_env, inherits = FALSE)
    if (!is.null(n_cty)) data_store$total_counties_in_state <- n_cty else
      with_job(paste0("counties_", state_code), "aqs", download_county_count, list(state_code = state_code),
               finish = function(n) { if (!is.null(n)) assign(state_code, n, envir = county_cache_env); n },
               # NA: AQS did not answer (NULL means still loading)
               then = function(n) if (still_on(state_code)) data_store$total_counties_in_state <- n %||% NA)
  })

  # Design values and Appendix D inputs load the first time a tab needs them
  load_dv <- function(state_code) {
    saved <- if (file.exists(dv_cache_path(state_code))) readRDS(dv_cache_path(state_code))
    show <- function(res) if (still_on(state_code)) data_store$dv <- c(res %||% list(failed = TRUE), state = state_code)
    if (is_fresh(saved)) return(show(saved))
    with_job(paste0("dv_", state_code), "web", download_design_values,
             list(state_codes = state_code, specs = NAAQS, service = DV_SERVICE),
             finish = function(res) {
               if (is.null(res)) return(saved)
               res$fetched <- Sys.time()
               saveRDS(res, dv_cache_path(state_code))
               res
             }, then = show)
  }
  load_metro <- function(state_code) {
    saved <- if (file.exists(metro_cache_path(state_code))) readRDS(metro_cache_path(state_code))
    show <- function(res) if (still_on(state_code)) data_store$metro <- c(res %||% list(failed = "all"), state = state_code)
    if (is_fresh(saved)) return(show(saved))
    job_key <- paste0("metro_", state_code)
    recent  <- recent_incomplete(job_key)
    if (!is.null(recent)) return(show(recent$result))
    with_job(job_key, "aqs", download_metro_inputs,
             list(state_code = state_code, vintages = POP_VINTAGES, specs = NAAQS, service = DV_SERVICE,
                  read_csv = read_census_csv, fetch_dv = download_design_values),
             finish = function(res) {
               # Missing neighbors would undercount a shared area, so an
               # incomplete answer is shown with a warning but never saved
               if (is.null(res) || length(res$failed) > 0) return(keep_incomplete(job_key, saved %||% res))
               res$fetched <- Sys.time()
               saveRDS(res, metro_cache_path(state_code))
               res
             }, then = show)
  }
  # Opening the tab again retries whatever failed last time
  observeEvent(list(input$state, input$main_tab), {
    state_code <- input$state
    req(state_code %in% state_df$stateFIPS, input$main_tab %in% c("Design Values", "Minimum Monitors"))
    needs <- function(x) !identical(x$state, state_code) || length(x$failed) > 0
    if (needs(data_store$dv)) load_dv(state_code)
    if (input$main_tab == "Minimum Monitors" && needs(data_store$metro)) load_metro(state_code)
  })

  # UX: 'All' silently disables the program filter, so drop it as soon as a
  # specific program is selected alongside it
  observeEvent(input$programs, {
    if (length(input$programs) > 1 && "All" %in% input$programs) {
      updateSelectizeInput(session, "programs", selected = setdiff(input$programs, "All"))
    }
  })

  # Refined Data Filtering (Shared across map and charts)
  filtered_raw <- reactive({
    shiny::validate(need(!is.null(data_store$raw), if (identical(data_store$raw_state, input$state)) "No monitoring data"
                         else "Loading from AQS..."))
    raw <- data_store$raw
    
    # 1. Primary Filters
    if (length(input$counties) > 0) raw <- raw %>% filter(county_name %in% input$counties)
    if (length(input$cbsas) > 0)    raw <- raw %>% filter(cbsa_name %in% input$cbsas)
    if (length(input$agencies) > 0) raw <- raw %>% filter(monitoring_agency %in% input$agencies)
    raw <- raw %>% filter(pollutant_type %in% input$pollutants)
    
    # 2. Universal Regulatory Filter (State-Agnostic)
    # (see is_regulatory)
    if (input$reg_only) {
      raw <- raw %>% filter(is_regulatory(parameter_code, monitor_type, naaqs_primary_monitor))
    }

    # 3. Network Program Filter (classification precomputed in prepare_raw)
    if (length(input$programs) > 0 && !"All" %in% input$programs) {
      # Sites appear if ANY of their programs match the selected list
      raw <- raw %>%
        filter(purrr::map_lgl(strsplit(network_program, ", ", fixed = TRUE),
                              function(p) any(input$programs %in% p)))
    }
    
    # Pre-filter for map sanity (removes the validateCoords warning)
    raw <- raw %>% filter(!is.na(latitude) & !is.na(longitude) & latitude != 0)
    
    return(raw)
  })
  
  # Processed Data (Refined History Logic)
  processed_history <- reactive({
    sites <- filtered_raw()

    # Attach reporting-audit flags (if an audit has been run) so phantom
    # monitors are labeled in popups and the data table
    flags <- data_store$audit_flags
    if (!is.null(flags) && nrow(flags) > 0) {
      sites <- sites %>%
        left_join(
          flags %>%
            transmute(county_code, site_number, parameter_code,
                      poc = as.character(poc), no_data_year = audit_year),
          by = c("county_code", "site_number", "parameter_code", "poc")
        )
    } else {
      sites$no_data_year <- rep(NA_real_, nrow(sites)) # filters can leave no rows
    }

    sites <- sites %>%
      as_tibble() %>%
      mutate(
        open_date = as_date(open_date),
        close_date = as_date(close_date),
        calc_close = if_else(is.na(close_date), Sys.Date(), close_date),
        
        is_reg = is_regulatory(parameter_code, monitor_type, naaqs_primary_monitor),

        # AQS gives only the latest method, so say when it began if the monitor
        # is older than that
        method_since = if_else(
          !is.na(last_method_begin_date) & !is.na(open_date) & instrument_name != "" &
            year(last_method_begin_date) > year(open_date),
          paste0(" (method since ", year(last_method_begin_date), ")"), ""),

        # Operational Timeline Text
        date_text = if_else(is.na(close_date), 
                            paste0(open_date, " to Present"), 
                            paste0(open_date, " to ", close_date)),
        
        # Build specific pollutant tag (escaped: it carries the AQS method
        # name into popups and the unescaped table columns; the <br> joins
        # are added afterwards)
        poll_tag = htmlEscape(paste0(
          pollutant_type,
          " (POC ", poc,
          if_else(instrument_name != "", paste0(" - ", instrument_name, method_since), ""),
          if_else(method_type != "", paste0(" - ", method_type), ""),
          if_else(is_reg | !parameter_code %in% NAAQS_CODES, "", " - Non-Reg"),
          if_else(!is.na(no_data_year), paste0(" - ⚠ NO ", no_data_year, " DATA"), ""),
          " - [", date_text, "])"
        ))
      ) %>%
      # Filter by Year Range (Site must have been open at some point in the
      # range; keep monitors with unknown open dates rather than dropping them)
      filter(is.na(open_date) | year(open_date) <= input$year_range[2]) %>%
      filter(is.na(close_date) | year(close_date) >= input$year_range[1]) %>%
      
      group_by(state_code, county_code, site_number) %>%
      summarize(
        local_site_name        = first(na.omit(local_site_name)),
        city_name              = first(na.omit(city_name)),
        county_name            = first(na.omit(county_name)),
        latitude               = as.numeric(first(na.omit(latitude))),
        longitude              = as.numeric(first(na.omit(longitude))),
        address                = first(na.omit(address)),
        elevation              = first(na.omit(elevation)),
        cbsa_name              = first(na.omit(cbsa_name)),
        monitoring_agency      = paste(sort(unique(na.omit(monitoring_agency))), collapse = "; "),
        monitor_type           = paste(sort(unique(na.omit(monitor_type))), collapse = ", "),
        measurement_scale      = first(na.omit(measurement_scale)),
        tribe_name             = first(na.omit(tribe_name)),
        network_program        = first(network_program), # Multi-program string
        networks               = first(na.omit(networks)),
        poc                    = paste(sort(unique(na.omit(poc))), collapse = ", "),
        naaqs_primary          = if_else(any(!is.na(naaqs_primary_monitor) & naaqs_primary_monitor == "Y"), "Yes", "No"),
        objectives             = paste(sort(unique(na.omit(monitoring_objective))), collapse = "; "),
        
        # Timeline
        Site_Established       = (if(length(na.omit(open_date)) > 0) min(open_date, na.rm = TRUE) else as.Date(NA)),
        Site_Closed            = (if(any(is.na(close_date)) || length(na.omit(close_date)) == 0) as.Date(NA) else max(close_date, na.rm = TRUE)),
        Years_Active           = round(as.numeric(difftime(max(calc_close, na.rm = TRUE), min(open_date, na.rm = TRUE), units = "days")) / 365.25, 1),
        
        # Pollutant Split Logic with POC/Method tags
        Active_Pollutants      = paste(sort(unique(poll_tag[is.na(close_date)])), collapse = "<br>"),
        Past_Pollutants        = paste(sort(unique(poll_tag[!is.na(close_date)])), collapse = "<br>"),
        
        .groups = "drop"
      ) %>%
      mutate(
        Status = if_else(is.na(Site_Closed), "Active", "Closed"),
        local_site_name = if_else(is.na(local_site_name), paste("Site", site_number), local_site_name),
        Tribal = if_else(!is.na(tribe_name) & tribe_name != "", "Yes", "No")
      ) %>%
      ungroup()
    
    # Apply 'Only Active' filter if requested
    if (input$only_active) {
      sites <- sites %>% filter(Status == "Active")
    }
    
    return(sites)
  })
  
  # Metrics
  output$active_coverage <- renderUI({ 
    hist <- processed_history()
    shiny::validate(need(nrow(hist) > 0, "No data..."))
    active <- sum(hist$Status == "Active")
    n_agencies <- filtered_raw() %>% filter(is.na(close_date)) %>%
      summarize(n = n_distinct(monitoring_agency, na.rm = TRUE)) %>% pull(n)
    box <- function(headline, note) HTML(paste0(
      "<div>", headline, "</div><div class='box-note' style='font-size: 0.6em; opacity: 0.8;'>", note, "</div>"))
    who <- paste0(active, " sites, ", n_agencies, if (n_agencies == 1) " agency" else " agencies")
    
    if (is.na(data_store$pop)) {
      box(paste(active, "Active Sites"), "Loading Population...")
    } else if (data_store$pop > 0) {
      density <- round(active / (data_store$pop / 100000), 2)
      box(paste(density, "Active Sites / 100k"),
          paste0(who, "<br>Pop: ", format(data_store$pop, big.mark = ","),
                 if (!is.null(data_store$pop_vintage)) paste0(" (", data_store$pop_vintage, ")")))
    } else {
      box(paste(active, "Active Sites"), paste0(who, "<br>Pop: no Census estimate available"))
    }
  })
  
  output$site_records <- renderUI({ 
    hist <- processed_history()
    shiny::validate(need(nrow(hist) > 0, "No records found"))
    active_sites <- hist %>% filter(Status == "Active" & !is.na(Site_Established))
    
    if (nrow(active_sites) > 0) {
      oldest <- active_sites %>% arrange(Site_Established) %>% slice(1)
      newest <- hist %>% arrange(desc(Site_Established)) %>% slice(1)
      
      HTML(paste0(
        "<div class='box-note' style='font-size: 0.55em; line-height: 1.35;'>",
        "<b>Oldest Active:</b> ", htmlEscape(oldest$local_site_name), " (", year(oldest$Site_Established), ")<br>",
        "<b>Newest Overall:</b> ", htmlEscape(newest$local_site_name), " (", year(newest$Site_Established), ")",
        "</div>"
      ))
    } else {
      HTML("<div style='font-size: 0.55em;'>No Active Sites Found</div>")
    }
  })
  
  output$county_coverage <- renderText({ 
    hist <- processed_history()
    shiny::validate(need(nrow(hist) > 0, "0/0"))
    
    # Only AQS's own county count is used as the total. Counties that ever had a
    # monitor are fewer, so using them would overstate the coverage.
    total_counties <- data_store$total_counties_in_state
    if (is.null(total_counties)) return("Loading...")

    monitored_counties <- length(unique(hist$county_name))
    if (is.na(total_counties)) return(paste(monitored_counties, "Counties (state total unavailable)"))
    paste0(monitored_counties, "/", total_counties, " Counties (", round(monitored_counties/total_counties*100), "%)")
  })
  
  # Leaflet Map (Base)
  output$map <- renderLeaflet({
    # CARTO raster basemaps now require an API key (carto.com/basemaps/apikey),
    # so Light/Dark use Esri's keyless Canvas services (base + labels layer).
    # Canvas tiles exist only up to zoom 16 (deeper zooms return a "Map data
    # not yet available" image), so Leaflet upscales zoom-16 tiles past that.
    # Esri's terms require "Powered by Esri" plus each service's own source
    # line (its copyrightText at .../MapServer?f=json). Base and labels share
    # one string, which Leaflet shows once.
    esri_canvas <- function(service) paste0(
      "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/", service, "/MapServer/tile/{z}/{y}/{x}")
    esri_attr <- "Powered by Esri | Esri, HERE, Garmin, &copy; OpenStreetMap contributors, and the GIS user community"
    esri_imagery_attr <- "Powered by Esri | Source: Esri, Vantor, Earthstar Geographics, and the GIS User Community"
    esri_opts <- tileOptions(maxNativeZoom = 16, maxZoom = 18)
    leaflet() %>%
      addTiles(esri_canvas("World_Light_Gray_Base"), attribution = esri_attr, options = esri_opts, group = "Modern Light") %>%
      addTiles(esri_canvas("World_Light_Gray_Reference"), attribution = esri_attr, options = esri_opts, group = "Modern Light") %>%
      addTiles(esri_canvas("World_Dark_Gray_Base"), attribution = esri_attr, options = esri_opts, group = "Dark Mode") %>%
      addTiles(esri_canvas("World_Dark_Gray_Reference"), attribution = esri_attr, options = esri_opts, group = "Dark Mode") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite",
                       options = providerTileOptions(attribution = esri_imagery_attr)) %>%
      addLayersControl(
        baseGroups = c("Modern Light", "Dark Mode", "Satellite"),
        overlayGroups = c("Active Sites", "Closed Sites"),
        options = layersControlOptions(collapsed = FALSE)
      ) %>%
      addScaleBar(position = "bottomleft") %>%
      addMiniMap(tiles = providers$Esri.WorldGrayCanvas, toggleDisplay = TRUE) %>%
      addSearchOSM()
  })
  
  # Reactive Legend Update
  observeEvent(list(input$only_active, input$state), {
    req(input$state)
    legend_values <- if(input$only_active) "Active" else c("Active", "Closed")
    
    leafletProxy("map") %>%
      removeControl("status_legend") %>%
      addLegend("bottomright", pal = status_pal, values = legend_values, 
                title = "Status", layerId = "status_legend")
  })
  
  # Leaflet Map (Reactive Markers)
  observe({
    req(input$state)
    if (is.null(data_store$raw)) {
      # Another state is loading: don't leave the last one's sites on the map
      leafletProxy("map") %>% clearMarkers() %>% clearMarkerClusters()
      return()
    }
    history <- processed_history()
    
    proxy <- leafletProxy("map", data = history) %>%
      clearMarkers() %>%
      clearMarkerClusters()
    
    # Active Sites
    active_data <- filter(history, Status == "Active")
    if (nrow(active_data) > 0) {
      proxy %>%
        addCircleMarkers(
          data = active_data,
          lng = ~longitude, lat = ~latitude,
          group = "Active Sites",
          color = "white", weight = 1,
          fillColor = ~status_pal(Status), fillOpacity = 0.8,
          radius = 6,
          clusterOptions = markerClusterOptions(),
          popup = render_site_popup(active_data)
        )
    }
    
    # Closed Sites
    closed_data <- filter(history, Status == "Closed")
    if (nrow(closed_data) > 0) {
      proxy %>%
        addCircleMarkers(
          data = closed_data,
          lng = ~longitude, lat = ~latitude,
          group = "Closed Sites",
          color = "white", weight = 1,
          fillColor = ~status_pal(Status), fillOpacity = 0.6,
          radius = 5,
          clusterOptions = markerClusterOptions(),
          popup = render_site_popup(closed_data)
        )
    }
  })
  
  # Logic to auto-center map on new data load
  observeEvent(data_store$raw, {
    req(data_store$raw)
    raw <- data_store$raw
    if (nrow(raw) > 0 && any(!is.na(raw$latitude) & !is.na(raw$longitude))) {
      leafletProxy("map") %>%
        fitBounds(
          lng1 = min(raw$longitude, na.rm = TRUE),
          lat1 = min(raw$latitude, na.rm = TRUE),
          lng2 = max(raw$longitude, na.rm = TRUE),
          lat2 = max(raw$latitude, na.rm = TRUE)
        )
    }
  })
  
  # Trends Plot (Network Growth)
  output$trend_plot <- renderPlotly({
    req(input$year_range[1], input$year_range[2]) # Prevent transition errors
    hist <- processed_history()
    shiny::validate(need(nrow(hist) > 0, "No data for selected range"))
    
    raw <- filtered_raw() %>%
      mutate(open = as_date(open_date), close = as_date(close_date))
    
    # Sync with Slider Range
    years_seq <- safe_year_seq(input$year_range)
    
    trend_data <- monitor_years(raw, years_seq) %>%
      group_by(Year) %>%
      summarize(Count = n_distinct(paste(state_code, county_code, site_number)), .groups = "drop") %>%
      tidyr::complete(Year = years_seq, fill = list(Count = 0))
    
    p <- ggplot(trend_data, aes(x = Year, y = Count)) +
      geom_line(color = "#2c3e50", linewidth = 1) +
      geom_area(fill = "#3498db", alpha = 0.3) +
      theme_minimal() +
      labs(title = "Network Growth: Active Sites per Year", y = "Count", x = "")
    
    ggplotly(p) %>% config(displayModeBar = FALSE)
  })
  
  # Pollutant Mix over Time (Stacked Area Chart)
  output$pollutant_plot <- renderPlotly({
    req(input$year_range[1], input$year_range[2]) # Prevent transition errors
    req(data_store$raw)
    shiny::validate(need(nrow(processed_history()) > 0, "No data..."))
    
    raw <- filtered_raw() %>%
      mutate(
        open = as_date(open_date), 
        close = as_date(close_date),
        # 1. FRM by EPA method code; other 88101/88502 filter samplers (e.g.
        # speciation) are neither FRM nor continuous
        is_filter = grepl("Gravimetric|Sequential|Sampler", last_method_description, ignore.case = TRUE) &
                    !grepl("TEOM|FDMS|BAM|Broadband", last_method_description, ignore.case = TRUE),
        
        plot_group = case_when(
          pollutant_type != "PM2.5" ~ pollutant_type,
          method_type == "FRM" ~ "PM2.5 (FRM)",
          is_filter ~ "PM2.5 (Other Filter)",
          TRUE ~ "PM2.5 (Continuous)"
        ),
        
        # 2. Determine Fill Type for the Stacked Area
        is_reg = is_regulatory(parameter_code, monitor_type, naaqs_primary_monitor),
        
        fill_type = case_when(
          pollutant_type != "PM2.5" ~ pollutant_type,
          plot_group == "PM2.5 (FRM)" ~ "PM2.5 (FRM)",
          is_reg ~ "Regulatory (88101)",
          TRUE ~ "Non-Regulatory (SPM/88502)"
        )
      )
    
    years_seq <- safe_year_seq(input$year_range)
    
    # Calculate active monitors per year AND fill category
    mix_data <- monitor_years(raw, years_seq) %>%
      group_by(Year, plot_group, fill_type) %>%
      summarize(
        Count = n_distinct(paste(state_code, county_code, site_number)),
        # Most common instrument for the year
        Method = {
          named <- instrument_name[instrument_name != ""]
          if (length(named) > 0) names(sort(table(named), decreasing = TRUE))[1] else NA_character_
        },
        .groups = "drop"
      ) %>%
      # Data Densification: Ensure every year has a record for every category to fix Plotly sync
      tidyr::complete(Year = years_seq, 
                      tidyr::nesting(plot_group, fill_type), 
                      fill = list(Count = 0)) %>%
      mutate(Method = tidyr::replace_na(Method, "Method Not Specified")) %>%
      # Strict ordering to prevent trace ghosting
      arrange(plot_group, Year, fill_type) %>%
      mutate(tooltip_text = paste0("<b>Year: ", Year, "</b><br>",
                                   "Type: ", fill_type, "<br>",
                                   "Most common method: ", Method, "<br>",
                                   "Active Total: ", Count))
    
    # Use geom_col (width=1) instead of geom_area for bulletproof tooltips
    p <- ggplot(mix_data, aes(x = Year, y = Count, fill = fill_type, group = fill_type, text = tooltip_text)) +
      geom_col(position = "stack", width = 1, color = "white", linewidth = 0.05) +
      scale_fill_brewer(palette = "Set3") +
      facet_wrap(~plot_group, scales = "free_y") +
      theme_minimal() +
      theme(legend.position = "bottom") +
      labs(title = "Network Trends: Continuous vs. Manual Sampling & Regulatory Mix", 
           x = "", y = "Active Sites", fill = "Monitor Type")
    
    ggplotly(p, tooltip = "text") %>% 
      layout(
        hovermode = "x unified",
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.2)
      )
  })
  
  # --- Design values, minimum monitors, completeness --------------------------

  # Sites matching the County, CBSA and Agency filters; NULL when none is set.
  # The pollutant and program filters do not apply to these three tabs.
  sites_in_view <- reactive({
    if (length(c(input$counties, input$cbsas, input$agencies)) == 0) return(NULL)
    raw <- data_store$raw
    req(raw)
    if (length(input$counties) > 0) raw <- raw %>% filter(county_name %in% input$counties)
    if (length(input$cbsas) > 0)    raw <- raw %>% filter(cbsa_name %in% input$cbsas)
    if (length(input$agencies) > 0) raw <- raw %>% filter(monitoring_agency %in% input$agencies)
    unique(paste0(raw$state_code, raw$county_code, raw$site_number))
  })
  dash_id <- function(id) paste(substr(id, 1, 2), substr(id, 3, 5), substr(id, 6, 9), sep = "-")
  result_colors <- function(tbl, column, good = character(0), bad = character(0), unsure = character(0)) {
    formatStyle(tbl, column, fontWeight = "bold",
                backgroundColor = styleEqual(c(good, bad, unsure), rep(c("#d4efdf", "#f9d6d2", "#fdf0d0"), c(length(good), length(bad), length(unsure)))),
                color = styleEqual(c(good, bad, unsure), rep(c("#145a32", "#78281f", "#6b4e00"), c(length(good), length(bad), length(unsure)))))
  }

  dv_ready <- reactive({
    dv <- data_store$dv
    shiny::validate(need(!is.null(dv), "Loading EPA's published design values..."))
    shiny::validate(need(is.null(dv$failed), "EPA's design value service did not answer. Switch to another tab and back to try again later."))
    shiny::validate(need(!is.null(dv$data) && nrow(dv$data) > 0, "EPA publishes no design values for this state."))
    dv
  })
  dv_history <- reactive({
    d <- dv_ready()$data
    ids <- sites_in_view()
    if (!is.null(ids)) d <- d %>% filter(site_id %in% ids)
    shiny::validate(need(nrow(d) > 0, "No design values for the selected county, CBSA or agency."))
    d
  })
  # "Newest year" is judged on the whole state, before the filters
  dv_latest <- reactive({
    d <- compare_dv(dv_ready()$data)
    ids <- sites_in_view()
    if (!is.null(ids)) d <- d %>% filter(site_id %in% ids)
    shiny::validate(need(nrow(d) > 0, "No current design values for the selected county, CBSA or agency."))
    d
  })

  output$dv_summary <- renderUI({
    dv <- dv_ready()
    d <- dv_latest()
    above <- d %>% filter(result == "Above NAAQS")
    tagList(
      if (nrow(above) == 0) p(class = "text-success", HTML(paste0(
        "<b>&#10003;</b> No valid ", max(d$year), " design value here is above the level of a primary NAAQS.")))
      else p(class = "text-danger", HTML(paste0(
        "<b>&#9888; ", nrow(above), " valid design value(s) above the level of a primary NAAQS:</b> ",
        paste(htmlEscape(paste0(above$site, " (", above$standard, " ", format(above$dv_shown, trim = TRUE, drop0trailing = TRUE), ")")),
              collapse = "; ")))),
      p(class = "text-muted small", paste0(
        "Published by EPA. Service last updated ", if (is.null(dv$edited)) "on an unknown date" else format_stamp(dv$edited),
        "; read ", format_stamp(dv$fetched), "."))
    )
  })

  output$dv_table <- renderDT({
    d <- dv_latest()
    datatable(
      d %>% transmute(Site = site, Standard = standard, `Design Value` = dv_shown, NAAQS = level, Result = result,
                      `% of NAAQS` = pct, Units = units, Period = period, County = county, AQS_ID = dash_id(site_id), Reference = cite),
      rownames = FALSE, extensions = 'Buttons', class = 'display compact nowrap',
      options = list(pageLength = 25, scrollX = TRUE, dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'))
    ) %>% result_colors("Result", good = "At or below NAAQS", bad = "Above NAAQS", unsure = "Not valid")
  }, server = FALSE)

  # Trend controls: keep the visitor's choice when it still exists
  observe({
    d <- tryCatch(dv_history(), error = function(e) NULL)
    req(d)
    stds <- intersect(NAAQS$standard, d$standard)
    std <- if (isTRUE(isolate(input$dv_standard) %in% stds)) isolate(input$dv_standard) else stds[1]
    updateSelectInput(session, "dv_standard", choices = stds, selected = std)
  })
  observe({
    d <- tryCatch(dv_history(), error = function(e) NULL)
    req(d, input$dv_standard)
    d <- d %>% filter(standard == input$dv_standard) %>% arrange(desc(year), desc(dv)) %>% distinct(site_id, .keep_all = TRUE)
    ids <- setNames(d$site_id, paste0(ifelse(is.na(d$site), "Site", d$site), " (", dash_id(d$site_id), ")"))
    pick <- if (isTRUE(isolate(input$dv_site) %in% ids)) isolate(input$dv_site) else ids[1]
    updateSelectInput(session, "dv_site", choices = ids, selected = unname(pick))
  })

  output$dv_trend <- renderPlotly({
    req(input$dv_standard, input$dv_site)
    std <- NAAQS[NAAQS$standard == input$dv_standard, ]
    req(nrow(std) == 1)
    d <- dv_history() %>% filter(standard == std$standard) %>%
      mutate(dv = round_up(dv, std$shown),
             tip = paste0("<b>", htmlEscape(ifelse(is.na(site), site_id, site)), "</b><br>",
                          if (std$years > 1) paste0(year - std$years + 1, "-"), year, ": ", format(dv, trim = TRUE, drop0trailing = TRUE),
                          " ", std$units, ifelse(valid, "", "<br>Not valid (incomplete data)")))
    req(input$dv_site %in% d$site_id)
    # A gap in the years breaks the line instead of being drawn across
    d <- d %>% tidyr::complete(year = seq(min(year), max(year)), site_id) %>% arrange(site_id, year)
    one  <- d %>% filter(site_id == input$dv_site)
    rest <- d %>% filter(site_id != input$dv_site)
    name <- na.omit(one$site)[1]
    span <- range(d$year)
    fig <- plot_ly()
    if (nrow(rest) > 0) fig <- fig %>%
      add_trace(data = group_by(rest, site_id), x = ~year, y = ~dv, type = "scatter", mode = "lines+markers",
                line = list(color = "#c3c9cf", width = 1.5), marker = list(color = "#c3c9cf", size = 5),
                text = ~tip, hoverinfo = "text", name = "Other sites", connectgaps = FALSE)
    fig %>%
      add_trace(data = one, x = ~year, y = ~dv, type = "scatter", mode = "lines+markers",
                line = list(color = "#1f6fb2", width = 2.5),
                marker = list(color = ifelse(one$valid %in% FALSE, "#ffffff", "#1f6fb2"), size = 9,
                              line = list(color = "#1f6fb2", width = 2)),
                text = ~tip, hoverinfo = "text", name = if (is.na(name)) dash_id(input$dv_site) else htmlEscape(name), connectgaps = FALSE) %>%
      add_trace(x = span + c(-0.3, 0.3), y = rep(std$level, 2), type = "scatter", mode = "lines", inherit = FALSE,
                line = list(color = "#444444", width = 1.5, dash = "dash"), hoverinfo = "text",
                text = paste0("Current NAAQS: ", std$level, " ", std$units), name = paste0("Current NAAQS (", std$level, ")")) %>%
      layout(xaxis = list(title = "Last year of the design value period", dtick = 1, showgrid = FALSE),
             yaxis = list(title = std$units, rangemode = "tozero", gridcolor = "#eceff1"),
             legend = list(orientation = "h", x = 0, y = 1.12), hovermode = "closest", margin = list(t = 30)) %>%
      config(displayModeBar = FALSE)
  })

  # Appendix D minimums
  minimums <- reactive({
    dv <- data_store$dv
    metro <- data_store$metro
    shiny::validate(need(!is.null(dv) && !is.null(metro) && !is.null(data_store$raw),
                         "Loading Census metropolitan areas, design values and neighboring states' monitors (up to a few minutes the first time)..."))
    shiny::validate(need(!is.null(metro$metros), "The Census metropolitan area file could not be read. Come back to this tab in 10 minutes to try again."))
    # Without design values every "85% of the NAAQS" test would quietly come out low
    shiny::validate(need(is.null(dv$failed), "EPA's design value service did not answer, and the minimums depend on it. Try again later."))
    shiny::validate(need(nrow(metro$metros) > 0, "Census lists no metropolitan statistical area in this state, so Tables D-2, D-4 and D-5 set no minimum."))
    cols <- c("state_code", "county_code", "site_number", "parameter_code", "monitor_type", "networks", "local_site_name")
    monitors <- bind_rows(data_store$raw %>% as_tibble() %>% filter(is.na(close_date)) %>% select(all_of(cols)),
                          if (!is.null(metro$monitors) && nrow(metro$monitors) > 0) metro$monitors %>% as_tibble() %>% select(all_of(cols)))
    all_dv <- compare_dv(bind_rows(dv$data, metro$dv))
    if (is.null(all_dv)) all_dv <- compare_dv(data.frame(standard = "Ozone 8-hour", site_id = "none", site = "", county = "", cbsa = "", year = 0, dv = 0, valid = FALSE))
    minimum_monitors(metro$metros, metro$counties, monitors, all_dv, metro$state)
  })
  output$min_summary <- renderUI({
    d <- minimums()
    metro <- data_store$metro
    low <- d %>% filter(result == "Below table minimum")
    tagList(
      if (length(metro$failed) > 0) p(class = "text-danger", HTML(
        "<b>&#9888; Incomplete:</b> AQS or EPA did not answer for part of a neighboring state, so areas that cross the state line may be undercounted. Come back to this tab in 10 minutes to try again.")),
      if (nrow(low) == 0) p(class = "text-success", HTML("<b>&#10003;</b> Every metropolitan area here has at least the table minimum for the pollutants checked."))
      else p(class = "text-danger", HTML(paste0("<b>&#9888; ", nrow(low), " count(s) below the table minimum:</b> ",
        paste(htmlEscape(paste0(low$area, " ", low$need, " (", low$counted, " of ", sub(" .*", "", low$required), ")")), collapse = "; "),
        ". Check for an EPA-approved deviation or an agreement with a neighboring agency before treating this as a gap."))),
      p(class = "text-muted small", paste0("Census ", metro$vintage, " population estimates and county lists; open SLAMS sites in AQS; EPA design values.",
                                           if (!is.null(metro$fetched)) paste0(" Neighboring states read ", format_stamp(metro$fetched), ".")))
    )
  })
  output$min_table <- renderDT({
    datatable(
      minimums() %>% transmute(`Metropolitan Area` = area, Pollutant = need, Required = required, `SLAMS Sites` = counted,
                               Result = result, `In This State` = in_state, Population = pop, `Sites Counted` = sites, `Other Open Sites` = not_counted, Basis = basis, Reference = cite),
      rownames = FALSE, extensions = 'Buttons', class = 'display compact',
      options = list(pageLength = 25, scrollX = TRUE, dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'))
    ) %>% formatRound("Population", digits = 0) %>%
      result_colors("Result", good = c("Meets minimum", "Meets low range"), bad = "Below table minimum")
  }, server = FALSE)

  # Completeness (saved by the audit)
  completeness_view <- reactive({
    d <- data_store$completeness
    shiny::validate(need(!is.null(d), "No completeness data for this state yet. Click 'Audit AQS Data Reporting' in the sidebar; the audit fills this in."))
    names_of <- data_store$raw %>% as_tibble() %>%
      transmute(county_code, site_number, parameter_code, poc = as.character(poc), local_site_name, county_name,
                pollutant_type, monitor_type, open_date, close_date) %>%
      distinct(county_code, site_number, parameter_code, poc, .keep_all = TRUE)
    yr <- attr(d, "year")
    out <- d %>% left_join(names_of, by = c("county_code", "site_number", "parameter_code", "poc")) %>%
      mutate(site_id = paste0(data_store$raw_state, county_code, site_number),
             note = case_when(year(open_date) == yr ~ paste("Opened", open_date),
                              year(close_date) == yr ~ paste("Closed", close_date), TRUE ~ ""))
    ids <- sites_in_view()
    if (!is.null(ids)) out <- out %>% filter(site_id %in% ids)
    shiny::validate(need(nrow(out) > 0, "No monitors for the selected county, CBSA or agency."))
    out %>% arrange(match(result, c("Below 75%", "Incomplete per AQS", "Not reported", "Complete")), observation_percent)
  })
  output$complete_summary <- renderUI({
    d <- completeness_view()
    full <- data_store$completeness
    short <- sum(d$result != "Complete")
    changed <- sum(grepl("data changed", d$certification_indicator))
    waiting <- sum(grepl("Requested|Uncertified", d$certification_indicator))
    tagList(
      p(class = if (short == 0) "text-success" else if (any(d$result == "Below 75%")) "text-danger", HTML(paste0(
        "<b>", sum(d$result == "Complete"), " of ", nrow(d), " monitors</b> were complete in ", attr(full, "year"), "."))),
      if (changed + waiting > 0) p(HTML(paste0("<b>Certification:</b> ",
        paste(c(if (waiting > 0) paste(waiting, "not yet concurred, denied or uncertified"),
                if (changed > 0) paste(changed, "certified but changed since")), collapse = "; "), "."))),
      p(class = "text-muted small", paste0("AQS annual summaries read ", format_stamp(attr(full, "run")), "."))
    )
  })
  output$complete_table <- renderDT({
    datatable(
      completeness_view() %>%
        transmute(Site = local_site_name, Pollutant = pollutant_type, POC = poc, `Data %` = observation_percent,
                  Result = result, `Valid Days` = valid_day_count, `Required Days` = required_day_count,
                  Certification = certification_indicator, Note = note, Parameter = parameter_code, Type = monitor_type,
                  County = county_name, AQS_ID = dash_id(site_id)),
      rownames = FALSE, extensions = 'Buttons', class = 'display compact nowrap',
      options = list(pageLength = 25, scrollX = TRUE, dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'))
    ) %>% result_colors("Result", good = "Complete", bad = "Below 75%", unsure = c("Incomplete per AQS", "Not reported"))
  }, server = FALSE)

  # Data Table
  # server = FALSE so the copy/csv/excel/pdf buttons export ALL filtered rows,
  # not just the visible page
  output$table <- renderDT({
    hist <- processed_history()
    shiny::validate(need(nrow(hist) > 0, "No data available"))

    # Wrap in datatable() to use formatStyle extension correctly
    datatable(
      hist %>%
        mutate(AQS_ID = paste0(state_code, "-", county_code, "-", site_number)) %>%
        select(AQS_ID, local_site_name, county_name, Status, naaqs_primary, monitor_type, objectives,
               measurement_scale, Years_Active, Active_Pollutants, Past_Pollutants, elevation, address, poc) %>%
        rename(`NAAQS Primary` = naaqs_primary, Objectives = objectives,
               Elevation = elevation, Address = address, POC = poc, `Current Pollutants` = Active_Pollutants, `Past Pollutants` = Past_Pollutants),
      rownames = FALSE,
      extensions = 'Buttons',
      escape = -c(10, 11), # Pollutant columns carry <br> markup; escape all other AQS strings
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel', 'pdf')
      )
    ) %>%
      formatStyle(
        'Status',
        backgroundColor = styleEqual(c("Active", "Closed"), c('#d4efdf', '#f9ebea')),
        color = styleEqual(c("Active", "Closed"), c('#145a32', '#78281f')),
        fontWeight = 'bold'
      )
  }, server = FALSE)
  
}

# 4. RUN APP
# ------------------------------------------------------------------------------
shinyApp(ui, server)
