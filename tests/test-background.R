# ==============================================================================
# Tests the background downloads in app.R with REAL helper processes (the server
# tests run everything in one process). No network, FAKE credentials only.
#
#   R_ENVIRON_USER=/dev/null Rscript --vanilla tests/test-background.R [app_dir]
# ==============================================================================
suppressPackageStartupMessages(library(shiny))
args <- commandArgs(trailingOnly = TRUE)
app_src <- normalizePath(if (length(args) > 0) args[1] else ".")
dir <- tempfile("amh-bg-"); dir.create(file.path(dir, "cache"), recursive = TRUE)
file.copy(file.path(app_src, "app.R"), dir); setwd(dir)
FAKE_KEY <- "FAKEkey9x2"
Sys.unsetenv("AMH_SYNC"); Sys.setenv(AQS_EMAIL = "fake.tester@example.com", AQS_KEY = FAKE_KEY)

LOG <- character(0)
E <- new.env(parent = globalenv())
withCallingHandlers(sys.source("app.R", envir = E),
                    message = function(m) { LOG <<- c(LOG, conditionMessage(m)); invokeRestart("muffleMessage") })
fails <- 0
check <- function(id, ok, note = "") {
  if (!isTRUE(ok)) fails <<- fails + 1
  cat(sprintf("%s  %-62s %s\n", if (isTRUE(ok)) "PASS" else "FAIL", id, note))
}
wait_for <- function(test, secs = 25) {
  end <- Sys.time() + secs
  while (!test() && Sys.time() < end) later::run_now(0.05)
  test()
}
visitor <- function(closed = FALSE) list(isClosed = function() closed)

check("helpers start with the app", setequal(ls(E$WORKERS), c("web", "aqs")))

# 1. A slow download neither blocks the app nor runs twice for two visitors
slow <- function(x) { Sys.sleep(3); list(value = x, pid = Sys.getpid()) }
got <- list(); n_finish <- 0
finish <- function(r) { n_finish <<- n_finish + 1; r }
t <- system.time({
  E$with_job("slow", "web", slow, list(x = 7), finish, function(r) got$a <<- r, visitor())
  E$with_job("slow", "web", slow, list(x = 7), finish, function(r) got$b <<- r, visitor())
  E$with_job("slow", "web", slow, list(x = 7), finish, function(r) got$gone <<- r, visitor(closed = TRUE))
})[[3]]
check("a 3-second download returns control at once", t < 1.5 && length(got) == 0, sprintf("%.2f s", t))
wait_for(function() length(got) >= 2)
check("both visitors get it, from another process", identical(got$a$value, 7) && identical(got$b$value, 7) && got$a$pid != Sys.getpid())
check("downloaded and saved once", n_finish == 1, paste(n_finish, "time(s)"))
check("a visitor who left is skipped", is.null(got$gone))
check("the finished download is forgotten, so it can run again", !E$job_running("slow"))

# 2. A failure gives NULL and says nothing about the error
bad <- function() stop("https://aqs.epa.gov/data/api/x?email=fake.tester@example.com&key=FAKEkey9x2")
res <- "waiting"
withCallingHandlers({
  E$with_job("bad", "web", bad, list(), identity, function(r) res <<- r, visitor())
  wait_for(function() is.null(res))
}, message = function(m) { LOG <<- c(LOG, conditionMessage(m)); invokeRestart("muffleMessage") })
check("a failed download arrives as NULL", is.null(res))
check("its error text (with the key) is not logged", any(grepl("bad did not finish", LOG)) && !any(grepl(FAKE_KEY, LOG)))

# 3. The AQS helper has the credentials, and a real download function runs there
#    on its own (nothing in app.R leaks into it)
probe <- function() list(ready = identical(getOption("aqs_key"), Sys.getenv("AQS_KEY")) && nzchar(Sys.getenv("AQS_KEY")),
                         aqs = "package:RAQSAPI" %in% search(), objects = exists("pollutants_default"))
E$with_job("probe", "aqs", probe, list(), identity, function(r) got$probe <<- r, visitor())
stub_dv <- function(state_codes, specs, service) list(data = data.frame(s = state_codes))
stub_csv <- function(url) data.frame(CBSA = c(1, 1), STCOU = c(NA, 28049), NAME = c("Jackson, MS", "Hinds"),
  LSAD = c("Metropolitan Statistical Area", "County or equivalent"), POPESTIMATE2025 = c(6e5, 2e5))
E$with_job("metro", "aqs", E$download_metro_inputs,
           list(state_code = "28", vintages = 2025, specs = E$NAAQS, service = "", read_csv = stub_csv, fetch_dv = stub_dv),
           identity, function(r) got$metro <<- r, visitor())
wait_for(function() !is.null(got$probe) && !is.null(got$metro))
check("AQS helper is signed in and separate", isTRUE(got$probe$ready) && isTRUE(got$probe$aqs) && !got$probe$objects)
check("a download function runs in the helper", identical(got$metro$metros$name, "Jackson, MS") && length(got$metro$failed) == 0)

# 4. A helper that dies is replaced
E$with_job("die", "web", function() quit(save = "no"), list(), identity, function(r) got$died <<- TRUE, visitor())
wait_for(function() isTRUE(got$died))
E$WORKERS$web <- Sys.time() - 120
E$with_job("after", "web", function() 42, list(), identity, function(r) got$after <<- r, visitor())
wait_for(function() !is.null(got$after))
check("a dead helper is replaced on the next download", identical(got$after, 42))

# 5. If helpers cannot start at all, the download still happens, in the app
E$start_worker <- function(profile) stop("no processes allowed")
quietly_got <- NULL
suppressMessages(E$with_job("inline", "web", function() Sys.getpid(), list(), identity, function(r) quietly_got <<- r, visitor()))
check("no helper available: downloads in the app instead", identical(quietly_got, Sys.getpid()))

for (p in ls(E$WORKERS)) mirai::daemons(0, .compute = p)
cat(sprintf("\n%d failed\n", fails))
quit(status = fails, save = "no")
