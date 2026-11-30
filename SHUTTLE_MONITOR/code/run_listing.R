## run_listing.R -- weekly Shuttle listing monitor (one live listing per run)
##
## Run from the REPO ROOT (the project's .Rprofile activates renv):
##   Rscript SHUTTLE_MONITOR/code/run_listing.R
## Scheduled by launchd via SHUTTLE_MONITOR/code/run_listing.sh.
##
## Listing only: no data downloads. Writes only inside SHUTTLE_MONITOR/
## (listings/ and logs/), never to data/snapshots/, never changes .env or the
## pipeline config, never runs git.
##
## Every run appends one line to logs/run_log.txt. On any failure it appends
## a FAILED line and writes logs/LAST_RUN_FAILED with the reason; a successful
## run removes LAST_RUN_FAILED (the run log keeps the history).

run_started <- Sys.time()
stamp <- function(t = Sys.time()) format(t, "%Y-%m-%dT%H:%M:%S%z")
log_dir <- file.path("SHUTTLE_MONITOR", "logs")
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
run_log <- file.path(log_dir, "run_log.txt")
fail_flag <- file.path(log_dir, "LAST_RUN_FAILED")
shuttle_version <- NA_character_

record_failure <- function(reason) {
  reason <- gsub("[\r\n]+", " ", reason)
  line <- paste0(stamp(run_started), " FAILED shuttle=", shuttle_version, " reason=", reason)
  try(cat(line, "\n", sep = "", file = run_log, append = TRUE), silent = TRUE)
  try(writeLines(c(paste0("time: ", stamp(run_started)), paste0("reason: ", reason),
                   "See SHUTTLE_MONITOR/logs/run_log.txt and launchd_stderr.log."), fail_flag), silent = TRUE)
  message(line)
}

result <- tryCatch({
  if (!file.exists("SHUTTLE_MONITOR/code/00_config.R")) {
    stop("not running from the repository root (working directory: ", getwd(), ")")
  }
  source("SHUTTLE_MONITOR/code/00_config.R")

  ## .env the way the pipeline loads it; nothing from it is printed.
  if (file.exists(".env")) {
    suppressPackageStartupMessages(library(dotenv))
    dotenv::load_dot_env()
  }
  source("R/pipeline_config.R")
  check_pipeline_config()
  suppressPackageStartupMessages(library(fluxnet))

  ## ---- Installed Shuttle version (same lookup as check_pipeline_config) ----
  shuttle_version <- tryCatch({
    exe <- fluxnet::flux_install_shuttle()
    raw <- system2(exe, "--version", stdout = TRUE, stderr = FALSE)
    trimws(sub("^.*\\s+", "", raw[1]))
  }, error = function(e) NA_character_)
  if (is.na(shuttle_version) || !nzchar(shuttle_version)) stop("could not determine the installed fluxnet-shuttle version")

  expected <- Sys.getenv("FLUXNET_SHUTTLE_VERSION", unset = "")
  if (nzchar(expected) && !identical(shuttle_version, expected)) {
    stop("installed fluxnet-shuttle version ", shuttle_version, " differs from FLUXNET_SHUTTLE_VERSION ", expected)
  }
  if (file.exists(SM_VERSION_FILE)) {
    accepted <- trimws(readLines(SM_VERSION_FILE, warn = FALSE)[1])
    if (!identical(shuttle_version, accepted)) {
      stop("fluxnet-shuttle version changed from ", accepted, " (last accepted) to ", shuttle_version,
           "; review, then update ", SM_VERSION_FILE, " to accept it")
    }
  }

  ## ---- One live listing, fresh: a private, empty cache directory so a
  ## listing cached by another call (flux_listall() keeps them for a day)
  ## is never reused, and the user's shared cache is never touched.
  cache_dir <- file.path(tempdir(), "shuttle_monitor_cache")
  dir.create(cache_dir, showWarnings = FALSE)
  shuttle_log <- file.path(SM_LOGS, paste0("shuttle_listall_", format(run_started, "%Y%m%dT%H%M%S"), ".log"))
  live <- fluxnet::flux_listall(cache_dir = cache_dir, cache_age = as.difftime(0, units = "secs"),
                                log_file = fs::path_abs(shuttle_log))
  live <- as.data.frame(live)
  if (nrow(live) == 0) stop("flux_listall() returned no rows")

  ## ---- Hub-drop guard (scripts/01_download.R), plus empty-hub check -----
  missing_hubs <- setdiff(SM_EXPECTED_HUBS, unique(live$data_hub))
  if (length(missing_hubs) > 0) stop("hub(s) missing from the live listing: ", paste(missing_hubs, collapse = ", "))
  if (file.exists(shuttle_log)) {
    err_lines <- grep("[1-9][0-9]* errors?", readLines(shuttle_log, warn = FALSE), value = TRUE)
    err_lines <- grep("get_all_sites", err_lines, value = TRUE)
    if (length(err_lines) > 0) stop("Shuttle log reports hub fetch errors: ", utils::tail(err_lines, 1))
  }

  ## ---- Save the listing (gitignored folder) -------------------------------
  ts <- format(run_started, "%Y%m%dT%H%M%S")
  out <- sm_assert_writable(file.path(SM_LISTINGS, paste0("fluxnet_shuttle_snapshot_", ts, ".csv")))
  readr::write_csv(live, out)
  if (!file.exists(out) || file.size(out) == 0) stop("listing file was not written: ", out)

  ## ---- Compare with the previous listing ----------------------------------
  prior_monitor <- setdiff(sort(Sys.glob(file.path(SM_LISTINGS, "fluxnet_shuttle_snapshot_*.csv"))), out)
  prev_path <- if (length(prior_monitor)) utils::tail(prior_monitor, 1) else {
    hist <- sort(unlist(lapply(SM_HISTORY_GLOBS, Sys.glob)))      # read-only fallback
    hist[order(listing_time(hist))][length(hist)]
  }
  if (length(prev_path) == 0 || is.na(prev_path)) stop("no previous listing found to compare with")
  new <- read_listing(out)
  old <- read_listing(prev_path)
  ev <- compare_listings(old, new, listing_time(prev_path), listing_time(out))
  if (nrow(ev)) {
    ev <- ev |> dplyr::mutate(run_time = stamp(run_started), shuttle_version = shuttle_version,
                              previous_file = prev_path, .before = 1)
    readr::write_csv(ev, SM_EVENTS_LOG, append = file.exists(SM_EVENTS_LOG))
  }

  if (!file.exists(SM_VERSION_FILE)) writeLines(shuttle_version, SM_VERSION_FILE)

  hubs <- table(new$data_hub)
  line <- paste0(stamp(run_started), " OK shuttle=", shuttle_version, " sites=", nrow(new), " ",
                 paste0(names(hubs), "=", as.integer(hubs), collapse = " "),
                 " changes=", nrow(ev), " sites_changed=", dplyr::n_distinct(ev$site_id),
                 " listing=", basename(out), " previous=", basename(prev_path))
  cat(line, "\n", sep = "", file = run_log, append = TRUE)
  if (file.exists(fail_flag)) file.remove(fail_flag)
  message(line)
  "ok"
}, error = function(e) {
  record_failure(conditionMessage(e))
  "failed"
})

quit(status = if (identical(result, "ok")) 0L else 1L, save = "no")
