#!/usr/bin/env Rscript
# scripts/update.R: change-gated r2u-downloads producer.
#
# Every run: pull the prior manifest, diff the source repo's per-file blob SHAs,
# and either heartbeat (no change -> bump last_checked) or rebuild the affected
# year shards from source, reassemble the rolling-window recent + summary shards,
# and rewrite the manifest. This script only writes into out/; the workflow
# uploads. The orchestration core, run_update(io, out_dir), takes an injectable
# `io` so it can be unit-tested offline against fixtures.

options(timeout = 600)

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(jsonlite)
})

# Resolve this file's directory whether invoked via Rscript or source(), then
# load the pure helpers (skipped if already sourced, e.g. by the test harness).
.this_file <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    of <- sys.frame(i)$ofile
    if (!is.null(of) && nzchar(of)) return(normalizePath(of))
  }
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", grep("^--file=", a, value = TRUE))
  if (length(f) == 1L && nzchar(f)) return(normalizePath(f))
  NA_character_
}
.script_dir <- {
  tf <- .this_file()
  if (!is.na(tf)) dirname(tf) else "scripts"
}
if (!exists("clean_aggregate_sql", mode = "function")) {
  source(file.path(.script_dir, "helpers.R"))
}
if (!exists("read_dictionary", mode = "function")) {
  source(file.path(.script_dir, "dictionary.R"))
}

SOURCE_REPO   <- "eddelbuettel/r2u-logs"
PUBLISH_REPO  <- "r-observatory/r2u-downloads"
CRAN_ARCHIVE_REPO <- "r-observatory/cran-archive"
CRAN_ARCHIVE_DB   <- "cran-archive.db"
BIOC_META_REPO    <- "r-observatory/bioconductor-metadata"
BIOC_META_DB      <- "bioconductor-metadata.db"
CRAN_NAMES_FLOOR  <- 15000L
BIOC_NAMES_FLOOR  <- 1500L
RECENT_WINDOW <- 400L
# What each published table and column means.
DICTIONARY_CSV <- file.path(.script_dir, "..", "dictionary.csv")
SUMMARY_COLS  <- c("package", "name_display", "repo",
                   "total_30d", "total_90d", "total_365d",
                   "rank_30d", "rank_90d", "rank_365d",
                   "avg_daily_30d", "trend", "identity_state")

iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---------------------------------------------------------------------------
# Working-store + aggregation helpers (impure: DuckDB / SQLite IO)
# ---------------------------------------------------------------------------

init_daily <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS r2u_downloads_daily
    (package TEXT, date TEXT, repo TEXT, dist TEXT, arch TEXT, count INTEGER)")
}

load_rows <- function(con, rows) {
  if (nrow(rows) == 0) return(invisible())
  DBI::dbWriteTable(con, "r2u_downloads_daily",
    rows[c("package", "date", "repo", "dist", "arch", "count")], append = TRUE)
}

load_shard <- function(con, path) {
  sc <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(sc), add = TRUE)
  rows <- DBI::dbGetQuery(sc,
    "SELECT package, date, repo, dist, arch, count FROM r2u_downloads_daily")
  load_rows(con, rows)
}

# Run the cleaning/aggregation query over local .csv.zst files via DuckDB.
# Returns a data.frame(package,date,repo,dist,arch,count) with attr "source_rows".
aggregate_files <- function(local_files) {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  df <- DBI::dbGetQuery(con, clean_aggregate_sql(local_files))
  flist <- paste(sprintf("'%s'", local_files), collapse = ", ")
  raw <- DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(*) AS n FROM read_csv([%s], header=true, all_varchar=true, union_by_name=true)",
    flist))$n
  attr(df, "source_rows") <- as.integer(raw)
  df
}

coverage <- function(rows) {
  if (nrow(rows) == 0) return(list(rows = 0L, date_min = NA, date_max = NA))
  list(rows = nrow(rows), date_min = min(rows$date), date_max = max(rows$date))
}

prev_shard_max_date <- function(prev_shards) {
  dmax <- unlist(lapply(prev_shards, function(s) s$date_max), use.names = FALSE)
  dmax <- dmax[!is.na(dmax) & nzchar(dmax)]
  if (length(dmax) == 0) return(as.Date(NA))
  max(as.Date(dmax))
}

# Embed the summary table inside r2u-recent.db (so it is a self-contained shard).
embed_summary <- function(recent_path, summary_df) {
  con <- DBI::dbConnect(RSQLite::SQLite(), recent_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "DROP TABLE IF EXISTS r2u_downloads_summary")
  DBI::dbExecute(con, "CREATE TABLE r2u_downloads_summary (
    package TEXT PRIMARY KEY, name_display TEXT, repo TEXT,
    total_30d INTEGER, total_90d INTEGER, total_365d INTEGER,
    rank_30d INTEGER, rank_90d INTEGER, rank_365d INTEGER,
    avg_daily_30d REAL, trend REAL, identity_state TEXT)")
  if (nrow(summary_df) > 0) {
    DBI::dbWriteTable(con, "r2u_downloads_summary", summary_df, append = TRUE)
  }
}

# ---------------------------------------------------------------------------
# Orchestrator
# ---------------------------------------------------------------------------

#' Run one update cycle.
#'
#' @param io  list of IO functions:
#'   release_exists() -> logical (does the rolling `current` release exist?)
#'   release_download(pattern, dir) -> int status (0 = downloaded, non-zero = absent/failed)
#'   contents() -> named list path -> list(sha, size)  (current source files)
#'   head_sha() -> character(1)
#'   fetch_sources(paths, dir) -> named character (source path -> local file)
#'   identity_dbs() -> list(cran = path, bioc = path) (org identity ledger assets)
#'   now() -> POSIXct
#' @param out_dir directory to write shards + manifest into
#' @param reclassify_only when TRUE, republish the enriched summary from the
#'   already-published year shards with ZERO source-log fetch (see the branch
#'   below). Requires an existing release and a reachable identity ledger.
#' @param live_floor minimum acceptable size of the CRAN identity table before
#'   the ledger is trusted (else this run degrades honestly, see below)
#' @param bioc_floor minimum acceptable size of the Bioc identity table
#' @param dictionary the dictionary.csv written into the published files
#' @return list(changed_shards, manifest)
run_update <- function(io, out_dir, force_full = FALSE, reclassify_only = FALSE,
                        live_floor = CRAN_NAMES_FLOOR, bioc_floor = BIOC_NAMES_FLOOR,
                        dictionary = DICTIONARY_CSV) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  manifest_path <- file.path(out_dir, "manifest.json")

  # RECLASSIFY-ONLY: republish the enriched summary (canonical name_display +
  # identity_state from the org identity ledger) from the ALREADY-PUBLISHED year
  # shards, with zero source-log fetch. Used when the identity conversion changed
  # the summary FORMAT but the underlying source data is unchanged, so a normal
  # run would only heartbeat and never publish the new format. It never touches
  # io$contents/head_sha/fetch_sources, rewrites no year shard (their raw daily
  # data is unchanged), and -- unlike a normal run -- ABORTS rather than degrades
  # if the ledger is unreachable, since (re)applying the ledger is the whole
  # point. This branch returns before any normal-path source diffing runs, so the
  # normal + force_full paths below are behaviorally unchanged.
  if (isTRUE(reclassify_only)) {
    if (!io$release_exists())
      stop("reclassify-only needs an existing release")
    st <- io$release_download("manifest.json", out_dir)
    if (!identical(st, 0L) || !file.exists(manifest_path)) {
      stop("release 'current' exists but manifest.json could not be downloaded; ",
           "aborting so the prior state stays authoritative")
    }
    prev        <- jsonlite::fromJSON(manifest_path, simplifyVector = FALSE)
    prev_shards <- prev$shards %||% list()
    now         <- io$now()

    # There is no source fetch to set the anchor, so derive the window from the
    # prior manifest's latest data date (falling back to now's year on a manifest
    # with no shard coverage), then read the TRUE anchor back from the loaded data.
    prov_anchor <- prev_shard_max_date(prev_shards)
    if (is.na(prov_anchor)) prov_anchor <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))
    wy <- window_years(prov_anchor, RECENT_WINDOW)

    con_work <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con_work), add = TRUE)
    init_daily(con_work)
    for (w in wy) {
      shard <- sprintf("r2u-%04d.db", w)
      st <- io$release_download(shard, out_dir)
      sp <- file.path(out_dir, shard)
      if (file.exists(sp)) {
        load_shard(con_work, sp)
      } else if (!is.null(prev_shards[[shard]])) {
        # Prior state says this window-year shard exists, so a missing file is a
        # failed download, not a genuinely-absent shard: abort rather than rebuild
        # the summary over a truncated window.
        stop("reclassify-only: window-year shard ", shard, " is expected on the ",
             "release (status ", st, ") but could not be downloaded; aborting")
      }
      # else: genuinely absent (a year with no published shard) -> skip
    }

    anchor <- as.Date(DBI::dbGetQuery(con_work,
      "SELECT MAX(date) AS m FROM r2u_downloads_daily")$m)
    if (is.na(anchor))
      stop("reclassify-only: no existing shard data to rebuild the summary")

    summary_df <- DBI::dbGetQuery(con_work, summary_sql(format(anchor)))

    # ABORT (never degrade) on a missing/failed ledger: applying it is the whole
    # point of this run, so republishing token name_display + NA identity_state
    # would defeat the purpose and clobber the good summary with a worse one.
    maps <- tryCatch({
      dbs <- io$identity_dbs()
      m   <- build_identity_maps(dbs$cran, dbs$bioc)
      if (!robservatory::check_size(m$n_cran, floor = live_floor) ||
          !robservatory::check_size(m$n_bioc, floor = bioc_floor)) {
        stop("identity size gate failed (cran=", m$n_cran, ", bioc=", m$n_bioc, ")")
      }
      m
    }, error = function(e)
      stop("reclassify-only requires the identity ledger; aborting rather than ",
           "republish degraded identity (", conditionMessage(e), ")"))

    s          <- apply_name_display(summary_df, maps$name_map)
    summary_df <- apply_identity_state(s, maps$state_map)
    summary_df <- summary_df[SUMMARY_COLS]

    recent_rows <- extract_recent_rows(con_work, anchor, RECENT_WINDOW)
    recent_path <- file.path(out_dir, "r2u-recent.db")
    export_shard(recent_path, recent_rows)
    summary_out <- file.path(out_dir, "r2u-summary.db")
    export_summary_shard(summary_out, summary_df)
    embed_summary(recent_path, summary_df)

    # FORCE exactly the recent + summary shards: no year shard is rewritten,
    # since the raw daily history was never re-fetched.
    changed_shards <- c("r2u-recent.db", "r2u-summary.db")
    shard_updates  <- list("r2u-recent.db" = coverage(recent_rows))
    describe_files(file.path(out_dir, changed_shards), dictionary)

    # Integrity/completeness core over the finalized summary asset. The summary
    # is a full rebuild over the window shards loaded from the release, whose
    # 400-day span fully covers every 365-day summary window, so complete = TRUE.
    core <- summary_integrity_core(summary_out, complete = TRUE)

    out <- prev
    out$tag            <- sprintf("v%s", format(now, "%Y%m%d-%H%M%S", tz = "UTC"))
    out$generated_at   <- iso(now)
    out$last_checked   <- iso(now)
    out$last_changed   <- iso(now)
    out$changed_shards <- as.list(changed_shards)
    out$shards         <- merge_shard_coverage(prev_shards, shard_updates)
    out$summary        <- list(affected_years = list(), source_rows_read = 0L)
    write_manifest(manifest_path, out, core = core)
    write_release_notes(file.path(out_dir, "release_notes.md"), out)
    return(list(changed_shards = changed_shards, manifest = out))
  }

  # 1. Prior manifest (persistent state). Only treat a MISSING manifest as a
  #    cold start when the release genuinely does not exist yet; if the release
  #    exists but the download fails, abort rather than silently full-rebuilding.
  rel_exists <- io$release_exists()
  if (rel_exists) {
    st <- io$release_download("manifest.json", out_dir)
    if (!identical(st, 0L) || !file.exists(manifest_path)) {
      stop("release 'current' exists but manifest.json could not be downloaded; ",
           "aborting so the prior state stays authoritative")
    }
  }
  prev <- if (file.exists(manifest_path)) {
    jsonlite::fromJSON(manifest_path, simplifyVector = FALSE)
  } else {
    list()
  }
  prev_sources <- prev$source_files %||% list()
  prev_shards  <- prev$shards %||% list()

  # force_full: treat every current source file as changed (reuses the proven
  # cold-start path) without deleting the live release. prev_shards is kept so
  # coverage merge still works when all shards are rebuilt.
  if (isTRUE(force_full)) prev_sources <- list()

  # 2. Current upstream state.
  curr <- io$contents()
  head <- io$head_sha()
  now  <- io$now()

  # 3-4. What changed, and which years it touches.
  changed <- diff_source_state(prev_sources, curr)
  ay <- affected_years(changed)

  # 5. Heartbeat: nothing changed.
  if (length(ay) == 0) {
    out <- prev
    out$last_checked      <- iso(now)
    out$upstream_head_sha <- head
    out$source_files      <- curr
    out$summary           <- list(affected_years = list(), source_rows_read = 0L)
    # A changed description goes out in the summary, the one file the merge
    # reads. last_changed stays: it says when the counts changed.
    core <- describe_published("r2u-summary.db", out_dir, io$release_download, dictionary, prev)
    changed_shards     <- if (is.null(core)) character(0) else "r2u-summary.db"
    out$changed_shards <- as.list(changed_shards)
    write_manifest(manifest_path, out, core = core)
    write_release_notes(file.path(out_dir, "release_notes.md"), out)
    return(list(changed_shards = changed_shards, manifest = out))
  }

  curr_paths <- names(curr)
  src_dir <- file.path(out_dir, "_src")
  dir.create(src_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(src_dir, recursive = TRUE), add = TRUE)

  con_work <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con_work), add = TRUE)
  init_daily(con_work)

  changed_shards   <- character(0)
  shard_updates    <- list()
  source_rows_read <- 0L
  rebuilt_max      <- as.Date(character(0))

  # 6-7. Rebuild each affected year from source (filter rows to that year).
  for (yr in ay) {
    shard <- sprintf("r2u-%04d.db", yr)
    fpaths <- files_for_year(curr_paths, yr)

    # Year fully deleted upstream: publish an empty shard so the release no
    # longer serves stale rows for it.
    if (length(fpaths) == 0) {
      empty <- data.frame(package = character(0), date = character(0),
                          repo = character(0), dist = character(0),
                          arch = character(0), count = integer(0))
      export_shard(file.path(out_dir, shard), empty)
      changed_shards <- c(changed_shards, shard)
      shard_updates[[shard]] <- coverage(empty)
      next
    }

    local <- io$fetch_sources(fpaths, src_dir)
    agg <- aggregate_files(unname(local))
    source_rows_read <- source_rows_read + (attr(agg, "source_rows") %||% 0L)
    yr_rows <- agg[substr(agg$date, 1, 4) == sprintf("%04d", yr), , drop = FALSE]

    export_shard(file.path(out_dir, shard), yr_rows)
    changed_shards <- c(changed_shards, shard)
    shard_updates[[shard]] <- coverage(yr_rows)
    if (nrow(yr_rows) > 0) {
      rebuilt_max <- c(rebuilt_max, as.Date(max(yr_rows$date)))
      load_rows(con_work, yr_rows)
    }
  }

  # 7. Anchor = latest data date (from rebuilt rows or prior shard coverage).
  candidates <- c(rebuilt_max, prev_shard_max_date(prev_shards))
  candidates <- candidates[!is.na(candidates)]
  anchor <- if (length(candidates) > 0) max(candidates) else as.Date(NA)

  # 8-9. Rebuild recent + summary only when a window year actually changed.
  wy <- if (!is.na(anchor)) window_years(anchor, RECENT_WINDOW) else integer(0)
  if (!is.na(anchor) && length(intersect(ay, wy)) > 0) {
    for (w in setdiff(wy, ay)) {
      shard <- sprintf("r2u-%04d.db", w)
      st <- io$release_download(shard, out_dir)
      sp <- file.path(out_dir, shard)
      if (file.exists(sp)) {
        load_shard(con_work, sp)
      } else if (!is.null(prev_shards[[shard]])) {
        # The prior manifest says this shard exists, so a missing file here is a
        # failed download, not a genuinely-absent shard. Abort: otherwise we
        # would publish a recent.db/summary.db missing a whole window-year and
        # clobber the correct assets.
        stop("window-year shard ", shard, " is expected on the release ",
             "(status ", st, ") but could not be downloaded; aborting")
      }
      # else: genuinely absent (e.g. a year with no data on a fresh release) -> skip
    }

    recent_rows <- extract_recent_rows(con_work, anchor, RECENT_WINDOW)
    recent_path <- file.path(out_dir, "r2u-recent.db")
    export_shard(recent_path, recent_rows)

    summary_df <- DBI::dbGetQuery(con_work, summary_sql(format(anchor)))

    # Enrich from the org identity ledger (size-gated release asset). ENRICH
    # ONLY: never drops a row. On a download error or a failed size gate,
    # degrade honestly for this run rather than fabricate a state -- r2u only
    # downloads year shards (no cheap prior summary to fall back to), and the
    # ledger is highly-available + republished every run, so a transient
    # outage self-heals next cycle.
    enriched <- tryCatch({
      dbs  <- io$identity_dbs()
      maps <- build_identity_maps(dbs$cran, dbs$bioc)
      if (!robservatory::check_size(maps$n_cran, floor = live_floor) ||
          !robservatory::check_size(maps$n_bioc, floor = bioc_floor)) {
        stop("identity size gate failed (cran=", maps$n_cran, ", bioc=", maps$n_bioc, ")")
      }
      s <- apply_name_display(summary_df, maps$name_map)
      apply_identity_state(s, maps$state_map)
    }, error = function(e) {
      message("identity ledger unavailable (", conditionMessage(e),
              "); publishing this run with token name_display and NA identity_state")
      s <- apply_name_display(summary_df, stats::setNames(character(0), character(0)))  # empty map -> name_display = token
      s$identity_state <- NA_character_
      s
    })
    summary_df <- enriched
    summary_df <- summary_df[SUMMARY_COLS]   # existing select; identity_state now present
    export_summary_shard(file.path(out_dir, "r2u-summary.db"), summary_df)
    embed_summary(recent_path, summary_df)

    changed_shards <- c(changed_shards, "r2u-recent.db", "r2u-summary.db")
    shard_updates[["r2u-recent.db"]] <- coverage(recent_rows)
  }

  # What each table and column means, in every file rebuilt above. The files
  # this run leaves alone are not rewritten for it, but for the summary.
  describe_files(file.path(out_dir, changed_shards), dictionary)
  described <- if (!"r2u-summary.db" %in% changed_shards)
    describe_published("r2u-summary.db", out_dir, io$release_download, dictionary, prev)
  if (!is.null(described)) changed_shards <- c(changed_shards, "r2u-summary.db")

  # 10-11. Manifest (run report + persistent state).
  out <- list(
    tag               = sprintf("v%s", format(now, "%Y%m%d-%H%M%S", tz = "UTC")),
    generated_at      = iso(now),
    last_checked      = iso(now),
    last_changed      = iso(now),
    upstream_repo     = SOURCE_REPO,
    upstream_head_sha = head,
    source_files      = curr,
    changed_shards    = as.list(changed_shards),
    shards            = merge_shard_coverage(prev_shards, shard_updates),
    summary           = list(affected_years = as.list(ay),
                             source_rows_read = source_rows_read)
  )

  # Integrity/completeness core describing the published r2u-summary.db. When the
  # summary was rebuilt this run (a changed year fell inside the rolling window),
  # hash the freshly-finalized file on disk; when it was not, carry the prior core
  # forward so the manifest keeps describing the unchanged published asset instead
  # of dropping it (`out` is built fresh here, so it does not inherit prev's core).
  # complete = TRUE: the summary is a full rebuild whose 400-day working window
  # fully covers every 365-day summary window (see the reclassify branch note).
  summary_out <- file.path(out_dir, "r2u-summary.db")
  core <- if (!is.null(described)) {
    described
  } else if ("r2u-summary.db" %in% changed_shards && file.exists(summary_out)) {
    summary_integrity_core(summary_out, complete = TRUE)
  } else {
    prev_integrity_core(prev)
  }

  write_manifest(manifest_path, out, core = core)
  write_release_notes(file.path(out_dir, "release_notes.md"), out)
  list(changed_shards = changed_shards, manifest = out)
}

# ---------------------------------------------------------------------------
# Default (production) IO
# ---------------------------------------------------------------------------

with_retry <- function(expr, tries = 3L, wait = 3) {
  for (i in seq_len(tries)) {
    val <- tryCatch(force(expr), error = function(e) e)
    if (!inherits(val, "error")) return(val)
    if (i < tries) Sys.sleep(wait * i)
  }
  stop(val)
}

# Run gh and capture stdout, RAISING on a non-zero exit (system2(stdout=TRUE)
# otherwise only attaches a "status" attribute, so a bare call would never let
# with_retry see a failure). Use for the read calls that gate the whole run.
gh_capture <- function(args) {
  out <- suppressWarnings(system2("gh", args, stdout = TRUE, stderr = TRUE))
  st  <- attr(out, "status") %||% 0L
  if (!identical(as.integer(st), 0L)) {
    stop("gh ", paste(args[1:2], collapse = " "), " failed (status ", st, "): ",
         paste(utils::head(out, 5), collapse = " "))
  }
  out
}

# Build the lowercased-token -> canonical-name and -> identity-state maps from
# the org identity ledger. Replaces the former live available.packages()/VIEWS
# fetch: the ledger is append-only (covers archived packages the live index has
# dropped) and size-gated upstream. Returns the maps plus the table sizes so the
# caller can size-gate before trusting them.
build_identity_maps <- function(cran_db_path, bioc_db_path) {
  maps <- robservatory::load_identity(cran_db_path, bioc_db_path)
  lk   <- maps$lookup
  tokens <- ls(lk)
  canon <- character(length(tokens)); state <- character(length(tokens))
  for (i in seq_along(tokens)) {
    r <- get(tokens[i], envir = lk)
    canon[i] <- r$canonical_name
    state[i] <- r$identity_state
  }
  list(
    name_map  = stats::setNames(canon, tokens),
    state_map = stats::setNames(state, tokens),
    n_cran    = maps$n_cran,
    n_bioc    = maps$n_bioc)
}

# Whether the `current` release exists. A run that took a failed request for "no
# release" would start over and publish over the history. gh is no help there: it
# prints "release not found" also when only its first request failed. So the HTTP
# status decides: 200 is yes, and 404 is no unless gh knows the release as a
# draft. Anything else is asked again and then stops the run. `gh` takes the
# arguments and returns list(status, output).
gh_release_exists <- function(gh, repo = PUBLISH_REPO, tries = 3L, wait = 3) {
  for (i in seq_len(tries)) {
    r <- gh(c("api", "-i", sprintf("repos/%s/releases/tags/current", repo)))
    code <- regmatches(r$output, regexpr("(?<=^HTTP/\\d\\.\\d |^HTTP/\\d )\\d{3}", r$output, perl = TRUE))
    if (identical(code, "200")) return(TRUE)
    if (identical(code, "404")) {
      v <- gh(c("release", "view", "current", "--repo", repo))
      if (identical(v$status, 0L)) return(TRUE)
      if (any(grepl("release not found", v$output, fixed = TRUE))) return(FALSE)
    }
    if (i < tries) Sys.sleep(wait * i)
  }
  stop("could not tell whether the current release exists: gh exited ", r$status, ": ",
       paste(utils::tail(r$output, 2L), collapse = " "), call. = FALSE)
}

default_io <- function() {
  list(
    release_exists = function() gh_release_exists(function(args) {
      out <- suppressWarnings(system2("gh", args, stdout = TRUE, stderr = TRUE))
      list(status = as.integer(attr(out, "status") %||% 0L), output = as.character(out))
    }),
    release_download = function(pattern, dir) {
      # Retry transient failures; a genuinely-absent asset stays non-zero and the
      # caller decides whether that is acceptable (cold release) or fatal.
      for (i in seq_len(3L)) {
        st <- suppressWarnings(system2("gh",
          c("release", "download", "current", "--repo", PUBLISH_REPO,
            "--pattern", pattern, "--dir", dir, "--clobber"),
          stdout = TRUE, stderr = TRUE))
        code <- as.integer(attr(st, "status") %||% 0L)
        if (identical(code, 0L)) return(0L)
        if (i < 3L) Sys.sleep(3 * i)
      }
      code
    },
    contents = function() {
      fetch_dir <- function(d) {
        txt <- with_retry(gh_capture(
          c("api", sprintf("repos/%s/contents/%s", SOURCE_REPO, d), "--paginate")))
        js <- jsonlite::fromJSON(paste(txt, collapse = "\n"), simplifyVector = FALSE)
        out <- list()
        for (it in js) {
          if (identical(it$type, "file") && grepl("\\.csv\\.zst$", it$name)) {
            out[[paste0(d, "/", it$name)]] <- list(sha = it$sha, size = it$size)
          }
        }
        out
      }
      c(fetch_dir("r2u"), fetch_dir("rob"))
    },
    head_sha = function() {
      trimws(paste(with_retry(gh_capture(
        c("api", sprintf("repos/%s/commits/master", SOURCE_REPO), "--jq", ".sha"))),
        collapse = ""))
    },
    fetch_sources = function(paths, dir) {
      stats::setNames(vapply(paths, function(p) {
        url  <- sprintf("https://raw.githubusercontent.com/%s/master/%s", SOURCE_REPO, p)
        dest <- file.path(dir, gsub("/", "_", p))
        with_retry(utils::download.file(url, dest, mode = "wb", quiet = TRUE))
        dest
      }, character(1)), paths)
    },
    # Downloads the shared identity assets (the CRAN archive's cran_names_all
    # and Bioconductor metadata's bioc_names_all) from each source repo's
    # `current` release into a temp dir, for robservatory::load_identity.
    identity_dbs = function() {
      tmp <- tempfile(); dir.create(tmp, showWarnings = FALSE)
      dl <- function(repo, db) {
        st <- suppressWarnings(system2("gh",
          c("release", "download", "current", "--repo", repo,
            "--pattern", db, "--dir", tmp, "--clobber"), stdout = FALSE, stderr = FALSE))
        p <- file.path(tmp, db)
        if (!identical(as.integer(st), 0L) || !file.exists(p)) stop("identity asset unreachable: ", repo, "/", db)
        p
      }
      list(cran = dl(CRAN_ARCHIVE_REPO, CRAN_ARCHIVE_DB),
           bioc = dl(BIOC_META_REPO, BIOC_META_DB))
    },
    now = function() Sys.time()
  )
}

# ---------------------------------------------------------------------------
# CLI entry point
# ---------------------------------------------------------------------------

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  out_dir         <- if (length(args) >= 1) args[1] else "out"
  reclassify_only <- tolower(Sys.getenv("R2U_RECLASSIFY_ONLY", "")) %in% c("true", "1", "yes")
  # force_full and reclassify_only are independent env flags, but reclassify_only
  # is the cheaper, no-source-fetch path -- if both are set it wins and force_full
  # is ignored, so the two are never both effectively active.
  force_full <- !reclassify_only &&
    tolower(Sys.getenv("R2U_FORCE_REBUILD", "")) %in% c("true", "1", "yes")
  res <- run_update(default_io(), out_dir, force_full = force_full,
                    reclassify_only = reclassify_only)
  cat("Changed shards:", if (length(res$changed_shards))
        paste(res$changed_shards, collapse = ", ") else "(none)", "\n")
}
