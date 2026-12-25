# dictionary.csv against the files run_update() writes.
.dictionary_csv <- file.path(.r2u_root, "dictionary.csv")

# The io of a run that reads the log fixtures. `store` is the folder that holds
# the published release, or NULL when there is none yet.
.fixture_io <- function(store = NULL, now = "2026-06-01 06:00:00") {
  logs <- c("r2u/r2u_r2u-2026-01.csv.zst", "rob/r2u_rob-2026-01.csv.zst",
            "r2u/r2u_r2u-2025-12.csv.zst", "rob/r2u_rob-2025-12.csv.zst")
  list(
    release_exists   = function() !is.null(store),
    release_download = function(pattern, dir) {
      if (is.null(store) || !file.exists(file.path(store, pattern))) return(1L)
      if (file.copy(file.path(store, pattern), dir, overwrite = TRUE)) 0L else 1L
    },
    contents         = function() stats::setNames(rep(list(list(sha = "a", size = 1)), 4), logs),
    head_sha         = function() "deadbeef",
    fetch_sources    = function(paths, dir)
      stats::setNames(vapply(paths, function(p) fixture_path(p), character(1)), paths),
    identity_dbs     = function() make_identity_dbs(cran = "dplyr", bioc = "BiocGenerics"),
    now              = function() as.POSIXct(now, tz = "UTC"))
}

.run <- function(out, store = NULL, dictionary, ...) {
  run_update(.fixture_io(store, ...), out, live_floor = 1L, bioc_floor = 1L,
             dictionary = dictionary)
}

# A small dictionary.csv of its own, so that a fault in the real one cannot
# fail these tests.
.small_dictionary <- function(text, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               sprintf('"r2u_downloads_summary","","%s","","",""', text)), path)
  path
}

# The tables are spread over several files, so each file is compared with the
# rows about its own tables.
.undescribed <- function(files, rows) {
  found <- character()
  problems <- character()
  for (file in files) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file)
    tables <- DBI::dbListTables(con)
    problems <- c(problems, dictionary_problems(con, rows[rows$table_name %in% tables, ]))
    DBI::dbDisconnect(con)
    found <- c(found, tables)
  }
  c(unique(problems), sprintf("%s is described but in no file", setdiff(rows$table_name, found)))
}

.dictionary_of <- function(file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))
  if (DBI::dbExistsTable(con, "data_dictionary")) DBI::dbReadTable(con, "data_dictionary")
}

.manifest <- function(dir) jsonlite::read_json(file.path(dir, "manifest.json"))

test_that("the run publishes a description of every table and column", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  out <- withr::local_tempdir()
  files <- file.path(out, .run(out, dictionary = .dictionary_csv)$changed_shards)
  expect_setequal(basename(files), c("r2u-2025.db", "r2u-2026.db", "r2u-recent.db", "r2u-summary.db"))
  rows <- read_dictionary(.dictionary_csv)
  expect_equal(.undescribed(files, rows), character(0))
  for (file in files) expect_equal(.dictionary_of(file), rows, info = basename(file))
  expect_equal(.manifest(out)$tables$data_dictionary, nrow(rows))
  expect_equal(.manifest(out)$db_sha256, file_sha256(file.path(out, "r2u-summary.db")))
})

test_that("a dictionary that cannot be read is a warning, and the day is published without it", {
  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  out <- withr::local_tempdir()
  expect_output(res <- .run(out, dictionary = bad),
                "::warning::data_dictionary not written: .*no column")
  expect_length(res$changed_shards, 4L)
  for (file in res$changed_shards) expect_null(.dictionary_of(file.path(out, file)), info = file)
  expect_named(.manifest(out)$tables, "r2u_downloads_summary")
})

test_that("without new logs, the summary goes up again only when a description changed", {
  store <- withr::local_tempdir()
  first <- .small_dictionary("One row per package.")
  .run(store, dictionary = first)
  before <- .manifest(store)

  out <- withr::local_tempdir()
  res <- .run(out, store, first, now = "2026-06-02 06:00:00")
  expect_length(res$changed_shards, 0L)
  expect_equal(.manifest(out)$db_sha256, before$db_sha256)
  expect_equal(list.files(out, "\\.db$"), character(0))

  out <- withr::local_tempdir()
  res <- .run(out, store, .small_dictionary("Another text."), now = "2026-06-03 06:00:00")
  expect_equal(res$changed_shards, "r2u-summary.db")
  after <- .manifest(out)
  summary <- file.path(out, "r2u-summary.db")
  expect_equal(.dictionary_of(summary)$description, "Another text.")
  expect_equal(after$changed_shards, list("r2u-summary.db"))
  expect_equal(after$db_sha256, file_sha256(summary))
  expect_equal(after$tables, list(data_dictionary = 1L, r2u_downloads_summary = 2L))
  expect_equal(after$last_checked, "2026-06-03T06:00:00Z")
  # No new logs, so the data did not change.
  expect_equal(after$last_changed, before$last_changed)
  expect_equal(after$shards, before$shards)
})

test_that("a summary that went up without its manifest gets one on the next run", {
  store <- withr::local_tempdir()
  csv <- .small_dictionary("One row per package.")
  .run(store, dictionary = csv)
  write_manifest(file.path(store, "manifest.json"), .manifest(store), core = list(db_sha256 = "old"))
  out <- withr::local_tempdir()
  expect_equal(.run(out, store, csv)$changed_shards, "r2u-summary.db")
  expect_equal(.manifest(out)$db_sha256, file_sha256(file.path(store, "r2u-summary.db")))
})

test_that("a run without new logs ends as before when the summary or the dictionary cannot be read", {
  store <- withr::local_tempdir()
  csv <- .small_dictionary("One row per package.")
  .run(store, dictionary = csv)
  before <- .manifest(store)
  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  out <- withr::local_tempdir()
  expect_output(res <- .run(out, store, bad), "::warning::data_dictionary not written: .*no column")
  expect_length(res$changed_shards, 0L)
  expect_equal(.manifest(out)$db_sha256, before$db_sha256)

  file.remove(file.path(store, "r2u-summary.db"))
  out <- withr::local_tempdir()
  expect_output(res <- .run(out, store, csv),
                "::warning::data_dictionary not written: r2u-summary.db could not be downloaded")
  expect_length(res$changed_shards, 0L)
  expect_equal(.manifest(out)$db_sha256, before$db_sha256)
})
