# A run that takes a failed request for "no release" starts over and publishes
# over the history. Here gh is a script that answers from two files, one line for
# each call and the last one from then on: `api` for `gh api`, `view` for
# `gh release view`. A line is the exit status and the text.
.fake_gh <- function(api, view = "1 release not found", env = parent.frame()) {
  bin <- withr::local_tempdir(.local_envir = env)
  writeLines(api, file.path(bin, "api"))
  writeLines(view, file.path(bin, "release"))
  writeLines(c("#!/bin/sh", 'dir=$(dirname "$0")', 'echo "$1" >> "$dir/calls"',
               'n=$(grep -c "^$1\\$" "$dir/calls")', 'max=$(grep -c "" "$dir/$1")',
               'if [ "$n" -gt "$max" ]; then n=$max; fi',
               'line=$(sed -n "${n}p" "$dir/$1")',
               'if [ "$1" = api ]; then echo "${line#* }"; else echo "${line#* }" >&2; fi',
               'exit "${line%% *}"'), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "755")
  withr::local_envvar(PATH = paste(bin, Sys.getenv("PATH"), sep = ":"), .local_envir = env)
  if (!exists("Sys.sleep", globalenv(), inherits = FALSE)) {
    assign("Sys.sleep", function(time) NULL, envir = globalenv())
    withr::defer(rm("Sys.sleep", envir = globalenv()), envir = env)
  }
  function() sum(readLines(file.path(bin, "calls")) == "api")
}
.release_exists <- function() default_io()$release_exists()

test_that("the HTTP status says whether the release exists", {
  .fake_gh("0 HTTP/2.0 200 OK")
  expect_true(.release_exists())
  .fake_gh("0 HTTP/2 200")
  expect_true(.release_exists())
  .fake_gh("1 HTTP/2.0 404 Not Found")
  expect_false(.release_exists())
})

test_that("a draft is a release, though its address answers 404", {
  .fake_gh("1 HTTP/2.0 404 Not Found", view = "0 title: current")
  expect_true(.release_exists())
})

test_that("a failed request is asked again", {
  calls <- .fake_gh(c("1 HTTP/2.0 502 Bad Gateway", "0 HTTP/2.0 200 OK"))
  expect_true(.release_exists())
  expect_equal(calls(), 2L)
})

test_that("a request that keeps failing stops the run, whatever gh release view says", {
  for (answer in c("1 HTTP/2.0 502 Bad Gateway", "1 HTTP/2.0 403 rate limit exceeded",
                   "1 error connecting to api.github.com")) {
    calls <- .fake_gh(answer, view = "1 release not found")
    expect_error(.release_exists(), "could not tell whether the current release exists")
    expect_equal(calls(), 3L)
  }
})
