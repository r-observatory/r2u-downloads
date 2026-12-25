# gh exits with 1 both when a release is missing and when it can't answer. Only
# the first is "no release": a run that takes the second for it starts over.
.fake_gh <- function(output, status, env = parent.frame()) {
  bin <- withr::local_tempdir(.local_envir = env)
  # One line for each call; the last one answers every further call.
  writeLines(paste(status, output), file.path(bin, "answers"))
  writeLines(c("#!/bin/sh", 'dir=$(dirname "$0")', 'echo x >> "$dir/calls"',
               'n=$(wc -l < "$dir/calls")', 'max=$(wc -l < "$dir/answers")',
               'if [ "$n" -gt "$max" ]; then n=$max; fi',
               'line=$(sed -n "$((n))p" "$dir/answers")',
               'echo "${line#* }" >&2', 'exit "${line%% *}"'), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "755")
  withr::local_envvar(PATH = paste(bin, Sys.getenv("PATH"), sep = ":"), .local_envir = env)
  function() length(readLines(file.path(bin, "calls")))
}

test_that("a release is missing only when gh says so", {
  calls <- .fake_gh("title: current", 0L)
  expect_true(default_io()$release_exists())
  calls <- .fake_gh("release not found", 1L)
  expect_false(default_io()$release_exists())
  expect_equal(calls(), 1L)
})

test_that("any other failure is asked again, and then stops the run", {
  local_mocked_bindings(Sys.sleep = function(time) NULL, .package = "base")
  calls <- .fake_gh(c("HTTP 502: Bad Gateway", "title: current"), c(1L, 0L))
  expect_true(default_io()$release_exists())
  expect_equal(calls(), 2L)
  calls <- .fake_gh("HTTP 401: Bad credentials", 1L)
  expect_error(default_io()$release_exists(), "could not tell whether .* exists.*401")
  expect_equal(calls(), 3L)
})
