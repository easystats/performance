# Variant for plot snapshots that differ between operating systems. Linux
# snapshots live in `_snaps/linux/`, all others in `_snaps/windows`. Calling one
# `expect_doppelganger()` per plot with this variant keeps the snapshot names
# the same on every OS, so a local test run does not delete the snapshots of
# the other OS.
snapshot_variant <- function() {
  switch(Sys.info()[["sysname"]], Linux = "linux", Windows = "windows", "mac")
}

# Skips the test when fitting a model fails, e.g. when a Stan model does not
# compile. rstan leaves its output sink open after a failed compilation, which
# breaks every later sink() call in the session, so the sink stack is restored.
skip_if_fit_failed <- function(expr) {
  n_sinks <- sink.number()
  suppressWarnings(
    tryCatch(
      expr,
      error = function(e) {
        while (sink.number() > n_sinks) {
          try(sink(), silent = TRUE)
        }
        testthat::skip(sprintf("Fitting model failed: %s", conditionMessage(e)))
      }
    )
  )
}
