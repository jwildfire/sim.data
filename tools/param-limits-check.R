# Local check: the largest studies the parameter limits allow, which are too
# slow for the tests: n_participants and n_sites at their maximum. The rules
# are those of tests/testthat/test-param-ranges.R (study_problems), which runs
# every other limit.
#
# Run from the repository root (about two minutes and 2 GB of memory):
#
#   Rscript tools/param-limits-check.R

Sys.setenv(TZ = "UTC")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
env <- new.env(parent = asNamespace("sim.data"))
env$test_that <- function(...) invisible(NULL)
sys.source(file.path("tests", "testthat", "test-param-ranges.R"), env)

max_of <- function(nm) as.numeric(env$limits$max[env$limits$name == nm])
cases <- list(
  n_participants = list(n_participants = max_of("n_participants"), n_sites = 50, months = 1, query_rate = 0),
  n_sites = list(n_participants = 100, n_sites = max_of("n_sites"))
)
failed <- 0
for (nm in names(cases)) {
  took <- system.time(bad <- env$whole(cases[[nm]]))[["elapsed"]]
  cat(nm, "at", format(cases[[nm]][[nm]], big.mark = ",", scientific = FALSE), if (length(bad)) "BROKEN:" else "whole", paste(bad, collapse = "; "),
      "in", round(took), "s\n")
  failed <- failed + length(bad)
}
quit(status = if (failed) 1L else 0L)
