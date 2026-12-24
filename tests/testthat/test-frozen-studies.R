test_that("the frozen studies keep every row they had", {
  was <- utils::read.csv(test_path("fixtures", "frozen_studies.csv"), colClasses = "character")
  now <- frozen_digests(test_path("fixtures"))
  now$rows <- as.character(now$rows)
  key <- function(x) paste(x$case, x$as_of, x$table)
  expect_identical(key(now), key(was))
  changed <- key(now)[now$rows != was$rows | now$digest != was$digest]
  expect_identical(changed, character(),
    info = "If the change is meant, run Rscript tools/freeze-studies.R and say in NEWS.md what moved."
  )
})
