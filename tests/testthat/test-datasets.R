# Bundled datasets are lazy data: a bare name inside a package function resolves only when
# the package is attached, so RstoxUtils::f() fails without library(RstoxUtils) (issue #1).
test_that("package functions do not use bundled datasets as free variables", {
  ns <- asNamespace("RstoxUtils")
  datasets <- c("FDIRcodes", "gearList", "taxaList", "cruiseSeriesList")
  funs <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  uses_dataset <- vapply(funs, function(f) {
    any(datasets %in% codetools::findGlobals(f, merge = FALSE)$variables)
  }, logical(1))
  expect_equal(names(uses_dataset)[uses_dataset], character())
})

test_that("fdir_codes() returns the bundled code lists", {
  codes <- fdir_codes()
  expect_named(codes, c("speciesCodes", "gearCodes"))
  expect_gt(nrow(codes$speciesCodes), 0)
})
