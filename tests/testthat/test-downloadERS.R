# A first download of a year into an empty folder failed while building the return value,
# because the file was treated as existing (issue #2). The web calls are mocked.
test_that("downloadERS() downloads a new year into an empty folder", {
  dest <- withr::local_tempdir()
  local_mocked_bindings(
    HEAD = function(url, ...) {
      structure(list(headers = list(`last-modified` = "Mon, 30 Nov 2026 08:00:00 GMT")),
                class = "response")
    },
    headers = function(x) x$headers,
    GET = function(url, ...) {
      writeLines("zip", file.path(dest, basename(url)))
      invisible(NULL)
    },
    .package = "httr"
  )

  for (mode in c("no", "yes", "force")) {
    unlink(list.files(dest, full.names = TRUE))
    out <- suppressMessages(downloadERS(dest, years = 2026, overwrite = mode))
    expect_equal(nrow(out), 1L, info = mode)
    expect_true(is.na(out$last_modified_dest), info = mode)
    expect_true(out$updated, info = mode)
    expect_true(file.exists(file.path(dest, "elektronisk-rapportering-ers-2026.zip")), info = mode)
  }
})
