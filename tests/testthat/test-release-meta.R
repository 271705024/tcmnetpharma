# ===========================================================================
# Release metadata guards (audit 2026-12-31)
#
#   - DESCRIPTION must expose URL + BugReports (contact path for users)
#   - inst/CITATION must not carry a placeholder e-mail (previously
#     tcmnp.maintainer@localhost, which leaked into citation("tcmnetpharma"))
#   - citation entries must mention both concept DOIs and both authors
#
# NOTE: CITATION.cff / .zenodo.json / README.md are excluded from the source
# tarball (.Rbuildignore), so they are checked on the repo worktree by
# tools/check-release-meta.py (run before tagging + in CI), not from here.
# ===========================================================================

test_that("DESCRIPTION exposes URL and BugReports", {
  desc <- packageDescription("tcmnetpharma")
  expect_true("URL" %in% names(desc), info = "DESCRIPTION has no URL field")
  expect_true("BugReports" %in% names(desc), info = "DESCRIPTION has no BugReports field")
  expect_match(desc[["URL"]], "github\\.com/271705024/tcmnetpharma")
  expect_match(desc[["BugReports"]], "^https://github\\.com/271705024/tcmnetpharma/issues")
})

test_that("inst/CITATION parses and carries no placeholder e-mail", {
  cit_file <- system.file("CITATION", package = "tcmnetpharma")
  skip_if(!nzchar(cit_file) || !file.exists(cit_file),
          "installed package has no CITATION file")
  txt <- readLines(cit_file, encoding = "UTF-8", warn = FALSE)
  expect_false(any(grepl("@localhost", txt, fixed = TRUE)))
  expect_false(any(grepl("tcmnp.maintainer", txt, fixed = TRUE)))

  be <- utils::readCitationFile(cit_file, meta = list(Encoding = "UTF-8"))
  expect_length(be, 2L)
  formatted <- paste(format(be), collapse = "\n")
  expect_true(grepl("10.5281/zenodo.23688902", formatted, fixed = TRUE))
  expect_true(grepl("10.5281/zenodo.23681366", formatted, fixed = TRUE))
  expect_true(grepl("Zheng", formatted, fixed = TRUE))
  expect_true(grepl("Yu", formatted, fixed = TRUE))
  # historical version records must never appear in shipped citation output
  expect_false(grepl("23688903", formatted, fixed = TRUE))
  expect_false(grepl("23975011", formatted, fixed = TRUE))
})

test_that("citation() runs and returns no localhost contact", {
  skip_if_not_installed("utils")
  cit <- suppressWarnings(utils::citation("tcmnetpharma"))
  out <- paste(format(cit), collapse = "\n")
  expect_false(grepl("@localhost", out, fixed = TRUE))
  expect_true(grepl("23688902", out, fixed = TRUE))
})
