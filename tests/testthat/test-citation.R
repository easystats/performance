test_that("CITATION has an entry for the package and one for the paper", {
  skip_on_cran()
  skip_if(!nzchar(system.file("CITATION", package = "performance")))
  cit <- utils::readCitationFile(
    system.file("CITATION", package = "performance"),
    meta = utils::packageDescription("performance")
  )
  expect_length(cit, 2L)
  expect_true(any(grepl("joss", unlist(cit$doi), ignore.case = TRUE)))
})
