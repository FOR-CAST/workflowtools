testthat::test_that(".bcdc_bibtex_entry() escapes LaTeX's special characters in the title and publisher", {
  entry <- .bcdc_bibtex_entry(
    key = "MOAB:2024",
    title = "Parks & Protected_Areas",
    publisher = "Ministry of A & B",
    year = 2024,
    url = "https://catalogue.example/a_b"
  )
  lines <- strsplit(entry, "\n", fixed = TRUE)[[1L]]
  testthat::expect_true("  title = {{Parks \\& Protected\\_Areas}}," %in% lines)
  testthat::expect_true("  author = {{Ministry of A \\& B}}," %in% lines)
  testthat::expect_true("  publisher = {{Ministry of A \\& B}}," %in% lines)
  ## the url is read verbatim
  testthat::expect_true("  url = {https://catalogue.example/a_b}," %in% lines)
})

testthat::test_that(".bcdc_bibtex_entry() leaves out an unknown year and an empty url", {
  entry <- .bcdc_bibtex_entry(key = "K", title = "T", publisher = "P", year = NULL, url = "")
  testthat::expect_false(grepl("year|url", entry))
})
