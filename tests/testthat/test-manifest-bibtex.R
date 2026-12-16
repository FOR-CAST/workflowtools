## Shared helpers --------------------------------------------------------------------------------

make_record <- function(id = "test-ds", ...) {
  defaults <- list(
    id = id,
    name = "Test Dataset",
    source = list(type = "http_download", url = "https://example.com/data.csv"),
    local_path = sprintf("data/%s.csv", id),
    retrieved_at = "2026-06-09T20:00:00Z"
  )
  args <- modifyList(defaults, list(...))
  do.call(input_manifest_record, args)
}

## format_bibtex_entry ---------------------------------------------------------------------------

testthat::test_that("format_bibtex_entry() composes a minimal @misc entry when none is supplied", {
  rec <- make_record(
    id = "nfdb",
    name = "Canadian National Fire Database",
    source = list(type = "http_download", url = "https://cwfis.cfs.nrcan.gc.ca/en_CA/nfdb"),
    version_or_vintage = "2024-12-01",
    citation = list(bibtex_key = "CFS:NFDB")
  )
  lines <- format_bibtex_entry(rec)
  testthat::expect_match(lines[1L], "^@misc\\{CFS:NFDB,")
  testthat::expect_true(any(grepl("title = \\{Canadian National Fire Database\\}", lines)))
  testthat::expect_true(any(grepl("url = \\{https://cwfis", lines)))
  testthat::expect_true(any(grepl("year = \\{2024\\}", lines)))
  testthat::expect_equal(lines[length(lines)], "}")
})

testthat::test_that("format_bibtex_entry() escapes LaTeX's special characters in what it typesets", {
  rec <- make_record(
    id = "layer",
    name = "road_lines & trails: 50% #1 $x, already a\\_b",
    source = list(type = "http_download", url = "https://example.com/a_b.zip"),
    version_or_vintage = "v2_2024",
    retrieved_at = "2026-06-09 (mirror_a)",
    citation = list(doi = "fixture_not_a_doi")
  )
  lines <- format_bibtex_entry(rec)
  testthat::expect_true(
    "  title = {road\\_lines \\& trails: 50\\% \\#1 \\$x, already a\\_b}," %in% lines
  )
  testthat::expect_true("  version = {v2\\_2024}," %in% lines)
  testthat::expect_true("  note = {Retrieved 2026-06-09 (mirror\\_a)}," %in% lines)
  ## a url and a doi are read verbatim
  testthat::expect_true("  url = {https://example.com/a_b.zip}," %in% lines)
  testthat::expect_true("  doi = {fixture_not_a_doi}," %in% lines)
  ## ^ and ~ are printed as themselves; an underscore after a line break (\\) is still bare
  testthat::expect_identical(
    .bibtex_escape(c("elev^2 grid~250m", "a\\\\_b", "a\\^{}b")),
    c("elev\\textasciicircum{}2 grid\\textasciitilde{}250m", "a\\\\\\_b", "a\\^{}b")
  )
})

testthat::test_that("format_bibtex_entry() falls back to record id when bibtex_key is absent", {
  rec <- make_record(id = "nfdb")
  lines <- format_bibtex_entry(rec)
  testthat::expect_match(lines[1L], "^@misc\\{nfdb,")
})

testthat::test_that("format_bibtex_entry() returns verbatim bibtex_entry when supplied", {
  raw <- "@article{Foo:2026,\n  title = {Foo},\n  author = {Smith, J.},\n  year = {2026},\n}"
  rec <- make_record(citation = list(bibtex_key = "Foo:2026", bibtex_entry = raw))
  lines <- format_bibtex_entry(rec)
  testthat::expect_equal(lines[1L], "@article{Foo:2026,")
  testthat::expect_equal(lines[length(lines)], "}")
})

testthat::test_that("format_bibtex_entry() rewrites the key in a verbatim entry when bibtex_key differs", {
  raw <- "@article{Old:Key,\n  title = {Foo},\n}"
  rec <- make_record(citation = list(bibtex_key = "New:Key", bibtex_entry = raw))
  lines <- format_bibtex_entry(rec)
  testthat::expect_equal(lines[1L], "@article{New:Key,")
})

## as_bibentry + citation_text ------------------------------------------------------------------

testthat::test_that("as_bibentry() returns a bibentry with the manifest's fields", {
  rec <- make_record(citation = list(bibtex_key = "TestKey"))
  b <- as_bibentry(rec)
  testthat::expect_s3_class(b, "bibentry")
  testthat::expect_equal(b$key, "TestKey")
  testthat::expect_equal(b$title, "Test Dataset")
})

testthat::test_that("format_bibtex_entry() never takes the year from the retrieval date", {
  ## retrieved_at is when we downloaded it, not when it was published
  rec <- make_record(id = "undated")
  lines <- format_bibtex_entry(rec)
  testthat::expect_false(any(grepl("year =", lines, fixed = TRUE)))
  testthat::expect_true(any(grepl("note = {Retrieved 2026-06-09", lines, fixed = TRUE)))
})

testthat::test_that("as_bibentry() takes the year from version_or_vintage", {
  rec <- make_record(version_or_vintage = "2024-12-01")
  testthat::expect_equal(as_bibentry(rec)$year, "2024")
})

testthat::test_that("as_bibentry() leaves an unknown year out rather than guessing it", {
  rec <- make_record(citation = list(bibtex_key = "TestKey"))
  b <- as_bibentry(rec)
  testthat::expect_null(b$year)
  testthat::expect_true(any(grepl("Test Dataset", format(b, style = "text"))))
})

testthat::test_that("a field that is NA or empty is left out, never written as NA", {
  ## as in a manifest edited by hand, or a record from a source that gives no value
  rec <- make_record(citation = list(bibtex_key = "TestKey"))
  rec$citation$doi <- ""
  rec$version_or_vintage <- NA_character_
  rec$retrieved_at <- NA_character_
  rec$source$url <- ""
  testthat::expect_identical(
    format_bibtex_entry(rec),
    c("@misc{TestKey,", "  title = {Test Dataset},", "}")
  )
  b <- as_bibentry(rec)
  testthat::expect_null(b$url)
  testthat::expect_null(b$note)
  testthat::expect_null(b$year)
  rec$retrieved_at <- ""
  testthat::expect_null(as_bibentry(rec)$note)
  ## a key or verbatim entry that is NA: the record's id, and an entry composed from the record
  rec$citation$bibtex_key <- NA_character_
  rec$citation$bibtex_entry <- NA_character_
  testthat::expect_identical(format_bibtex_entry(rec)[[1L]], "@misc{test-ds,")
  testthat::expect_identical(as_bibentry(rec)$key, "test-ds")
})

testthat::test_that("citation_text() returns formatted prose", {
  rec <- make_record(citation = list(bibtex_key = "TestKey"))
  out <- citation_text(rec)
  testthat::expect_true(any(grepl("Test Dataset", out)))
})

## bibtex_keys_in_file --------------------------------------------------------------------------

testthat::test_that("bibtex_keys_in_file() returns the keys in a .bib", {
  testthat::skip_if_not_installed("withr")
  path <- withr::local_tempfile(fileext = ".bib")
  writeLines(
    c(
      "% leading comment",
      "@article{Smith:2026,",
      "  title = {Foo},",
      "}",
      "",
      "@misc{Jones:2025,",
      "  title = {Bar},",
      "}"
    ),
    path
  )
  testthat::expect_setequal(bibtex_keys_in_file(path), c("Smith:2026", "Jones:2025"))
})

testthat::test_that("bibtex_keys_in_file() returns character(0) when the file is absent", {
  testthat::expect_equal(bibtex_keys_in_file(tempfile(fileext = ".bib")), character(0))
})

## sync_manifest_to_bibtex ----------------------------------------------------------------------

setup_sync_fixture <- function(curated_keys = character(0), envir = parent.frame()) {
  testthat::skip_if_not_installed("jsonlite")
  testthat::skip_if_not_installed("withr")
  ## Tie tempfile lifetimes to the caller (the test), not this helper.
  manifest_path <- withr::local_tempfile(fileext = ".json", .local_envir = envir)
  out_path <- withr::local_tempfile(fileext = ".bib", .local_envir = envir)
  refs_path <- withr::local_tempfile(fileext = ".bib", .local_envir = envir)

  writeLines(
    vapply(
      curated_keys,
      function(k) sprintf("@article{%s,\n  title = {Curated},\n}", k),
      character(1L)
    ),
    refs_path
  )

  list(manifest = manifest_path, out = out_path, refs = refs_path)
}

testthat::test_that("sync_manifest_to_bibtex() writes eligible records sorted by key", {
  paths <- setup_sync_fixture()

  recs <- list(
    make_record(id = "gamma", citation = list(bibtex_key = "Gamma:2026")),
    make_record(id = "alpha", citation = list(bibtex_key = "Alpha:2026")),
    make_record(id = "beta", citation = list(bibtex_key = "Beta:2026"))
  )
  for (r in recs) {
    register_input(r, paths$manifest)
  }

  res <- sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs)

  testthat::expect_equal(res$written, 3L)
  testthat::expect_equal(res$skipped_external, 0L)
  testthat::expect_equal(res$skipped_collision, character(0))

  keys <- bibtex_keys_in_file(paths$out)
  testthat::expect_equal(keys, c("Alpha:2026", "Beta:2026", "Gamma:2026"))
})

testthat::test_that("sync_manifest_to_bibtex() writes a key shared by the same entry once", {
  ## several layers citing one dataset
  paths <- setup_sync_fixture()
  raw <- "@misc{Shared:2026,\n  title = {One Dataset},\n}"
  for (id in c("layer-a", "layer-b")) {
    register_input(
      make_record(id = id, citation = list(bibtex_key = "Shared:2026", bibtex_entry = raw)),
      paths$manifest
    )
  }
  ## entries that differ only in when the data were retrieved: layer-2, retrieved first
  for (i in 1:2) {
    register_input(
      make_record(
        id = paste0("layer-", i),
        retrieved_at = sprintf("2026-06-0%dT20:00:00Z", 3L - i),
        citation = list(bibtex_key = "Layer:2026")
      ),
      paths$manifest
    )
  }
  register_input(
    make_record(id = "other", citation = list(bibtex_key = "Other:2026")),
    paths$manifest
  )

  res <- sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs)
  testthat::expect_equal(res$written, 3L)
  testthat::expect_equal(
    bibtex_keys_in_file(paths$out),
    c("Layer:2026", "Other:2026", "Shared:2026")
  )
  ## the earliest retrieval date, not that of the record whose id sorts first
  bib <- readLines(paths$out)
  testthat::expect_true("  note = {Retrieved 2026-06-01T20:00:00Z}," %in% bib)
  testthat::expect_false("  note = {Retrieved 2026-06-02T20:00:00Z}," %in% bib)
})

testthat::test_that("sync_manifest_to_bibtex() stops when one key is given to different entries", {
  ## a citation of one would print the other
  paths <- setup_sync_fixture()
  for (id in c("layer-a", "layer-b")) {
    register_input(
      make_record(id = id, name = id, citation = list(bibtex_key = "FAIB:2024")),
      paths$manifest
    )
  }
  writeLines("kept", paths$out)

  testthat::expect_error(
    sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs),
    "FAIB:2024 (layer-a, layer-b)",
    fixed = TRUE
  )
  ## nothing written
  testthat::expect_identical(readLines(paths$out), "kept")
})

testthat::test_that("sync_manifest_to_bibtex() skips records without citation", {
  paths <- setup_sync_fixture()
  register_input(make_record(id = "alpha"), paths$manifest)
  register_input(
    make_record(id = "beta", citation = list(bibtex_key = "Beta:2026")),
    paths$manifest
  )

  res <- sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs)
  testthat::expect_equal(res$written, 1L)
  testthat::expect_equal(bibtex_keys_in_file(paths$out), "Beta:2026")
})

testthat::test_that("sync_manifest_to_bibtex() skips external = TRUE records silently", {
  paths <- setup_sync_fixture()
  register_input(
    make_record(id = "alpha", citation = list(bibtex_key = "Alpha:2026", external = TRUE)),
    paths$manifest
  )
  register_input(
    make_record(id = "beta", citation = list(bibtex_key = "Beta:2026")),
    paths$manifest
  )

  res <- sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs)
  testthat::expect_equal(res$written, 1L)
  testthat::expect_equal(res$skipped_external, 1L)
  testthat::expect_equal(bibtex_keys_in_file(paths$out), "Beta:2026")
})

testthat::test_that("sync_manifest_to_bibtex() warns on key collision with references.bib", {
  paths <- setup_sync_fixture(curated_keys = "Collide:2026")
  register_input(
    make_record(id = "alpha", citation = list(bibtex_key = "Collide:2026")),
    paths$manifest
  )
  register_input(
    make_record(id = "beta", citation = list(bibtex_key = "Beta:2026")),
    paths$manifest
  )

  testthat::expect_warning(
    res <- sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs),
    regexp = "Collide:2026.*external = TRUE"
  )
  testthat::expect_equal(res$written, 1L)
  testthat::expect_equal(res$skipped_collision, "Collide:2026")
  testthat::expect_equal(bibtex_keys_in_file(paths$out), "Beta:2026")
})

testthat::test_that("sync_manifest_to_bibtex() writes a banner identifying the file as auto-generated", {
  paths <- setup_sync_fixture()
  register_input(
    make_record(id = "alpha", citation = list(bibtex_key = "Alpha:2026")),
    paths$manifest
  )
  sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs)
  lines <- readLines(paths$out)
  testthat::expect_match(lines[1L], "AUTO-GENERATED")
  testthat::expect_match(lines[1L], "sync_manifest_to_bibtex")
})

testthat::test_that("sync_manifest_to_bibtex() produces a banner-only file when the manifest is empty", {
  paths <- setup_sync_fixture()
  sync_manifest_to_bibtex(paths$manifest, paths$out, paths$refs)
  testthat::expect_equal(bibtex_keys_in_file(paths$out), character(0))
  lines <- readLines(paths$out)
  testthat::expect_match(lines[1L], "AUTO-GENERATED")
})
