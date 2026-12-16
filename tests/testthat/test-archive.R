test_that("archive_extract_once extracts, then skips re-extraction", {
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()

  f1 <- archive_extract_once(a, d, "iris.csv")
  expect_contains(list.files(d), "iris.csv")

  ## already present -> returns the same path without re-extracting
  f2 <- archive_extract_once(a, d, "iris.csv")
  expect_identical(f1, f2)
})

test_that("unzip fallback extracts a zip", {
  skip_if(!nzchar(Sys.which("unzip")))
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()

  .extract_unzip_fallback(a, d, "airquality.csv", simpleError("forced"))
  expect_contains(list.files(d), "airquality.csv")
})

test_that("fallback re-throws when it cannot handle the archive", {
  expect_snapshot(
    error = TRUE,
    .extract_unzip_fallback("foo.tar.gz", tempdir(), NULL, simpleError("boom"))
  )
})

test_that("archive_extract_once re-extracts a TRUNCATED file rather than trusting existence", {
  ## The failure this guards against: an interrupted extraction leaves a short file, and an
  ## existence-only check then treats it as done forever. A pipeline lost ~70% of a 1.88 GB fire
  ## perimeter shapefile this way, silently.
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()

  archive_extract_once(a, d, "iris.csv")
  full <- file.size(file.path(d, "iris.csv"))

  ## simulate the interrupted extraction
  con <- file(file.path(d, "iris.csv"), "r+b")
  truncate(con, 10)
  close(con)
  expect_lt(file.size(file.path(d, "iris.csv")), full)

  archive_extract_once(a, d, "iris.csv")
  expect_identical(file.size(file.path(d, "iris.csv")), full)
})

test_that("archive_extract_once skips when files are complete, including files = NULL", {
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()

  archive_extract_once(a, d)
  before <- file.mtime(list.files(d, full.names = TRUE))

  ## everything is present at full size -> nothing is re-extracted
  archive_extract_once(a, d)
  expect_identical(file.mtime(list.files(d, full.names = TRUE)), before)
})

test_that("archive_extract_once errors when extraction leaves a file short", {
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()
  manifest <- archive::archive(a)

  ## a manifest claiming a bigger file than the archive holds: extraction can never satisfy it
  manifest$size[manifest$path == "iris.csv"] <- 1e9
  local_mocked_bindings(archive = function(...) manifest, .package = "archive")

  expect_error(archive_extract_once(a, d, "iris.csv"), "extraction incomplete")
})

test_that("a failed extraction leaves an existing good file INTACT", {
  ## The regression this locks down: extraction used to write straight into `dir`, so a failure
  ## part-way through replaced a complete file with a truncated one -- and because one short
  ## member makes the next call re-extract everything, that turned a single interrupted run into
  ## a permanent loop. The mock writes a partial file and then fails, which is exactly the
  ## mid-write failure that cost a pipeline a 1.88 GB shapefile repeatedly.
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()

  archive_extract_once(a, d, "iris.csv")
  good <- file.size(file.path(d, "iris.csv"))

  testthat::local_mocked_bindings(
    archive_extract = function(archive, dir, files, ...) {
      writeLines("partial", file.path(dir, "iris.csv")) ## a half-written member
      stop("interrupted mid-extraction")
    },
    .package = "archive"
  )
  testthat::local_mocked_bindings(
    .extract_unzip_fallback = function(archive, dir, files, err) stop(err)
  )

  expect_error(archive_extract_once(a, d, "iris.csv", force = TRUE))
  expect_identical(file.size(file.path(d, "iris.csv")), good)
})

test_that("staging directory is not left behind", {
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()

  archive_extract_once(a, d, "iris.csv")
  expect_length(list.files(d, pattern = "^[.]archive_extract_once-", all.files = TRUE), 0L)

  ## also cleaned when the extraction fails
  testthat::local_mocked_bindings(
    archive_extract = function(archive, dir, files, ...) stop("boom"),
    .package = "archive"
  )
  testthat::local_mocked_bindings(
    .extract_unzip_fallback = function(archive, dir, files, err) stop(err)
  )
  expect_error(archive_extract_once(a, d, "iris.csv", force = TRUE))
  expect_length(list.files(d, pattern = "^[.]archive_extract_once-", all.files = TRUE), 0L)
})

test_that("a member of 2 GiB or more is not taken for a short file", {
  ## archive 1.1.14 lists sizes as 32-bit integers (r-lib/archive#122), so a pipeline's input zips
  ## (a 2.0 GiB .dbf, a 2.9 GiB .gdbtable) failed verification on every extraction. Sparse files
  ## stand in for the extracted members: they take no disk space.
  skip_on_os("windows") ## seek() past the end there writes the zeros out
  d <- withr::local_tempdir()
  sparse_file <- function(name, bytes) {
    con <- file(file.path(d, name), "wb")
    seek(con, bytes - 1, rw = "write")
    writeBin(as.raw(0), con)
    close(con)
  }
  sparse_file("a.dbf", 2^31 + 970) ## listed as negative
  sparse_file("b.gdbtable", 4.5 * 2^30) ## listed at its size modulo 2^32
  listed <- function(bytes) as.integer(bytes - 2^32 * round(bytes / 2^32))
  manifest <- data.frame(path = c("a.dbf", "b.gdbtable"), size = listed(c(2^31 + 970, 4.5 * 2^30)))
  expect_true(all(manifest$size == c(-2147482678L, 536870912L)))

  expect_identical(.archive_incomplete(manifest, d, manifest$path), character(0))

  ## a short file is still caught
  manifest$size[1] <- manifest$size[1] + 1L
  expect_identical(.archive_incomplete(manifest, d, manifest$path), "a.dbf")

  ## sizes listed as doubles (archive's fix) are compared exactly
  manifest$size <- c(2^31 + 970, 4.5 * 2^30)
  expect_identical(.archive_incomplete(manifest, d, manifest$path), character(0))
  manifest$size[2] <- manifest$size[2] + 2^32
  expect_identical(.archive_incomplete(manifest, d, manifest$path), "b.gdbtable")
})

test_that("archive_extract_once reads the archive under a binary-safe encoding", {
  ## archive::archive() opens the archive with file(path, "rb"), which takes its encoding from
  ## getOption("encoding"). Under UTF-8 a re-encoding layer is applied to a BINARY stream and
  ## libarchive misreads member sizes as 0 -- so every file compares as short, the archive is
  ## re-extracted on EVERY call, and the post-extraction verification can never pass. That
  ## option is in force inside a SpaDES run, which is why this never showed up standalone.
  ##
  ## NOTE the misparse is size-dependent: verified that a 929-byte zip reads correctly under
  ## either encoding while a 1.26 GB one returns all zeros, so the small test archive here
  ## CANNOT reproduce it. Assert the guard itself instead: the encoding must be binary-safe
  ## while the archive is read, and restored afterwards.
  a <- system.file("extdata", "data.zip", package = "archive")
  d <- withr::local_tempdir()
  withr::local_options(encoding = "UTF-8")

  real_archive <- archive::archive
  seen <- NULL
  testthat::local_mocked_bindings(
    archive = function(file, ...) {
      seen <<- getOption("encoding")
      real_archive(file, ...)
    },
    .package = "archive"
  )

  archive_extract_once(a, d, "iris.csv")
  expect_identical(seen, "native.enc")
  expect_identical(getOption("encoding"), "UTF-8") ## restored on exit
})
