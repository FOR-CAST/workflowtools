## The caller is shared the destination folder of a shared drive without being a member of the drive,
## as a project service account is. Drive then refuses a search scoped to the shared drive, which is
## what drive_ls() runs there ("Shared drive not found"), and answers one over all drives with the
## folder's contents: `children[[<folder id>]]`, a data frame of `name`, `id`, `mime_type` and `md5`
## (nothing for a folder not listed). The n-th upload returns the id "<folder id>__f<n>" (a Drive id is
## letters, digits, "_" and "-"), so the result
## shows where each file went; `uploads` counts them.
local_fake_destination <- function(children, frame = parent.frame()) {
  uploads <- new.env()
  uploads$n <- 0L
  uploads$names <- list()
  dribble <- function(d) {
    if (is.null(d) || !nrow(d)) {
      d <- data.frame(
        name = character(),
        id = character(),
        mime_type = character(),
        md5 = character()
      )
    }
    out <- dplyr::tibble(name = d$name, id = d$id)
    out$drive_resource <- lapply(seq_len(nrow(d)), function(i) {
      list(mimeType = d$mime_type[[i]], md5Checksum = d$md5[[i]])
    })
    out
  }
  local_mocked_bindings(
    drive_ls = function(...) stop("Client error: (404) Not Found. Shared drive not found"),
    drive_find = function(..., q = NULL, shared_drive = NULL, corpus = NULL) {
      if (!is.null(shared_drive) || !identical(corpus, "allDrives")) {
        stop("Client error: (404) Not Found. Shared drive not found")
      }
      dribble(children[[sub("^'(.*)' in parents$", "\\1", q)]])
    },
    drive_mkdir = function(name, path = NULL, ...) dplyr::tibble(id = "new-folder", name = name),
    drive_upload = function(media, path = NULL, name = NULL, ...) {
      uploads$n <- uploads$n + 1L
      id <- sprintf("%s__f%d", as.character(path), uploads$n)
      uploads$names[[id]] <- name
      dplyr::tibble(id = id, name = name)
    },
    drive_get = function(path = NULL, id = NULL, ...) {
      x <- as.character(if (is.null(id)) path else id)
      dplyr::tibble(name = vapply(x, function(i) uploads$names[[i]] %||% i, character(1), USE.NAMES = FALSE), id = x)
    },
    .package = "googledrive",
    .env = frame
  )
  uploads
}

folder_row <- function(id, name) {
  data.frame(name = name, id = id, mime_type = "application/vnd.google-apps.folder", md5 = NA_character_)
}

## a local folder `_handoff` holding one file
local_handoff <- function(frame = parent.frame()) {
  src <- withr::local_tempdir(.local_envir = frame)
  dir.create(file.path(src, "_handoff"))
  writeLines("x", file.path(src, "_handoff", "a.txt"))
  file.path(src, "_handoff")
}

test_that("drive_upload_folder() uploads into a folder of a shared drive the caller is not a member of", {
  local_fake_destination(list(dest = folder_row("existing", "_handoff")))

  up <- drive_upload_folder(local_handoff(), "dest")
  expect_identical(as.character(up$id), "existing__f1")
  expect_identical(up$name, "a.txt")
})

test_that("drive_upload_folder() creates the folder when the destination lacks it", {
  local_fake_destination(list())

  up <- drive_upload_folder(local_handoff(), "dest")
  expect_identical(as.character(up$id), "new-folder__f1")
  expect_identical(up$name, "a.txt")
})

test_that("drive_upload_folder() does not send a file Drive already has unchanged", {
  src <- local_handoff()
  md5 <- unname(tools::md5sum(file.path(src, "a.txt")))
  uploads <- local_fake_destination(list(
    dest = folder_row("existing", "_handoff"),
    existing = data.frame(name = "a.txt", id = "file-a", mime_type = "text/plain", md5 = md5)
  ))

  up <- drive_upload_folder(src, "dest")
  expect_identical(uploads$n, 0L)
  expect_identical(as.character(up$id), "file-a")
})

test_that("drive_upload_folder()'s batch_size is deprecated", {
  local_fake_destination(list(dest = folder_row("existing", "_handoff")))
  lifecycle::expect_deprecated(drive_upload_folder(local_handoff(), "dest", batch_size = 20))
})
