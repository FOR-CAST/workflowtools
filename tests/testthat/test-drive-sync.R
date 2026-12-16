## drive_sync() and drive_sync_plan(), against a fake Drive: no googledrive calls, no network.

sa_email <- "project@project-123456.iam.gserviceaccount.com"
sa_pattern <- "[.]iam[.]gserviceaccount[.]com$"

## A Drive in memory. `api` has the functions drive_sync() calls; `state$items` is what Drive holds
## (the destination folder has id "DEST"), `state$calls` names every call made, and `state$batches`
## the sizes asked of new_ids(). An item is stored under the id it is created with, and, as on Drive,
## creating a second item with an id already used fails (409). With `lose_first_upload`, the first
## upload stores its file and then fails, as when Drive's reply is lost. With `resend_first`
## ("upload" and/or "mkdir"), the first such call stores its item and then sends the same request
## again, as googledrive does after Drive keeps an item but answers 500.
fake_drive <- function(user = sa_email, lose_first_upload = FALSE, resend_first = character()) {
  state <- new.env()
  state$items <- data.frame(
    id = "DEST",
    parent = NA_character_,
    name = "v3",
    md5 = NA_character_,
    mime_type = .drive_folder_mime,
    stringsAsFactors = FALSE
  )
  state$calls <- character()
  state$batches <- integer()
  state$n <- 0L
  state$g <- 0L
  state$lost <- FALSE
  state$resent <- character()
  add <- function(parent, name, md5, mime_type, id = NULL) {
    if (!is.null(id) && id %in% state$items$id) {
      stop("Client error: (409) Conflict. A file already exists with the provided ID.")
    }
    state$n <- state$n + 1L
    id <- id %||% sprintf("id%03d", state$n)
    state$items <- rbind(
      state$items,
      data.frame(
        id = id,
        parent = parent,
        name = name,
        md5 = md5,
        mime_type = mime_type,
        stringsAsFactors = FALSE
      )
    )
    id
  }
  log <- function(what) state$calls <- c(state$calls, what)
  api <- list(
    login = function() {
      log("login")
      invisible(TRUE)
    },
    user = function() {
      log("user")
      user
    },
    ls = function(id) {
      log("ls")
      state$items[state$items$parent %in% id, c("name", "id", "md5", "mime_type")]
    },
    mkdir = function(name, parent, id = NULL) {
      log("mkdir")
      send <- function() add(parent, name, NA_character_, .drive_folder_mime, id)
      out <- send()
      if ("mkdir" %in% resend_first && !"mkdir" %in% state$resent) {
        state$resent <- c(state$resent, "mkdir")
        out <- send()
      }
      out
    },
    upload = function(file, parent, name, id = NULL) {
      log("upload")
      send <- function() {
        add(parent, name, unname(tools::md5sum(file)), "application/octet-stream", id)
      }
      out <- send()
      if ("upload" %in% resend_first && !"upload" %in% state$resent) {
        state$resent <- c(state$resent, "upload")
        out <- send()
      }
      if (lose_first_upload && !state$lost) {
        state$lost <- TRUE
        stop("connection reset")
      }
      out
    },
    update = function(id, file) {
      log("update")
      state$items$md5[state$items$id == id] <- unname(tools::md5sum(file))
      id
    },
    retry = function(fn) {
      for (i in 1:3) {
        res <- tryCatch(fn(), error = function(e) e)
        if (!inherits(res, "error")) {
          return(res)
        }
      }
      stop(res)
    },
    new_ids = function(n) {
      log("new_ids")
      state$batches <- c(state$batches, as.integer(n))
      ids <- sprintf("gen%03d", state$g + seq_len(n))
      state$g <- state$g + as.integer(n)
      ids
    },
    in_fork = function() {
      log("in_fork")
      invisible(TRUE)
    }
  )
  list(api = api, state = state)
}

## An empty Drive whose writes are logged to a file, so that uploads made in forked processes are
## seen: items get the ids they are created with ("n1", "n2", ...), each upload logs
## "<pid>\t<parent>\t<name>" and each in_fork() call "<pid>\tin_fork\t". An upload of `fail` stops.
## Each process logs to a file of its own in the directory `log`: cat() can write a line in more
## than one write, so lines that several processes append to one file can interleave.
disk_drive <- function(env = parent.frame(), fail = character()) {
  log <- withr::local_tempdir(.local_envir = env)
  note <- function(...) {
    path <- file.path(log, sprintf("calls-%d.log", Sys.getpid()))
    cat(paste(..., sep = "\t"), "\n", file = path, append = TRUE, sep = "")
  }
  api <- list(
    login = function() invisible(TRUE),
    user = function() sa_email,
    ls = function(id) {
      data.frame(name = character(), id = character(), md5 = character(), mime_type = character())
    },
    mkdir = function(name, parent, id = NULL) id %||% paste(parent, name, sep = "/"),
    upload = function(file, parent, name, id = NULL) {
      if (name %in% fail) {
        stop("upload refused")
      }
      note(Sys.getpid(), parent, name)
      id %||% paste(parent, name, sep = "/")
    },
    update = function(id, file) id,
    retry = function(fn) fn(),
    new_ids = function(n) paste0("n", seq_len(n)),
    in_fork = function() note(Sys.getpid(), "in_fork", "")
  )
  list(api = api, log = log)
}
## the calls disk_drive() logged, each process's in the order it made them
read_calls <- function(log) {
  files <- list.files(log, pattern = "^calls-[0-9]+[.]log$", full.names = TRUE)
  calls <- lapply(
    files,
    utils::read.delim,
    header = FALSE,
    col.names = c("pid", "parent", "name"),
    colClasses = "character",
    fill = TRUE
  )
  none <- data.frame(pid = character(), parent = character(), name = character())
  do.call(rbind, c(list(none), calls))
}

## files under a temporary root: 05-X.pdf, figures/a.png and figures/lm/b.png
local_bundle <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "figures", "lm"), recursive = TRUE)
  writeLines("pdf", file.path(dir, "05-X.pdf"))
  writeLines("a", file.path(dir, "figures", "a.png"))
  writeLines("b", file.path(dir, "figures", "lm", "b.png"))
  dir
}
bundle_files <- function(dir) {
  file.path(dir, c("05-X.pdf", "figures/a.png", "figures/lm/b.png"))
}

writes <- c("mkdir", "upload", "update")

## ---- drive_sync_plan() --------------------------------------------------------------------------

remote_row <- function(dir, name, id, md5 = NA_character_, mime_type = "application/pdf") {
  data.frame(dir = dir, name = name, id = id, md5 = md5, mime_type = mime_type)
}

test_that("new files are uploaded, unchanged skipped, changed updated in place", {
  local <- data.frame(
    path = c("a.csv", "b.csv", "c.csv", "sub/d.png"),
    md5 = c("m1", "m2", "m3new", "m4")
  )
  remote <- rbind(
    remote_row("", "b.csv", "idB", "m2"),
    remote_row("", "c.csv", "idC", "m3old"),
    remote_row("", "old.csv", "idOld", "m9")
  )
  plan <- drive_sync_plan(local, remote)
  expect_identical(plan$path, c("sub", "a.csv", "b.csv", "c.csv", "sub/d.png"))
  expect_identical(plan$type, c("folder", rep("file", 4L)))
  expect_identical(plan$action, c("create", "upload", "skip", "update", "upload"))
  expect_identical(plan$drive_id, c(NA, NA, "idB", "idC", NA))
})

test_that("a plan never deletes: a file only on Drive is left out of it", {
  plan <- drive_sync_plan(
    data.frame(path = "a.csv", md5 = "m1"),
    rbind(remote_row("", "a.csv", "idA", "m1"), remote_row("", "gone.csv", "idG", "m2"))
  )
  expect_false("gone.csv" %in% plan$path)
  expect_true(all(plan$action %in% c("create", "exists", "upload", "update", "skip")))
})

test_that("folders already on Drive are reused and their files compared", {
  remote <- rbind(
    remote_row("", "sub", "idSub", mime_type = .drive_folder_mime),
    remote_row("sub", "d.png", "idD", "m4"),
    ## same name, other folder: not a match
    remote_row("", "d.png", "idTop", "m4")
  )
  plan <- drive_sync_plan(
    data.frame(path = c("sub/d.png", "sub/e.png"), md5 = c("m4", "m5")),
    remote
  )
  expect_identical(plan$action, c("exists", "skip", "upload"))
  expect_identical(plan$drive_id, c("idSub", "idD", NA))
})

test_that("two files or folders of one name on Drive stop the plan", {
  dup_files <- rbind(remote_row("", "a.csv", "id1", "m1"), remote_row("", "a.csv", "id2", "m1"))
  expect_error(
    drive_sync_plan(data.frame(path = "a.csv", md5 = "m1"), dup_files),
    "2 files named 'a.csv'"
  )
  dup_dirs <- rbind(
    remote_row("", "sub", "id1", mime_type = .drive_folder_mime),
    remote_row("", "sub", "id2", mime_type = .drive_folder_mime)
  )
  expect_error(
    drive_sync_plan(data.frame(path = "sub/a.csv", md5 = "m1"), dup_dirs),
    "2 folders named 'sub'"
  )
})

test_that("a Google-native file is not replaced", {
  remote <- remote_row("", "notes", "idN", mime_type = "application/vnd.google-apps.document")
  expect_error(drive_sync_plan(data.frame(path = "notes", md5 = "m1"), remote), "Google-native")
})

test_that("destination paths must be relative and clean, and each file named once", {
  for (p in c("/a.csv", "../a.csv", "a//b.csv", "./a.csv", "a/")) {
    expect_error(drive_sync_plan(data.frame(path = p, md5 = "m"), NULL), "invalid destination")
  }
  expect_error(
    drive_sync_plan(data.frame(path = c("a.csv", "a.csv"), md5 = c("m1", "m2")), NULL),
    "more than one local file"
  )
  expect_identical(
    nrow(drive_sync_plan(data.frame(path = character(), md5 = character()), NULL)),
    0L
  )
})

## ---- drive_sync() -------------------------------------------------------------------------------

test_that("a dry run lists and plans but writes nothing", {
  dir <- local_bundle()
  fd <- fake_drive()
  before <- fd$state$items
  plan <- drive_sync(bundle_files(dir), dir, "DEST", path = "X", dry_run = TRUE, api = fd$api)
  expect_identical(fd$state$items, before)
  expect_false(any(fd$state$calls %in% c(writes, "new_ids")))
  expect_identical(
    plan$path,
    c("X", "X/figures", "X/figures/lm", "X/05-X.pdf", "X/figures/a.png", "X/figures/lm/b.png")
  )
  expect_identical(plan$action, c(rep("create", 3L), rep("upload", 3L)))
  expect_true(all(plan$dry_run))
})

test_that("a sync uploads the tree, and a second sync of the same files writes nothing", {
  dir <- local_bundle()
  fd <- fake_drive()
  first <- drive_sync(bundle_files(dir), dir, "DEST", path = "X", dry_run = FALSE, api = fd$api)
  expect_identical(sum(fd$state$calls == "mkdir"), 3L)
  expect_identical(sum(fd$state$calls == "upload"), 3L)
  expect_false(anyNA(first$drive_id))
  ## each file is in its folder on Drive, under its own name
  items <- fd$state$items
  lm <- items$id[items$name == "lm"]
  expect_identical(items$parent[items$name == "b.png"], lm)
  expect_identical(items$parent[items$name == "X"], "DEST")

  fd$state$calls <- character()
  second <- drive_sync(bundle_files(dir), dir, "DEST", path = "X", dry_run = FALSE, api = fd$api)
  expect_false(any(fd$state$calls %in% c(writes, "new_ids")))
  expect_identical(second$action, c(rep("exists", 3L), rep("skip", 3L)))
  expect_identical(second$drive_id, first$drive_id)
  ## one listing per folder
  expect_identical(sum(fd$state$calls == "ls"), 4L)
})

test_that("a changed file is updated in place and a file gone locally stays on Drive", {
  dir <- local_bundle()
  fd <- fake_drive()
  first <- drive_sync(bundle_files(dir), dir, "DEST", path = "X", dry_run = FALSE, api = fd$api)
  writeLines("a, redrawn", file.path(dir, "figures", "a.png"))
  fd$state$calls <- character()
  files <- bundle_files(dir)[1:2] ## figures/lm/b.png no longer sent
  second <- drive_sync(files, dir, "DEST", path = "X", dry_run = FALSE, api = fd$api)
  expect_identical(fd$state$calls[fd$state$calls %in% writes], "update")
  a <- second$path == "X/figures/a.png"
  expect_identical(second$action[a], "update")
  expect_identical(second$drive_id[a], first$drive_id[first$path == "X/figures/a.png"])
  expect_true("b.png" %in% fd$state$items$name)
  expect_identical(
    fd$state$items$md5[fd$state$items$name == "a.png"],
    unname(tools::md5sum(file.path(dir, "figures", "a.png")))
  )
})

test_that("with workers, files are uploaded from several processes, each once, into its folder", {
  skip_on_os("windows")
  dir <- local_bundle()
  files <- c(bundle_files(dir), file.path(dir, "figures", c("c.png", "d.png")))
  writeLines("c", files[4])
  writeLines("d", files[5])
  dd <- disk_drive()
  plan <- drive_sync(files, dir, "DEST", path = "X", dry_run = FALSE, api = dd$api, workers = 2L)
  ## every item was created under an id fetched for it
  expect_setequal(plan$drive_id, paste0("n", seq_len(nrow(plan))))
  calls <- read_calls(dd$log)
  up <- calls[calls$parent != "in_fork", ]
  folder <- stats::setNames(plan$drive_id, plan$path)
  sent <- plan$path[plan$type == "file"]
  expect_setequal(
    paste(up$parent, up$name, sep = "/"),
    paste(folder[dirname(sent)], basename(sent), sep = "/")
  )
  expect_false(anyDuplicated(up$name) > 0)
  expect_identical(length(unique(up$pid)), 2L)
  expect_false(as.character(Sys.getpid()) %in% calls$pid)
})

test_that("with workers, each process sets up its own connections before its first upload", {
  skip_on_os("windows")
  dir <- local_bundle()
  dd <- disk_drive()
  drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE, api = dd$api, workers = 2L)
  calls <- read_calls(dd$log)
  expect_identical(length(unique(calls$pid)), 2L)
  for (pid in unique(calls$pid)) {
    expect_identical(calls$parent[calls$pid == pid][[1]], "in_fork")
  }
})

test_that("with workers, a failed upload stops the sync after the others, naming it", {
  skip_on_os("windows")
  dir <- local_bundle()
  dd <- disk_drive(fail = "a.png")
  expect_error(
    drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE, api = dd$api, workers = 2L),
    "1 of 3 files failed; the first: figures/a.png: upload refused"
  )
  calls <- read_calls(dd$log)
  expect_setequal(calls$name[calls$parent != "in_fork"], c("05-X.pdf", "b.png"))
})

test_that("one worker uploads in this process, keeping its connections", {
  dir <- local_bundle()
  fd <- fake_drive()
  plan <- drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE, api = fd$api, workers = 1L)
  expect_false("in_fork" %in% fd$state$calls)
  expect_identical(sum(fd$state$calls == "upload"), 3L)
})

test_that("a retried upload whose first attempt reached Drive leaves one copy", {
  dir <- local_bundle()
  fd <- fake_drive(lose_first_upload = TRUE)
  plan <- drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE, api = fd$api)
  expect_identical(sum(fd$state$items$name == "05-X.pdf"), 1L)
  expect_identical(
    plan$drive_id[plan$path == "05-X.pdf"],
    fd$state$items$id[fd$state$items$name == "05-X.pdf"]
  )
})

test_that("an upload Drive kept although it failed, then sent again by googledrive, leaves one copy", {
  dir <- local_bundle()
  fd <- fake_drive(resend_first = "upload")
  plan <- drive_sync(bundle_files(dir), dir, "DEST", dry_run = FALSE, api = fd$api)
  expect_identical(sum(fd$state$items$name == "05-X.pdf"), 1L)
  expect_identical(
    plan$drive_id[plan$path == "05-X.pdf"],
    fd$state$items$id[fd$state$items$name == "05-X.pdf"]
  )
})

test_that("a folder Drive kept although it failed, then sent again by googledrive, is made once", {
  dir <- local_bundle()
  fd <- fake_drive(resend_first = "mkdir")
  plan <- drive_sync(bundle_files(dir), dir, "DEST", path = "X", dry_run = FALSE, api = fd$api)
  expect_identical(sum(fd$state$items$name == "X"), 1L)
  expect_identical(sum(fd$state$items$name == "05-X.pdf"), 1L)
})

test_that("ids for new items are fetched before writing, at most 1,000 per request", {
  dir <- local_bundle()
  fd <- fake_drive()
  plan <- drive_sync(bundle_files(dir), dir, "DEST", path = "X", dry_run = FALSE, api = fd$api)
  expect_identical(fd$state$batches, 6L)
  expect_lt(match("new_ids", fd$state$calls), match("mkdir", fd$state$calls))
  expect_setequal(plan$drive_id, sprintf("gen%03d", 1:6))

  asked <- integer()
  api <- list(retry = function(fn) fn(), new_ids = function(n) {
    asked <<- c(asked, as.integer(n))
    paste0("b", length(asked), "_", seq_len(n))
  })
  ids <- .drive_new_ids(api, 2500L)
  expect_identical(asked, c(1000L, 1000L, 500L))
  expect_length(unique(ids), 2500L)
  expect_identical(.drive_new_ids(api, 0L), character())
  expect_identical(asked, c(1000L, 1000L, 500L))
})

test_that("with account_pattern, only a matching account may sync, checked before Drive is listed", {
  dir <- local_bundle()
  fd <- fake_drive(user = "someone@example.org")
  expect_error(
    drive_sync(bundle_files(dir), dir, "DEST", api = fd$api, account_pattern = sa_pattern),
    "someone@example.org, not as an account matching"
  )
  expect_identical(fd$state$calls, c("login", "user"))
  expect_error(.drive_check_account("someone@gmail.com", sa_pattern), "someone@gmail.com")
  expect_error(.drive_check_account(NA_character_, sa_pattern), "as nobody")
  expect_error(.drive_check_account(NULL, sa_pattern), "as nobody")
  expect_error(.drive_check_account("iam.gserviceaccount.com@example.org", sa_pattern), "refusing")
  expect_identical(.drive_check_account(sa_email, sa_pattern), sa_email)
})

test_that("without account_pattern, the account is not checked", {
  dir <- local_bundle()
  fd <- fake_drive(user = "someone@example.org")
  plan <- drive_sync(bundle_files(dir), dir, "DEST", api = fd$api)
  expect_false("user" %in% fd$state$calls)
  expect_identical(nrow(plan), 5L)
})

test_that("create_folders = FALSE stops before writing when a folder is missing", {
  dir <- local_bundle()
  fd <- fake_drive()
  expect_error(
    drive_sync(
      bundle_files(dir)[1L],
      dir,
      "DEST",
      path = "_REPORTS",
      dry_run = FALSE,
      create_folders = FALSE,
      api = fd$api
    ),
    "no folder _REPORTS"
  )
  expect_false(any(fd$state$calls %in% writes))
  ## with the folder there, the file goes into it
  rid <- fd$api$mkdir("_REPORTS", "DEST")
  plan <- drive_sync(
    bundle_files(dir)[1L],
    dir,
    "DEST",
    path = "_REPORTS",
    dry_run = FALSE,
    create_folders = FALSE,
    api = fd$api
  )
  expect_identical(plan$action, c("exists", "upload"))
  expect_identical(fd$state$items$parent[fd$state$items$name == "05-X.pdf"], rid)
})

test_that("files must exist and lie below root", {
  dir <- local_bundle()
  other <- withr::local_tempfile(lines = "x")
  fd <- fake_drive()
  expect_error(drive_sync(other, dir, "DEST", api = fd$api), "not below")
  expect_error(drive_sync(file.path(dir, "nope.pdf"), dir, "DEST", api = fd$api), "not files")
  expect_length(fd$state$calls, 0L)
})

test_that("the real Drive functions have the fake's names, and a dribble reads as a listing", {
  ## building the list calls nothing on Drive
  expect_named(drive_api(key = "unused"), names(fake_drive()$api))
  dribble <- data.frame(name = c("a.png", "sub"), id = c("i1", "i2"))
  dribble$drive_resource <- list(
    list(md5Checksum = "m1", mimeType = "image/png"),
    list(mimeType = .drive_folder_mime)
  )
  expect_identical(
    .drive_dribble_frame(dribble),
    data.frame(
      name = c("a.png", "sub"),
      id = c("i1", "i2"),
      md5 = c("m1", NA),
      mime_type = c("image/png", .drive_folder_mime)
    )
  )
})

test_that("drive_api()$in_fork() makes a forked process open its own connections, not this one", {
  skip_on_os("windows")
  job <- parallel::mcparallel({
    drive_api()$in_fork()
    opts <- getOption("httr_config")$options
    c(opts$fresh_connect, opts$forbid_reuse)
  })
  expect_equal(unname(parallel::mccollect(job)[[1]]), c(1, 1))
  expect_null(getOption("httr_config")$options$fresh_connect)
})

test_that("drive_api() creates items under the id given, and fetches ids from files.generateIds", {
  got <- new.env()
  local_mocked_bindings(
    drive_upload = function(media, path = NULL, name = NULL, ...) {
      got$upload <- list(path = as.character(path), name = name, ...)
      dplyr::tibble(id = list(...)$id, name = name)
    },
    drive_mkdir = function(name, path = NULL, ...) {
      got$mkdir <- list(path = as.character(path), name = name, ...)
      dplyr::tibble(id = list(...)$id, name = name)
    },
    request_generate = function(endpoint = character(), params = list(), ...) {
      got$generate <- list(endpoint = endpoint, params = params)
      params
    },
    request_make = function(x, ...) x,
    .package = "googledrive"
  )
  local_mocked_bindings(
    response_process = function(resp, ...) list(ids = as.list(paste0("g", seq_len(resp$count)))),
    .package = "gargle"
  )
  api <- drive_api()
  expect_identical(api$upload("f.png", "P1", "f.png", "ID9"), "ID9")
  expect_identical(
    got$upload[c("path", "name", "id")],
    list(path = "P1", name = "f.png", id = "ID9")
  )
  expect_identical(api$mkdir("sub", "P1", "ID8"), "ID8")
  expect_identical(got$mkdir[c("path", "name", "id")], list(path = "P1", name = "sub", id = "ID8"))
  expect_identical(api$new_ids(3L), c("g1", "g2", "g3"))
  expect_identical(got$generate$endpoint, "drive.files.generateIds")
  expect_identical(got$generate$params, list(count = 3L, space = "drive", type = "files"))
})
