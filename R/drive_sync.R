## One-way sync of local files to a Google Drive folder.
##
## drive_sync_plan() decides, without touching Drive, what to do with each file: a file whose name
## and md5 match the one file of that name on Drive is skipped, a changed file is updated in place
## (so its Drive id and links stay the same), a new file is uploaded, and a missing folder is created.
## Nothing on Drive is ever deleted, so a file removed locally stays there until removed by hand.
##
## drive_sync() lists each destination folder once, plans, and carries out the plan. Every Drive call
## goes through `api` (drive_api() by default), so the tests run against a fake Drive with neither
## googledrive nor a network.

.drive_folder_mime <- "application/vnd.google-apps.folder"

#' Plan a one-way sync of local files to a Drive folder
#'
#' Decides, without touching Drive, what [drive_sync()] does with each file: a file whose name and
#' MD5 checksum match the one file of that name on Drive is skipped, a changed file is updated in
#' place (keeping its Drive id, so links to it keep working), a new file is uploaded, and a missing
#' folder is created. A plan never deletes: a file only on Drive is left out of it.
#'
#' @param local Data frame of the files to sync, one row each: `path`, the file's path below the
#'   destination folder ("/"-separated, e.g. `"figures/lm/a.png"`), and `md5`. Any other columns
#'   (such as `local`, the file on disk) are carried into the plan.
#' @param remote Data frame of what is on Drive below the destination, one row per item: `dir` (the
#'   folder holding the item, relative to the destination, `""` for the destination itself), `name`,
#'   `id`, `md5` (`NA` for folders and Google-native files) and `mime_type`. `NULL` for nothing.
#'
#' @return Data frame, one row per folder the files need (parents first) and then one per file:
#'   `path`, `type` (`"folder"` or `"file"`), `action` (`"create"` or `"exists"` for a folder;
#'   `"upload"`, `"update"` or `"skip"` for a file), `drive_id` (`NA` where Drive has no such item
#'   yet), `md5`, and the extra columns of `local`. Two items of one name in a Drive folder, or a
#'   local file that would replace a Google-native file, are errors.
#'
#' @seealso [drive_sync()]
#' @export
drive_sync_plan <- function(local, remote) {
  local <- as.data.frame(local, stringsAsFactors = FALSE)
  if (!all(c("path", "md5") %in% names(local))) {
    stop("drive_sync_plan(): `local` needs columns path and md5", call. = FALSE)
  }
  bad <- local$path[!.drive_valid_path(local$path)]
  if (length(bad)) {
    stop("drive_sync_plan(): invalid destination path(s): ", toString(bad), call. = FALSE)
  }
  dup <- unique(local$path[duplicated(local$path)])
  if (length(dup)) {
    stop("drive_sync_plan(): more than one local file for: ", toString(dup), call. = FALSE)
  }
  remote <- .drive_remote_frame(remote)
  is_folder <- remote$mime_type %in% .drive_folder_mime

  ## every folder above a file, parents before children
  dirs <- unique(as.character(unlist(lapply(.drive_dirname(local$path), .drive_ancestors))))
  dirs <- dirs[order(lengths(strsplit(dirs, "/", fixed = TRUE)), dirs)]
  folder_id <- c("." = "") ## "" is the destination itself; drive_sync() supplies its id
  folders <- lapply(dirs, function(d) {
    parent <- .drive_dirname(d)
    name <- basename(d)
    ## a parent being created has nothing in it yet
    hit <- if (identical(folder_id[[.drive_parent_key(parent)]], NA_character_)) {
      remote[0, ]
    } else {
      remote[is_folder & remote$dir == parent & remote$name == name, ]
    }
    if (nrow(hit) > 1L) {
      stop(
        "drive_sync_plan(): ",
        nrow(hit),
        " folders named '",
        d,
        "' on Drive; remove all but one by hand",
        call. = FALSE
      )
    }
    id <- if (nrow(hit)) hit$id[[1L]] else NA_character_
    folder_id[[.drive_parent_key(d)]] <<- id
    data.frame(
      path = d,
      type = "folder",
      action = if (is.na(id)) "create" else "exists",
      drive_id = id,
      md5 = NA_character_,
      stringsAsFactors = FALSE
    )
  })

  files <- lapply(seq_len(nrow(local)), function(i) {
    p <- local$path[[i]]
    parent <- .drive_dirname(p)
    hit <- if (identical(folder_id[[.drive_parent_key(parent)]], NA_character_)) {
      remote[0, ]
    } else {
      remote[!is_folder & remote$dir == parent & remote$name == basename(p), ]
    }
    if (nrow(hit) > 1L) {
      stop(
        "drive_sync_plan(): ",
        nrow(hit),
        " files named '",
        p,
        "' on Drive; remove all but one by hand",
        call. = FALSE
      )
    }
    if (nrow(hit) && isTRUE(startsWith(hit$mime_type[[1L]], "application/vnd.google-apps."))) {
      stop(
        "drive_sync_plan(): '",
        p,
        "' is a Google-native file on Drive and cannot be replaced by a local file",
        call. = FALSE
      )
    }
    action <- if (!nrow(hit)) {
      "upload"
    } else if (identical(hit$md5[[1L]], local$md5[[i]])) {
      "skip"
    } else {
      "update"
    }
    data.frame(
      path = p,
      type = "file",
      action = action,
      drive_id = if (nrow(hit)) hit$id[[1L]] else NA_character_,
      md5 = local$md5[[i]],
      stringsAsFactors = FALSE
    )
  })

  plan <- do.call(rbind, c(folders, files))
  if (is.null(plan)) {
    plan <- data.frame(
      path = character(),
      type = character(),
      action = character(),
      drive_id = character(),
      md5 = character(),
      stringsAsFactors = FALSE
    )
  }
  extra <- setdiff(names(local), names(plan))
  for (col in extra) {
    plan[[col]] <- local[[col]][match(plan$path, local$path)]
  }
  rownames(plan) <- NULL
  plan
}

#' Sync local files to a Google Drive folder
#'
#' Uploads `files` to the Drive folder `folder` (below its subfolder `path`), keeping their layout
#' below `root`. Lists each destination folder once; skips files whose name and MD5 checksum match
#' Drive; updates changed files in place, keeping their Drive ids; uploads new ones; creates missing
#' folders. Never deletes anything on Drive. Each Drive call is retried (`api$retry`). Each new file
#' or folder is created under a Drive id fetched for it beforehand, and an upload or folder creation
#' that is retried first checks whether the failed attempt reached Drive, so a request that Drive
#' kept although it failed does not leave a second copy when it is sent again.
#'
#' Unlike [drive_upload_folder()], which sends every file each time, a second sync of unchanged files
#' writes nothing, and `dry_run = TRUE` returns the plan without writing.
#'
#' @param files Local paths of the files to sync.
#' @param root Local directory the files are below; their paths below it are their paths on Drive.
#' @param folder Drive id of the destination folder.
#' @param path Character vector of subfolder names below `folder` to sync into (`"BigTroutLake"`,
#'   say), or `character()` for `folder` itself.
#' @param dry_run If `TRUE`, list and plan but write nothing to Drive.
#' @param create_folders If `FALSE`, stop rather than create a folder that is not on Drive yet
#'   (for a destination that must already exist).
#' @param workers Number of processes the files are sent from. Folders are created first, in this
#'   process; with `workers > 1` (on Unix) the files are then sent from that many forked processes,
#'   each of which first runs `api$in_fork()`. Every file is attempted; if any failed, the sync then
#'   stops, naming the first. Drive takes a few seconds per file, so one process sends roughly 1,000 files an hour.
#' @param api Drive functions; see [drive_api()].
#' @param account_pattern `NULL`, or a regular expression the logged-in account must match before
#'   anything is listed or written (`"[.]iam[.]gserviceaccount[.]com$"` for a service account, so a
#'   pipeline never writes under a person's login).
#'
#' @return The plan from [drive_sync_plan()] with the Drive id of every item, a `local` column (the
#'   file), `dry_run`, and `time` (when the sync finished).
#'
#' @seealso [drive_sync_plan()], [drive_api()]
#' @export
#' @examples
#' \dontrun{
#' ## plan first, then sync, as a service account
#' api <- drive_api(key = "~/.config/myproject/drive-sa.json")
#' files <- list.files("outputs/upload", recursive = TRUE, full.names = TRUE)
#' plan <- drive_sync(files, "outputs/upload", folder = "<folder id>", path = "run1", api = api,
#'   account_pattern = "[.]iam[.]gserviceaccount[.]com$")
#' table(plan$action)
#' drive_sync(files, "outputs/upload", folder = "<folder id>", path = "run1", dry_run = FALSE,
#'   workers = 8L, api = api, account_pattern = "[.]iam[.]gserviceaccount[.]com$")
#' }
drive_sync <- function(
  files,
  root,
  folder,
  path = character(),
  dry_run = TRUE,
  create_folders = TRUE,
  workers = 1L,
  api = drive_api(),
  account_pattern = NULL
) {
  files <- as.character(files)
  missing <- files[!file.exists(files) | dir.exists(files)]
  if (length(missing)) {
    stop("drive_sync(): not files: ", toString(missing), call. = FALSE)
  }
  rel <- .drive_relative_paths(files, root)
  dest <- if (length(path)) paste(paste(path, collapse = "/"), rel, sep = "/") else rel
  local <- data.frame(
    path = dest,
    md5 = unname(tools::md5sum(files)),
    local = files,
    stringsAsFactors = FALSE
  )

  api$login()
  if (!is.null(account_pattern)) {
    .drive_check_account(api$user(), account_pattern)
  }

  remote <- .drive_list_tree(folder, .drive_dirname(dest), api)
  plan <- drive_sync_plan(local, remote)
  to_create <- plan$path[plan$type == "folder" & plan$action == "create"]
  if (!create_folders && length(to_create)) {
    stop(
      "drive_sync(): no folder ",
      toString(to_create),
      " on Drive below ",
      folder,
      ", and create_folders = FALSE; check the folder and the account's access to it",
      call. = FALSE
    )
  }

  if (!isTRUE(dry_run)) {
    ## each new item is created under an id fetched for it first: Drive refuses a second item with
    ## that id, so a create that Drive kept although it failed, sent again (googledrive retries a
    ## 500 itself), cannot leave a second copy
    new <- plan$action %in% c("create", "upload")
    new_id <- rep(NA_character_, nrow(plan))
    new_id[new] <- .drive_new_ids(api, sum(new))
    ids <- c("." = folder)
    write_item <- function(i) {
      parent <- ids[[.drive_parent_key(.drive_dirname(plan$path[[i]]))]]
      name <- basename(plan$path[[i]])
      switch(
        plan$action[[i]],
        exists = plan$drive_id[[i]],
        skip = plan$drive_id[[i]],
        create = .drive_once(api, parent, name, NA_character_, function() {
          api$mkdir(name, parent, new_id[[i]])
        }),
        upload = .drive_once(api, parent, name, plan$md5[[i]], function() {
          api$upload(plan$local[[i]], parent, name, new_id[[i]])
        }),
        update = api$retry(function() api$update(plan$drive_id[[i]], plan$local[[i]]))
      )
    }
    ## folders first, top down (the plan lists a folder before the folders inside it): a file
    ## needs its folder's id
    for (i in which(plan$type == "folder")) {
      plan$drive_id[[i]] <- write_item(i)
      ids[[.drive_parent_key(plan$path[[i]])]] <- plan$drive_id[[i]]
    }
    is_file <- which(plan$type == "file")
    sends <- is_file[plan$action[is_file] %in% c("upload", "update")]
    workers <- if (.Platform$OS.type == "unix") min(as.integer(workers), length(sends)) else 1L
    plan$drive_id[is_file] <- .drive_map(
      is_file,
      write_item,
      plan$path[is_file],
      workers,
      init = api$in_fork
    )
  }
  plan$dry_run <- rep(isTRUE(dry_run), nrow(plan))
  plan$time <- rep(Sys.time(), nrow(plan))
  plan
}

#' The Drive functions drive_sync() uses
#'
#' A list of functions on the real Drive, through \pkg{googledrive}: `login()`; `user()`, the
#' logged-in address; `ls(id)`, a folder's contents (via [drive_ls_folder()], which works for an
#' account shared into a folder of a shared drive without being a member of the drive) as a data
#' frame of `name`, `id`, `md5` and `mime_type`; `mkdir(name, parent, id)` and
#' `upload(file, parent, name, id)`, which create the item under `id` (from `new_ids()`) and return
#' it; `update(id, file)`, which returns the item's Drive id; `retry(fn)`, which runs `fn()` with
#' [with_retry()]; `new_ids(n)`, `n` unused Drive ids (at most 1,000); and `in_fork()`, run in each
#' forked process before its first call, which makes that process open a new connection for each
#' request and close it after. A forked process inherits the connections \pkg{curl} keeps open for
#' the whole session, and would otherwise share them with the parent and the other processes, so
#' that one could read the answer to another's request.
#'
#' @param key `NULL`, or the path to a service-account key. With a key, `login()` logs in with that
#'   key only, never falling back to a cached personal token if it fails. With `NULL`, `login()` does
#'   nothing, and the calls run as whatever \pkg{googledrive} is logged in as
#'   (`googledrive::drive_auth()`).
#' @param retry_times,retry_wait Attempts and seconds between them, for [with_retry()].
#'
#' @return A named list of functions, for the `api` argument of [drive_sync()].
#'
#' @seealso [drive_sync()]
#' @export
drive_api <- function(key = NULL, retry_times = 3L, retry_wait = 10) {
  list(
    login = function() {
      if (!is.null(key) && nzchar(key)) {
        gargle::with_cred_funs(
          list(credentials_service_account = gargle::credentials_service_account),
          googledrive::drive_auth(path = key)
        )
      }
      invisible(TRUE)
    },
    user = function() {
      u <- googledrive::drive_user()
      if (is.null(u)) NA_character_ else u$emailAddress %||% NA_character_
    },
    ls = function(id) .drive_dribble_frame(drive_ls_folder(googledrive::as_id(id))),
    mkdir = function(name, parent, id) {
      as.character(googledrive::drive_mkdir(name, path = googledrive::as_id(parent), id = id)$id)
    },
    upload = function(file, parent, name, id) {
      as.character(
        googledrive::drive_upload(file, path = googledrive::as_id(parent), name = name, id = id)$id
      )
    },
    update = function(id, file) {
      as.character(googledrive::drive_update(googledrive::as_id(id), media = file)$id)
    },
    retry = function(fn) with_retry(fn, times = retry_times, wait = retry_wait),
    new_ids = function(n) {
      req <- googledrive::request_generate(
        "drive.files.generateIds",
        params = list(count = n, space = "drive", type = "files")
      )
      as.character(unlist(gargle::response_process(googledrive::request_make(req))$ids))
    },
    in_fork = function() {
      httr::set_config(httr::config(fresh_connect = 1L, forbid_reuse = 1L))
      invisible(TRUE)
    }
  )
}

## Stop unless the logged-in account matches `pattern`.
.drive_check_account <- function(email, pattern) {
  if (length(email) != 1L || is.na(email) || !nzchar(email) || !grepl(pattern, email)) {
    stop(
      "drive_sync(): logged in to Drive as ",
      if (length(email) == 1L && !is.na(email) && nzchar(email)) email else "nobody",
      ", not as an account matching '",
      pattern,
      "'; refusing to sync",
      call. = FALSE
    )
  }
  invisible(email)
}

## List what is on Drive below `folder`, one listing per folder: `folder`, then each of `dirs` (and
## their parents) that exists there. A folder missing on Drive, or held there more than once, is
## not listed: drive_sync_plan() creates the first and stops on the second. Returns `dir`, `name`,
## `id`, `md5` and `mime_type`.
.drive_list_tree <- function(folder, dirs, api) {
  dirs <- unique(as.character(unlist(lapply(dirs, .drive_ancestors))))
  dirs <- dirs[order(lengths(strsplit(dirs, "/", fixed = TRUE)), dirs)]
  listing <- function(id, dir) {
    out <- .drive_remote_frame(api$retry(function() api$ls(id)))
    out$dir <- rep(dir, nrow(out))
    out
  }
  found <- list(listing(folder, ""))
  for (d in dirs) {
    seen <- do.call(rbind, found)
    hit <- seen[
      seen$mime_type %in%
        .drive_folder_mime &
        seen$dir == .drive_dirname(d) &
        seen$name == basename(d),
    ]
    if (nrow(hit) == 1L) {
      found[[length(found) + 1L]] <- listing(hit$id[[1L]], d)
    }
  }
  out <- do.call(rbind, found)
  rownames(out) <- NULL
  out
}

## A dribble as the data frame drive_sync_plan() reads.
.drive_dribble_frame <- function(d) {
  res <- d$drive_resource
  pick <- function(field) {
    vapply(res, function(r) r[[field]] %||% NA_character_, character(1))
  }
  data.frame(
    name = as.character(d$name),
    id = as.character(d$id),
    md5 = pick("md5Checksum"),
    mime_type = pick("mimeType"),
    stringsAsFactors = FALSE
  )
}

## Create an item once: on a retry, first look for what the failed attempt may have left on Drive
## (an item of that name, and for a file that md5), so that retrying does not leave a duplicate.
.drive_once <- function(api, parent, name, md5, create) {
  attempt <- 0L
  api$retry(function() {
    attempt <<- attempt + 1L
    if (attempt > 1L) {
      have <- .drive_remote_frame(api$ls(parent))
      same <- if (is.na(md5)) have$mime_type %in% .drive_folder_mime else have$md5 %in% md5
      hit <- have[have$name == name & same, ]
      if (nrow(hit) == 1L) {
        return(hit$id[[1L]])
      }
    }
    create()
  })
}

## `n` unused Drive ids, fetched in requests of at most 1,000 (Drive's limit).
.drive_new_ids <- function(api, n) {
  out <- character()
  while (length(out) < n) {
    k <- min(1000L, n - length(out))
    got <- api$retry(function() api$new_ids(k))
    if (!length(got)) {
      stop("drive_sync(): Drive returned no new ids", call. = FALSE)
    }
    out <- c(out, got)
  }
  out
}

## The value of `fun(i)` for each `i` in `index` (character ids), from `workers` forked processes
## when `workers > 1`, each of which first runs `init()`. Every element is attempted; then any
## failure stops, naming the first by its `labels` entry and counting the rest. A process that died
## without a result counts as a failure.
.drive_map <- function(index, fun, labels, workers = 1L, init = function() invisible(NULL)) {
  if (workers <= 1L) {
    return(vapply(index, function(i) as.character(fun(i)), character(1)))
  }
  out <- parallel::mclapply(
    seq_along(index),
    function(k) {
      tryCatch(
        {
          init()
          as.character(fun(index[[k]]))
        },
        error = function(e) simpleError(paste0(labels[[k]], ": ", conditionMessage(e)))
      )
    },
    mc.cores = workers,
    mc.preschedule = TRUE
  )
  failed <- vapply(out, function(o) !is.character(o) || length(o) != 1L, logical(1))
  if (any(failed)) {
    first <- out[[which(failed)[1L]]]
    why <- if (inherits(first, "error")) {
      conditionMessage(first)
    } else {
      paste0(labels[[which(failed)[1L]]], ": its process ended without a result")
    }
    stop(
      sprintf(
        "drive_sync(): %d of %d files failed; the first: %s",
        sum(failed),
        length(index),
        why
      ),
      call. = FALSE
    )
  }
  unlist(out, use.names = FALSE)
}

## `remote` with the columns drive_sync_plan() reads, all character.
.drive_remote_frame <- function(remote) {
  cols <- c("dir", "name", "id", "md5", "mime_type")
  if (is.null(remote) || !nrow(remote)) {
    out <- as.data.frame(
      stats::setNames(rep(list(character()), length(cols)), cols),
      stringsAsFactors = FALSE
    )
    return(out)
  }
  remote <- as.data.frame(remote, stringsAsFactors = FALSE)
  for (col in cols) {
    remote[[col]] <- if (col %in% names(remote)) as.character(remote[[col]]) else NA_character_
  }
  remote[cols]
}

## Paths of `files` below `root`, "/"-separated; stops on a file outside `root`.
.drive_relative_paths <- function(files, root) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  abs <- normalizePath(files, winslash = "/", mustWork = TRUE)
  inside <- startsWith(abs, paste0(root, "/"))
  if (!all(inside)) {
    stop("drive_sync(): not below ", root, ": ", toString(files[!inside]), call. = FALSE)
  }
  substring(abs, nchar(root) + 2L)
}

## A destination path is relative, "/"-separated, with no empty, "." or ".." part.
.drive_valid_path <- function(p) {
  vapply(
    strsplit(p, "/", fixed = TRUE),
    function(parts) length(parts) > 0L && all(nzchar(parts) & !parts %in% c(".", "..")),
    logical(1)
  ) &
    !startsWith(p, "/") &
    !endsWith(p, "/")
}

## dirname() of a "/"-separated destination path, "" at the top.
.drive_dirname <- function(p) {
  d <- dirname(p)
  d[d == "."] <- ""
  d
}

## The folder `d` and every folder above it, top first; nothing for "".
.drive_ancestors <- function(d) {
  if (!nzchar(d)) {
    return(character())
  }
  parts <- strsplit(d, "/", fixed = TRUE)[[1L]]
  vapply(seq_along(parts), function(i) paste(parts[seq_len(i)], collapse = "/"), character(1))
}

## Name of a folder in a lookup vector: "." for the destination itself.
.drive_parent_key <- function(d) if (nzchar(d)) d else "."
