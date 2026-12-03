#' Upload a folder to Google Drive
#'
#' Uploads a local folder and everything in it to Google Drive, as a folder of the same name in
#' `drive_path`, by [drive_sync()]: missing folders are created, new files uploaded, changed files
#' updated in place (keeping their Drive ids), and files Drive already has unchanged (same name and
#' MD5 checksum) are not sent again. Nothing on Drive is deleted. Only files are uploaded: an empty
#' local folder is not created on Drive.
#'
#' @param folder The local folder that is to be uploaded, given as a path e.g. with `fs::path()`.
#'   The folder and its contents are uploaded.
#'
#' @param drive_path The destination folder on Google Drive, given as a URL, file id, or dribble
#'
#' @param batch_size Deprecated and ignored: the files are sent by [drive_sync()]; pass `workers`
#'   to send them from several processes.
#'
#' @param ... Passed to [drive_sync()], e.g. `workers`, `api` or `account_pattern`.
#'
#' @return Invisibly, a dribble of the folder's files on Drive (not directories), whether they were
#'   sent now or were there already.
#'
#' @export
drive_upload_folder <- function(folder, drive_path, batch_size = lifecycle::deprecated(), ...) {
  if (lifecycle::is_present(batch_size)) {
    lifecycle::deprecate_soft(
      "0.0.24",
      "drive_upload_folder(batch_size)",
      details = "Files are sent by `drive_sync()`; use `workers` to send them from several processes."
    )
  }
  files <- fs::dir_ls(folder, recurse = TRUE, type = "file")
  plan <- drive_sync(
    files,
    root = dirname(folder),
    folder = as.character(googledrive::as_id(drive_path)),
    dry_run = FALSE,
    ...
  )
  ids <- plan$drive_id[plan$type == "file"]
  if (!length(ids)) {
    empty <- dplyr::tibble(name = character(), id = character(), drive_resource = list())
    return(invisible(googledrive::as_dribble(empty)))
  }
  invisible(googledrive::as_dribble(googledrive::as_id(ids)))
}
