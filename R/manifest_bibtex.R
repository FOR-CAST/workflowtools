## BibTeX sync for the input-data manifest.
##
## One-way export of citations from the JSON manifest to a sidecar .bib file
## (typically `citations/data-sources.bib`), deduplicated against the project's
## hand-curated bibliography (typically `citations/references.bib`). The
## sidecar is auto-generated; the curated bib is read-only as far as this
## module is concerned.

## ---- bibentry / text formatters ---------------------------------------------------------------

#' Convert a manifest record's citation to a `bibentry`
#'
#' If `record$citation$bibtex_entry` is set, that raw BibTeX string is
#' returned as a character vector (the caller can paste it into a .bib).
#' Otherwise a minimal `@misc{...}` entry is composed from the record's
#' identifying fields. Use [as_bibentry()] to obtain a structured
#' [utils::bibentry()] object instead.
#'
#' @param record A manifest record (named list).
#' @returns A character vector of BibTeX text, terminating with `}`.
#' @export
format_bibtex_entry <- function(record) {
  cit <- record$citation %||% list()
  bibtex_key <- .bib_field(cit$bibtex_key)
  key <- bibtex_key %||% record$id

  ## If the record carries a verbatim BibTeX entry, prefer it. Replace the
  ## key if `bibtex_key` was provided separately and differs.
  entry <- .bib_field(cit$bibtex_entry)
  if (!is.null(entry)) {
    entry <- trimws(entry)
    if (!is.null(bibtex_key)) {
      entry <- sub("^(@[A-Za-z]+\\{)[^,]+", paste0("\\1", bibtex_key), entry)
    }
    return(strsplit(entry, "\n", fixed = TRUE)[[1L]])
  }

  ## Otherwise compose a minimal @misc entry.
  year <- .bibtex_year(record)
  url <- .bib_field(record$source$url)
  doi <- .bib_field(cit$doi)
  version <- .bib_field(record$version_or_vintage)
  retrieved <- .bib_field(record$retrieved_at)
  lines <- c(sprintf("@misc{%s,", key), sprintf("  title = {%s},", .bibtex_escape(record$name)))
  if (!is.null(url)) {
    lines <- c(lines, sprintf("  url = {%s},", url))
  }
  if (!is.null(year)) {
    lines <- c(lines, sprintf("  year = {%s},", year))
  }
  if (!is.null(doi)) {
    lines <- c(lines, sprintf("  doi = {%s},", doi))
  }
  if (!is.null(version)) {
    lines <- c(lines, sprintf("  version = {%s},", .bibtex_escape(version)))
  }
  if (!is.null(retrieved)) {
    lines <- c(lines, sprintf("  note = {Retrieved %s},", .bibtex_escape(retrieved)))
  }
  c(lines, "}")
}

#' Convert a manifest record to a `utils::bibentry`
#'
#' Returns a structured [utils::bibentry()] object that can be formatted
#' for prose ([citation_text()]) or rendered as BibTeX by `print()`.
#' Its fields are the record's plain text: for a .bib file that LaTeX
#' typesets, use [format_bibtex_entry()], which escapes LaTeX's special
#' characters.
#'
#' @param record A manifest record.
#' @returns A `utils::bibentry`.
#' @export
as_bibentry <- function(record) {
  cit <- record$citation %||% list()
  fields <- list(
    bibtype = "Misc",
    key = .bib_field(cit$bibtex_key) %||% record$id,
    title = record$name
  )
  ## an unknown url or retrieval date is left out, not written as "NA", "" or "Retrieved NA"
  fields$url <- .bib_field(record$source$url)
  retrieved <- .bib_field(record$retrieved_at)
  if (!is.null(retrieved)) {
    fields$note <- sprintf("Retrieved %s", retrieved)
  }
  ## an unknown year is left out, never filled with today's date
  fields$year <- .bibtex_year(record)

  do.call(utils::bibentry, fields)
}

#' Format a manifest record's citation as prose
#'
#' Convenience wrapper over [as_bibentry()] + `format(..., style = "text")`.
#'
#' @param record A manifest record.
#' @returns A character vector of formatted citation text.
#' @export
citation_text <- function(record) {
  format(as_bibentry(record), style = "text")
}

## `x` with the characters LaTeX treats as special in text escaped, for the fields of a composed
## entry that a bibliography typesets: & % $ # _ take a backslash, ^ and ~ become \textasciicircum{}
## and \textasciitilde{}. A bare underscore stops biblatex with "Missing $ inserted". `x` is plain
## text, so $ is a dollar sign, not math. A character already escaped (after an odd number of
## backslashes) is left as is; braces and backslashes are left alone.
.bibtex_escape <- function(x) {
  bare <- "(?<!\\\\)((?:\\\\\\\\)*)"
  x <- gsub(paste0(bare, "([&%$#_])"), "\\1\\\\\\2", x, perl = TRUE)
  x <- gsub(paste0(bare, "\\^"), "\\1\\\\textasciicircum{}", x, perl = TRUE)
  gsub(paste0(bare, "~"), "\\1\\\\textasciitilde{}", x, perl = TRUE)
}

## `x` when it is one known value, else NULL: a field that is NA, empty or blank is left out of an
## entry, never written as "NA" or as an empty field (as utils::bibentry() drops it)
.bib_field <- function(x) {
  if (length(x) != 1L || is.na(x) || !nzchar(trimws(as.character(x)))) NULL else x
}

## Extract a 4-digit year from version_or_vintage, or NULL.
## Not from retrieved_at: that is when the data were downloaded, not when they were
## published, and a citation with a guessed year looks verified when it is not.
.bibtex_year <- function(record) {
  val <- .bib_field(record$version_or_vintage)
  if (is.null(val)) {
    return(NULL)
  }
  m <- regmatches(val, regexpr("[0-9]{4}", val))
  if (length(m)) m[1L] else NULL
}

## ---- key extraction ---------------------------------------------------------------------------

#' Extract BibTeX keys from a .bib file
#'
#' A small regex-based extractor that returns the keys of every top-level
#' `@<bibtype>{<key>,` entry in `path`. Comments and string definitions are
#' ignored. Used by [sync_manifest_to_bibtex()] to detect collisions with a
#' hand-curated bibliography.
#'
#' @param path Path to a .bib file. If the file does not exist, returns
#'   `character(0)`.
#' @returns A character vector of BibTeX keys.
#' @export
bibtex_keys_in_file <- function(path) {
  if (!file.exists(path)) {
    return(character(0))
  }
  lines <- readLines(path, warn = FALSE)
  m <- regmatches(lines, regexec("^@[A-Za-z]+\\{([^,\\s]+)", lines, perl = TRUE))
  keys <- vapply(m, function(x) if (length(x) >= 2L) x[2L] else NA_character_, character(1L))
  keys[!is.na(keys)]
}

## ---- sync orchestrator ------------------------------------------------------------------------

#' Sync manifest citations to a sidecar BibTeX file
#'
#' One-way, conservative writer. Reads the manifest and the existing
#' (curated) references bib; for every manifest record whose citation is
#' eligible, writes one BibTeX entry to `out`. Eligible means:
#'
#' - The record has a `citation` field with a `bibtex_key`.
#' - `citation$external` is not `TRUE` (records flagged `external = TRUE`
#'   live in the curated bib and are deliberately not re-exported).
#' - The `bibtex_key` is not already present in `references_bib` (warns and
#'   skips on collision so the curated bib stays the source of truth for
#'   keys it owns).
#'
#' Eligible records that share a `bibtex_key` are written once when their
#' entries are the same apart from the retrieval date in `note`, as for
#' several layers that cite one dataset through the same verbatim
#' `bibtex_entry`; the entry with the earliest retrieval date is written. A
#' composed entry's title is its record's name, so layers with names of
#' their own need that shared `bibtex_entry`, or `external = TRUE` and an
#' entry in `references_bib`. When the entries differ otherwise the sync
#' stops, naming the key and the records, since a citation of one would
#' print another.
#'
#' Records are sorted by `bibtex_key` for stable diffs. The output file
#' starts with a banner identifying it as auto-generated; do not edit it
#' by hand.
#'
#' @param manifest Path to the manifest JSON file.
#' @param out Path to the sidecar .bib file to write. Created if missing.
#' @param references_bib Path to the curated bibliography. Read for key
#'   deduplication only; never modified.
#' @param prune Logical. When `TRUE`, removes any entries already in `out`
#'   whose keys are no longer in the manifest. When `FALSE` (default), the
#'   function fully regenerates `out` from the manifest each call, which
#'   has the same effect; the argument is reserved for a future
#'   incremental-merge mode.
#'
#' @returns A list summarising the write: `written` (integer count of entries),
#'   `skipped_external` (integer count), `skipped_collision` (character
#'   vector of keys that collided with `references_bib`), invisibly.
#' @export
sync_manifest_to_bibtex <- function(
  manifest = "data/input_manifest.json",
  out = "citations/data-sources.bib",
  references_bib = "citations/references.bib",
  prune = FALSE
) {
  records <- read_input_manifest(manifest)
  curated_keys <- bibtex_keys_in_file(references_bib)

  eligible <- list()
  skipped_external <- 0L
  skipped_collision <- character(0)

  for (rec in records) {
    cit <- rec$citation
    if (is.null(cit) || is.null(.bib_field(cit$bibtex_key))) {
      next
    }
    if (isTRUE(cit$external)) {
      skipped_external <- skipped_external + 1L
      next
    }
    if (cit$bibtex_key %in% curated_keys) {
      skipped_collision <- c(skipped_collision, cit$bibtex_key)
      next
    }
    eligible[[length(eligible) + 1L]] <- rec
  }

  if (length(skipped_collision)) {
    warning(
      sprintf(
        "%d manifest record(s) skipped due to key collision with %s: %s.\n  Mark these records with citation.external = TRUE to suppress this warning.",
        length(skipped_collision),
        references_bib,
        paste(skipped_collision, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  keys <- vapply(eligible, function(r) r$citation$bibtex_key, character(1L))
  entries <- lapply(eligible, format_bibtex_entry)

  ## records that share a key: one entry when theirs are the same apart from when the data were
  ## retrieved (several layers citing one dataset), but different entries under one key would let
  ## a citation of one print another
  cited <- lapply(entries, function(e) {
    grep("^\\s*note = \\{Retrieved ", e, value = TRUE, invert = TRUE)
  })
  shared <- unique(keys[duplicated(keys)])
  differ <- shared[vapply(shared, function(k) length(unique(cited[keys == k])) > 1L, logical(1L))]
  if (length(differ)) {
    ids <- vapply(eligible, function(r) r$id %||% "?", character(1L))
    stop(
      sprintf(
        "Records in %s give one BibTeX key to different entries: %s.\n  Give each its own citation$bibtex_key before register_input() (a verbatim bibtex_entry takes that key), or mark the citation external = TRUE and cite it from the curated bibliography.",
        manifest,
        paste(
          vapply(
            differ,
            function(k) sprintf("%s (%s)", k, paste(ids[keys == k], collapse = ", ")),
            character(1L)
          ),
          collapse = "; "
        )
      ),
      call. = FALSE
    )
  }
  ## by key, and within a shared key the earliest retrieval first: the entry written
  retrieved <- vapply(
    eligible,
    function(r) as.character(.bib_field(r$retrieved_at) %||% NA_character_),
    character(1L)
  )
  first <- order(keys, retrieved, na.last = TRUE)
  keys <- keys[first]
  entries <- entries[first][!duplicated(keys)]

  banner <- c(
    paste("% AUTO-GENERATED by workflowtools::sync_manifest_to_bibtex() from", manifest),
    "% Do not edit by hand: manual edits will be overwritten on the next",
    "% pipeline run. Add new entries to the manifest and rerun the sync.",
    ""
  )

  body <- unlist(lapply(entries, c, ""))

  parent <- dirname(out)
  if (!dir.exists(parent)) {
    dir.create(parent, recursive = TRUE)
  }
  writeLines(c(banner, body), out)

  invisible(list(
    written = length(entries),
    skipped_external = skipped_external,
    skipped_collision = skipped_collision
  ))
}
