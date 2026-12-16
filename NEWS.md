# workflowtools (development version)

# workflowtools 0.0.24

## New features

* New `drive_sync()`: a one-way sync of local files to a Google Drive folder, keeping their layout. It lists each destination folder once, skips files whose name and MD5 checksum match Drive, updates changed files in place (keeping their Drive ids, so links keep working), uploads new ones and creates missing folders; it never deletes. `dry_run = TRUE` returns the plan without writing; a retried upload first checks whether the failed attempt reached Drive, so it does not leave two copies; `workers` sends the files from several forked processes (Drive takes a few seconds per file); and `account_pattern` refuses to write unless the logged-in account matches, e.g. a service account. Unlike `drive_upload_folder()`, a second sync of unchanged files writes nothing. `drive_sync_plan()` is the planning step on its own, and `drive_api()` the Drive calls it makes, with an optional service-account key that never falls back to a cached personal token. From a downstream pipeline's upload targets.

## Enhancements

* `drive_upload_folder()` now uploads with `drive_sync()`: files Drive already has unchanged are not sent again, changed files are updated in place, and an upload that is retried does not leave two copies. It no longer uses futures; pass `workers` (through `...`) to send files from several processes. `batch_size` is deprecated and ignored. It still returns a dribble of the folder's files on Drive, now including those that were already there; an empty local folder is no longer created on Drive.

## Bug fixes

* `format_bibtex_entry()`, and so `sync_manifest_to_bibtex()`, escapes LaTeX's special characters in the title, version and note of an entry it composes from a record (not in the url or doi, which are read verbatim): `&`, `%`, `$`, `#` and `_` take a backslash, and `^` and `~` print as themselves (a character already escaped is left as is). A record name with an underscore, such as a layer name, stopped a LaTeX bibliography (biblatex) with "Missing $ inserted". A record's name is plain text, so `$` is a dollar sign, not math. `metadata_bcdata()` escapes the title and publisher of the entry it writes the same way. A verbatim `bibtex_entry` is otherwise written unchanged, as before, and `as_bibentry()` keeps the plain text, for prose.

* `metadata_bcdata()` and `extract_metadata()` no longer date the citation of a BC Data Catalogue record that has no last-modified date with the current year. The year is left out of the entry, as `as_bibentry()` and `format_bibtex_entry()` have done for an unknown year since 0.0.20, the prose citation reads "(n.d.)" in its place, and the citation is keyed on the record's id, since a `<publisher>:<year>` key needs a year. The entry now carries the retrieval date in `note`, as the entries `format_bibtex_entry()` composes do. Such a record's key changes from `<publisher>:<current year>` to its id. A record already registered in a manifest keeps its stored entry until it is extracted and registered again: regenerating the .bib alone does not change it. A last-modified date of `NA` or `""` counts as no date: `NA` no longer gives a `version_or_vintage` of `NA`, and `""` no longer stops `extract_metadata()` with an error.

* `metadata_bcdata()` no longer reuses a record cached by another version of workflowtools, so a record cached before the two fixes above is fetched again rather than served, unescaped or dated with the year it was cached, for up to 30 days.

* `sync_manifest_to_bibtex()` writes an entry that several records share under one key once, as for several layers that cite one dataset through the same verbatim `bibtex_entry` (entries that differ only in their retrieval date count as one, and the earliest is written), and stops, naming the key and the records, when records give one key to different entries. It wrote every record's entry, so two BC Data Catalogue records from one publisher and year, both keyed `<publisher>:<year>`, put two entries under one key in the bibliography, and a citation of one could print the other.

* `format_bibtex_entry()` leaves out a url, doi, version or retrieval date that is `NA`, empty or blank, as it already did for one that is missing: it wrote `version = {NA}` or `url = {}`. A `bibtex_key` or `bibtex_entry` that is `NA`, empty or blank counts as none: the key is the record's id and the entry is composed from the record, where it wrote `@misc{NA,` or an entry reading "NA"; `sync_manifest_to_bibtex()` skips a record whose key is `NA`, empty or blank, as one with no key. `as_bibentry()` leaves out an unknown retrieval date rather than writing "Retrieved NA", and the entries `metadata_bcdata()` writes leave out an empty url. A manifest read from its file holds no `NA` (the writer stores it as null), so these came from records built in R.

* `drive_sync()` with `workers > 1` no longer lets the forked processes share the connection to Google that curl keeps open in the parent, through which one process could read the answer to another's request and so put a file in the wrong folder: each forked process now opens a new connection for each request. Each new file or folder is now created under a Drive id fetched for it beforehand, so a create that Drive kept although it answered with an error (such as `500 DATA_LOSS`), and that googledrive then sent again, no longer leaves a second copy.

# workflowtools 0.0.23

## New features

* New `drive_ls_folder()`: the contents of a Drive folder, for any account that can see the folder, including one given access to a folder of a shared drive without being a member of the drive (a project service account, say). `googledrive::drive_ls()` searches within the shared drive, which Drive answers only for its members.

## Enhancements

* An input-manifest record's `source` can be `access = "restricted"`, for data shared only with named people, and then needs no `url`: recording the link would publish it. Its BibTeX entry has no `url` either.
* `description()` gains `take_snapshot`. With `FALSE`, `snapshot` must name an existing renv lockfile or Require snapshot, which is read as it is, so a project can rebuild its `DESCRIPTION` from its own `renv.lock`. With the default (`TRUE`), `description()` first writes a snapshot of the installed packages to `snapshot`, which with `snapshot = "renv.lock"` overwrites the project's lockfile.
* `write_input_manifest()` gains `keep_retrieved_at`. With `TRUE`, a record whose fields other than `retrieved_at` match the record of the same `id` already in the manifest keeps that record's `retrieved_at`, so a manifest rebuilt from a registry on every change no longer re-dates every record. The default (`FALSE`) writes every record as given.
* `drive_download_folder()` gains `skip_unchanged`. With `TRUE`, a file whose local copy already has the Drive file's MD5 checksum is not downloaded again, so a caller that refreshes a whole folder on every run (for example a `targets` target with `cue = "always"`) no longer re-transfers multi-GB files it already has. Google-native files have no checksum and are always downloaded. The default (`FALSE`) keeps the old behaviour.
* `drive_download_folder()` gains `files`: only the named files of the folder are downloaded (its subfolders are then not searched), and it stops, naming them, if the folder lacks any or holds one twice, before downloading anything. A caller then never goes on to read an old local copy of a file that was removed from Drive.

## Bug fixes

* `drive_download_folder()` and `drive_upload_folder()` now work for an account given access to a folder of a shared drive without being a member of the drive. They listed the folder with `googledrive::drive_ls()`, which Drive refuses for a non-member ("Shared drive not found"); they now list it with `drive_ls_folder()`.
* `archive_extract_once()` no longer refuses an archive holding a member of 2 GiB or more. archive 1.1.14 lists member sizes as 32-bit integers (r-lib/archive#122), so such a member was listed with a negative size, the check after extraction always failed, and the call stopped with "extraction incomplete". Sizes listed as integers are now compared modulo 2^32.

# workflowtools 0.0.22

* `download_once()` and `drive_download_once()` now download to a temporary file beside the destination and rename it into place once the download has finished. They used to skip any destination that existed and download straight into it, so a concurrent caller could find a half-written file and use it (two pipeline workers fetching the same 1.1 GB input zip: one extracted the other's partial copy), and a failed download left a partial file that every later call then skipped. `teams_download_folder()` now downloads each file the same way, so a failed download no longer leaves a partial file that a later call with `overwrite = FALSE` keeps.

# workflowtools 0.0.21

* New `project_relative_path()`: a saved file's path relative to the project root, mapped back through the project's own symlinks (an `outputs` link to shared storage, say) before falling back on a directory named like the project. It replaces the copy in SpaDES.targets, which matched folder names only and returned a wrong path when a symlink's target did not contain the project's name.

# workflowtools 0.0.20

* `info_git()` now records the latest commit in `Head`. It called `system2()` without `stdout = TRUE`, which prints git's output to the console and returns the exit status, so every receipt built by `info_project()` and `reproducibility_receipt()` carried `Head = 0` in place of the commit it was meant to identify. The receipts looked complete, and the one field that ties results to code was the one missing;
* `as_bibentry()` and `format_bibtex_entry()` no longer invent a year. When `version_or_vintage` gave no year, `.bibtex_year()` fell back to the year in `retrieved_at` -- the download date, not the publication date -- and `as_bibentry()` then fell back again to the current year. Both produced a citation whose year looked verified and was not. An unknown year is now left out, so the gap is visible in the rendered bibliography instead of hidden behind a plausible number;

# workflowtools 0.0.19

* `project_path()` now actually searches upward for the project root. The criterion was `is_rstudio_project | is_git_root | from_wd`, and `rprojroot::from_wd` matches **every** directory it is given -- so the combined criterion was satisfied at the first level tested, the search never walked up, and `project_path()` returned `getwd()` verbatim with the RStudio and git criteria as dead code. It happened to be right whenever it was called from the project root, which is where pipelines usually start, so the defect stayed invisible in exactly the situations anyone would have checked it in; called from a `tests/testthat` directory it returned that directory, and anything composing a path from it wrote somewhere no one would look. The fallback to the working directory is kept, but as a fallback -- it now applies only when neither marker is found anywhere above. `project_name()` and the deprecated `findProjectPath()` both go through it and are fixed with it;

# workflowtools 0.0.18

* `archive_extract_once()` now forces a binary-safe `encoding` while it reads and extracts. `archive::archive()` and `archive::archive_extract()` open the archive with `file(path, "rb")`, which takes its encoding from `getOption("encoding")`; under `options(encoding = "UTF-8")` a re-encoding layer is applied to a **binary** stream, libarchive misparses the ZIP, and every member's recorded size comes back as `0`. Sizes are exactly what this function compares against, so under that option every file looks short: the archive was re-extracted on **every single call**, and the post-extraction verification could never pass no matter what landed on disk. `options(encoding = "UTF-8")` is in force inside a SpaDES run, which is why this only ever bit in a pipeline and never in a standalone test. The misparse is also size-dependent -- a 929-byte zip reads correctly under either encoding while a 1.26 GB one returns all zeros -- so a small fixture cannot reproduce it; the regression test asserts the guard directly instead. Worth reporting upstream: `archive` should open its connections with `encoding = "native.enc"`;

# workflowtools 0.0.17

* `archive_extract_once()` now extracts into a staging directory and only moves members into `dir` once the whole set verifies against the archive manifest, so a failure part-way through can no longer leave a truncated file behind. Extracting in place was actively harmful rather than merely untidy: `archive::archive_extract()` opens each member `O_WRONLY|O_TRUNC`, so a complete file was destroyed the instant extraction began, and because a single short member makes the next call re-extract the *whole* archive, one interrupted run became a self-sustaining loop that re-truncated the same file on every retry. A downstream pipeline hit this on a 1.88 GB NBAC shapefile, which was left at 525 MB, then 274 MB, then 103 MB, then 0 across successive runs. Note the staging directory needs room for a second copy of the extracted members while it exists;

# workflowtools 0.0.16

* `get_module_packages()` no longer warns "no non-missing arguments to max; returning -Inf". A package may be declared in `reqdPkgs` with no version constraint at all (`"data.table"` rather than `"data.table (>= 1.14)"`), so every version in that group is `NA`; `max(..., na.rm = TRUE)` then reduced an empty vector and produced a meaningless version. Such groups now yield `NA_character_`;
* `archive_extract_once()` now decides whether to extract by comparing each wanted file against the **size recorded in the archive manifest**, not merely whether it exists, and verifies the result afterwards -- raising an error if anything is still missing or short. An interrupted extraction leaves a truncated file behind, and the previous existence-only test then treated that stub as "already extracted" on every later call, so the truncation became permanent and silent: a downstream pipeline ended up with a 1.88 GB NBAC fire-perimeter shapefile cut to 567 MB, which made GDAL log 74,178 read errors while `sf::st_read()` still returned the full feature count (the `.shx` index was intact) and the pipeline completed with historic fire summaries built from ~30% of the record. As a side benefit, `files = NULL` no longer re-extracts unconditionally -- a complete archive is now skipped;

# workflowtools 0.0.15

* `archive_extract_once()` falls back to the system `unzip` (Info-ZIP) when
  `libarchive` fails on large `ZIP64` archives.

# workflowtools 0.0.14

## Build-stamp and provenance collectors

* `build_stamp_date()` formats a one-line git/date stamp for a Quarto `date:` field.
* `build_stamp_git()` returns the short SHA, branch, and dirty flag of a repo (base R + `git` only).
* `prov_build_identity()` returns a build-identity data.frame (timestamp, optional scenario, git commit/branch).
* `prov_r_packages()` returns a data.frame of installed versions for a set of packages.
* `prov_repository_state()` returns a data.frame of HEAD, branch, and submodule status, shortened to fit PDF tables.
* `prov_toolchain()` returns a data.frame of R, GEOS/GDAL/PROJ, and Pandoc/Quarto versions.

# workflowtools 0.0.13

## Reconcile with `main`

* Carries forward functions that landed on `main` while `development`
  was working through the 0.0.10 → 0.0.12 sequence:
  - `download_once()` and `drive_download_once()` skip the download
    when the destination already exists locally.
  - `archive_extract_once()` skips re-extracting an archive whose
    files are already present.
* New `air.toml` + `.vscode/` configuration carried forward from
  `main`.
* `archive` added to `Imports`.

# workflowtools 0.0.12

## Input-data manifest

* New manifest API for tracking project input datasets in a JSON file at
  `data/input_manifest.json`:
  `register_input()` (idempotent upsert keyed by `id`),
  `read_input_manifest()`, `write_input_manifest()` (stable, sorted record
  order), `input_manifest_record()` (validated constructor),
  `input_manifest_schema()`. Manifest format carries a `@context` field for
  forward-compatible JSON-LD interpretation; current readers ignore it.
* `sync_manifest_to_bibtex()` is a one-way, conservative exporter that
  writes eligible manifest citations to a sidecar `.bib` (typically
  `citations/data-sources.bib`), deduplicated against a curated
  `references.bib`. Records marked `citation.external = TRUE` are skipped
  silently; key collisions warn and skip. `format_bibtex_entry()`,
  `bibtex_keys_in_file()`, `as_bibentry()`, and `citation_text()` cover
  the per-record formatting cases.
* `extract_metadata()` S3 generic turns a source-specific object into a
  manifest record. Methods shipped: `.character` (URL + optional HEAD
  probe for `Last-Modified`) and `.bcdc_record` (from
  `bcdata::bcdc_get_record()`). `metadata_bcdata(record_id)` is the
  user-facing wrapper -- fetch via bcdata, extract, and cache to
  `tools::R_user_dir("workflowtools", which = "cache")/metadata/` for 30
  days (override via `workflowtools.metadata_cache.ttl_days`).
* `jsonlite` promoted from Suggests to Imports. `bcdata` added to
  Suggests.

## Vignettes

* New: `input-data-manifest` walks through the full lifecycle.
* Removed: the long-obsolete `Managing large SpaDES projects` vignette.

# workflowtools 0.0.11

## Microsoft Teams / SharePoint helpers

* New `teams_*()` family for syncing project files with a Microsoft Teams
  channel's file area (the SharePoint document library), mirroring the existing
  Google Drive helpers:
  - `teams_connect()` authenticates and resolves a team/channel/root folder.
  - `teams_download_folder()` recursively mirrors a remote folder locally
    (walks the tree itself, since the built-in recursive download silently
    skips nested subfolders), with an `exclude` list.
  - `teams_upload_files()` uploads local files into a destination folder.
  - `teams_ensure_folder()` creates a (possibly nested) folder path.
  - `Microsoft365R` added to `Suggests` (guarded with `requireNamespace()`).
* New `with_retry()` retries a flaky network call with a short backoff and
  applies HTTP/1.1 hardening. The curl "HTTP2 framing layer" workaround
  previously inlined in `drive_download_folder()` / `drive_upload_folder()` is
  now centralised in the internal `.use_http11()` helper used by all three.

# workflowtools 0.0.10

## snake_case migration with prefix-grouped families

* All exported functions are renamed to snake_case. Two new families group
  related functions for discoverability:
  - **`project_*()`** for project-root accessors: `project_path()` (was
    `findProjectPath()`) and `project_name()` (was `findProjectName()`).
  - **`info_*()`** for introspection: `info_git()` (was `gitInfo()`),
    `info_submodules()` (was `submoduleInfo()`), `info_session()` (was
    `sessInfo()`), `info_spatial_libs()` (was `spatialLibs()`), and the
    aggregator `info_project()` (was `projectSessionInfo()`).
  - `reproducibility_receipt()` (was `reproducibilityReceipt()`) stays as a
    standalone wrapper that uses the `info_*()` family.
* The old camelCase names remain available as deprecation shims that emit a
  one-time-per-session warning via `lifecycle::deprecate_warn()` and delegate
  to the new names. Update callers at your own pace.
* `lifecycle` added to `Imports`. Internal helpers `modList` and `normPath`
  hard-renamed to `mod_list` and `norm_path` (not exported, no shim).

# workflowtools 0.0.9

* fix shell quoting for Windows in `gitInfo()` (#4);

# workflowtools 0.0.8

* replace `"NULL"` with `NA` in `packages_from_snapshot()` (#2);

# workflowtools 0.0.7

* add `tibble` and `tidyr` to imports;
* allow use of new `renv` lockfile format (#1);

# workflowtools 0.0.6

* add `glue` to imports;
* add internal helpers for parsing GitHub user, repo, and branch/tag ref;
* improve `use_module()` messaging and code output;

# workflowtools 0.0.5

* add `purrr` to Imports;
* add `drive_download_folder()` to recursively download Google Drive folders;

# workflowtools 0.0.4

* add `cli` to Imports for improved messaging;
* add project and machine setup helpers `setup_machine()` and `setup_project()`;
* fixed issue writing GitHub package metadata in `description()`;
* fixed and improved `get_module_packages()` to work with nested/multiple module paths;
* new function `find_modules()` to assist with module path discovery;
* added tests;
* improved documentation;

# workflowtools 0.0.3

* add `packages_from_snapshot()`, `get_module_packages()`, and `check_project_packages()`
  to compare module and project packages;
* allow user to pass existing pkg snapshot to `description()`;
* improved documentation;

# workflowtools 0.0.2

* move `Require` to Suggests;
* `description()` can use `renv` or `Require`;
* improved documentation;

# workflowtools 0.0.1

* initial version;
* moved various project utils from `SpaDES.project` since that package is no longer
  intended to be used to work with existing (large/complex) projects;
