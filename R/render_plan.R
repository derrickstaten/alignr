# ---------------------------------------------------------------------------
# The render contract in the live R session (DS-1031 part B, DSN-93
# "Rendering"; the contract is docs/tech/render-contract.md).
#
# A figure whose code is in the user's own script renders here. Until
# DS-1031 only its code came: a figure made on Align web that reads
# `counts.csv` (or `csv_data__counts`, or a sheet of an .xlsx) failed once
# linked into a script. The pane now sends the shared plan (from
# @align/core's planRenderInputs) with the code; this file sets the
# figure's world up from it: a per-figure directory under tempdir() holding
# its files, the `csv_data__x` / `rds_data__x` variables in the render's
# child environment, and that directory as the working directory while the
# code runs. render.R deletes the directory afterwards.
#
# Bytes travel apart from the plan. Input files come from a byte cache on
# this side, keyed by (document id, content hash) like every byte store,
# because the pane's own storage dies with every random-port align_start().
# A miss answers `need` and the pane puts the bytes it holds, then asks
# again. Rebuilt workbooks arrive inline (base64) — they are derived, not
# stored. The pane keeps the cache under DS-1039's budget with core's
# planner, from align_data_cache_list(); ALIGN_DATA_CACHE_BUDGET is read
# here and passed through.
#
# Session data (the `.align_session.rds` a handoff captured, DS-396) is NOT
# restored here, deliberately: in the live session the user's own globals
# are the session, and copying a capture into globalenv() would overwrite
# their objects with stale ones; a capture someone else made is also an
# .rds from another person, which this session should not readRDS() on its
# own initiative (R < 4.4 deserialisation runs code, CVE-2024-27322).
# The capture's file and its variable are still set up like any input.
# ---------------------------------------------------------------------------

.ALIGN_RENDER_CONTRACT <- 1L

.align_data_cache_dir <- function() {
  file.path(tools::R_user_dir("alignr", which = "cache"), "data")
}

# Document ids and hashes become path segments, so only safe spellings.
.align_valid_doc_id <- function(x) is.character(x) && length(x) == 1 && grepl("^[A-Za-z0-9_-]{1,128}$", x)
.align_valid_hash <- function(x) is.character(x) && length(x) == 1 && grepl("^[0-9a-f]{64}$", x)

# Lower-case hex SHA-256 as a plain string (openssl keeps a class on it).
.align_sha256_hex <- function(bytes) paste(as.character(openssl::sha256(bytes)), collapse = "")

.align_cache_file <- function(doc_id, hash) file.path(.align_data_cache_dir(), doc_id, hash)

.align_now_ms <- function() round(as.numeric(Sys.time()) * 1000)

# Records the document's data level and when it was last used here, which
# the pane's budget sweep reads (DS-1039: never evict "Stored on each
# person's computer" files, least recently used first).
.align_cache_touch <- function(doc_id, level = NULL) {
  dir <- file.path(.align_data_cache_dir(), doc_id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  meta_path <- file.path(dir, "meta.json")
  meta <- tryCatch(jsonlite::fromJSON(meta_path), error = function(e) list())
  if (is.character(level) && length(level) == 1 && level %in% c("device", "document", "document-ai")) meta$level <- level
  meta$docId <- doc_id
  meta$lastOpenedAt <- .align_now_ms()
  writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE), meta_path)
  Sys.chmod(meta_path, mode = "0600")
  invisible(TRUE)
}

#' One cached input's stored string, or NULL. DS-1031.
align_data_cache_get <- function(doc_id, hash) {
  if (!.align_valid_doc_id(doc_id) || !.align_valid_hash(hash)) return(list(content = NULL))
  path <- .align_cache_file(doc_id, hash)
  if (!file.exists(path)) return(list(content = NULL))
  raw <- readBin(path, "raw", file.size(path))
  content <- rawToChar(raw)
  Encoding(content) <- "UTF-8"
  list(content = content)
}

# Align's identity hash for a text input is the SHA-256 of its NORMALISED
# text (packages/core/src/state/file/normalize.ts normalizeTextForHash: no
# BOM, LF line ends, no trailing spaces/tabs on a line, no trailing
# whitespace at the end), so `put` accepts either form, as fetchDataFile
# does. Kept in step with that function; an exotic difference (a trailing
# non-ASCII space) only makes a put refuse, never accept wrong bytes.
.align_normalize_text <- function(x) {
  x <- sub("^\ufeff", "", x, perl = TRUE)
  x <- gsub("\r\n", "\n", x, perl = TRUE)
  x <- gsub("[ \t]+(?=\n)", "", x, perl = TRUE)
  sub("\\s+$", "", x, perl = TRUE)
}

#' Stores one input's stored string under (document, hash), after checking
#' the hash is the content's SHA-256, raw or normalised (how Align names
#' every file), so a cache entry can never hold other bytes than its name
#' says. DS-1031.
align_data_cache_put <- function(doc_id, hash, content, level = NULL) {
  if (!.align_valid_doc_id(doc_id) || !.align_valid_hash(hash)) return(list(error = "Invalid document or file id."))
  if (!is.character(content) || length(content) != 1) return(list(error = "content must be a string"))
  bytes <- charToRaw(enc2utf8(content))
  if (!identical(.align_sha256_hex(bytes), hash) &&
      !identical(.align_sha256_hex(charToRaw(enc2utf8(.align_normalize_text(content)))), hash)) {
    return(list(error = "The file's contents don't match its id."))
  }
  path <- .align_cache_file(doc_id, hash)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  writeBin(bytes, tmp)
  Sys.chmod(tmp, mode = "0600")
  file.rename(tmp, path)
  .align_cache_touch(doc_id, level)
  list(ok = TRUE)
}

#' Every cached file and document record, plus the budget override, for the
#' pane's DS-1039 sweep. DS-1031.
align_data_cache_list <- function() {
  root <- .align_data_cache_dir()
  entries <- list()
  docs <- list()
  for (doc_dir in list.dirs(root, full.names = TRUE, recursive = FALSE)) {
    doc_id <- basename(doc_dir)
    if (!.align_valid_doc_id(doc_id)) next
    files <- list.files(doc_dir, pattern = "^[0-9a-f]{64}$", full.names = TRUE)
    for (f in files) entries[[length(entries) + 1]] <- list(docId = doc_id, hash = basename(f), bytes = as.numeric(file.size(f)))
    meta <- tryCatch(jsonlite::fromJSON(file.path(doc_dir, "meta.json")), error = function(e) list())
    docs[[length(docs) + 1]] <- list(docId = doc_id, level = meta$level, lastOpenedAt = meta$lastOpenedAt)
  }
  budget <- Sys.getenv("ALIGN_DATA_CACHE_BUDGET", unset = "")
  list(entries = entries, docs = docs, budgetOverride = if (nzchar(budget)) budget else NULL)
}

#' Removes cached files of one document (the budget sweep's verdict). DS-1031.
align_data_cache_remove <- function(doc_id, hashes) {
  if (!.align_valid_doc_id(doc_id)) return(list(error = "Invalid document id."))
  for (h in unlist(hashes)) if (.align_valid_hash(h)) unlink(.align_cache_file(doc_id, h))
  doc_dir <- file.path(.align_data_cache_dir(), doc_id)
  if (!length(list.files(doc_dir, pattern = "^[0-9a-f]{64}$"))) unlink(doc_dir, recursive = TRUE)
  list(ok = TRUE)
}

# A plan path is relative POSIX with no `..` (the planner never emits
# anything else); checked again because it becomes a real path here.
.align_plan_path_ok <- function(p) {
  is.character(p) && length(p) == 1 && nzchar(p) && !startsWith(p, "/") && !grepl("\\\\", p) &&
    !grepl("^[A-Za-z]:", p) && !(".." %in% strsplit(p, "/", fixed = TRUE)[[1]])
}

#' Sets one figure's world up from its render plan (DS-1031; the steps of
#' docs/tech/render-contract.md). Returns list(need = <blob ids>) when this
#' side's cache lacks input bytes (nothing is written then), list(error =)
#' for a plan it can't run, else list(dir = <figure dir or NULL>,
#' variables = <named list>). `setup` is the request's
#' {plan, inline, docId, level}, parsed without simplification.
.align_prepare_render <- function(setup) {
  plan <- setup$plan
  if (is.null(plan)) return(list(dir = NULL, variables = list()))
  if (!identical(as.integer(plan$contract), .ALIGN_RENDER_CONTRACT)) {
    return(list(error = sprintf("This figure needs a newer Align R package (render contract %s) — reinstall alignr and restart (align_stop(); align_open()).", format(plan$contract))))
  }
  missing <- unlist(plan$missing)
  if (length(missing)) return(list(error = paste0("Cannot render: missing content for files: ", paste(missing, collapse = ", "))))
  inline <- if (is.null(setup$inline)) list() else setup$inline
  doc_id <- setup$docId
  # Recorded only for a render that reads cached files, so a figure without
  # data doesn't leave an empty document folder behind.
  has_inputs <- any(vapply(plan$blobs, function(b) identical(b$kind, "input"), logical(1)))
  if (has_inputs && .align_valid_doc_id(doc_id)) .align_cache_touch(doc_id, setup$level)

  # Resolve every input blob's stored string before touching the disk.
  stored <- list()
  need <- character()
  for (b in plan$blobs) {
    if (!identical(b$kind, "input")) next
    content <- inline[[b$id]]
    if (is.null(content) && .align_valid_doc_id(doc_id) && .align_valid_hash(b$hash)) {
      content <- align_data_cache_get(doc_id, b$hash)$content
    }
    if (is.null(content)) need <- c(need, b$id) else stored[[b$id]] <- content
  }
  if (length(need)) return(list(need = need))

  blob_by_id <- list()
  for (b in plan$blobs) blob_by_id[[b$id]] <- b
  bytes_of <- function(id) {
    b <- blob_by_id[[id]]
    if (identical(b$kind, "workbook")) {
      if (is.null(inline[[id]])) stop("Couldn't rebuild the workbook ", b$fileName, ": the page didn't send it.")
      return(openssl::base64_decode(inline[[id]]))
    }
    if (identical(b$encoding, "base64")) openssl::base64_decode(stored[[id]]) else charToRaw(enc2utf8(stored[[id]]))
  }

  dir <- NULL
  written <- list()
  if (length(plan$files)) {
    root <- file.path(tempdir(), "align-render")
    dir <- file.path(root, gsub("[^A-Za-z0-9_-]", "_", as.character(plan$figureDir)))
    # Emptied, not reused, so an earlier render's figure.svg can't be taken
    # for this one's output (ALI-236).
    unlink(dir, recursive = TRUE)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    dir <- normalizePath(dir, winslash = "/")
    for (f in plan$files) {
      alias <- identical(f$role, "alias")
      ok <- tryCatch({
        if (!.align_plan_path_ok(f$path)) stop("unsafe path ", f$path)
        target <- file.path(dir, f$path)
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeBin(bytes_of(f$blob), target)
        if (!alias) written[[f$blob]] <- target
        TRUE
      }, error = function(e) {
        # ALI-275 aliases are best effort: the basename copy already landed.
        if (alias) { message("[align] couldn't write ", f$path, ": ", conditionMessage(e)); return(TRUE) }
        stop(e)
      })
    }
  }

  variables <- list()
  for (v in plan$variables) {
    if (identical(v$kind, "path")) {
      path <- written[[v$blob]]
      if (is.null(path)) {
        path <- tempfile(fileext = ".rds")
        writeBin(bytes_of(v$blob), path)
      }
      variables[[v$name]] <- path
    } else {
      variables[[v$name]] <- stored[[v$blob]]
    }
  }
  list(dir = dir, variables = variables)
}

#' The error a figure with input files shows when its code opened a project
#' file by relative path (DS-1274, option 1A of the DS-1031 decision page).
#'
#' Such a figure runs in its own folder (`tempdir()/align-render/<figure>`),
#' so a file sitting in the person's working directory isn't found, and R
#' only says "cannot open the connection" (the file's name is in a warning).
#' The rule stays; the error now says what happened and how to fix it. The
#' names come from the error and the warnings the render raised, and only
#' from messages about opening a file (so `object 'x' not found` never
#' names a file); a name counts only when it is relative, missing from the
#' figure folder and present in the original working directory, so any
#' other failure keeps its own message.
#'
#' @param err The render's error message.
#' @param warnings Warning messages raised while the code ran.
#' @param orig_wd The working directory before the render switched to `fig_dir`.
#' @param fig_dir The figure's own folder (its working directory while it ran).
#' @return The friendly message, with the original error after it in
#'   parentheses, or `err` unchanged.
.align_project_file_hint <- function(err, warnings, orig_wd, fig_dir) {
  if (!is.character(err) || length(err) != 1 || is.null(orig_wd) || is.null(fig_dir)) return(err)
  msgs <- c(err, unlist(warnings))
  msgs <- msgs[grepl("cannot open|does not exist|No such file|non-readable", msgs, ignore.case = TRUE)]
  quoted <- "['‘`\"]([^'‘’`\"]+)['’`\"]"
  for (m in msgs) {
    hits <- regmatches(m, gregexpr(quoted, m, perl = TRUE))[[1]]
    for (h in hits) {
      name <- substr(h, 2, nchar(h) - 1)
      if (!nzchar(name) || grepl("^(/|~|[A-Za-z]:|\\\\)", name)) next
      if (file.exists(file.path(fig_dir, name))) next
      if (!utils::file_test("-f", file.path(orig_wd, name))) next
      return(sprintf(
        "%s is in your project folder, but figures with input files run in their own folder. Read it with here::here(\"%s\"), or add it as an input. (%s)",
        name, name, err
      ))
    }
  }
  err
}
