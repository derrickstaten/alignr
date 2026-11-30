# httpuv transport for the Align RStudio addin (ALI-186 T1).
#
# Design constraints carried from the ALI-179 spike:
#  - Validate resources BEFORE binding the port: binding without content made
#    every request 500 in a way that read as "broken server", not "wrong dir".
#  - Never hard-code the port: an abandoned rsession can strand it, and
#    stopAllServers() can't reach across processes. Ask httpuv for a free one.
#  - Cache-Control: no-store on everything — the Viewer pane caches hard.
#  - R errors travel as JSON data ({error: ...}), never as thrown conditions.
#  - httpuv drives itself off later's event loop, so the console stays free —
#    that's what makes the live-session demo possible at all.

.align_state <- new.env(parent = emptyenv())

.align_json <- function(body, status = 200L) {
  list(
    status = status,
    headers = list(
      "Content-Type" = "application/json; charset=utf-8",
      "Cache-Control" = "no-store"
    ),
    body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
  )
}

.align_read_body <- function(req, simplify = TRUE) {
  raw <- req$rook.input$read()
  if (length(raw) == 0) return(list())
  jsonlite::fromJSON(rawToChar(raw), simplifyVector = simplify)
}

#' Minimal application/x-www-form-urlencoded query-string parser — httpuv
#' hands us the raw QUERY_STRING and does no parsing of its own.
.align_parse_query <- function(qs) {
  if (is.null(qs) || !nzchar(qs)) return(list())
  qs <- sub("^\\?", "", qs)
  out <- list()
  for (pair in strsplit(qs, "&", fixed = TRUE)[[1]]) {
    kv <- strsplit(pair, "=", fixed = TRUE)[[1]]
    if (length(kv) < 1 || !nzchar(kv[1])) next
    key <- utils::URLdecode(kv[1])
    out[[key]] <- if (length(kv) >= 2) utils::URLdecode(kv[2]) else ""
  }
  out
}

.align_static <- function(www_root, path) {
  rel <- sub("^/", "", path)
  if (rel == "" || rel == "/") rel <- "index.html"
  file <- normalizePath(file.path(www_root, rel), mustWork = FALSE)
  # Path traversal guard: resolved file must stay inside www_root, with a
  # separator boundary so a sibling "www2/" never counts (DS-908 #27).
  if (!.align_path_within(file, normalizePath(www_root)) || !file.exists(file)) {
    return(list(status = 404L, headers = list("Cache-Control" = "no-store"), body = "Not found"))
  }
  ext <- tolower(tools::file_ext(file))
  type <- switch(ext,
    html = "text/html; charset=utf-8",
    js = "text/javascript; charset=utf-8",
    mjs = "text/javascript; charset=utf-8",
    css = "text/css; charset=utf-8",
    svg = "image/svg+xml",
    json = "application/json",
    png = "image/png",
    woff2 = "font/woff2",
    "application/octet-stream"
  )
  list(
    status = 200L,
    headers = list("Content-Type" = type, "Cache-Control" = "no-store"),
    body = readBin(file, "raw", file.info(file)$size)
  )
}

#' A fresh per-launch secret for the pane (DS-908, audit finding #2): 32 random
#' bytes from openssl, hex-encoded. base R's RNG is not a cryptographic source.
.align_nonce_new <- function() {
  paste(as.character(openssl::rand_bytes(32)), collapse = "")
}

#' The only requests served without the pane secret: the bundle itself (DS-908).
#' Everything else either runs R, touches files, or hands out a credential.
.align_is_static_request <- function(method, path) {
  identical(method, "GET") && (
    path %in% c("/", "/index.html", "/build-stamp.json", "/favicon.ico") ||
      startsWith(path, "/assets/") || startsWith(path, "/fonts/")
  )
}

#' Whether a request carries this launch's secret in X-Align-Nonce (DS-908,
#' audit finding #2).
#'
#' Until DS-908 the 127.0.0.1 bind was the only control, and it can't tell the
#' user's own Viewer pane from another OS account on a shared RStudio Server
#' host, or from a web page posting text/plain to the loopback port: any of them
#' could POST /render (arbitrary R in this session) or GET /auth/token. The
#' secret reaches the pane only through the URL fragment align_start() returns,
#' which browsers never send over the network. Requiring it as a custom header
#' also forces a CORS preflight for any cross-origin caller, which this server
#' never approves. Digests are compared rather than the raw strings so the
#' comparison doesn't leak a matching prefix through timing.
.align_nonce_ok <- function(req) {
  expected <- .align_state$nonce
  got <- req$HTTP_X_ALIGN_NONCE
  if (is.null(expected) || !is.character(got) || length(got) != 1L || !nzchar(got)) return(FALSE)
  identical(as.character(openssl::sha256(got)), as.character(openssl::sha256(expected)))
}

.align_app <- function(www_root) {
  list(call = function(req) {
    path <- req$PATH_INFO
    method <- req$REQUEST_METHOD
    if (!.align_is_static_request(method, path) && !.align_nonce_ok(req)) {
      return(.align_json(list(error = "Forbidden"), status = 403L))
    }
    tryCatch({
      if (method == "GET" && path == "/ready") {
        return(.align_json(list(ready = TRUE, r = R.version.string)))
      }
      if (method == "GET" && path == "/vars") {
        return(.align_json(list(vars = align_list_session_data())))
      }
      if (method == "GET" && startsWith(path, "/var/")) {
        return(.align_json(align_preview_session_data(utils::URLdecode(sub("^/var/", "", path)))))
      }
      if (method == "POST" && path == "/render") {
        # Unsimplified (DS-1031): the render plan's arrays of objects must
        # stay lists, not become data frames.
        b <- .align_read_body(req, simplify = FALSE)
        return(.align_json(align_render_svg(
          code = b$code,
          width_inches = if (is.null(b$widthInches)) 6 else as.numeric(b$widthInches),
          height_inches = if (is.null(b$heightInches)) 4 else as.numeric(b$heightInches),
          font_scale = if (is.null(b$fontScale)) 1 else as.numeric(b$fontScale),
          setup = b$setup
        )))
      }
      # ── Data byte cache (DS-1031, render_plan.R) ─────────────────────────
      if (method == "GET" && path == "/data-cache/get") {
        qs <- .align_parse_query(req$QUERY_STRING)
        return(.align_json(align_data_cache_get(qs$docId, qs$hash)))
      }
      if (method == "POST" && path == "/data-cache/put") {
        b <- .align_read_body(req)
        return(.align_json(align_data_cache_put(b$docId, b$hash, b$content, b$level)))
      }
      if (method == "GET" && path == "/data-cache/list") {
        return(.align_json(align_data_cache_list()))
      }
      if (method == "POST" && path == "/data-cache/remove") {
        b <- .align_read_body(req)
        return(.align_json(align_data_cache_remove(b$docId, b$hashes)))
      }
      if (method == "GET" && path == "/doc/list") {
        # wd rides along (DS-390): the Open menu shows WHICH directory the
        # listing is scoped to, so an empty list explains itself after a
        # setwd() instead of reading as "my file is gone".
        return(.align_json(list(docs = align_list_docs(), wd = getwd())))
      }
      if (method == "GET" && startsWith(path, "/doc/read/")) {
        return(align_read_doc(utils::URLdecode(sub("^/doc/read/", "", path))))
      }
      if (method == "POST" && path == "/doc/write") {
        b <- .align_read_body(req)
        return(.align_json(align_write_doc(b$name, b$content)))
      }
      if (method == "POST" && path == "/export/write") {
        # Export menu (ALI-186): binary PNG/PDF/ZIP/PPTX bytes,
        # base64-transported since the request body here is JSON text — see
        # export.R's header comment for why this can't reuse /doc/write.
        b <- .align_read_body(req)
        return(.align_json(align_write_export(b$name, b$contentBase64)))
      }
      if (method == "GET" && startsWith(path, "/file/stat")) {
        qs <- .align_parse_query(req$QUERY_STRING)
        return(.align_json(align_stat_file(if (is.null(qs$path)) "" else qs$path)))
      }
      if (method == "GET" && startsWith(path, "/file/read")) {
        qs <- .align_parse_query(req$QUERY_STRING)
        return(.align_json(align_read_file(if (is.null(qs$path)) "" else qs$path)))
      }
      if (method == "GET" && path == "/file/active") {
        return(.align_json(align_active_document_state()))
      }
      if (method == "POST" && path == "/annotate") {
        # DS-423: a body with a line range tracks that range (the "Your
        # code" list); no body falls back to the editor selection.
        b <- tryCatch(.align_read_body(req), error = function(e) list())
        if (!is.null(b$startLine) && !is.null(b$endLine)) {
          return(.align_json(align_annotate_range(b$startLine, b$endLine)))
        }
        return(.align_json(align_annotate_selection()))
      }
      if (method == "GET" && path == "/annotate/pending") {
        return(.align_json(align_drain_pending_annotations()))
      }
      if (method == "GET" && path == "/annotate/context") {
        return(.align_json(align_get_editor_context()))
      }
      if (method == "POST" && path == "/insert-figure") {
        # DS-449: every plugin add path writes its figure into the script.
        b <- .align_read_body(req)
        return(.align_json(align_insert_figure(b$code, b$label, isTRUE(b$allowNew))))
      }
      if (method == "POST" && path == "/apply-edit") {
        b <- .align_read_body(req)
        return(.align_json(align_apply_file_edit(b$filePath, b$markerId, b$code)))
      }
      if (method == "GET" && startsWith(path, "/chat-history/")) {
        return(.align_json(align_get_chat_history(utils::URLdecode(sub("^/chat-history/", "", path)))))
      }
      if (method == "POST" && path == "/chat-history") {
        b <- .align_read_body(req)
        return(.align_json(align_set_chat_history(b$docId, b$json)))
      }
      if (method == "GET" && startsWith(path, "/store/list")) {
        # DS-1033: the pane's durable store (store.R) — a cloud document's
        # unsent edits must outlive this session's random-port origin.
        qs <- .align_parse_query(req$QUERY_STRING)
        return(.align_json(align_store_list(if (is.null(qs$prefix)) "" else qs$prefix)))
      }
      if (method == "POST" && path == "/store/set") {
        b <- .align_read_body(req)
        return(.align_json(align_store_set(b$key, b$value)))
      }
      if (method == "GET" && path == "/chat-connection") {
        return(.align_json(align_get_chat_connection()))
      }
      if (method == "POST" && path == "/chat-connection") {
        b <- .align_read_body(req)
        # An empty body clears — the pane's Disconnect action. The server is
        # never taken from the pane (DS-452).
        if (is.null(b$token)) {
          return(.align_json(align_clear_chat_connection()))
        }
        return(.align_json(align_set_chat_connection(align_server_config()$serverUrl, b$token)))
      }
      # ── OAuth sign-in (DS-273) ──────────────────────────────────────────
      # The pane can't run the flow itself (no system browser, no durable
      # storage), so it drives these five endpoints and the R side owns the
      # credential. Only /auth/token ever hands a secret to the pane, and it
      # is the short-lived access token — never the refresh token.
      if (method == "GET" && path == "/auth/config") {
        # Which Align this plugin talks to (DS-452) — resolved here, never
        # chosen in the pane.
        return(.align_json(align_server_config()))
      }
      if (method == "GET" && path == "/auth/status") {
        return(.align_json(align_oauth_status()))
      }
      if (method == "POST" && path == "/auth/signin") {
        b <- .align_read_body(req)
        return(.align_json(align_signin(mode = if (identical(b$mode, "code")) "code" else "loopback")))
      }
      if (method == "POST" && path == "/auth/code") {
        b <- .align_read_body(req)
        return(.align_json(align_oauth_submit_code(b$code)))
      }
      if (method == "POST" && path == "/auth/signout") {
        return(.align_json(align_signout()))
      }
      if (method == "GET" && path == "/auth/token") {
        return(.align_json(align_oauth_access_token()))
      }
      if (method == "POST" && path == "/storage") {
        # DS-1033: presigned storage requests the pane can't make itself
        # (the bucket's CORS doesn't cover its loopback origin) — see
        # storage_proxy.R for what is and isn't allowed.
        return(.align_storage_proxy(req))
      }
      if (method == "POST" && path == "/open-web") {
        # Tier A "Open in Align web" (ALI-273): the Viewer pane can't reliably
        # open the system browser itself, so the host asks the R side to.
        # http(s) only — this must never become a general command runner.
        # DS-908 hardening H40: only pages on the Align server this plugin
        # is configured for (align_server_config()), which is all the pane
        # ever opens (`<server>/editor?doc=...`).
        b <- .align_read_body(req)
        url <- as.character(b$url)
        if (!.align_open_web_allowed(url, align_server_config()$serverUrl)) {
          return(.align_json(list(error = "Only Align pages can be opened."), status = 400L))
        }
        utils::browseURL(url)
        return(.align_json(list(ok = TRUE)))
      }
      # DS-908 (audit lead N19): there is no /file/describe-rds any more. It
      # ran readRDS() on document-supplied bytes, with a script the caller
      # sent, in the person's own R session; the Data tab's .rds preview now
      # runs in Align's sandboxed R (packages/rstudio-host/src/rds-preview.ts).
      if (method == "POST" && path == "/handoff/capture") {
        # DS-396: the slice of the live session one figure's code depends
        # on, for the host to attach before the handoff save. See handoff.R.
        b <- .align_read_body(req)
        return(.align_json(align_capture_session(as.character(b$code))))
      }
      if (method == "POST" && path == "/install") {
        b <- .align_read_body(req)
        pkg <- as.character(b$name)
        # DS-908 hardening H41: a CRAN-style package name and nothing else,
        # so install.packages never sees a path, URL or vector of names.
        if (!.align_valid_package_name(pkg)) {
          return(.align_json(list(error = "That isn't a valid R package name."), status = 400L))
        }
        if (!align_package_installed(pkg)) {
          utils::install.packages(pkg)
        }
        return(.align_json(list(installed = align_package_installed(pkg))))
      }
      .align_static(www_root, path)
    }, error = function(e) {
      .align_json(list(error = conditionMessage(e)), status = 500L)
    })
  })
}

#' Whether POST /open-web may open `url` (DS-908 hardening H40): a single
#' http(s) URL whose origin (scheme, host and port, compared exactly, so no
#' userinfo or lookalike host gets through) is the configured Align server's,
#' with no whitespace or control characters. The route exists only for "Open
#' in Align web"; before this it opened any http(s) URL a caller sent, which
#' made the R session a launcher for arbitrary pages.
.align_open_web_allowed <- function(url, server_url) {
  if (!is.character(url) || length(url) != 1 || is.na(url)) return(FALSE)
  if (grepl("[[:space:][:cntrl:]]", url)) return(FALSE)
  origin_of <- function(u) {
    m <- regmatches(u, regexec("^(https?)://([^/?#]+)([/?#].*)?$", u))[[1]]
    if (length(m) == 0) return(NA_character_)
    tolower(paste0(m[2], "://", m[3]))
  }
  want <- origin_of(sub("/+$", "", server_url))
  got <- origin_of(url)
  !is.na(want) && !is.na(got) && identical(got, want)
}

#' Whether `name` is a valid R package name (DS-908 hardening H41): letters,
#' digits and dots, starting with a letter, not ending with a dot, at least two
#' characters. POST /install hands it straight to install.packages().
.align_valid_package_name <- function(name) {
  is.character(name) && length(name) == 1 && !is.na(name) &&
    grepl("^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$", name)
}

#' Start the Align server. Returns the URL to open, which carries this launch's
#' pane secret in its fragment (`#align-nonce=...`, DS-908): open exactly this
#' URL, because the bare origin can load the bundle but not call the server.
#'
#' @param www_root Directory holding the built rstudio-host bundle. Defaults to
#'   the installed package's inst/www; a source-tree path works for dev.
#' @param port Optional; a free port is chosen when NULL (see header).
align_start <- function(www_root = system.file("www", package = "alignr"), port = NULL) {
  cfg <- align_server_config()
  if (isTRUE(cfg$overridden)) {
    message("alignr: ALIGNR_SERVER is set - this plugin talks to ", cfg$serverUrl, ", not alignfigures.com.")
  }
  if (!nzchar(www_root) || !file.exists(file.path(www_root, "index.html"))) {
    stop(
      "Align bundle not found (no index.html in '", www_root, "'). ",
      "Build packages/rstudio-host and copy dist/ into r-package/inst/www ",
      "before starting — refusing to bind a port with nothing to serve."
    )
  }
  .align_check_bundle_freshness(www_root)
  .align_check_release_version(www_root)
  align_stop()
  if (is.null(port)) port <- httpuv::randomPort()
  .align_state$nonce <- .align_nonce_new()
  .align_state$server <- httpuv::startServer("127.0.0.1", port, .align_app(www_root))
  .align_state$url <- sprintf("http://127.0.0.1:%d/#align-nonce=%s", port, .align_state$nonce)
  message("Align server: ", .align_state$url, " (lives with this R session; align_stop() to end)")
  invisible(.align_state$url)
}

#' Stop the Align server, if running.
align_stop <- function() {
  if (!is.null(.align_state$server)) {
    httpuv::stopServer(.align_state$server)
    .align_state$server <- NULL
    .align_state$url <- NULL
    .align_state$nonce <- NULL
  }
  invisible(NULL)
}
