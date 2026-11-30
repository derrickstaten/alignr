# Align's shipped fonts in local R (DS-1184).
#
# Why: the web draws an R figure in WebR with Align's shipped fonts
# (packages/core/src/wasm/webr-fonts.ts, DS-828). Local R only had the
# computer's fonts, so `family = "EB Garamond"` on a Mac without it matched
# Helvetica, svglite wrote "Helvetica" into the SVG, and the plugin page drew
# Helvetica where the web drew EB Garamond (measured by
# scripts/plugin-parity/run.sh, DS-1032).
#
# The files are already on this computer: the RStudio pane build bundles
# every shipped face into inst/www/fonts/ for the pane's own @font-face rules
# (DS-432; downloaded and sha256-checked from the pinned mirrors, DS-832),
# with fonts/manifest.json mapping each family to its files (DS-1184). So
# nothing is downloaded here; R registers those files once per session:
#
#  - open families (Inter, EB Garamond, ...) via systemfonts::register_font(),
#    under their own names, where the computer has no font of that name
#    (register_font refuses an existing name), and in svglite `user_fonts`
#    under their own names, so a render measures with the shipped file even
#    where the computer has its own copy (DS-1263: an installed Merriweather
#    measured differently from the web's, 12.6% of ink different);
#  - the stand-ins (Arial, Times New Roman, Courier New, their aliases and
#    R's sans/serif/mono generics) as svglite `user_fonts`: measured with the
#    metric-identical Croscore file, written under the name the code used,
#    exactly the table WebR passes (svgliteUserFonts), so the SVG says
#    "Arial" for `sans` as it does on the web.
#
# Fails soft: no bundle (an alignr installed without its pane build) or a
# registration error leaves figures on the computer's fonts, with one
# message per session. A render never fails because of fonts.

.align_fonts <- new.env(parent = emptyenv())

#' The svglite `user_fonts` table for a plugin render, registering the open
#' shipped families first on the session's first render. DS-1184.
#'
#' @return A list for `svglite::svglite(user_fonts = )`; `list()` when the
#'   fonts are unavailable, which is svglite's own default.
#' @noRd
.align_plugin_fonts <- function() {
  if (!is.null(.align_fonts$user_fonts)) return(.align_fonts$user_fonts)
  .align_fonts$user_fonts <- list()
  tryCatch({
    .align_fonts$user_fonts <- .align_register_shipped_fonts(.align_fonts_dir())
  }, error = function(e) {
    .align_fonts_note(conditionMessage(e))
  })
  .align_fonts$user_fonts
}

#' Where the pane build put the shipped faces: inst/www/fonts in this
#' package (installed, or a pkgload checkout with the pane built). DS-1184.
#' @noRd
.align_fonts_dir <- function() {
  system.file("www", "fonts", package = "alignr")
}

#' One message per session that figures fall back to this computer's
#' fonts, so a missing bundle is visible without repeating on every render.
#' DS-1184.
#' @noRd
.align_fonts_note <- function(why) {
  if (isTRUE(.align_fonts$noted)) return(invisible())
  .align_fonts$noted <- TRUE
  message("Align: figures use this computer's fonts, not Align's shipped fonts (", why, ").")
  invisible()
}

#' Registers the open families from `dir` and returns the stand-ins'
#' svglite `user_fonts` table. Split from `.align_plugin_fonts` so tests can
#' point it at any folder holding a manifest. DS-1184.
#' @noRd
.align_register_shipped_fonts <- function(dir) {
  manifest <- if (nzchar(dir)) file.path(dir, "manifest.json") else ""
  if (!nzchar(manifest) || !file.exists(manifest)) {
    stop("this alignr has no bundled fonts; rebuild the pane with npm run build --workspace=@align/rstudio-host")
  }
  m <- jsonlite::fromJSON(manifest, simplifyVector = FALSE)
  faces <- c("plain", "bold", "italic", "bolditalic")
  existing <- unique(c(systemfonts::system_fonts()$family, systemfonts::registry_fonts()$family))
  generic <- c(sans = "sans", serif = "serif", mono = "mono")
  user_fonts <- list()
  for (fam in m$families) {
    files <- vapply(faces, function(k) file.path(dir, fam$faces[[k]]), character(1))
    if (!all(file.exists(files))) {
      .align_fonts_note(paste("missing files for", fam$family))
      next
    }
    if (is.null(fam$standIn)) {
      if (!(fam$family %in% existing)) {
        tryCatch(
          systemfonts::register_font(fam$family, plain = files[["plain"]], bold = files[["bold"]],
                                     italic = files[["italic"]], bolditalic = files[["bolditalic"]]),
          error = function(e) .align_fonts_note(paste(fam$family, conditionMessage(e)))
        )
      }
      # DS-1263: svglite measures with the shipped file even when the
      # computer has its own copy (an installed Merriweather or Roboto of
      # another version), as WebR does; the SVG keeps the family's name.
      spec <- lapply(faces, function(k) list(alias = fam$family, file = files[[k]]))
      names(spec) <- faces
      user_fonts[[fam$family]] <- spec
    } else {
      # R's generic draws with the Microsoft name (WebR's standInNames), each
      # Microsoft name and alias keeps its own name in the SVG.
      names_in_code <- c(fam$family, unlist(fam$aliases))
      entries <- c(fam$family, names_in_code)
      names(entries) <- c(generic[[fam$category]], names_in_code)
      for (r_name in names(entries)) {
        spec <- lapply(faces, function(k) list(alias = entries[[r_name]], file = files[[k]]))
        names(spec) <- faces
        user_fonts[[r_name]] <- spec
      }
    }
  }
  user_fonts
}
