# Adapted from ItemSemanticLab (tools/add_menu_icons.R), itself from AssumptionsLab.
# ES: Adaptado de ItemSemanticLab, que a su vez lo tomó de AssumptionsLab.
#
# Adds the Analyses-menu icons declared under `menuIcons:` in jamovi/0000.yaml
# to a built module.
#
# Why: jamovi loads each menu icon from inside the installed module folder
# (path relative to that folder). The compiler bundled with jamovi itself,
# the one the jamovi library uses, copies those SVG files into the module
# since 2026-11-28 ("module API: Added module icons"). The standalone
# compiler shipped with jmvtools does not yet, so a .jmo built with
# jmvtools::create() or jmvtools::install() comes without icons/ and the menu
# shows no icon. This script fills that gap and does nothing harmful when the
# icon is already there.
#
# Usage, from the repository root:
#   Rscript tools/add_menu_icons.R                       # newest *.jmo in the root
#   Rscript tools/add_menu_icons.R PLSsemLab_1.3.0.jmo
#   Rscript tools/add_menu_icons.R "<jamovi modules folder>/PLSsemLab"
#
# A .jmo argument is rewritten in place. A folder argument is treated as an
# already installed module (e.g. after jmvtools::install()) and the icons are
# copied into it; restart jamovi afterwards.
#
# ES: Añade al módulo compilado los iconos del menú Análisis declarados en
# `menuIcons:` de jamovi/0000.yaml. jamovi busca el icono dentro de la carpeta
# del módulo instalado; el compilador de jamovi (el que usa la biblioteca) los
# copia, pero el de jmvtools todavía no, así que el .jmo de jmvtools::create()
# o jmvtools::install() llega sin icons/. Se ejecuta desde la raíz del repo
# justo después de compilar; acepta un .jmo (lo reescribe) o la carpeta del
# módulo ya instalado (copia los iconos dentro; reiniciar jamovi después).

local({
  root <- getwd()
  yaml_path <- file.path(root, "jamovi", "0000.yaml")
  if (!file.exists(yaml_path))
    stop("Run this script from the repository root (jamovi/0000.yaml not found).")

  lines <- readLines(yaml_path, warn = FALSE, encoding = "UTF-8")
  name <- sub("^name:\\s*", "", grep("^name:", lines, value = TRUE)[1])
  name <- gsub("^['\"]|['\"]$", "", trimws(name))

  # Parse the `menuIcons:` mapping (top-level key, indented `group: path` lines)
  # without depending on the yaml package.
  start <- grep("^menuIcons:\\s*$", lines)
  if (length(start) == 0) {
    message("No menuIcons in jamovi/0000.yaml: nothing to do.")
    return(invisible())
  }
  icons <- character()
  for (ln in lines[-seq_len(start)]) {
    if (!grepl("^\\s+\\S", ln)) break
    val <- sub("^\\s+[^:]+:\\s*", "", ln)
    icons <- c(icons, gsub("^['\"]|['\"]$", "", trimws(val)))
  }
  icons <- unique(icons)
  for (ic in icons) {
    if (!file.exists(file.path(root, "jamovi", ic)))
      stop("Icon declared in menuIcons not found: jamovi/", ic)
  }

  args <- commandArgs(trailingOnly = TRUE)
  target <- if (length(args) >= 1) args[1] else {
    jmos <- list.files(root, pattern = "\\.jmo$", full.names = TRUE)
    if (length(jmos) == 0) stop("No .jmo found in the repository root; pass a path.")
    jmos[which.max(file.mtime(jmos))]
  }
  target <- normalizePath(target, mustWork = TRUE)

  copy_icons <- function(mod_dir) {
    for (ic in icons) {
      dest <- file.path(mod_dir, ic)
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      if (!file.copy(file.path(root, "jamovi", ic), dest, overwrite = TRUE))
        stop("Could not copy ", ic, " to ", dest)
      message("added: ", ic)
    }
  }

  if (dir.exists(target)) {
    if (!file.exists(file.path(target, "jamovi.yaml")))
      stop("Folder does not look like an installed jamovi module (no jamovi.yaml): ", target)
    copy_icons(target)
    message("Done. Restart jamovi to see the menu icon.")
    return(invisible())
  }

  # .jmo = zip archive whose single top-level folder is the module name.
  tmp <- tempfile("jmo-")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(target, exdir = tmp)
  if (!dir.exists(file.path(tmp, name)))
    stop("Unexpected .jmo layout: top-level folder '", name, "' not found.")
  copy_icons(file.path(tmp, name))

  new_jmo <- file.path(tmp, "new.jmo")
  old_wd <- setwd(tmp)
  on.exit(setwd(old_wd), add = TRUE)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zip(new_jmo, files = name, recurse = TRUE)
  } else {
    status <- utils::zip(new_jmo, files = name, flags = "-r9Xq")
    if (!identical(as.integer(status), 0L) || !file.exists(new_jmo))
      stop("Zipping failed. Install the 'zip' package (install.packages('zip')) ",
           "or make a zip program available (Rtools on Windows).")
  }
  if (!file.copy(new_jmo, target, overwrite = TRUE))
    stop("Could not overwrite ", target)
  message("Done: ", basename(target), " now includes the menu icon(s).")
})
