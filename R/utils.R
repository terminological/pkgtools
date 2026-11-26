# from rex:::escape.character
# escape a regex
.escape = function(x) {
  chars = c(
    "*",
    ".",
    "?",
    "^",
    "+",
    "$",
    "|",
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    "\\"
  )
  .sanitize(x, chars)
}

.sanitize = function(x, chars) {
  gsub(
    paste0("([\\", paste0(collapse = "\\", chars), "])"),
    "\\\\\\1",
    x,
    perl = TRUE
  )
}

.pkgtools_message = function(...) {
  if (getOption("pkgtools.verbose", FALSE)) message(...)
}


#' Safely move a file, creating backups if the target already exists
#' @noRd
.move_safe = function(file, new_file = paste0(file, ".old")) {
  if (fs::file_exists(new_file)) {
    .move_safe(file = new_file)
  }
  suppressMessages(fs::file_move(file, new_file))
  return(new_file)
}

#' Write a file ensuring a backup and git commit exist
#' @noRd
.write_safe = function(x, file, commit = "writing '%s'") {
  fs::dir_create(fs::path_dir(file))
  .commit_if_needed(file, sprintf(commit, file))

  if (inherits(x, "description")) {
    x$write(file = file)
  } else {
    if (length(x) > 1) {
      x = paste0(x, collapse = "\n")
    }
    suppressMessages(readr::write_file(x, file))
  }

  return(unname(file))
}

#' Write a file without safety checks (no backup, no commit)
#' @noRd
.write_unsafe = function(x, file) {
  if (inherits(x, "description")) {
    x$write(file = file)
  } else {
    if (length(x) > 1) {
      x = paste0(x, collapse = "\n")
    }
    suppressMessages(readr::write_file(x, file))
  }

  return(unname(file))
}

#' Write a file after interactive merge if it already exists
#' @noRd
.write_merge = function(x, file) {
  if (fs::file_exists(file)) {
    old = readr::read_file(file)
    x = merge_code(old, x, lhs = "Existing file", rhs = "Update")
  }
  readr::write_lines(x)
}

#' Escape non-ASCII characters as \uXXXX or \UXXXXXXXX sequences
#' @unit
#' testthat::expect_equal(
#'   .escape_utf8("café\tcafé"),
#'   "caf\\u00e9\tcaf\\u00e9"
#' )
#' @noRd
.escape_utf8 = function(x) {
  x %>%
    stringi::stri_escape_unicode() %>%
    stringr::str_replace_all(
      "\\\\(?:u[0-9A-Fa-f]{4}|U[0-9A-Fa-f]{8}|.)",
      function(escape) {
        # Only Unicode escapes have more than two characters.
        ifelse(
          nchar(escape) > 2L,
          escape,
          stringi::stri_unescape_unicode(escape)
        )
      }
    )
}


#' Find the latest file modification time in a directory
#'
#' @noRd
.latestchange = function(dir, exc = "[.](Rproj|Rhistory|git.*)") {
  max(c(
    as.POSIXct("1900-01-01"),
    fs::file_info(fs::dir_ls(
      dir,
      recurse = TRUE,
      type = "file",
      regexp = exc,
      invert = TRUE
    ))$modification_time
  ))
}

#' Check if punk mode is enabled (skip merge dialogs)
#' @noRd
.punkmode = function() {
  getOption("pkgtools.punk_mode", FALSE)
}

#' Get the import packages of a named package
#' @noRd
.imports = function(packagename) {
  tryCatch(
    {
      pkgload::parse_deps(
        devtools::as.package(pkgload::inst(packagename))$imports
      )$name
    },
    error = function(e) character()
  )
}
