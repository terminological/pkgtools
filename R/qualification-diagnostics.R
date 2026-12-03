.qualification_public <- function(rows, pkg) {
  rows$block_kind %in% c('examples', 'rmd_chunk', 'rmd_inline') |
    (rows$block_kind == 'r' & vapply(rows$file, .qualification_is_vignette, logical(1), pkg))
}

.qualification_diagnostic_template <- function() {
  tibble::tibble(kind = character(), name = character(), package = character(), file = character(),
    start_line = integer(), start_column = integer(), start_byte = integer(), end_byte = integer(),
    block_kind = character())
}

.qualification_internal_function <- function(package, name) {
  if (!package %in% loadedNamespaces()) return(FALSE)
  namespace <- asNamespace(package)
  exists(name, namespace, inherits = FALSE) && is.function(get(name, namespace, inherits = FALSE))
}

.qualification_issues <- function(result, path, pkg, settings, private, unresolved) {
  findings <- list()
  add <- function(kind, rows) {
    if (!nrow(rows)) return(invisible(NULL))
    columns <- setdiff(names(.qualification_diagnostic_template()), 'kind')
    findings[[length(findings) + 1L]] <<- tibble::add_column(rows[, columns], kind = kind, .before = 1L)
  }
  add('private_function', private)
  add('unresolved_function', unresolved)
  rows <- result$functions[result$functions$file == path & result$functions$qualification %in% c('::', ':::'), ]
  public <- .qualification_public(rows, pkg)
  available <- paste(settings$available$package, settings$available$function_name, sep = '::')
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, ]
    own <- !is.null(pkg) && row$package == pkg$package
    index <- if (own) match(row$name, settings$current$function_name) else NA_integer_
    known_private <- if (own) !is.na(index) && !settings$current$exported[[index]] else
      !paste(row$package, row$name, sep = '::') %in% available &&
      .qualification_internal_function(row$package, row$name)
    if (public[[i]] && (row$qualification == ':::' || known_private)) {
      add('private_function', row)
      next
    }
    if (row$role != 'call') next
    valid <- if (own) !is.na(index) && (row$qualification == ':::' || settings$current$exported[[index]]) else
      if (row$qualification == ':::') .qualification_internal_function(row$package, row$name) else
        paste(row$package, row$name, sep = '::') %in% available
    if (!valid) add('unresolved_function', row)
  }
  # A bare private helper passed as a callback is also an internal API exposure,
  # but arbitrary unknown values remain outside function-call diagnostics.
  if (!is.null(pkg)) {
    names <- settings$current$function_name[!settings$current$exported]
    view <- result
    view$variables <- result$variables[result$variables$file == path, ]
    view$variables <- view$variables[!.qualification_document_bound(view$variables, settings$document), ]
    references <- source_function_references(view, stats::setNames(list(names), pkg$package))
    references <- references[.qualification_public(references, pkg), ]
    if (nrow(references)) references$package <- rep(pkg$package, nrow(references))
    add('private_function', references)
  }
  out <- dplyr::bind_rows(.qualification_diagnostic_template(), findings)
  out <- out[!duplicated(out[c('kind', 'file', 'start_byte', 'end_byte', 'name')]), ]
  out[order(out$file, out$start_byte, out$kind), ]
}

.qualification_vignette <- function(rows, pkg) {
  rows$block_kind %in% c('rmd_chunk', 'rmd_inline') |
    (rows$block_kind == 'r' & vapply(rows$file, .qualification_is_vignette, logical(1), pkg))
}

.qualification_has_warnings <- function(diagnostics, pkg) {
  any(diagnostics$kind == 'private_function' |
    (diagnostics$kind == 'unresolved_function' & !.qualification_vignette(diagnostics, pkg)))
}

.qualification_warn <- function(diagnostics, pkg = NULL) {
  for (kind in c('private_function', 'unresolved_function')) {
    rows <- diagnostics[diagnostics$kind == kind, ]
    if (kind == 'unresolved_function') rows <- rows[!.qualification_vignette(rows, pkg), ]
    if (!nrow(rows)) next
    title <- if (kind == 'private_function') 'PRIVATE PACKAGE API USED IN PUBLIC DOCUMENTATION' else
      'UNRESOLVED FUNCTION CALLS NEED ATTENTION'
    advice <- if (kind == 'private_function')
      'Export a supported API or revise the documentation. Internal access is not inserted; these expressions are unchanged.' else
      'Check for typos, missing definitions or unavailable dependencies. These calls are unchanged.'
    locations <- paste0(rows$file, ':', rows$start_line, ':', rows$start_column + 1L,
      ' [', rows$block_kind, '] ', ifelse(nzchar(rows$package), paste0(rows$package, '::'), ''), rows$name)
    cli::cli_warn(c(title, stats::setNames(locations, rep('!', length(locations))), i = advice),
      class = c(paste0('pkgtools_', kind, '_warning'), 'pkgtools_qualification_warning'), diagnostics = rows)
  }
  rows <- diagnostics[diagnostics$kind == 'unresolved_function' & .qualification_vignette(diagnostics, pkg), ]
  if (nrow(rows)) {
    labels <- ifelse(nzchar(rows$package), paste0(rows$package, '::', rows$name), rows$name)
    labels <- sort(unique(labels), method = 'radix')
    rlang::inform(paste0('Unmatched vignette functions: ', paste(labels, collapse = ', ')),
      class = 'pkgtools_vignette_unmatched_message', diagnostics = rows)
  }
  invisible(NULL)
}
