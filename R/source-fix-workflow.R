# Shared review, optimistic concurrency, and rollback for source fixers.
.source_editor_fix = function(planner, no_changes_message) {
  context = rstudioapi::getSourceEditorContext()
  if (is.null(context) || !is.character(context$id) || length(context$id) != 1L ||
    !nzchar(context$id) || !is.character(context$contents) || anyNA(context$contents) ||
    !is.character(context$path) || length(context$path) != 1L || is.na(context$path)) {
    cli::cli_abort("No source document is available in the editor.")
  }
  review = planner(context)
  if (identical(review$new, review$old)) {
    if (!identical(review$message, FALSE)) {
      message(if (is.null(review$message)) no_changes_message else review$message)
    }
    return(invisible(NULL))
  }
  merged = if (.punkmode()) review$new else merge_code(value = review$old, new = review$new)
  text = paste(unlist(merged, use.names = FALSE), collapse = "\n")
  if (identical(text, paste(review$old, collapse = "\n"))) return(invisible(NULL))

  current = tryCatch(
    rstudioapi::getSourceEditorContext(id = context$id),
    error = function(err) cli::cli_abort(
      "The editor document could not be rechecked; no contents were replaced.", parent = err
    )
  )
  if (is.null(current) || !identical(current$id, context$id) ||
    !identical(current$path, context$path) || !identical(current$contents, context$contents)) {
    cli::cli_abort("Editor document changed while preparing source edits. Run again using the current buffer; no contents were replaced.")
  }
  rstudioapi::setDocumentContents(text = text, id = context$id)
  invisible(NULL)
}

.source_write_bulk <- function(files, snapshots, description, description_path, description_snapshot, commit_message) {
  selected <- which(files$changed)
  check <- function() {
    for (i in selected) .qualification_check_snapshot(files$path[[i]], snapshots[[i]])
    .qualification_check_snapshot(description_path, description_snapshot)
  }
  check()
  .commit_if_needed(dirname(description_path), commit_message)
  check()
  written <- list()
  complete <- FALSE
  on.exit({
    if (!complete) {
      for (entry in rev(written)) {
        tryCatch(writeBin(entry$bytes, entry$path), error = function(err) {
          warning("Could not restore ", entry$path, ": ", conditionMessage(err))
        })
      }
    }
  }, add = TRUE)
  for (i in selected) {
    path <- files$path[[i]]
    .qualification_check_snapshot(path, snapshots[[i]])
    written[[length(written) + 1L]] <- list(path = path, bytes = snapshots[[i]]$bytes)
    .write_unsafe(files$content[[i]], path)
  }
  if (!is.null(description)) {
    .qualification_check_snapshot(description_path, description_snapshot)
    written[[length(written) + 1L]] <- list(path = description_path, bytes = description_snapshot$bytes)
    .write_unsafe(description, description_path)
  }
  complete <- TRUE
  invisible(NULL)
}
