#' Import a standalone for use in vignettes
#'
#' Copies a standalone into `vignettes/` and updates the managed block in
#' `vignettes/setup.R`. Source the script in a setup chunk with
#' `source("setup.R", local = TRUE)` to check package requirements and load
#' the standalones in dependency order. From the project root, use
#' `source("vignettes/setup.R", local = TRUE, chdir = TRUE)`.
#'
#' If the project has a DESCRIPTION, package requirements are added to
#' Suggests unless the package is already a required dependency. In an
#' analysis project, the setup script checks the packages in the current R
#' library.
#'
#' YAML `imports:` and `suggests:` fields both contribute package requirements,
#' using the same package/version syntax. Both are added to Suggests and checked
#' by `setup.R`; the distinction only changes dependency placement for
#' [use_standalone()] imports into a package's R directory.
#'
#' Vignette standalones may reuse dependencies already imported into `R/`.
#' Other dependencies are imported into `vignettes/`. An R standalone
#' cannot depend on a vignette standalone. Duplicate names, different
#' sources for the same file, cycles, and unresolved dependencies stop
#' the import before files are written.
#'
#' @param repo_spec GitHub repository in `OWNER/REPO` form.
#' @param file Standalone filename. The `standalone-` prefix and `.R`
#'   extension are optional. Omit it to select a file interactively.
#' @param ref Branch, tag, or commit. Omit it to prefer a matching local
#'   checkout before reading the repository's default branch on GitHub.
#' @param host Optional GitHub API URL, passed to [gh::gh()].
#' @param git_dir Directory containing local Git repositories.
#' @concept standalone
#' @returns Invisible NULL. Called for its effects on project files.
#' @export
#' @examples
#' if (FALSE) {
#'   use_standalone_vignette("terminological/ggrrr", "codegen")
#' }
use_standalone_vignette = function(
  repo_spec,
  file = NULL,
  ref = NULL,
  host = NULL,
  git_dir = fs::path_home("Git")
) {
  wd = here::here()
  plan = plan_standalone_import(
    wd, "vignettes", repo_spec, file, ref, host, git_dir
  )
  setup = prepare_vignette_setup(wd, plan)
  description = vignette_suggests(setup$description, setup$requirements)

  write_vignette_import(plan, setup, description)
  invisible(NULL)
}

# Build the complete graph in memory so conflicts never leave a partial import.
plan_standalone_import = function(wd, directory, repo_spec, file, ref, host, git_dir) {
  files = list()
  for (folder in c("R", "vignettes")) {
    path = fs::path(wd, folder)
    if (!fs::dir_exists(path)) next
    installed_files = fs::dir_ls(
      path, type = "file", regexp = "/import-standalone-[^/]+\\.[Rr]$"
    )
    for (installed in installed_files) {
      name = sub("^import-", "", basename(installed))
      record = standalone_record(name, folder, readr::read_lines(installed), wd)
      if (!is.null(files[[name]])) {
        cli::cli_abort("Standalone filename conflict: {files[[name]]$relative} and {record$relative}.")
      }
      files[[name]] = record
    }
  }

  pending = character()
  fetch = function(file, folder, parent = NULL) {
    source = tryCatch(
      read_standalone_source(repo_spec, file, ref, host, git_dir, folder),
      error = function(err) {
        if (is.null(parent)) stop(err)
        cli::cli_abort(
          "{parent} requires standalone {file}, which could not be imported.",
          parent = err
        )
      }
    )
    name = source$name
    record = standalone_record(name, folder, source$lines, wd)
    existing = files[[name]]
    if (!is.null(existing) && existing$folder != folder) {
      cli::cli_abort("{name} is already imported at {existing$relative}.")
    }
    if ((!is.null(existing) && !identical(existing$origin, record$origin)) ||
        (is.null(existing) && file.exists(record$path))) {
      cli::cli_abort("Standalone source conflict at {record$relative}. Move or remove the existing file before importing {record$origin}.")
    }

    files[[name]] <<- record
    pending <<- c(pending, name)
    name
  }

  root = fetch(file, directory)
  order = character()
  visit = function(name, chain = character()) {
    if (name %in% chain) {
      cli::cli_abort("Standalone dependency cycle: {paste(c(chain, name), collapse = ' -> ')}.")
    }
    if (name %in% order) return(invisible(NULL))

    record = files[[name]]
    for (dependency in record$dependencies) {
      if (is.null(files[[dependency]])) {
        if (!name %in% pending) {
          cli::cli_abort("{record$relative} requires missing standalone {dependency}.")
        }
        fetch(dependency, record$folder, record$relative)
      }
      other = files[[dependency]]
      if (record$folder == "R" && other$folder == "vignettes") {
        cli::cli_abort("{record$relative} cannot depend on vignette standalone {other$relative}.")
      }
      if (nzchar(record$origin) && nzchar(other$origin) &&
          record$origin != other$origin) {
        cli::cli_abort("Standalone source conflict: {record$relative} requires {dependency} from {record$origin}, but {other$relative} is from {other$origin}.")
      }
      if (directory == "R" && name %in% pending && !dependency %in% pending &&
          nzchar(other$origin) && identical(other$origin, record$origin)) {
        fetch(dependency, "R", record$relative)
      }
      visit(dependency, c(chain, name))
    }
    order <<- c(order, name)
  }

  visit(root)
  for (name in names(files)) visit(name)
  list(files = files[order], pending = intersect(order, pending))
}

standalone_record = function(name, folder, lines, wd) {
  relative = paste0(folder, "/import-", name)
  metadata = .parse_yaml(lines)
  depends = metadata$dependencies
  if (identical(depends, list())) depends = NULL
  if (!is.null(depends) && !is.character(depends)) {
    cli::cli_abort("Invalid standalone dependencies in {relative}. Supply standalone filenames.")
  }
  origins = sub("^# Source: ", "", grep("^# Source: ", lines, value = TRUE))
  list(
    folder = folder, relative = relative, path = fs::path(wd, relative),
    origin = sub("/R/standalone-[^/]+$", "", paste(utils::head(origins, 1L), collapse = "")),
    dependencies = unique(vapply(depends, standalone_source_name, "")),
    imports = standalone_package_imports(metadata$imports, relative),
    suggests = standalone_package_imports(metadata$suggests, relative), lines = lines
  )
}

write_standalone_imports = function(plan) {
  for (record in plan$files[plan$pending]) {
    fs::dir_create(dirname(record$path))
    readr::write_lines(record$lines, record$path)
  }
}

prepare_vignette_setup = function(wd, plan) {
  vignette_names = names(Filter(function(x) x$folder == "vignettes", plan$files))
  if (!length(vignette_names)) return(NULL)

  # Follow only the R helpers used by one or more vignette standalones.
  required = vignette_names
  for (name in rev(names(plan$files))) {
    if (name %in% required) {
      required = union(required, plan$files[[name]]$dependencies)
    }
  }
  records = plan$files[names(plan$files) %in% required]
  r_files = Filter(function(x) x$folder == "R", records)
  paths = function(files) unname(vapply(files, function(x) x$relative, ""))

  all_requirements = vignette_requirements(plan$files)
  requirements = if (length(records) == length(plan$files)) {
    all_requirements
  } else {
    vignette_requirements(records)
  }
  description = fs::path(wd, "DESCRIPTION")
  package = if (fs::file_exists(description)) {
    declared = desc::desc_get_deps(file = description)
    for (name in intersect(names(all_requirements), declared$package)) {
      vignette_versions(name, c(
        all_requirements[[name]],
        declared$version[declared$package == name]
      ))
    }
    desc::desc_get_field("Package", file = description)
  } else NULL

  setup = fs::path(wd, "vignettes", "setup.R")
  lines = if (fs::file_exists(setup)) readr::read_lines(setup) else character()
  start = "# Start pkgtools vignette standalones ----"
  end = "# End pkgtools vignette standalones ----"
  begin = which(lines == start)
  finish = which(lines == end)
  managed = c(
    start,
    vignette_setup_lines(
      requirements, vapply(r_files, function(x) paste0("../", x$relative), ""),
      basename(paths(records[vignette_names])), package
    ),
    end
  )
  if (length(begin) == 0L && length(finish) == 0L) {
    lines = c(lines, if (length(lines)) "", managed)
  } else if (length(begin) == 1L && length(finish) == 1L && begin < finish) {
    lines = c(lines[seq_len(begin - 1L)], managed, lines[seq_along(lines) > finish])
  } else {
    cli::cli_abort("Conflicting pkgtools markers in {setup}. Repair the managed block before importing.")
  }
  list(path = setup, lines = lines, description = description, requirements = requirements)
}

write_vignette_setup = function(setup) {
  if (!is.null(setup)) {
    fs::dir_create(dirname(setup$path))
    readr::write_lines(setup$lines, setup$path)
  }
}

write_vignette_import = function(plan, setup, description) {
  paths = c(
    vapply(plan$files[plan$pending], function(record) record$path, ""),
    setup$path,
    if (!is.null(description)) setup$description
  )
  backup = withr::local_tempdir()
  saved = file.path(backup, seq_along(paths))
  existed = file.exists(paths)
  fs::file_copy(paths[existed], saved[existed])
  complete = FALSE
  on.exit({
    if (!complete) {
      restored = file.copy(saved[existed], paths[existed], overwrite = TRUE)
      if (!all(restored)) {
        warning("Could not restore: ", paste(paths[existed][!restored], collapse = ", "))
      }
      unlink(paths[!existed], expand = FALSE)
    }
  }, add = TRUE, after = FALSE)

  write_standalone_imports(plan)
  write_vignette_setup(setup)
  if (!is.null(description)) {
    description$write(setup$description)
  }
  complete = TRUE
}

vignette_setup_lines = function(requirements, r_files, vignette_files, package) {
  # Serialize data as R literals rather than interpolating raw filenames.
  style_text(c(
    "local({",
    paste0("  requirements <- ", deparse1(requirements)),
    paste0("  r_files <- ", deparse1(r_files)),
    paste0("  vignette_files <- ", deparse1(vignette_files)),
    paste0("  package <- ", deparse1(package)),
    "  target <- parent.env(environment())",
    "  for (pkg in names(requirements)) {",
    "    versions <- requirements[[pkg]]",
    "    installed <- requireNamespace(pkg, quietly = TRUE)",
    "    if (installed) {",
    "      version <- getNamespaceVersion(pkg)",
    "      for (requirement in setdiff(versions, '*')) {",
    "        parts <- strsplit(requirement, ' ', fixed = TRUE)[[1L]]",
    "        compare <- get(parts[1L], envir = baseenv())",
    "        installed <- installed && compare(version, numeric_version(parts[2L]))",
    "      }",
    "    }",
    "    if (!installed) {",
    "      stop(sprintf('Vignette standalones require package %s (%s).',",
    "                   pkg, paste(versions, collapse = ', ')), call. = FALSE)",
    "    }",
    "  }",
    "  if (all(file.exists(r_files))) {",
    "    standalone_env <- new.env(parent = target)",
    "    for (file in r_files) sys.source(file, envir = standalone_env)",
    "  } else {",
    "    if (is.null(package) || !requireNamespace(package, quietly = TRUE)) {",
    "      stop(paste('Cannot load R standalone dependencies:',",
    "                 paste(r_files[!file.exists(r_files)], collapse = ', ')), call. = FALSE)",
    "    }",
    "    standalone_env <- new.env(parent = asNamespace(package))",
    "  }",
    "  for (file in vignette_files) sys.source(file, envir = standalone_env)",
    "  list2env(as.list(standalone_env, all.names = TRUE), envir = target)",
    "})"
  ))
}

# Reduce duplicate bounds and reject genuinely contradictory requirements.
vignette_versions = function(package, constraints) {
  constraints = unique(setdiff(constraints, "*"))
  if (!length(constraints)) return("*")

  operators = sub(" .*$", "", constraints)
  if (any(!operators %in% c(">=", ">", "<=", "<", "=="))) {
    cli::cli_abort("Unsupported version requirement for {package}: {constraints}.")
  }
  versions = tryCatch(
    numeric_version(sub("^[^ ]+ ", "", constraints)),
    error = function(err) {
      cli::cli_abort("Invalid version requirement for {package}: {constraints}.", parent = err)
    }
  )
  lower = which(operators %in% c(">", ">=", "=="))
  upper = which(operators %in% c("<", "<=", "=="))
  if (length(lower)) {
    lower = lower[order(versions[lower], operators[lower] == ">", decreasing = TRUE)][1L]
  }
  if (length(upper)) {
    upper = upper[order(versions[upper], operators[upper] != "<")][1L]
  }

  if (length(lower) && length(upper)) {
    if (versions[lower] > versions[upper] ||
        (versions[lower] == versions[upper] &&
         (operators[lower] == ">" || operators[upper] == "<"))) {
      cli::cli_abort("Conflicting version requirements for {package}: {constraints}.")
    }
    if (versions[lower] == versions[upper]) {
      return(paste("==", versions[lower]))
    }
  }
  constraints[c(lower, upper)]
}

vignette_suggests = function(path, requirements) {
  if (!fs::file_exists(path)) return(NULL)
  description = desc::desc(file = path)
  existing = description$get_deps()
  changed = FALSE
  for (package in names(requirements)) {
    declared = existing[existing$package == package, , drop = FALSE]
    version = vignette_versions(package, c(requirements[[package]], declared$version))
    if (any(declared$type %in% c("Depends", "Imports"))) next
    suggested = declared$version[declared$type == "Suggests"]
    if (length(version) > 1L && length(suggested) && suggested %in% version) {
      version = suggested
    } else {
      # DESCRIPTION records one constraint. setup.R checks all bounds.
      version = version[[1L]]
    }
    if (!identical(suggested, version)) {
      description$set_dep(package, type = "Suggests", version = version)
      changed = TRUE
    }
  }
  if (changed) description else NULL
}

vignette_requirements = function(records) {
  imports = dplyr::bind_rows(lapply(records, standalone_package_requirements))
  requirements = split(
    ifelse(is.na(imports$ver), "*", paste(imports$cmp, imports$ver)),
    imports$pkg
  )
  Map(vignette_versions, names(requirements), requirements)
}

standalone_package_requirements = function(record) {
  dplyr::bind_rows(record$imports, record$suggests)
}
