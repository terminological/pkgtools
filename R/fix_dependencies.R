#' Fixes dependencies in the namespace file.
#'
#' @param pkg the package to scan
#'
#' @concept usethis
#'
#' @return nothing
#' @export
fix_dependencies = function(pkg = ".") {
  block_kind = function_name = package = qualification = source_kind = NULL
  pkg = devtools::as.package(pkg)

  desc_path = fs::path(pkg$path, "DESCRIPTION")
  desc = desc::desc(file = desc_path)

  blocks = read_r_blocks(fs::path(pkg$path, c("R", "tests", "vignettes")))
  # imports_blocks = blocks %>% dplyr::filter(stringr::str_starts(path, fs::path(pkg$path, "R")) & kind == "r")
  map = .package_map(pkg, all = TRUE)

  analysis = analyze_r_blocks(blocks)
  needed = analysis %>%
    filter_function_candidates() %>%
    dplyr::filter(qualification == "unqualified") %>%
    dplyr::select(-package) %>%
    dplyr::inner_join(
      map %>% dplyr::transmute(
        name = function_name,
        package = as.character(package)
      ),
      by = c("name")
    ) %>%
    # tibble::view()
    dplyr::bind_rows(
      analysis$functions %>%
        dplyr::filter(qualification == "::") %>%
        dplyr::mutate(package = trimws(package))
    ) %>%
    dplyr::mutate(
      source_kind = dplyr::case_when(
        stringr::str_starts(file, fs::path(pkg$path, "R")) ~ "R",
        stringr::str_starts(file, fs::path(pkg$path, "tests", "testthat")) ~ "tests",
        stringr::str_starts(file, fs::path(pkg$path, "vignettes")) ~ "vignettes",
        TRUE ~ NA
      )
    ) %>%
    dplyr::reframe(
      package = unique(trimws(package)),
      .by = c(source_kind, block_kind)
    ) %>%
    dplyr::filter(!package %in% c("base", pkg$package, NA))

  declared_imports = stringr::str_split(pkg$imports, "\\s*,\\s*") %>%
    unlist() %>%
    lapply(parse_version) %>%
    dplyr::bind_rows() %>%
    dplyr::rename(package = pkg)
  declared_suggests = stringr::str_split(pkg$suggests, "\\s*,\\s*") %>%
    unlist() %>%
    lapply(parse_version) %>%
    dplyr::bind_rows() %>%
    dplyr::rename(package = pkg)

  required_imports = needed %>%
    dplyr::filter(source_kind == "R" & block_kind %in% c("r", "examples")) %>%
    dplyr::select(package) %>%
    dplyr::distinct()
  required_suggests = needed %>%
    dplyr::filter(source_kind %in% c("tests", "vignettes")) %>%
    dplyr::select(package) %>%
    dplyr::distinct() 
  
  required_suggests = tibble::tibble(package = unique(c(required_suggests$package,pkg$vignettebuilder)))
  
  required_suggests = required_suggests %>% dplyr::anti_join(required_imports, by = "package")

  changes = dplyr::bind_rows(
    required_imports %>% dplyr::anti_join(declared_imports, by = "package") %>% dplyr::mutate(type = "added to imports"),
    declared_imports %>% dplyr::anti_join(required_imports, by = "package") %>% dplyr::mutate(type = "removed from imports"),
    required_suggests %>% dplyr::anti_join(declared_suggests, by = "package") %>% dplyr::mutate(type = "added to suggests"),
    declared_suggests %>% dplyr::anti_join(required_suggests, by = "package") %>% dplyr::mutate(type = "removed from suggests")
  )

  if (nrow(changes) == 0) {
    .pkgtools_message("No changes to imports or suggests needed.")
    return(invisible(NULL))
  }

  changes %>%
    dplyr::summarise(
      tmp = paste0(package, collapse = ", "),
      .by = "type"
    ) %>%
    purrr::pmap(
      function(type, tmp) .pkgtools_message(sprintf("%s:\n\t%s\n", type, tmp))
    ) %>%
    invisible()

  final =
    dplyr::bind_rows(
      required_imports %>% dplyr::mutate(type = "Imports"),
      required_suggests %>% dplyr::mutate(type = "Suggests"),
    ) %>%
    dplyr::left_join(
      dplyr::bind_rows(declared_imports, declared_suggests) %>% dplyr::distinct(),
      by = "package"
    )

  desc$del_deps()

  for (i in seq_len(nrow(final))) {
    ver = sprintf("%s %s", final[[i, "cmp"]], final[[i, "ver"]])
    if (is.na(final[[i, "ver"]])) ver = "*"
    desc$set_dep(
      package = final[[i, "package"]],
      type = final[[i, "type"]],
      version = ver
    )
  }

  .write_safe(desc, desc_path)
}