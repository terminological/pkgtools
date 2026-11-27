test_that("geom_hexagon adds regular geometry and an optional edge label", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  p <- ggplot2::ggplot(data.frame(value = 1), ggplot2::aes(value, value)) +
    geom_hexagon(2, x = 3, y = -1, fill = "orange",
                 label = list(text = "Example", edge = 7, size = 12,
                              size.unit = "pt"))
  layers <- ggplot2::ggplot_build(p)$data

  expect_length(layers, 2L)
  vertex <- unique(layers[[1]][c("x", "y")])
  expect_equal(nrow(vertex), 6L)
  expect_equal(sqrt((vertex$x - 3)^2 + (vertex$y + 1)^2), rep(2, 6))
  expect_identical(layers[[2]]$label, "Example")
  expect_equal(layers[[2]]$angle, 30)

  bare <- ggplot2::ggplot_build(ggplot2::ggplot() + geom_hexagon(1))$data
  expect_length(bare, 1L)
})

icon_test_package <- function(name = "logofixture") {
  path <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines(c(
    paste("Package:", name),
    "Title: A Fixture Title",
    "Version: 0.0.1"
  ), file.path(path, "DESCRIPTION"))
  path
}

icon_test_plot <- function() {
  ggplot2::ggplot(data.frame(x = 1, y = 1), ggplot2::aes(x, y)) +
    ggplot2::geom_point() + ggplot2::theme_void()
}

test_that("generate_icon saves the package logo and updates its README", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("pkgdown")
  skip_if_not(capabilities("png"))
  withr::local_options(list(rlang_interactive = FALSE))
  path <- icon_test_package()
  target <- devtools::as.package(path)
  readme <- file.path(path, "README.md")
  writeLines(c("Fixture project", "===============", "", "Existing content."), readme)
  output <- file.path(path, "man", "figures", "logo.png")
  expected <- paste(
    '# Fixture project',
    '<img src="man/figures/logo.png" align="right" height="139" alt="" />'
  )
  favicons <- 0L
  local_mocked_bindings(
    build_favicons = function(pkg, overwrite) {
      expect_identical(normalizePath(pkg), normalizePath(path))
      expect_true(overwrite)
      expect_true(file.exists(output))
      expect_identical(readLines(readme), c(expected, "", "Existing content."))
      favicons <<- favicons + 1L
    },
    .package = "pkgdown"
  )

  result <- generate_icon(icon_test_plot(), target, dpi = 100)
  expect_true(inherits(result, "ggplot"))
  withr::with_dir(path, generate_icon(icon_test_plot(), dpi = 100))
  expect_identical(favicons, 2L)
  con <- file(output, "rb")
  on.exit(close(con), add = TRUE)
  seek(con, 16)
  expect_identical(readBin(con, integer(), 2L, size = 4L, endian = "big"),
                   c(200L, 200L))
})

test_that("an interactive preview precedes approval and cancellation is safe", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("pkgdown")
  skip_if_not(capabilities("png"))
  withr::local_options(list(rlang_interactive = TRUE))
  path <- icon_test_package()
  logo <- file.path(path, "man", "figures", "logo.png")
  readme <- file.path(path, "README.md")
  writeLines(c("# Existing title", "Existing content."), readme)
  events <- character()
  accept <- FALSE
  local_mocked_bindings(
    browseURL = function(url) {
      expect_true(file.exists(sub("^file://", "", url)))
      expect_false(file.exists(logo))
      events <<- c(events, "preview")
    },
    askYesNo = function(...) {
      expect_false(file.exists(logo))
      expect_identical(readLines(readme)[1], "# Existing title")
      events <<- c(events, "prompt")
      accept
    },
    .package = "utils"
  )
  local_mocked_bindings(
    build_favicons = function(...) events <<- c(events, "favicon"),
    .package = "pkgdown"
  )

  expect_null(generate_icon(icon_test_plot(), path))
  expect_false(dir.exists(file.path(path, "man")))
  expect_identical(events, c("preview", "prompt"))
  accept <- TRUE
  generate_icon(icon_test_plot(), path)
  expect_true(file.exists(logo))
  expect_identical(events, c("preview", "prompt", "preview", "prompt", "favicon"))
})

test_that("SVG artwork keeps its proportions and the package label fits", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("rsvg")
  skip_if_not_installed("svglite")
  skip_if_not_installed("pkgdown")
  skip_if_not(capabilities("png"))
  withr::local_options(list(rlang_interactive = FALSE))
  local_mocked_bindings(build_favicons = function(...) NULL, .package = "pkgdown")
  artwork <- withr::local_tempfile(fileext = ".svg")
  writeLines(c(
    '<svg xmlns="http://www.w3.org/2000/svg" width="120" height="40">',
    '<rect width="120" height="40" fill="steelblue"/></svg>'
  ), artwork)
  output <- withr::local_tempfile(fileext = ".svg")
  label <- "AnIllustrativelyLongPackageName"
  path <- icon_test_package(label)
  p <- generate_icon(artwork, path, label_size = 12, image_scale = 1.5)
  ggplot2::ggsave(output, p, width = 2, height = 2, bg = "transparent")
  svg <- readLines(output)
  expect_true(any(grepl("width='144.00pt' height='144.00pt'", svg, fixed = TRUE)))
  expect_true(any(grepl("<image ", svg, fixed = TRUE)))
  label_element <- grep(label, svg, fixed = TRUE, value = TRUE)
  expect_length(label_element, 1L)
  size <- as.numeric(sub(".*font-size: ([0-9.]+)px.*", "\\1", label_element))
  expect_true(is.finite(size) && size > 0 && size < 12)
  art_layer <- Filter(function(layer) {
    inherits(layer$geom_params$grob, "rastergrob")
  }, p$layers)[[1L]]
  raster <- art_layer$geom_params$grob$raster
  expect_equal(dim(raster)[2L] / dim(raster)[1L], 3, tolerance = 0.02)
})

test_that("preview TRUE opens only and leaves the temporary PNG available", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not(capabilities("png"))
  withr::local_options(list(rlang_interactive = FALSE))
  path <- icon_test_package()
  viewed <- NULL
  local_mocked_bindings(
    browseURL = function(url) viewed <<- url,
    askYesNo = function(...) stop("unexpected prompt"),
    .package = "utils"
  )

  result <- generate_icon(icon_test_plot(), path, preview = TRUE)
  expect_true(inherits(result, "ggplot"))
  expect_true(file.exists(viewed))
  expect_false(dir.exists(file.path(path, "man")))
  expect_false(file.exists(file.path(path, "README.md")))
  expect_false(dir.exists(file.path(path, "pkgdown")))
  unlink(viewed)
})

test_that("preview FALSE saves directly in an interactive session", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("pkgdown")
  skip_if_not(capabilities("png"))
  withr::local_options(list(rlang_interactive = TRUE))
  path <- icon_test_package()
  local_mocked_bindings(
    browseURL = function(...) stop("unexpected browser"),
    askYesNo = function(...) stop("unexpected prompt"),
    .package = "utils"
  )
  built <- FALSE
  local_mocked_bindings(
    build_favicons = function(...) built <<- TRUE,
    .package = "pkgdown"
  )

  generate_icon(icon_test_plot(), path, preview = FALSE)
  expect_true(file.exists(file.path(path, "man", "figures", "logo.png")))
  expect_true(built)
})
