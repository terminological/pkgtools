test_that("geom_hexagon adds regular geometry and an optional edge label", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  p <- ggplot2::ggplot(data.frame(value = 1), ggplot2::aes(value, value)) +
    geom_hexagon(2, x = 3, y = -1, fill = "orange",
                 annotation = list(label = "Example", edge = 7, size = 12,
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

  result <- generate_icon(
    icon_test_plot(), target, dpi = 100, preview = FALSE
  )
  expect_s3_class(result, "magick-image")
  withr::with_dir(path, generate_icon(icon_test_plot(), dpi = 100, preview = FALSE))
  expect_identical(favicons, 2L)
  con <- file(output, "rb")
  on.exit(close(con), add = TRUE)
  seek(con, 16)
  expect_identical(readBin(con, integer(), 2L, size = 4L, endian = "big"),
                   c(173L, 200L))
})

test_that("geom_hexframe uses the inner edge for its annotation", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  p <- ggplot2::ggplot() +
    geom_hexframe(2, inner_radius = 1, x = 3, y = -1,
                  annotation = list(label = "Frame", edge = 7, hjust = 0.5))
  layers <- ggplot2::ggplot_build(p)$data
  polygon <- layers[[1L]]
  radius <- sqrt((polygon$x - 3)^2 + (polygon$y + 1)^2)

  expect_equal(unname(split(radius, polygon$subgroup)),
               list(rep(2, 6), rep(1, 6)))
  expect_identical(layers[[2L]]$label, "Frame")
  expect_equal(layers[[2L]]$angle, 30)
  expect_lt(abs(layers[[2L]]$x - 3), 1)
})

test_that("an interactive preview precedes approval and cancellation is safe", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("pkgdown")
  skip_if_not(capabilities("png"))
  path <- icon_test_package()
  logo <- file.path(path, "man", "figures", "logo.png")
  readme <- file.path(path, "README.md")
  writeLines(c("# Existing title", "Existing content."), readme)
  events <- character()
  accept <- FALSE
  withr::local_options(list(magick.viewer = function(img) {
    expect_s3_class(img, "magick-image")
    expect_false(file.exists(logo))
    events <<- c(events, "preview")
  }))
  local_mocked_bindings(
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

  invisible(capture.output(
    result <- withVisible(generate_icon(icon_test_plot(), path))
  ))
  expect_false(result$visible)
  expect_s3_class(result$value, "magick-image")
  expect_false(dir.exists(file.path(path, "man")))
  expect_identical(events, c("preview", "prompt"))
  invisible(capture.output({
    accept <- TRUE
    generate_icon(icon_test_plot(), path, preview = NA)
  }))
  expect_true(file.exists(logo))
  expect_identical(events, c("preview", "prompt", "preview", "prompt", "favicon"))
})

test_that("preview TRUE returns a sticker from an existing raster file", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not(capabilities("png"))
  path <- icon_test_package()
  artwork <- withr::local_tempfile(fileext = ".png")
  magick::image_write(magick::image_blank(120, 80, "steelblue"), artwork)

  withr::local_options(list(magick.viewer = function(...) stop("unexpected viewer")))
  local_mocked_bindings(
    askYesNo = function(...) stop("unexpected prompt"),
    .package = "utils"
  )

  result <- withVisible(generate_icon(
    artwork, path, dpi = 100, image_scale = 1.5, preview = TRUE
  ))
  expect_s3_class(result$value, "magick-image")
  expect_true(result$visible)
  info <- magick::image_info(result$value)
  expect_equal(info$height, 200L)
  expect_lte(abs(info$width - sqrt(3) * 100), 1)
  expect_false(dir.exists(file.path(path, "man")))
  expect_false(file.exists(file.path(path, "README.md")))
  expect_false(dir.exists(file.path(path, "pkgdown")))
})

test_that("preview FALSE saves without opening the viewer or prompting", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("pkgdown")
  skip_if_not(capabilities("png"))
  path <- icon_test_package()
  withr::local_options(list(magick.viewer = function(...) stop("unexpected viewer")))
  local_mocked_bindings(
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

test_that("hex_crop and hex_frame preserve transparency and the canvas", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not(capabilities("png"))
  artwork <- magick::image_blank(120, 80, "steelblue")
  cropped <- hex_crop(artwork, scale = 0.6, dpi = 72)
  framed <- hex_frame(cropped, fill = "navy", dpi = 72)
  original <- magick::image_info(cropped)
  result <- magick::image_info(framed)

  expect_equal(original$height, 144L)
  expect_lte(abs(original$width - sqrt(3) * 72), 1)
  expect_identical(result[c("width", "height")], original[c("width", "height")])

  before <- magick::image_data(cropped, channels = "rgba")
  after <- magick::image_data(framed, channels = "rgba")
  centre_x <- original$width %/% 2L
  centre_y <- original$height %/% 2L
  expect_identical(after[, centre_x, centre_y], before[, centre_x, centre_y])
  expect_identical(after[4L, 1L, 1L], as.raw(0))
  expect_false(identical(after, before))
})

test_that("generate_icon accepts a local SVG source", {
  skip_if_not_installed("ggplot2", minimum_version = "3.5.0")
  skip_if_not_installed("rsvg")
  skip_if_not(capabilities("png"))
  path <- icon_test_package()
  artwork <- withr::local_tempfile(fileext = ".svg")
  writeLines(c(
    '<svg xmlns="http://www.w3.org/2000/svg" width="120" height="40">',
    '<rect width="120" height="40" fill="steelblue"/></svg>'
  ), artwork)

  result <- generate_icon(artwork, path, dpi = 100, preview = TRUE)
  expect_s3_class(result, "magick-image")
  expect_equal(magick::image_info(result)$height, 200L)
})

test_that("hex_annotate places and sizes the label at the requested DPI", {
  image <- magick::image_blank(250, 288, "white")
  annotate <- magick::image_annotate
  local_mocked_bindings(
    image_annotate = function(image, text, gravity, location, degrees, size, ...) {
      expect_identical(text, "Example")
      expect_identical(gravity, "center")
      expect_equal(degrees, 0)
      expect_equal(size, 24)
      expect_identical(list(...)$strokecolor, "navy")
      annotate(image, text, gravity, location, degrees, size, ...)
    },
    .package = "magick"
  )

  result <- hex_annotate(image, "Example", edge = 7, dpi = 144, strokecolor = "navy")
  expect_identical(magick::image_info(result)[c("width", "height")],
    magick::image_info(image)[c("width", "height")])
  expect_false(identical(magick::image_data(result), magick::image_data(image)))
})
