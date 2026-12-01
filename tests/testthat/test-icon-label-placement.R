icon_label_bounds <- function(image) {
  rgba <- magick::image_data(image, channels = 'rgba')
  mask <- rgba[4, , ] != as.raw(0) &
    (rgba[1, , ] != as.raw(255) | rgba[2, , ] != as.raw(255) | rgba[3, , ] != as.raw(255))
  points <- which(mask, arr.ind = TRUE)
  if (!nrow(points)) stop('Expected visible annotation pixels')
  c(x = mean(range(points[, 1])), y = mean(range(points[, 2])),
    width = diff(range(points[, 1])) + 1, height = diff(range(points[, 2])) + 1)
}

test_that('text justification offsets rotate in the image coordinate system', {
  # Right-hand vertical edge: top-justified text moves left (inward),
  # and left/right text justification moves down/up after a 90-degree rotation.
  top <- hexagon_edge(100, 0, 0, 3, 0, 1, flip_y = TRUE)
  bottom <- hexagon_edge(100, 0, 0, 3, 1, 1, flip_y = TRUE)
  expect_equal(unlist(hexagon_text_centre(top, 80, 20)), c(x = top$x - 10, y = top$y + 40))
  expect_equal(unlist(hexagon_text_centre(bottom, 80, 20)), c(x = bottom$x - 10, y = bottom$y - 40))
})

test_that('Magick composites measured text using both justification dimensions', {
  image <- magick::image_blank(400, 400, 'none')
  local_mocked_bindings(hexagon_text_image = function(...) magick::image_blank(80, 20, 'red'),
    .package = 'pkgtools')
  for (h in c(0, 0.5, 1)) {
    annotated <- hex_annotate(image, 'Label', edge = 3, hjust = h, vjust = 1, dpi = 100, radius = 0.7)
    bounds <- icon_label_bounds(annotated)
    scale <- 0.7 * 100 * 100 / 102
    anchor <- c(x = sqrt(3) / 2 * scale, y = (h - 0.5) * scale)
    expect_lt(max(abs(unname(bounds[c('x', 'y')]) -
      c(200.5 + anchor[['x']] - 10, 200.5 + anchor[['y']] + (0.5 - h) * 80))), 1.1)
    expect_lte(max(abs(unname(bounds[c('width', 'height')]) - c(20, 80))), 2)
  }
})

test_that('isolated text dimensions include DPI, multiple lines and stroke', {
  small <- hexagon_text_image('Ag pq', 20, font = 'sans', color = 'black')
  big <- hexagon_text_image('Ag pq', 40, font = 'sans', color = 'black')
  multiline <- hexagon_text_image('Ag pq\nAg pq', 20, font = 'sans', color = 'black')
  outlined <- hexagon_text_image('Ag pq', 20, font = 'sans', color = 'black', strokecolor = 'black', strokewidth = 4)
  a <- magick::image_info(small); b <- magick::image_info(big)
  expect_lte(abs(b$width - 2 * a$width), 4)
  expect_lte(abs(b$height - 2 * a$height), 4)
  expect_gt(magick::image_info(multiline)$height, a$height)
  expect_gt(magick::image_info(outlined)$width, a$width)
  blank <- magick::image_blank(50, 50)
  expect_identical(hex_annotate(blank, ''), blank)
})

test_that('rendered edge labels have comparable locations in both backends', {
  skip_if_not(capabilities('png'))
  dpi <- 144
  image <- magick::image_blank(round(sqrt(3) * dpi), 2 * dpi, 'white')
  for (edge in c(1, 3, 5)) for (h in c(0.25, 0.75)) {
    gg <- hex_frame(image, dpi = dpi, inner_radius = 0.8, fill = NA, colour = NA,
      annotation = list(label = 'Label', edge = edge, hjust = h, vjust = 0.8,
        family = 'sans', colour = 'black', size = 18))
    im <- hex_annotate(image, 'Label', edge = edge, hjust = h, vjust = 0.8,
      radius = 0.8, dpi = dpi, font = 'sans', color = 'black', size = 18)
    expect_lt(max(abs(icon_label_bounds(gg)[1:2] - icon_label_bounds(im)[1:2])), 5)
  }
})

test_that('generate_icon routes the actual DPI and inner label radius to Magick', {
  source <- withr::local_tempfile(fileext = '.png')
  magick::image_write(magick::image_blank(10, 10, 'blue'), source)
  called <- list()
  local_mocked_bindings(hex_crop = function(image, ...) image,
    hex_frame = function(image, ..., dpi) { called$frame <<- c(list(...), list(dpi = dpi)); image },
    hex_annotate = function(image, ..., dpi, radius) {
      called$annotation <<- c(list(...), list(dpi = dpi, radius = radius)); image
    }, .package = 'pkgtools')
  generate_icon(source, package = list(package = 'fixture'), preview = TRUE,
    frame_width = 0.2, dpi = 72, label_linewidth = 1)
  expect_equal(called$frame$dpi, 72)
  expect_equal(called$annotation$dpi, 72)
  expect_equal(called$annotation$radius, 0.8)
})

test_that('vertices number clockwise from the top and follow their neighbour chords', {
  r <- 2
  expected <- data.frame(x = 3 + r * sqrt(3) / 2 * c(0, 1, 1, 0, -1, -1),
    y = -1 + r * c(1, 0.5, -0.5, -1, -0.5, 0.5), angle = c(0, -60, 60, 0, -60, 60))
  for (vertex in seq_len(6)) {
    pos <- hexagon_edge(r, 3, -1, edge = 4, hjust = 0.5, vjust = 1, vertex = vertex)
    expect_equal(unname(unlist(pos[c('x', 'y', 'angle')])), unname(as.numeric(expected[vertex, ])))
    expect_equal(hexagon_edge(r, 3, -1, 1, 0.5, 1, vertex = vertex + 6), pos)
  }
  top <- hexagon_edge(1, 0, 0, 1, 0.25, 0.75, vertex = 1)
  expect_equal(top$x, -sqrt(3) / 4 * 0.75)
  expect_equal(top$y, 0.75)
  expect_equal(top$angle, 0)
  bottom <- hexagon_edge(1, 0, 0, 1, 0.5, 1, vertex = 4)
  expect_equal(bottom$vjust, 0)
  expect_error(hexagon_edge(1, 0, 0, 1, 0.5, 1, vertex = NA_real_), 'vertex')
})

test_that('ggplot hexagons and frames can label their vertices', {
  polygon <- ggplot2::ggplot_build(ggplot2::ggplot() + geom_hexagon(2, x = 3, y = -1,
    annotation = list(label = 'Top', vertex = 1, vjust = 1, hjust = 0.5)))$data[[2]]
  frame <- ggplot2::ggplot_build(ggplot2::ggplot() + geom_hexframe(2, inner_radius = 1, x = 3, y = -1,
    annotation = list(label = 'Top', vertex = 1, vjust = 1, hjust = 0.5)))$data[[2]]
  expect_equal(polygon$x, 3); expect_equal(polygon$y, 1)
  expect_equal(frame$x, 3); expect_equal(frame$y, 0)
  expect_equal(polygon$angle, 0); expect_equal(frame$angle, 0)
})

test_that('rendered vertex labels align between both backends', {
  skip_if_not(capabilities('png'))
  dpi <- 144
  image <- magick::image_blank(round(sqrt(3) * dpi), 2 * dpi, 'white')
  for (vertex in seq_len(6)) {
    gg <- hex_frame(image, dpi = dpi, inner_radius = 0.8, fill = NA, colour = NA,
      annotation = list(label = 'Label', vertex = vertex, hjust = 0.35, vjust = 0.8,
        family = 'sans', colour = 'black', size = 18))
    im <- hex_annotate(image, 'Label', vertex = vertex, hjust = 0.35, vjust = 0.8,
      radius = 0.8, dpi = dpi, font = 'sans', color = 'black', size = 18)
    expect_lt(max(abs(icon_label_bounds(gg)[1:2] - icon_label_bounds(im)[1:2])), 5)
  }
})

test_that('generate_icon routes label_vertex to either rendering path', {
  source <- withr::local_tempfile(fileext = '.png')
  magick::image_write(magick::image_blank(10, 10, 'blue'), source)
  called <- list()
  local_mocked_bindings(hex_crop = function(image, ...) image,
    hex_frame = function(image, ..., dpi) { called$frame <<- list(...); image },
    hex_annotate = function(image, ..., dpi, radius) { called$annotation <<- list(...); image },
    .package = 'pkgtools')
  generate_icon(source, package = list(package = 'fixture'), preview = TRUE, label_vertex = 1)
  expect_identical(called$frame$annotation$vertex, 1)
  generate_icon(source, package = list(package = 'fixture'), preview = TRUE,
    label_vertex = 4, label_linewidth = 1)
  expect_identical(called$annotation$vertex, 4)
})

test_that('rotating isolated text does not paint opaque background rectangles', {
  image <- magick::image_blank(400, 400, 'none')
  local_mocked_bindings(hexagon_text_image = function(...) magick::image_blank(80, 20, 'red'),
    .package = 'pkgtools')
  result <- hex_annotate(image, 'Label', edge = 1, hjust = 0.5, vjust = 0.6, dpi = 100)
  rgba <- magick::image_data(result, channels = 'rgba')
  white <- rgba[1, , ] == as.raw(255) & rgba[2, , ] == as.raw(255) &
    rgba[3, , ] == as.raw(255) & rgba[4, , ] != as.raw(0)
  expect_false(any(white))
})

test_that('subpixel font sizes can be measured without a degenerate canvas', {
  expect_no_error(text <- hexagon_text_image('tiny', 0.01, font = 'sans', color = 'black'))
  expect_true(is.null(text) || inherits(text, 'magick-image'))
})
