# Measure painted ink on transparency; a trimmed raster gives its pixel bounds.
image <- magick::image_annotate(magick::image_blank(600, 200, 'none'),
  'Ag pq', size = 40, font = 'sans', color = 'black', gravity = 'center')
label <- magick::image_repage(magick::image_trim(image))
bounds <- magick::image_info(label)
stopifnot(bounds$width > 0, bounds$width < 600, bounds$height > 0, bounds$height < 200)
# At a clockwise right-angle, local downward text offset becomes leftward.
shift <- c(x = 40, y = 10)
rotation <- matrix(c(0, 1, -1, 0), 2)
stopifnot(isTRUE(all.equal(as.vector(rotation %*% shift), c(-10, 40))))
