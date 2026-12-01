#' Draw a regular hexagon with an optional edge label
#'
#' Coordinates use the plot's data units. Use `ggplot2::coord_fixed()` to
#' keep the sides equal on the page.
#'
#' @param radius Distance from the centre to each vertex.
#' @param x,y Coordinates of the centre.
#' @inheritDotParams ggplot2::geom_polygon -mapping -data -stat -inherit.aes
#' @param annotation Optional named list with `label` and aesthetics such as
#'   `colour`, `size`, and `size.unit`. Edge 1 is the upper-left edge.
#'   Edges advance clockwise and wrap every six. `hjust` positions the
#'   annotation along the edge and `vjust` sets its radial position, with 1
#'   on the edge and smaller numbers closer to the centre.
#' @return A ggplot2 polygon layer, or a list of the polygon and
#'   annotation layers.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot() +
#'     geom_hexagon(
#'       1,
#'       fill = "darkorange",
#'       annotation = list(label = "Example", size = 12)
#'     ) +
#'     ggplot2::coord_fixed()
#' }
geom_hexagon = function(radius, x = 0, y = 0, ..., annotation) {
  rlang::check_installed("ggplot2 (>= 3.5.0)")

  vertices = hexagon_vertices(radius, x, y)
  polygon = ggplot2::geom_polygon(
    mapping = ggplot2::aes(x = .data$x, y = .data$y),
    data = vertices,
    inherit.aes = FALSE,
    ...
  )
  if (rlang::is_missing(annotation)) {
    return(polygon)
  }
  if (!is.list(annotation) || !rlang::is_named(annotation)) {
    cli::cli_abort("{.arg annotation} must be a named list containing a label.")
  }

  label = c(radius = radius, x = x, y = y, annotation)

  ann = do.call(hexagon_label, label)
  return(list(polygon, ann))
}


#' Draw a regular hexagonal frame with an optional edge label
#'
#' Draws a filled ring with a transparent opening. Use
#' `ggplot2::coord_fixed()` to keep the sides equal on the page.
#'
#' @param outer_radius Distance from the centre to an outer vertex.
#' @param inner_radius Distance from the centre to an inner vertex. Use a
#'   value between zero and `outer_radius`.
#' @param fill,colour Colours of the frame fill and edges.
#' @inheritParams geom_hexagon
#' @inheritDotParams ggplot2::geom_polygon -mapping -data -stat -inherit.aes -rule
#' @return A ggplot2 polygon layer, or a list of the polygon and
#'   annotation layers. Annotation positions are relative to the inner edge.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot() +
#'     geom_hexframe(
#'       1,
#'       fill = "steelblue",
#'       annotation = list(label = "Example", size = 12)
#'     ) +
#'     ggplot2::coord_fixed()
#' }
geom_hexframe = function(
  outer_radius,
  inner_radius = outer_radius * 0.9,
  x = 0,
  y = 0,
  fill = "grey",
  colour = "black",
  ...,
  annotation
) {
  rlang::check_installed("ggplot2 (>= 3.5.0)")

  outer_vertices = hexagon_vertices(outer_radius, x, y)
  inner_vertices = hexagon_vertices(inner_radius, x, y)

  combined = dplyr::bind_rows(
    outer_vertices %>% dplyr::mutate(subgroup = 1),
    inner_vertices %>% dplyr::mutate(subgroup = 2)
  )

  polygon = ggplot2::geom_polygon(
    mapping = ggplot2::aes(x = .data$x, y = .data$y, subgroup = .data$subgroup),
    data = combined,
    inherit.aes = FALSE,
    colour = colour,
    fill = fill,
    rule = "evenodd",
    ...
  )

  if (rlang::is_missing(annotation)) {
    return(polygon)
  }
  if (!is.list(annotation) || !rlang::is_named(annotation)) {
    cli::cli_abort("{.arg annotation} must be a named list containing a label.")
  }

  label = c(radius = inner_radius, x = x, y = y, annotation)

  ann = do.call(hexagon_label, label)
  return(list(polygon, ann))
}


hexagon_label = function(
  radius,
  label,
  ...,
  edge = 1,
  x = 0,
  y = 0,
  vjust = 0.95,
  hjust = 0.05,
  geom = "text",
  angle = NA,
  size.unit = "pt"
) {
  # angle just to consume and ignore provided aesthetics
  edge = trunc(edge)
  dots = rlang::list2(...)

  position = hexagon_edge(radius, x, y, edge, hjust, vjust)
  annotation = do.call(ggplot2::annotate, c(list(
    geom = geom,
    x = position$x,
    y = position$y,
    label = label,
    angle = position$angle,
    hjust = position$hjust,
    vjust = position$vjust,
    size.unit = size.unit
  ), dots))
  return(annotation)
}

#' Generate a package logo from a plot or image file
#'
#' Composes a two-inch-high, point-up hex sticker with [hex_crop()] and
#' [hex_frame()]. A ggplot source is rendered to a raster with
#' [ggplot2::ggsave()] before compositing. The final width is approximately
#' `sqrt(3)` inches.
#'
#' When saving, writes `man/figures/logo.png` and adds the logo to the
#' README title. [pkgdown::build_favicons()] then refreshes the favicons
#' using RealFaviconGenerator.
#'
#' @param source A ggplot object or a path to a local image file. Raster
#'   files are read with [magick::image_read()]. SVG files use
#'   [magick::image_read_svg()].
#' @param pkg A package path or object accepted by [devtools::as.package()].
#' @param ... Reserved for future use.
#' @param preview `TRUE` returns the image for preview. `FALSE` saves
#'   directly. `NA` displays the image using Magick's viewer and asks
#'   whether to save.
#' @param package Resolved package object. Defaults to resolving `pkg` with
#'   [devtools::as.package()].
#' @param background Background colour inside the hexagon.
#' @param frame_colour,frame_fill Colours of the frame outline and fill.
#' @param frame_width Thickness of the frame in units of the outer radius.
#'   Use a value between zero and one.
#' @param label Text along the frame edge. Defaults to the package name.
#' @param label_colour Stroke colour for outlined text.
#' @param label_fill Text colour. Defaults to the frame fill.
#' @param label_linewidth Stroke width passed to [magick::image_annotate()].
#'   Use `NA` to draw the label with ggplot2 or supply a width for
#'   outlined text.
#' @param label_size Label size in points.
#' @param label_edge,label_vjust,label_hjust Edge number, radial position,
#'   and position along the edge. See [geom_hexagon()] for the convention.
#' @param label_font Font family for the label.
#' @param image_scale Positive multiplier for the artwork. A ggplot source
#'   starts at 66 percent of the scale used for an image file.
#' @param image_nudge_x,image_nudge_y Horizontal and vertical offsets in
#'   units of the outer radius. Positive values move right and up.
#' @param dpi Raster resolution in pixels per inch.
#' @return A Magick image. Returned visibly for `preview = TRUE` and
#'   invisibly after saving or declining to save.
#' @export
#' @examples
#' if (FALSE) {
#'   artwork = ggplot2::ggplot(mtcars, ggplot2::aes(disp, mpg)) +
#'     ggplot2::geom_point(colour = "darkorange") +
#'     ggplot2::theme_void()
#'   generate_icon(artwork, pkg = ".", label_edge = 2, preview = TRUE)
#' }
generate_icon = function(
  source,
  pkg = ".",
  ...,
  preview = NA,
  package = devtools::as.package(pkg),
  background = "white",
  frame_colour = "black",
  frame_fill = "grey",
  frame_width = 0.1,
  label = package$package,
  label_colour = frame_colour,
  label_fill = frame_fill,
  label_linewidth = NA,
  label_size = 12,
  label_edge = 1,
  label_vjust = 0.95,
  label_hjust = 0.5,
  label_font = "sans",
  image_scale = 1,
  image_nudge_x = 0,
  image_nudge_y = 0,
  image_background = NA,
  dpi = 300
) {
  rlang::check_installed("ggplot2 (>= 3.5.0)")

  yrng = range(hexagon_vertices(1)$y)

  if (inherits(source, "ggplot")) {
    xrng = range(hexagon_vertices(1)$x)

    tmp = tempfile(fileext = ".png")
    ggplot2::ggsave(
      tmp,
      plot = source,
      width = diff(xrng),
      height = diff(yrng),
      units = "in",
      dpi = dpi,
      bg = "transparent"
    )
    image = magick::image_read(tmp)
    image_scale = image_scale * 0.66
  } else {
    if (!is.character(source) || length(source) > 1) stop("source must be either a ggplot or a single filename")
    if (!fs::file_exists(source)) stop("file does not exist: ", source)
    if (fs::path_ext(source) == "svg") {
      image = magick::image_read_svg(source, height = dpi * diff(yrng))
    } else {
      image = magick::image_read(source)
    }
  }

  if (!is.na(image_background)) {
    image = magick::image_transparent(image, image_background)
  }

  bg_image = hex_crop(
    image,
    scale = image_scale,
    nudge_x = image_nudge_x,
    nudge_y = image_nudge_y,
    background = background,
    dpi = dpi
  )

  if (is.na(label_linewidth)) {
    out = bg_image %>% hex_frame(
      outer_radius = 1,
      inner_radius = (1 - frame_width),
      fill = frame_fill,
      colour = frame_colour,
      annotation = list(
        label = label,
        colour = label_fill,
        edge = label_edge,
        vjust = label_vjust,
        hjust = label_hjust,
        family = label_font,
        size = label_size
      )
    )
  } else {
    out = bg_image %>%
      hex_frame(
        outer_radius = 1,
        inner_radius = (1 - frame_width),
        fill = frame_fill,
        colour = frame_colour
      ) %>%
      hex_annotate(
        label = label,
        color = label_fill,
        strokecolor = label_colour,
        strokewidth = label_linewidth,
        size = label_size,
        edge = label_edge,
        vjust = label_vjust,
        hjust = label_hjust,
        font = label_font
      )
  }

  if (isTRUE(preview)) {
    return(out)
  }

  if (is.na(preview)) {
    print(out)
    proceed = utils::askYesNo(
      paste(
        "Save this 2 x 2 inch logo, update the README,",
        "and send the logo to RealFaviconGenerator through pkgdown?"
      ),
      default = FALSE
    )
    if (!isTRUE(proceed)) {
      return(invisible(out))
    }
  }

  logo = fs::path(package$path, "man", "figures", "logo.png")
  fs::dir_create(fs::path_dir(logo))
  magick::image_write(out, logo, format = "png")

  rlang::check_installed(
    "pkgdown",
    reason = "to build package favicons"
  )
  readme = fs::path(package$path, "README.md")
  readme_lines = icon_readme_lines(readme, package$title %||% label)
  readr::write_lines(readme_lines, readme)

  pkgdown::build_favicons(pkg = package$path, overwrite = TRUE)
  invisible(out)
}

icon_readme_lines = function(path, title) {
  lines = if (fs::file_exists(path)) readr::read_lines(path) else character()
  if (length(lines) && grepl("^#[[:blank:]]+", lines[[1L]])) {
    title = sub("^#[[:blank:]]+", "", lines[[1L]])
    title = sub("[[:blank:]]+#+[[:blank:]]*$", "", title)
    lines = lines[-1L]
  } else if (length(lines) >= 2L && nzchar(trimws(lines[[1L]])) &&
    grepl("^[[:blank:]]*=+[[:blank:]]*$", lines[[2L]])) {
    title = lines[[1L]]
    lines = lines[-c(1L, 2L)]
  } else if (length(lines) && nzchar(lines[[1L]])) {
    lines = c("", lines)
  }
  title = sub(
    "[[:blank:]]*(<a[^>]*>[[:blank:]]*)?<img[^>]*>([[:blank:]]*</a>)?[[:blank:]]*$",
    "",
    title
  )
  tag = '<img src="man/figures/logo.png" align="right" height="139" alt="" />'
  c(paste("#", trimws(title), tag), lines)
}

hexagon_vertices = function(radius, x = 0, y = 0) {
  data.frame(
    x = x + radius * sqrt(3) / 2 * c(-1, 0, 1, 1, 0, -1),
    y = y + radius * c(0.5, 1, 0.5, -0.5, -1, -0.5)
  )
}

hexagon_edge = function(radius, x, y, edge, hjust, vjust, flip_y = FALSE) {
  vertices = hexagon_vertices(radius)
  start = vertices[(edge - 1) %% 6 + 1L, ]
  finish = vertices[edge %% 6 + 1L, ]
  offset = finish - start
  angle = atan2(offset$y, offset$x) * 180 / pi
  poshjust = if (angle > 90 || angle < -90) 1 - hjust else hjust
  anchor = (start + poshjust * offset) * vjust
  vjust = vjust / 2 + 0.5
  if (angle > 90 || angle < -90) {
    angle = if (angle > 90) angle - 180 else angle + 180
    vjust = 1 - vjust
  }
  if (flip_y) {
    return(list(x = x + anchor$x, y = y - anchor$y, angle = -angle %% 360, hjust = hjust, vjust = vjust))
  } else {
    return(list(x = x + anchor$x, y = y + anchor$y, angle = angle, hjust = hjust, vjust = vjust))
  }
}

#' Add text along an edge of a hex sticker
#'
#' Positions text on a point-up hexagon centred in the image. The radius is
#' one inch at the given resolution. The text follows the edge and stays
#' upright.
#'
#' @param image A Magick image containing a hex sticker.
#' @param label Annotation text.
#' @param edge Edge number. Edge 1 is the upper-left edge. Edges advance
#'   clockwise and wrap every six.
#' @param vjust Radial position as a fraction of the radius. Use 1 at the
#'   edge and smaller values toward the centre.
#' @param hjust Position along the edge, with 0.5 at its midpoint.
#' @param size Font size in points.
#' @inheritDotParams magick::image_annotate -image -text -gravity -location -degrees -size
#' @param dpi Resolution of the sticker in pixels per inch.
#' @return The annotated Magick image.
#' @export
#' @examples
#' if (FALSE) {
#'   sticker = hex_crop(magick::image_blank(128, 128, "steelblue"), dpi = 72)
#'   hex_annotate(
#'     sticker,
#'     "Example",
#'     color = "navy",
#'     font = "sans",
#'     dpi = 72
#'   )
#' }
hex_annotate = function(
  image,
  label,
  edge = 1,
  vjust = 0.8,
  hjust = 0.5,
  size = 12,
  ...,
  dpi = 300
) {
  pos = hexagon_edge(
    dpi,
    0,
    0,
    edge = edge,
    vjust = vjust,
    hjust = hjust,
    flip_y = TRUE
  )
  magick::image_annotate(
    image,
    text = label,
    gravity = "center",
    location = magick::geometry_point(pos$x, pos$y),
    degrees = pos$angle,
    size = size * dpi / 72,
    ...
  )
}

#' Overlay a frame on a hex sticker
#'
#' Renders a [geom_hexframe()] layer to a transparent PNG and composites
#' it over an existing Magick image. Use the same resolution as the
#' underlying sticker to align the frame with its edges.
#'
#' @param image A Magick image, typically cropped with [hex_crop()].
#' @inheritDotParams geom_hexframe -outer_radius
#' @param dpi Frame resolution in pixels per inch.
#' @param outer_radius Distance from the centre to a frame vertex, in inches.
#' @return The framed Magick image.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   cropped = hex_crop(magick::image_blank(128, 128, "steelblue"), dpi = 72)
#'   hex_frame(cropped, fill = "navy", dpi = 72)
#' }
hex_frame = function(image, ..., dpi = 300, outer_radius = 1) {
  xrng = range(hexagon_vertices(outer_radius)$x)
  yrng = range(hexagon_vertices(outer_radius)$y)
  p = ggplot2::ggplot() +
    geom_hexframe(outer_radius = outer_radius, ...) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    ) +
    ggplot2::coord_fixed(
      xlim = xrng * (dpi + 2) / dpi,
      ylim = yrng * (dpi + 2) / dpi,
      expand = FALSE
    )
  tmp = tempfile(fileext = ".png")
  ggplot2::ggsave(
    tmp,
    p,
    height = diff(yrng),
    width = diff(xrng),
    dpi = dpi
  )
  frame = magick::image_read(tmp)
  return(magick::image_composite(image, frame, gravity = "center"))
}

#' Centre, scale, and mask an image as a hexagon
#'
#' Crops the source to the hexagon canvas aspect ratio, scales it, and
#' composites it against a point-up hexagon. The canvas outside the hexagon
#' is transparent. The default canvas is two inches high.
#'
#' @param image A Magick image containing the artwork.
#' @param scale Positive multiplier for the artwork size.
#' @inheritDotParams geom_hexagon -radius -x -y -annotation
#' @param nudge_x,nudge_y Artwork offsets in inches. Positive values move
#'   right and up.
#' @param background Fill behind the artwork inside the hexagon.
#' @param dpi Canvas resolution in pixels per inch.
#' @return The cropped Magick image.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   artwork = magick::image_blank(600, 600, "steelblue")
#'   hex_crop(artwork, scale = 1, background = "white", dpi = 72)
#' }
hex_crop = function(
  image,
  scale = 1,
  ...,
  nudge_x = 0,
  nudge_y = 0,
  background = "white",
  dpi = 300
) {
  xrng = range(hexagon_vertices(1)$x)
  yrng = range(hexagon_vertices(1)$y)
  p = ggplot2::ggplot() +
    geom_hexagon(1, fill = background, colour = background, ...) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    ) +
    ggplot2::coord_fixed(
      xlim = xrng * (dpi + 2) / dpi,
      ylim = yrng * (dpi + 2) / dpi,
      expand = FALSE
    )
  tmp = tempfile(fileext = ".png")
  ggplot2::ggsave(
    tmp,
    p,
    height = diff(yrng),
    width = diff(xrng),
    dpi = dpi
  )
  # target_ar = diff(xrng) / diff(yrng)
  mask = magick::image_read(tmp)
  scaled = magick::image_scale(
    image,
    geometry = magick::geometry_area(2 * dpi * scale, 2 * dpi * scale)
  )
  dims = magick::image_info(scaled)
  smallest = min(dims$height, dims$width)
  crop = magick::image_crop(
    scaled,
    geometry = magick::geometry_area(smallest, smallest),
    gravity = "center"
  )
  magick::image_composite(
    mask,
    scaled,
    operator = "atop",
    offset = magick::geometry_point(nudge_x * dpi, -nudge_y * dpi),
    gravity = "center"
  )
}
