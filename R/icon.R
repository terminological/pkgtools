#' Draw a regular hexagon with an optional edge label
#'
#' Coordinates use the plot's data units. Use `ggplot2::coord_fixed()` to
#' keep the sides equal on the page.
#'
#' @param radius Distance from the centre to each vertex.
#' @param x,y Coordinates of the centre.
#' @inheritDotParams ggplot2::geom_polygon -mapping -data -stat
#' @param annotation Optional named list with `label` and aesthetics such as
#'   `colour`, `size`, and `size.unit`. Edge 1 is the upper-left edge.
#'   Edges advance clockwise and wrap every six. `hjust` positions the
#'   annotation along the edge and `vjust` sets its radial position, with 1
#'   on the edge and smaller numbers closer to the centre.
#' @return A ggplot2 layer, or a list of layers when a label is supplied.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot() +
#'     geom_hexagon(1, fill = "darkorange", label = list(text = "Example")) +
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
#' Coordinates use the plot's data units. Use `ggplot2::coord_fixed()` to
#' keep the sides equal on the page.
#'
#' @param outer_radius Distance from the centre to each vertex of the outside.
#' @param inner_radius Distance from the centre to each vertex of the inside.
#' @param x,y Coordinates of the centre.
#' @param fill,colour colours of the frame fill and edge
#' @inheritDotParams ggplot2::geom_polygon -mapping -data -stat
#' @param annotation Optional named list with `label` and aesthetics such as
#'   `colour`, `size`, and `size.unit`. Edge 1 is the upper-left edge.
#'   Edges advance clockwise and wrap every six. `hjust` positions the
#'   annotation along the edge and `vjust` sets its radial position, with 1
#'   on the edge and smaller numbers closer to the centre.
#' @return A ggplot2 layer, or a list of layers when a label is supplied.
#' @export
#' @examples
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
    outer_vertices %>% dplyr::mutate(subgroup=1),
    inner_vertices %>% dplyr::mutate(subgroup=2)
  )

  polygon = ggplot2::geom_polygon(
    mapping = ggplot2::aes(x = .data$x, y = .data$y, subgroup= .data$subgroup),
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

#' Generate a package logo from a plot or SVG
#'
#' The package name is used as the label. The sticker is rendered on a
#' transparent two-inch high canvas using [ggplot2::ggsave()]. When saving,
#' the PNG is copied to `man/figures/logo.png` and linked from the README title.
#'
#' [pkgdown::build_favicons()] then refreshes the favicons using
#' RealFaviconGenerator.
#'
#' @param source A ggplot object or the path to a local image file.
#' @param pkg Package path or object accepted by [devtools::as.package()].
#' @param dpi Resolution for raster output.
#' @param preview `NA` opens the PNG and asks before saving in an interactive
#'   session, and saves directly in a non-interactive session. `TRUE` only
#'   opens the PNG. `FALSE` saves directly. A preview-only PNG stays in the
#'   session's temporary directory for the browser to read.
#' @return Invisibly, the sticker as a ggplot object or `NULL` if declined.
#' @export
#' @examples
#' if (FALSE) {
#'   artwork = ggplot2::ggplot(mtcars, ggplot2::aes(disp, mpg)) +
#'     ggplot2::geom_point(colour = "darkorange") +
#'     ggplot2::geom_line() +
#'     ggplot2::theme_void()
#'   generate_icon(artwork, pkg = ".", label_edge=2preview = TRUE)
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
  dpi = 300
) {
  rlang::check_installed("ggplot2 (>= 3.5.0)")

  if (inherits(source, "ggplot")) {
    xrng = range(hexagon_vertices(1)$x)
    yrng = range(hexagon_vertices(1)$y)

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

#' Title
#'
#' @param image
#' @param label
#' @param edge
#' @param vjust
#' @param hjust
#' @param size
#' @inheritDotParams magick::image_annotate
#' @param dpi
#'
#' @returns
#' @export
#'
#' @examples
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

#' Title
#'
#' @param image
#' @inheritDotParams geom_hexframe
#' @param dpi 
#' @param outer_radius only required in highly customised situations
#'
#' @returns
#' @export
#'
#' @examples
#' tiger = magick::image_read_svg('http://jeroen.github.io/images/tiger.svg', width = 350)
#' hex_frame(hex_crop(tiger,background="black",scale=0.8))
#' 
hex_frame = function(image, ..., dpi = 300, outer_radius=1) {
  xrng = range(hexagon_vertices(outer_radius)$x)
  yrng = range(hexagon_vertices(outer_radius)$y)
  p = ggplot2::ggplot() +
    geom_hexframe(outer_radius=outer_radius, ...) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    ) +
    ggplot2::coord_fixed(xlim = xrng*(dpi+2)/dpi, ylim = yrng*(dpi+2)/dpi, expand=FALSE)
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

#' Title
#'
#' @param image
#' @param scale
#' @param ... Not used
#' @param nudge_x
#' @param nudge_y
#' @param background
#' @param dpi
#'
#' @returns
#' @export
#'
#' @examples
#' tiger = magick::image_read_svg('http://jeroen.github.io/images/tiger.svg', width = 350)
#' hex_crop(tiger,background="black")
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
    ggplot2::coord_fixed(xlim = xrng*(dpi+2)/dpi, ylim = yrng*(dpi+2)/dpi, expand=FALSE)
  tmp = tempfile(fileext = ".png")
  ggplot2::ggsave(
    tmp,
    p,
    height = diff(yrng),
    width = diff(xrng),
    dpi = dpi
  )
  target_ar = diff(xrng) / diff(yrng)
  mask = magick::image_read(tmp)
  dims = magick::image_info(image)
  smallest = min(dims$height * target_ar, dims$width)
  crop = magick::image_crop(
    image,
    geometry = magick::geometry_area(smallest, smallest / target_ar),
    gravity = "center"
  )
  scaled = magick::image_scale(
    crop,
    geometry = magick::geometry_area(2 * dpi * scale, 2 * dpi * scale)
  )
  magick::image_composite(
    mask,
    scaled,
    operator = "atop",
    offset = magick::geometry_point(nudge_x * dpi, -nudge_y * dpi),
    gravity = "center"
  )
}
