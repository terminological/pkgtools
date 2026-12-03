# Generate a package logo from a plot or image file

Composes a two-inch-high, point-up hex sticker with
[`hex_crop()`](https://terminological.github.io/pkgtools/reference/hex_crop.md)
and
[`hex_frame()`](https://terminological.github.io/pkgtools/reference/hex_frame.md).
A ggplot source is rendered to a raster with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
before compositing. The final width is approximately `sqrt(3)` inches.

## Usage

``` r
generate_icon(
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
  label_vertex = NULL,
  label_vjust = 0.95,
  label_hjust = 0.5,
  label_font = "sans",
  image_scale = 1,
  image_nudge_x = 0,
  image_nudge_y = 0,
  image_background = NA,
  dpi = 300
)
```

## Arguments

- source:

  A ggplot object or a path to a local image file. Raster files are read
  with
  [`magick::image_read()`](https://docs.ropensci.org/magick/reference/editing.html).
  SVG files use
  [`magick::image_read_svg()`](https://docs.ropensci.org/magick/reference/editing.html).

- pkg:

  A package path or object accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `.` `` \[character\])

- ...:

  Reserved for future use.

- preview:

  `TRUE` returns the image for preview. `FALSE` saves directly. `NA`
  displays the image using Magick's viewer and asks whether to save.
  (default `` `NA` `` \[logical\])

- package:

  Resolved package object. Defaults to resolving `pkg` with
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `devtools::as.package(pkg)` ``)

- background:

  Background colour inside the hexagon. (default `` `white` ``
  \[character\])

- frame_colour, frame_fill:

  Colours of the frame outline and fill. (default `` `black` ``
  \[character\])

- frame_width:

  Thickness of the frame in units of the outer radius. Use a value
  between zero and one. (default `` `0.1` `` \[numeric\])

- label:

  Text along the frame edge. Defaults to the package name. (default
  `` `package$package` ``)

- label_colour:

  Stroke colour for outlined text. (default `` `frame_colour` ``)

- label_fill:

  Text colour. Defaults to the frame fill. (default `` `frame_fill` ``)

- label_linewidth:

  Stroke width passed to
  [`magick::image_annotate()`](https://docs.ropensci.org/magick/reference/painting.html).
  Use `NA` to draw the label with ggplot2 or supply a width for outlined
  text. (default `` `NA` `` \[logical\])

- label_size:

  Label size in points. (default `` `12` `` \[numeric\])

- label_edge, label_vjust, label_hjust:

  Edge number, radial position, and position along the edge. Both label
  backends use the inner frame radius and requested DPI. See
  [`geom_hexagon()`](https://terminological.github.io/pkgtools/reference/geom_hexagon.md)
  for the convention. (default `` `1` `` \[numeric\])

- label_vertex:

  Optional vertex number (1 at the top, then clockwise). Overrides
  `label_edge`. Text follows the line between the neighbouring vertices;
  `label_vjust = 1` anchors at the vertex and `label_hjust = 0.5`
  centres it. Defaults to NULL for edge labels. (default `` `NULL` ``
  \[NULL\])

- label_font:

  Font family for the label. (default `` `sans` `` \[character\])

- image_scale:

  Positive multiplier for the artwork. A ggplot source starts at 66
  percent of the scale used for an image file. (default `` `1` ``
  \[numeric\])

- image_nudge_x, image_nudge_y:

  Horizontal and vertical offsets in units of the outer radius. Positive
  values move right and up. (default `` `0` `` \[numeric\])

- image_background:

  If a colour is given the input image will have this colour reverted to
  transparent before it is used in the icon. (default `` `NA` ``
  \[logical\])

- dpi:

  Raster resolution in pixels per inch. (default `` `300` ``
  \[numeric\])

## Value

A Magick image. Returned visibly for `preview = TRUE` and invisibly
after saving or declining to save.

## Details

When saving, writes `man/figures/logo.png` and adds the logo to the
README title.
[`pkgdown::build_favicons()`](https://pkgdown.r-lib.org/reference/build_favicons.html)
then refreshes the favicons using RealFaviconGenerator.

## Examples

``` r
if (FALSE) {
  artwork = ggplot2::ggplot(mtcars, ggplot2::aes(disp, mpg)) +
    ggplot2::geom_point(colour = "darkorange") +
    ggplot2::theme_void()
  generate_icon(artwork, pkg = ".", label_edge = 2, preview = TRUE)
}
```
