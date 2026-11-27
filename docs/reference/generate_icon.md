# Generate a package logo from a plot or SVG

The artwork sits below the upper-left label. The label is measured on
the output device and shrinks to fit its edge. Artwork scales
independently of label size. Plot artwork retains its ggplot theme and
vector layers stay vector on vector devices. SVG artwork is rendered
proportionally to a bitmap.

## Usage

``` r
generate_icon(
  image,
  pkg = ".",
  border = "darkorange",
  fill = "white",
  label_colour = border,
  label_size = 12,
  image_scale = 1,
  font_family = "",
  dpi = 300,
  preview = NA
)
```

## Arguments

- image:

  A ggplot object or the path to a local SVG file.

- pkg:

  Package path or object accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `.` `` \[character\])

- border, fill:

  Colours for the outer border and inner face. (default
  `` `darkorange` `` \[character\])

- label_colour:

  Label colour, which defaults to the border colour. (default
  `` `border` ``)

- label_size:

  Maximum label font size in points. (default `` `12` `` \[numeric\])

- image_scale:

  Positive multiplier for the artwork inset. Values above 1 enlarge the
  artwork beyond its default inset. (default `` `1` `` \[numeric\])

- font_family:

  Font family for the label. The empty string uses the graphics device's
  default font. (default ``` `` ``` \[character\])

- dpi:

  Resolution for raster output. (default `` `300` `` \[numeric\])

- preview:

  `NA` opens the PNG and asks before saving in an interactive session,
  and saves directly in a non-interactive session. `TRUE` only opens the
  PNG. `FALSE` saves directly. A preview-only PNG stays in the session's
  temporary directory for the browser to read. (default `` `NA` ``
  \[logical\])

## Value

Invisibly, the sticker as a ggplot object or `NULL` if declined.

## Details

The package name is used as the label. The sticker is rendered on a
transparent two-inch square canvas using
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).
When saving, the PNG is copied to `man/figures/logo.png` and linked from
the README title.

[`pkgdown::build_favicons()`](https://pkgdown.r-lib.org/reference/build_favicons.html)
then refreshes the favicons using RealFaviconGenerator. SVG input
requires `rsvg`.

## Examples

``` r
if (FALSE) {
  artwork <- ggplot2::ggplot(mtcars, ggplot2::aes(disp, mpg)) +
    ggplot2::geom_point(colour = "darkorange") +
    ggplot2::theme_void()
  generate_icon(artwork, pkg = ".")
}
```
