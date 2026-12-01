# Centre, scale, and mask an image as a hexagon

Crops the source to the hexagon canvas aspect ratio, scales it, and
composites it against a point-up hexagon. The canvas outside the hexagon
is transparent. The default canvas is two inches high.

## Usage

``` r
hex_crop(
  image,
  scale = 1,
  ...,
  nudge_x = 0,
  nudge_y = 0,
  background = "white",
  dpi = 300
)
```

## Arguments

- image:

  A Magick image containing the artwork.

- scale:

  Positive multiplier for the artwork size. (default `` `1` ``
  \[numeric\])

- nudge_x, nudge_y:

  Artwork offsets in inches. Positive values move right and up. (default
  `` `0` `` \[numeric\])

- background:

  Fill behind the artwork inside the hexagon. (default `` `white` ``
  \[character\])

- dpi:

  Canvas resolution in pixels per inch. (default `` `300` ``
  \[numeric\])

- ...:

  Additional named arguments passed on to
  [`geom_hexagon`](https://terminological.github.io/pkgtools/reference/geom_hexagon.md)

  `...`

  :   Additional named arguments passed on to
      [`ggplot2::geom_polygon`](https://ggplot2.tidyverse.org/reference/geom_polygon.html)

      `position`

      :   A position adjustment to use on the data for this layer. This
          can be used in various ways, including to prevent overplotting
          and improving the display. The position argument accepts the
          following:

          The result of calling a position function, such as
          position_jitter(). This method allows for passing extra
          arguments to the position. A string naming the position
          adjustment. To give the position as a string, strip the
          function name of the position\_ prefix. For example, to use
          position_jitter(), give the position as "jitter". For more
          information and other ways to specify the position, see the
          layer position documentation.

      `...`

      :   Other arguments passed on to layer()'s params argument. These
          arguments broadly fall into one of 4 categories below.
          Notably, further arguments to the position argument, or
          aesthetics that are required can not be passed through ....
          Unknown arguments that are not part of the 4 categories below
          are ignored.

          Static aesthetics that are not mapped to a scale, but are at a
          fixed value and apply to the layer as a whole. For example,
          colour = "red" or linewidth = 3. The geom's documentation has
          an Aesthetics section that lists the available options. The
          'required' aesthetics cannot be passed on to the params.
          Please note that while passing unmapped aesthetics as vectors
          is technically possible, the order and required length is not
          guaranteed to be parallel to the input data. When constructing
          a layer using a stat\_\*() function, the ... argument can be
          used to pass on parameters to the geom part of the layer. An
          example of this is stat_density(geom = "area", outline.type =
          "both"). The geom's documentation lists which parameters it
          can accept. Inversely, when constructing a layer using a
          geom\_\*() function, the ... argument can be used to pass on
          parameters to the stat part of the layer. An example of this
          is geom_area(stat = "density", adjust = 0.5). The stat's
          documentation lists which parameters it can accept. The
          key_glyph argument of layer() may also be passed on through
          .... This can be one of the functions described as key glyphs,
          to change the display of the layer in the legend.

      `rule`

      :   Either "evenodd" or "winding". If polygons with holes are
          being drawn (using the subgroup aesthetic) this argument
          defines how the hole coordinates are interpreted. See the
          examples in grid::pathGrob() for an explanation.

      `lineend`

      :   Line end style (round, butt, square).

      `linejoin`

      :   Line join style (round, mitre, bevel).

      `linemitre`

      :   Line mitre limit (number greater than 1).

      `na.rm`

      :   If FALSE, the default, missing values are removed with a
          warning. If TRUE, missing values are silently removed.

      `show.legend`

      :   logical. Should this layer be included in the legends? NA, the
          default, includes if any aesthetics are mapped. FALSE never
          includes, and TRUE always includes. It can also be a named
          logical vector to finely select the aesthetics to display. To
          include legend keys for all levels, even when no data exists,
          use TRUE. If NA, all levels are shown in legend, but
          unobserved levels are omitted.

## Value

The cropped Magick image.

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  artwork = magick::image_blank(128, 128, "steelblue")
  hex_crop(artwork, scale = 0.8, background = "white", dpi = 72)
}
#> # A tibble: 1 × 7
#>   format width height colorspace matte filesize density                         
#>   <chr>  <int>  <int> <chr>      <lgl>    <int> <chr>                           
#> 1 PNG      124    144 sRGB       TRUE         0 +28.339999999999999858x+28.3399…
```
