# Add text along an edge or at a vertex of a hex sticker

Positions text on a point-up hexagon centred in the image. The radius is
one inch by default. Text follows the edge (or a vertex's neighbour
chord) and stays upright. Uses the same anchor and text-justification
conventions as
[`geom_hexframe()`](https://terminological.github.io/pkgtools/reference/geom_hexframe.md).
It renders text onto transparency, measures its trimmed pixel bounds
(including outlines), and rotates the justification-to-centre offset
before compositing. Rotation retains a transparent background.
Independent font renderers can differ slightly in glyph metrics and
antialiasing; the placement convention is shared, not the exact pixels.

## Usage

``` r
hex_annotate(
  image,
  label,
  edge = 1,
  vjust = 0.8,
  hjust = 0.5,
  size = 12,
  ...,
  dpi = 300,
  radius = 1,
  vertex = NULL
)
```

## Arguments

- image:

  A Magick image containing a hex sticker.

- label:

  Annotation text.

- edge:

  Edge number. Edge 1 is the upper-left edge. Edges advance clockwise
  and wrap every six. (default `` `1` `` \[numeric\])

- vjust:

  Radial position as a fraction of the radius. Use 1 at the selected
  edge or vertex and smaller values toward the centre. (default
  `` `0.8` `` \[numeric\])

- hjust:

  Position along the edge, or along the parallel line through the
  selected vertex. Use 0.5 to centre the anchor. (default `` `0.5` ``
  \[numeric\])

- size:

  Font size in points. (default `` `12` `` \[numeric\])

- dpi:

  Resolution of the sticker in pixels per inch. (default `` `300` ``
  \[numeric\])

- radius:

  Reference hexagon radius in inches. For a frame annotation, use its
  inner radius. Includes the same rendering margin as
  [`hex_frame()`](https://terminological.github.io/pkgtools/reference/hex_frame.md).
  (default `` `1` `` \[numeric\])

- vertex:

  Optional vertex number, overriding `edge`. Vertex 1 is at the top,
  increasing clockwise and wrapping every six. Text follows the chord
  from the preceding to following vertex, horizontal for vertex 1.
  (default `` `NULL` `` \[NULL\])

- ...:

  Additional named arguments passed on to
  [`magick::image_annotate`](https://docs.ropensci.org/magick/reference/painting.html)

  `color`

  :   a valid https://imagemagick.org/Magick++/Color.htmlcolor string
      such as "navyblue" or "#000080". Use "none" for transparency.

  `point`

  :   a geometry_point string indicating the starting point of the
      flood-fill

  `fuzz`

  :   relative color distance (value between 0 and 100) to be considered
      similar in the filling algorithm

  `refcolor`

  :   if set, fuzz color distance will be measured against this color,
      not the color of the starting point. Any color (within fuzz color
      distance of the given refcolor), connected to starting point will
      be replaced with the color. If the pixel at the starting point
      does not itself match the given refcolor (according to fuzz) then
      no action will be taken.

  `font`

  :   string with font family such as "sans", "mono", "serif", "Times",
      "Helvetica", "Trebuchet", "Georgia", "Palatino" or "Comic Sans".
      See magick_fonts() for what is available.

  `style`

  :   value of style_types for example "italic"

  `weight`

  :   thickness of the font, 400 is normal and 700 is bold, see
      magick_fonts().

  `kerning`

  :   increases or decreases whitespace between letters

  `decoration`

  :   value of decoration_types for example "underline"

  `strokecolor`

  :   a https://imagemagick.org/Magick++/Color.htmlcolor string adds a
      stroke (border around the text)

  `strokewidth`

  :   set the strokewidth of the border around the text

  `boxcolor`

  :   a https://imagemagick.org/Magick++/Color.htmlcolor string for
      background color that annotation text is rendered on.

## Value

The annotated Magick image.

## Examples

``` r
if (FALSE) {
  sticker = hex_crop(magick::image_blank(128, 128, "steelblue"), dpi = 72)
  hex_annotate(
    sticker,
    "Example",
    color = "navy",
    font = "sans",
    dpi = 72
  )
}
```
