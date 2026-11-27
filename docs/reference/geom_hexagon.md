# Draw a regular hexagon with an optional edge label

Coordinates use the plot's data units. Use
[`ggplot2::coord_fixed()`](https://ggplot2.tidyverse.org/reference/coord_fixed.html)
to keep the sides equal on the page.

## Usage

``` r
geom_hexagon(radius, x = 0, y = 0, ..., label = NULL)
```

## Arguments

- radius:

  Distance from the centre to each vertex.

- x, y:

  Coordinates of the centre. (default `` `0` `` \[numeric\])

- ...:

  Aesthetics and other arguments for
  [`ggplot2::geom_polygon()`](https://ggplot2.tidyverse.org/reference/geom_polygon.html).

- label:

  Optional named list with `text` and text aesthetics such as `colour`,
  `size`, and `size.unit`. Edge 1 is the upper-left edge. Edges advance
  clockwise and wrap every six. `hjust` positions the text along the
  edge and `vjust` sets its radial position, with 1 on the edge and
  smaller numbers closer to the centre. (default `` `NULL` `` \[NULL\])

## Value

A ggplot2 layer, or a list of layers when a label is supplied.

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggplot2::ggplot() +
    geom_hexagon(1, fill = "darkorange", label = list(text = "Example")) +
    ggplot2::coord_fixed()
}
```
