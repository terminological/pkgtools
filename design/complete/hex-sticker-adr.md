# Hex sticker generation

Build a regular point-up hexagon with ggplot2 polygon and text layers.
Use a square two-inch canvas to match the source design. The sticker
label uses points and fits the available edge at draw time. Artwork uses
a separate inset and a scale relative to that inset.

Embed ggplot artwork as a grid grob so it stays vector in vector output.
Rasterize SVG artwork proportionally with librsvg and place it with grid
without stretching. The sticker border and label stay vector in SVG
output. Use ordinary ggplot2 ggsave for file output.
