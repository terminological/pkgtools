# Planned Functionality

## Remove the deprecated `@dparam` alias in 2.0

The alias remains available in 1.x. The [default documentation decision](complete/dparam-as-param.md#decisions-confirmed-by-the-user-2026-09-08) schedules its removal for 2.0.


## Formatting

can you add functions to style_roxygen style_markdown and style_R_markdown and style_source?

style_roxygen, style_markdown will identify text blocks and bulleted lists and @param style annotations and word wrap them to the default width (I created a .get_width() helper which looks up RStudios settings.) plus breaking at the end of the sentence if the following sentence does not fit in the current line and the sentence end is >60% of the width (semantic line breaks). Leaving all other content alone, and not breaking links / URLs or `unformatted text` blocks.

style_R_markdown will apply style_markdown to markdown blocks, and style_text to executable R blocks.
style_source will apply style_roxygen, & style_text to @examples and @unit blocks and style_text to code.

Then update inst/pkgtools-fmt.R to use the style_source, style_markdown and style_R_markdown as appropriate.

I'd also like a function to style a whole package (all 3 file types) in the R, vignettes, data-raw, and tests directory plus README and other markdown files in the root. and rebuild documentation with devtools::document().