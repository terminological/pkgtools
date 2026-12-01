# Tree-sitter source analysis

[`read_r_blocks()`](https://terminological.github.io/pkgtools/reference/read_r_blocks.md)
reads R files, roxygen examples and unit bodies, R Markdown chunks, and
inline R. It parses without running the source. Each block keeps a
Tree-sitter tree and a mapping back to its original file.

``` r
library(pkgtools)
path <- tempfile(fileext = ".R")
writeLines(c(
  "#' @examples",
  "#' stats::median(1:3)",
  "summarise_values <- function(data) {",
  "  dplyr::filter(data, amount > cutoff)",
  "}"
), path)
blocks <- read_r_blocks(path)
blocks[c("block_id", "kind", "label")]
```

    ## # A tibble: 2 × 3
    ##   block_id kind     label             
    ##      <int> <chr>    <chr>             
    ## 1        1 r        file451c3feee1ae.R
    ## 2        2 examples examples

``` r
findings <- analyze_r_blocks(blocks)
findings$functions[c("name", "role", "qualification", "classification")]
```

    ## # A tibble: 3 × 4
    ##   name   role      qualification classification 
    ##   <chr>  <chr>     <chr>         <chr>          
    ## 1 filter call      ::            namespaced     
    ## 2 data   reference unqualified   lexical_binding
    ## 3 median call      ::            namespaced

``` r
findings$variables[c("name", "classification", "context", "function_name")]
```

    ## # A tibble: 3 × 4
    ##   name   classification      context     function_name   
    ##   <chr>  <chr>               <chr>       <chr>           
    ## 1 data   bound               ""          summarise_values
    ## 2 amount data_mask_candidate "data_mask" summarise_values
    ## 3 cutoff data_mask_candidate "data_mask" summarise_values

``` r
unlink(path)
```

The returned tables contain the original Tree-sitter nodes in a `node`
list-column. Keep those nodes and the associated trees together when
passing findings to another tool. Columns `start_byte` and `end_byte`
address the original UTF-8 file, including the roxygen prefixes or
Markdown delimiters. Offsets are zero-based and the end is exclusive.
Lines are one-based and columns are zero-based bytes. Use these ranges
with the original bytes, before making any edits.

``` r
treesitter::node_text(findings$functions$node[[1]])
```

    ## [1] "dplyr::filter"

`functions` records namespace-qualified calls and references,
unqualified calls, and candidate callback/default values recognized
using package exports. The default catalog consults base, stats and
utils, plus explicitly named namespaces in the code. Add
`function_packages = c("base", "stats", "utils", "tibble")` or pass
`known_functions` for other candidate function names. A recognized
exported name used as an argument could also refer to a local value, so
this catalog supports discovery rather than proving a provider.

`definitions` records parameters, simple assignments, loops and nonlocal
assignment sites. `variables` records uses with a basic lexical
classification. An unresolved value is a candidate global, since the
source may rely on imports, other files, or an existing analysis
environment. Function calls have their own resolution classification in
`functions`.

Inside data-masking calls, `amount` and `cutoff` above both become
`data_mask_candidate` findings. Their spelling cannot establish which is
a column. An explicit `.data$amount` is classified as `explicit_data`.
An unresolved `.env$cutoff` becomes `environment_unresolved`. Bare dplyr
verb names have `possible_data_mask` context because another function
might have that name. No finding authorizes an automatic `.data$`
rewrite.

Quoted code, formulas and tidy injection have separate classifications.
Arguments named `total =` in a summary are not ordinary lexical
assignments. This first pass does not infer the resulting data schema.

`sources` records [`source()`](https://rdrr.io/r/base/source.html) and
[`sys.source()`](https://rdrr.io/r/base/sys.source.html). Literal
filenames have `kind = "literal"`; computed paths have
`kind = "dynamic"` and an unknown path. No files are sourced during
analysis. Cross-file scope and execution order remain later work. Each R
Markdown chunk and extracted roxygen block is currently independent.

`diagnostics` contains parse-error nodes. A block with a parse error
contributes no function, definition, or variable findings until its
syntax is repaired. The parser tolerates invalid input for diagnostics
without treating it as successfully analyzed code.

The fixture projects under `tests/fixtures/` cover package masking and
namespace defects, standalone private functions, startup scripts, and
vignette setup directives. Tests also compare ordinary fixture functions
with
[`codetools::findGlobals()`](https://rdrr.io/pkg/codetools/man/findGlobals.html).
Runtime oracles execute only controlled test fixtures, never source
provided to the analyzer.
