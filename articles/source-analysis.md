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
    ## 1        1 r        file231813db335c.R
    ## 2        2 examples examples

``` r

findings <- analyze_r_blocks(blocks)
findings$functions[c("name", "role", "qualification", "classification")]
```

    ## # A tibble: 2 × 4
    ##   name   role  qualification classification
    ##   <chr>  <chr> <chr>         <chr>         
    ## 1 filter call  ::            namespaced    
    ## 2 median call  ::            namespaced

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
`known_functions` for other candidate function names. A nearer lexical
binding takes precedence over the catalog. Parameters and other locally
bound values of unknown type are not promoted to function references
through name matching. A recognized unbound name can still resolve
through imports or other runtime context, so the catalog does not prove
its provider.

`function_evidence` explains inclusion in the function table: `call`
identifies call syntax; `function_definition` identifies an explicit
lexical function; `package_export` and `package_internal` describe
package-function evidence; `name_catalog` identifies a caller-supplied
candidate; and `unverified_namespace` marks a namespace reference whose
type could not be checked. Call syntax itself does not establish that
the runtime value is callable. `lexical_binding` describes where a name
is bound, independently of this evidence. For example, a locally defined
`server` passed to another function has `lexical_binding` classification
and `function_definition` evidence. A parameter used as a value remains
in `variables`. For unqualified value references, `package_export` only
establishes a matching exported function name; it does not prove that
this occurrence denotes it.

Known namespaced nonfunctions, such as the list
[`shiny::tags`](https://rstudio.github.io/htmltools/reference/builder.html),
appear in `variables` as `namespaced_nonfunction`. The expression
`shiny::tags$div()` also produces a separate member-call finding for
`div` in `functions`.

`definitions` records parameters, simple assignments, loops and nonlocal
assignment sites. `variables` records uses with a basic lexical
classification. An unresolved value is a candidate global, since the
source may rely on imports, other files, or an existing analysis
environment. Function calls have their own resolution classification in
`functions`.

For the simpler separation used by qualification and globals workflows,
three internal extractors operate on the same analysis:

``` r

known <- pkgtools:::filter_function_candidates(findings)
references <- pkgtools:::filter_function_references(
  findings, packages = c("base", "stats", "utils")
)
globals <- pkgtools:::filter_undefined_globals(
  findings, packages = c("base", "stats", "utils")
)
```

`known` contains literal function definitions and syntactic calls. It
excludes bare values guessed to be function references. The `role`,
`qualification`, `package`, and `classification` columns distinguish
definitions, calls, namespaced calls, and local resolution. Calls of
unknown providers still need provider resolution before qualification.

`references` contains unresolved bare symbols whose names match exported
functions in exactly the selected packages. It includes defaults and
values outside callback arguments. `candidate_packages` lists every
matching package for each occurrence;
`function_evidence = "export_name_match"` makes the uncertainty
explicit. This view does not attempt to recognise data masks.

`globals` contains the remaining unresolved symbols inside function
bodies, excluding those possible references. Parameters, assignments,
and enclosing bindings resolve using the existing static scope model.
Analyzed package R files also share top-level bindings. Ordinary scripts
remain independent. Quoted/formula syntax, explicit pronoun members,
base constants, and defaults outside function bodies are excluded. No
source is changed: callers can group the occurrences by block, scope,
and name to prepare NULL assignments. No `.data` rewriting is involved.

All three retain occurrence locations and nodes. They reuse the analyzed
source; only the explicitly selected packages’ function exports are
inspected.

For development, two unexported filters preserve the finding columns and
nodes:

``` r

pkgtools:::filter_package_functions(findings, pkg = ".")
pkgtools:::filter_unqualified_functions(
  findings, pkg = ".", include_base = FALSE, include_package = FALSE
)
```

The first returns definition rows for top-level function assignments in
the package’s R files, including private functions. It only returns
definitions already present in the supplied analysis; analyze the R
directory for a complete inventory. Definition nodes identify the
assigned name.

The second returns unqualified calls and references, excluding base
functions and package functions by default. Its flags independently
include those groups. This older discovery filter can include
export-name guesses; use the three extractors above to keep calls,
possible references, and globals separate. Base means the base
namespace, rather than all default packages. Package definitions take
precedence over matching base names. Locally resolved functions and
parameters are always excluded, including bindings in enclosing
functions, regardless of the inclusion flags. They already resolve
without a namespace. Their raw analyzer findings retain syntactic
`unqualified` status; the filter treats lexical resolution as sufficient
qualification. Other package R files are read on demand to recognise
cross-file definitions; their additional findings are not added to the
returned table. Use `pkg = NULL` for an analysis without package
context.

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

To prepare an edit for review, add a `replace` column to selected
findings and pass the changeset with either the original file or a
character vector:

``` r

path <- "R/example.R"
findings <- analyze_r_blocks(read_r_blocks(path))
changes <- subset(findings$functions,
  role == "call" & name == "median" & qualification == "unqualified")
changes$replace <- rep("stats::median", nrow(changes))
review <- pkgtools:::apply_source_changes(changes, file = path)
# Alternatively: apply_source_changes(changes, code = readr::read_lines(path))
merge_code(value = review$old, new = review$new)
```

The internal helper returns `list(new = ..., old = ...)` and never
writes the file. It validates all node texts, source positions, and
freshly parsed node ranges/types before applying the changes in reverse
source order. Overlapping edits are rejected. An empty replacement
deletes the matched text; an insertion beside a node includes that
node’s text in its replacement. Only entirely empty input permits a
zero-width insertion, with one row and all six positions zero.

Both original code and replacements are split into line vectors,
preserving blank lines and normalizing CRLF separators. Input files are
read using
[`readr::read_lines()`](https://readr.tidyverse.org/reference/read_lines.html),
including its handling of the final line terminator. Replacements may
contain newlines and need not be syntactically complete for review. A
multiline extracted node must match the actual original-file slice;
wrappers removed during extraction are not automatically recreated.

The single-file
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md)
function uses this pipeline directly against the editor snapshot. It
only qualifies explicit calls; possible bare function references remain
unchanged. Other package R files supply scope on demand, and the
examined package is not loaded. After merge review, the addin fetches
the original document by ID and verifies that its path and exact
contents still match the snapshot before setting the editor text. Punk
mode performs the same check. Unsaved differences from disk are
permitted, and the function does not write the file.

`fix_unqualified_fns_eager(using = c("stats", "utils"))` uses the same
editor checks and adds possible references to exported functions from
`using`. Matching references follow the supplied package order; explicit
calls retain the existing provider preferences. `using = character()`
selects calls only. Base and locally resolved bindings remain
unqualified.

Namespace discovery is independent of Imports versus Suggests. Calls can
use function exports from installed Depends, Imports and Suggests, plus
loaded package namespaces, in every source context. Existing provider
preferences still apply. No examined project is loaded, no packages are
attached, and missing optional dependencies are skipped. Bare references
remain restricted to `using`.

Package functions stay unqualified in runtime R code, tests and `@unit`
blocks. In public documentation (vignettes, R Markdown and `@examples`),
exported package functions use `pkg::function()`. A private helper stays
unchanged and produces a prominent warning. The fixer never inserts an
internal namespace operator. Existing internal access in public
documentation is warned about, including already qualified expressions.

The qualifier also recognizes top-level function assignments in earlier
runnable chunks of the same R Markdown document. These bindings stay
unqualified and shadow package candidates, including in later inline R.
Definitions in chunks explicitly marked `eval = FALSE` (or
`#| eval: false`) are excluded. Nested or later chunk definitions do not
become earlier document bindings. Raw
[`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md)
output remains block-local; this additional context belongs to the
qualification planner.

Remaining unmatched vignette names produce one informational message per
invocation, such as `Unmatched vignette functions: helper_a, helper_b`.
Repeated occurrences and names across bulk vignette inputs are
deduplicated for that summary, while all source locations remain in
diagnostics. Functions provided by
[`source()`](https://rdrr.io/r/base/source.html) or standalone setup
scripts are not recursively resolved and may appear here; those files
are never executed by the fixer.

Unmatched calls in package R code, tests, examples and unit blocks still
warn with source locations. Private API use in public documentation also
retains prominent warnings. Computed/member calls and arbitrary unknown
bare values are outside these diagnostics. Resolution remains best
effort for conditional execution, dynamic chunk options and externally
created bindings.

Bulk qualification uses the same planner:

``` r

report <- fix_unqualified_fns_bulk(
  pkg = ".", rDirectories = c("R", "tests/testthat", "vignettes"),
  using = c("stats", "utils")
)
report$diagnostics
```

Directories are resolved relative to `pkg`, and missing directories are
skipped. The bulk tool plans and validates all changes and emits
warnings and one vignette summary as appropriate before confirmation or
writing. It records the existing Git safety point and verifies source
snapshots before writing. If a later write fails, earlier writes are
restored. It returns per-file old/planned contents, occurrence counts
and structured diagnostics. Problematic expressions stay unchanged while
other safe edits can proceed. The warning classes are
`pkgtools_private_function_warning` and
`pkgtools_unresolved_function_warning`, both inheriting from
`pkgtools_qualification_warning`; each carries a `diagnostics` table.
The informational vignette summary has class
`pkgtools_vignette_unmatched_message` and carries its detailed table
too. Setting `options(warn = 2)` makes warnings abort before any writes;
it does not turn vignette informational messages into errors.

Qualification does not modify DESCRIPTION. Run
[`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md)
afterward: the project’s conservative policy puts dependencies used in R
code/examples in Imports, while tests and vignettes can use Suggests. It
does not infer gates around optional example code. This is intentionally
stricter than the [conditional example
guidance](https://r-pkgs.org/dependencies-in-practice.html#sec-dependencies-in-suggests-in-examples-and-vignettes).

The unresolved-symbol fixers use the third extraction view. In the
editor, run `fix_unresolved_symbols(width = 80)`; for package files, use
`fix_unresolved_symbols_bulk(pkg = ".", width = 80)`. Each outermost
function gets a declaration such as
`column1 = column2 = plot_x = plot_y = NULL` as its first executable
statement after leading comments. Long chains wrap at assignment
boundaries. An existing leading uncommented NULL chain is extended when
possible, and repeated runs make no further edits.

The fixers use `filter_undefined_globals(..., packages = character())`,
so export-name matching does not suppress columns such as `offset`,
`mean` or `head`. Bare callback values such as `rnorm` remain eligible
too. Explicit function calls and namespaced values are unaffected;
parameters, local/package bindings and base constants remain resolved.
The configurable analysis extractor keeps its existing default, and
eager qualification is unchanged.

Names used in nested functions are grouped under the outermost parent.
Parameters and enclosing assignments remain resolved: a generator such
as `function(x) return(function(y) x + y)` needs no declaration.
Expression bodies are wrapped in braces when needed; function-local
return and capture behaviour is preserved for the controlled generator
fixtures. These are static candidates, so merge review and package tests
remain the way to assess the chosen names.

Only executable R-file functions are edited. Vignettes, R Markdown,
globals.R, roxygen example/unit text and top-level expressions are
skipped. The fixers neither register global variables nor add `.data`
pronouns. Editor snapshots and bulk commit/rollback checks are shared
with qualification; bulk symbol fixing does not update DESCRIPTION.
[`fix_global_variables()`](https://terminological.github.io/pkgtools/reference/fix_global_variables.md)
is deprecated, and
[`fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md)
includes the new bulk fixer without running a package check.
[`fix_check()`](https://terminological.github.io/pkgtools/reference/fix_check.md)
combines editor qualification, local declarations and Unicode string
edits into one review against the original buffer.

The fixture projects under `tests/fixtures/` cover package masking and
namespace defects, standalone private functions, startup scripts, and
vignette setup directives. Tests also compare ordinary fixture functions
with
[`codetools::findGlobals()`](https://rdrr.io/pkg/codetools/man/findGlobals.html).
Runtime oracles execute only controlled test fixtures, never source
provided to the analyzer.
