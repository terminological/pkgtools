# Function-reference evidence

## Standalone suggested package dependencies

Accept a YAML `suggests:` list using the same package/version syntax as
`imports:`. Parse it for every standalone, including transitive dependencies.
In a package, `use_standalone()` adds these packages to Suggests; an `imports:`
requirement for the same package takes precedence. Preserve existing stronger
DESCRIPTION dependency types through the existing usethis dependency handling.
For vignette imports, both fields remain Suggests requirements and are checked
by setup.R. Non-package analysis projects treat both fields as dependency
requirements through the existing renv/.Rprofile workflows. Do not change
the standalone-file `dependencies:` field, which names other standalone files.

The current decision is the [three-extractor contract](analysis-extractors.md).
It separates syntactic functions, possible exported-function references, and
remaining globals without probability scoring or `.data` rewriting. Existing
analyzer evidence fields remain informational rather than automation policy.

Function calls are identified by syntax. Function values require separate
evidence: a nearest lexical binding explicitly defined as a function, an
installed package function, or an explicit caller-supplied name catalog.
An exported function with the same name must not override a nearer parameter
or nonfunction binding. Unknown callback parameters remain variables unless
they occur as the callee of a call.

Keep binding classification separate from function evidence. Add
`function_evidence` to finding tables so callers can distinguish call syntax,
local function definitions, package exports, caller-supplied names, and
unverified namespace references. A namespaced value known to be a nonfunction
belongs in the variable table, including list objects used in member calls.
Unknown namespace references remain candidates with explicit uncertainty.

This correction retains block-local, order-insensitive analysis. It does not
introduce runtime evaluation of target code or project-level type inference.

## Internal analysis filters

`filter_package_functions(result, pkg = ".")` returns original definition
rows for top-level literal function assignments in the examined package's R
directory. Both exported and private definitions are included, independently
of NAMESPACE. Nested functions, nonfunctions, examples, and vignettes are
excluded. It filters the supplied analysis rather than discovering additional
definitions; analyze the package R files to obtain a complete inventory.

`filter_unqualified_functions(result, pkg = ".", include_base = FALSE,
include_package = FALSE)` returns original function findings whose qualification
is `unqualified`. The flags independently include base-namespace functions and
top-level package functions. Locally resolved bindings are always excluded:
local functions, callback parameters, and bindings in enclosing lexical scopes
already resolve without a namespace. This applies for every combination of
the two flags; there is no `include_local` option. The underlying analyzer
continues to report their syntactic qualification as `unqualified`, while the
filter treats lexical resolution as sufficient qualification. A binding in an
unrelated scope must not suppress an unresolved call with the same name.
Package definitions take precedence over base names. Other default packages
such as stats are not base.

When excluding package functions, reuse analyzed R blocks and read missing
package R files on demand to find definitions in other files. No target code
is executed and no package is installed or loaded. `pkg = NULL` permits filtering
non-package analyses without a package inventory. Preserve finding columns,
nodes, ordering, duplicates, and typed empty results. These utilities remain
unexported and do not change the analyzer's output schema.

