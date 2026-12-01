# Tree-sitter code analysis infrastructure

Expose read_r_blocks() for source-mapped R, R Markdown chunks, inline R,
and roxygen examples/unit bodies. Use the R grammar for R syntax and
CommonMark for Markdown boundaries. Each block retains its original path,
line/byte mapping, and a Tree-sitter tree.

Expose analyze_r_blocks() to return node-bearing tables for function calls
and references, binding sites, variable references, source directives,
and parse diagnostics. Classify named argument labels, namespace names,
member names and quoted syntax separately from variable references.
Function values can be recognized using a caller-provided catalog and
exports of explicit packages, plus base/stats/utils. Unknown value names
remain variable references with an uncertain role.

Track basic function lexical bindings for useful local/global candidates,
without evaluating user code. Treat dplyr data masks, explicit .data/.env,
formula quotation and tidy injection as syntax contexts. An unresolved
mask name is ambiguous between a column and environment lookup, and is
never declared safe for automatic .data rewriting. Bare dplyr function
names are candidates because their runtime binding may be unknown.

A project is not loaded or sourced. Record source() paths and block/file
boundaries for phase 2. No data-flow or cross-file execution-order claims
are made. Compare ordinary fixture function globals with codetools in tests.
Existing fixers continue to use their current analysis until integration.
