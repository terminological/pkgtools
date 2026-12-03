# Package index

## usethis style functions

These functions typically exist to make package development simpler by
fixing common errors in bulk. They assume the project is managed in a
git repository and make changes that may need manual reversion

- [`bump_dev_version()`](https://terminological.github.io/pkgtools/reference/bump_dev_version.md)
  : Update the version of a package, incrementing dev versions.

- [`document()`](https://terminological.github.io/pkgtools/reference/document.md)
  : Document package and non-package projects

- [`fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md)
  : Fix common source and package metadata issues in bulk

- [`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md)
  : Fixes dependencies in the namespace file.

- [`fix_global_variables()`](https://terminological.github.io/pkgtools/reference/fix_global_variables.md)
  :

  Adds global variables identified at `R CMD check` to a `globals.R`
  file

- [`fix_non_standard_files()`](https://terminological.github.io/pkgtools/reference/fix_non_standard_files.md)
  : Add non-standard and hidden package files to .Rbuildignore

- [`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md)
  : Fix unqualified functions in active source pane

- [`fix_unqualified_fns_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_bulk.md)
  : Qualify function calls and selected references across package files

- [`fix_unqualified_fns_eager()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_eager.md)
  : Qualify calls and possible function references in the editor

- [`fix_unresolved_symbols()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols.md)
  : Declare unresolved symbols locally in the active editor

- [`fix_unresolved_symbols_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols_bulk.md)
  : Declare unresolved symbols locally across package R files

- [`fix_utf8_encoding()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding.md)
  : Escape Unicode string literals in the active editor

- [`fix_utf8_encoding_bulk()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding_bulk.md)
  : Escape Unicode string literals across package source files

- [`migrate_to_pins()`](https://terminological.github.io/pkgtools/reference/migrate_to_pins.md)
  : Migrate package data to a github hosted pin board

- [`qcheck()`](https://terminological.github.io/pkgtools/reference/qcheck.md)
  : Check the package structure without running any code

- [`undo()`](https://terminological.github.io/pkgtools/reference/undo.md)
  :

  Undo a bulk `pkgtools` operation

- [`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)
  : Set up a package for pkgtools roxygen tags

- [`use_template()`](https://terminological.github.io/pkgtools/reference/use_template.md)
  : Use a template file

## Support for analysis projects

`usethis` focusses on package projects, but similar functions are useful
in analysis projects which may be maintained using `renv` rather than
description files.

- [`install_local()`](https://terminological.github.io/pkgtools/reference/install_local.md)
  :

  Install package locally using `renv` if available.

- [`set_renv_repos()`](https://terminological.github.io/pkgtools/reference/set_renv_repos.md)
  :

  Adds new repositories to the beginning of an `renv` lockfile

- [`unstable()`](https://terminological.github.io/pkgtools/reference/unstable.md)
  : Reload a set of packages that are in development on the local
  machine

## Standalone files

Standalones make a lot of sense for utility functions that are reused in
many places but not exposed to the user. This set of tools help you
setup and maintain them.

- [`sync_standalone_to_master()`](https://terminological.github.io/pkgtools/reference/sync_standalone_to_master.md)
  : Synchronise master version of standalone file with editor contents

- [`update_standalone()`](https://terminological.github.io/pkgtools/reference/update_standalone.md)
  : Update or create a standalone metadata block in the Rstudio editor.

- [`use_standalone()`](https://terminological.github.io/pkgtools/reference/use_standalone.md)
  :

  Extended version of `use_standalone` that works with analysis projects

- [`use_standalone_vignette()`](https://terminological.github.io/pkgtools/reference/use_standalone_vignette.md)
  : Import a standalone for use in vignettes

## Editing utilities

Some additional tools to help general editing tasks.

- [`find_and_replace()`](https://terminological.github.io/pkgtools/reference/find_and_replace.md)
  : Regex find and replace on a codebase

- [`install_cli()`](https://terminological.github.io/pkgtools/reference/install_cli.md)
  : Install pkgtools CLI tools

- [`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md)
  : Merge Code Versions using Shiny and CodeMirror 5 MergeView

- [`style_text()`](https://terminological.github.io/pkgtools/reference/style_text.md)
  :

  Style code in `pkgtools` style

- [`what_has_changed()`](https://terminological.github.io/pkgtools/reference/what_has_changed.md)
  : Compare content of editor with last saved version

## RStudio addins

Commands available from the RStudio Addins menu.

- [`cycle_comments()`](https://terminological.github.io/pkgtools/reference/cycle_comments.md)
  : Cycle line comments in the active RStudio editor
- [`fix_check()`](https://terminological.github.io/pkgtools/reference/fix_check.md)
  : Fix common source issues in the active editor
- [`run_commented_code()`](https://terminological.github.io/pkgtools/reference/run_commented_code.md)
  : Execute commented out code
- [`switch_expect_equals()`](https://terminological.github.io/pkgtools/reference/switch_expect_equals.md)
  : Switch expression for equality based test case.
- [`switch_standalone_snapshot()`](https://terminological.github.io/pkgtools/reference/switch_standalone_snapshot.md)
  : Switch global variable for hash based test case.

## Roxygen tags

Custom roxygen tags for adding unit tests and documenting formal
paramters

- [`pkgtools_unit()`](https://terminological.github.io/pkgtools/reference/pkgtools_unit.md)
  :

  Roclet for `@unit` testthat file generation

- [`roxy_tag_parse(`*`<roxy_tag_dparam>`*`)`](https://terminological.github.io/pkgtools/reference/roxy_tag_parse.roxy_tag_dparam.md)
  :

  Parser for `@dparam` tags (deprecated alias of `@param`)

- [`roxy_tag_parse(`*`<roxy_tag_unit>`*`)`](https://terminological.github.io/pkgtools/reference/roxy_tag_parse.roxy_tag_unit.md)
  :

  Parser for `@unit` tags

- [`roxy_tag_rd(`*`<roxy_tag_dparam>`*`)`](https://terminological.github.io/pkgtools/reference/roxy_tag_rd.roxy_tag_dparam.md)
  :

  Support for `@dparam` tags (deprecated alias of `@param`)

- [`roxy_tag_rd(`*`<roxy_tag_unit>`*`)`](https://terminological.github.io/pkgtools/reference/roxy_tag_rd.roxy_tag_unit.md)
  :

  Support for `@unit` tags

## Others

- [`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md)
  : Analyze R blocks using Tree-sitter nodes
- [`.data_description_template`](https://terminological.github.io/pkgtools/reference/dot-data_description_template.md)
  : title
- [`generate_data_description()`](https://terminological.github.io/pkgtools/reference/generate_data_description.md)
  : Auto generate data documentation
- [`generate_icon()`](https://terminological.github.io/pkgtools/reference/generate_icon.md)
  : Generate a package logo from a plot or image file
- [`geom_hexagon()`](https://terminological.github.io/pkgtools/reference/geom_hexagon.md)
  : Draw a regular hexagon with an optional edge or vertex label
- [`geom_hexframe()`](https://terminological.github.io/pkgtools/reference/geom_hexframe.md)
  : Draw a regular hexagonal frame with an optional edge or vertex label
- [`hex_annotate()`](https://terminological.github.io/pkgtools/reference/hex_annotate.md)
  : Add text along an edge or at a vertex of a hex sticker
- [`hex_crop()`](https://terminological.github.io/pkgtools/reference/hex_crop.md)
  : Centre, scale, and mask an image as a hexagon
- [`hex_frame()`](https://terminological.github.io/pkgtools/reference/hex_frame.md)
  : Overlay a frame on a hex sticker
- [`pkgtools_rd()`](https://terminological.github.io/pkgtools/reference/pkgtools_rd.md)
  : Use this roclet for pkgtools tags and extensions
- [`read_r_blocks()`](https://terminological.github.io/pkgtools/reference/read_r_blocks.md)
  : Read R source blocks with their original locations
