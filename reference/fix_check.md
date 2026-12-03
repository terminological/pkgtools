# Fix common source issues in the active editor

Combines explicit function-call qualification, function-local
unresolved-symbol declarations and Unicode string escaping into one
merge review and one editor update. Uses unsaved buffer contents; the
document identity, path and text are rechecked before replacing it.
Planning errors or cancelled reviews leave the buffer untouched. The
normal punk-mode option skips review but retains the final snapshot
guard.

## Usage

``` r
fix_check()
```

## Value

Invisible NULL, called for editor effects.

## Details

Each pass retains its individual rules: local/base functions remain
unqualified, package exports are qualified in vignettes/examples, and
unresolved symbols are not declared in vignettes. Unicode changes target
R strings, preserving prose and comments. Bare possible function
references are not eagerly qualified. Package R files may be read for
lexical context. Private API use in public documentation and unresolved
calls outside vignettes warn before review. Unmatched vignette calls use
one informational summary, after resolving functions defined in earlier
runnable chunks. Problematic expressions are unchanged. No internal
namespaces are inserted.

Available as the RStudio **Fix current file** addin, which can be
assigned a keyboard shortcut. Does not save the file, create commits or
update package metadata. Use
[`fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md)
for package-wide fixes, including dependencies and `.Rbuildignore`.
Neither workflow runs R CMD check.

## See also

[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md),
[`fix_unresolved_symbols()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols.md),
[`fix_utf8_encoding()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding.md)
