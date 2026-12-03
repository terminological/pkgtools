# Generate a hash based expectation for a standalone object

`testthat` does not use hash based checking anymore, in favour of
snapshots. These don't work well in tests of standalones because the
file will move projects independently of the test directory. This
function lets you quickly create a check based on a gold standard.

## Usage

``` r
standalone_snapshot(obj, .clip = interactive(), .as = deparse(substitute(obj)))
```

## Arguments

- obj:

  the gold standard to test

- .clip:

  copy the result to the clipboard (needs `clipr`) (default
  `` `interactive()` `` \[logical\])

- .as:

  what name to use for the comparison (default
  `` `deparse(substitute(obj))` `` \[character\])

## Value

The formatted lines of an `expect_equal()` expression as a character
vector. The result is invisible if copied to the clipboard.
