# Active Issues

## 10. Standalone YAML rejects an explicitly empty imports list

A fixture with `imports: []` failed with `Invalid dependencies
specification`. The YAML reader returns an empty list for that value.
Omitting `imports` works. Treat an empty list as no imports while
continuing to validate nonempty dependency declarations.

## 11. Inherited documentation flattens lifecycle badges to text

The `cleanup` argument inherited from `devtools::check()` displays the
badge's URL, image name, and attributes inline. The `rd2text()` helper
flattens nested Rd content with `unlist()`. Preserve the meaning of the
badge without emitting its markup attributes as visible text.
