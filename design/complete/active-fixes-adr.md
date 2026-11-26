# Active issue fixes

Keep `unstable()` callable and issue a lifecycle deprecation warning from
version 1.1.2. Detect installed packages from the library path in the join.
The function coordinates several packages, so the deprecation names no
drop-in replacement.

Use the resolved standalone filename for imports, and register cleanup
only when `document()` creates a temporary DESCRIPTION. Preserve Unicode
escape tokens while decoding ordinary escapes. Keep check and documentation
fixes scoped to the issues in the active issue log.
