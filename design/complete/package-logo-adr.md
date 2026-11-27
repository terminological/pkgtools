# Package logo workflow

Resolve the target package using devtools, render a temporary two-inch PNG,
and open that PNG before asking for confirmation in interactive sessions.
Copy the approved PNG into man/figures and preserve the README title and
body while adding the logo to its first line.

Refresh favicons using pkgdown's exported build_favicons function. It uses
an external service, so automated tests substitute the favicon call.
