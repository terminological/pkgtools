# Unicode escaping is syntax-dependent: raw strings need a normal-string form.
ordinary <- parse(text = '"caf\\u00e9"')[[1L]]
raw <- parse(text = 'r"(caf\\u00e9)"')[[1L]]
stopifnot(identical(ordinary, 'café'), !identical(raw, ordinary))
# Escapes inside a quoted literal never require evaluating arbitrary R code.
