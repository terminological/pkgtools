# Prototype: nearest lexical binding wins over export-name candidates.
# Scope 1 defines a function; scope 2 shadows it with an unknown parameter.
prototype_binding <- function(name, scope, bindings, functions, parents) {
  repeat {
    if (name %in% bindings[[scope]]) {
      return(if (name %in% functions[[scope]]) "function" else "unknown")
    }
    scope <- parents[[scope]]
    if (!scope) return("absent")
  }
}

stopifnot(
  prototype_binding("server", 2L,
    list("server", "server"), list("server", character()), c(0L, 1L)) == "unknown",
  prototype_binding("server", 2L,
    list("server", character()), list("server", character()), c(0L, 1L)) == "function",
  is.function(getExportedValue("base", "mean")),
  !is.function(getExportedValue("base", "letters"))
)
