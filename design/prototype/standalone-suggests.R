# Prototype: dependency strength is determined across every imported standalone.
records <- list(
  list(imports = "utils", suggests = c("rlang", "cli")),
  list(imports = "rlang", suggests = "glue")
)
required <- unique(unlist(lapply(records, `[[`, "imports")))
suggested <- setdiff(unique(unlist(lapply(records, `[[`, "suggests"))), required)
stopifnot(setequal(required, c("utils", "rlang")),
  setequal(suggested, c("cli", "glue")))
