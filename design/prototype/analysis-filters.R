# Prototype package definitions as top-level assignment targets whose value
# is a function literal. This works with private names without NAMESPACE.
prototype_function_value <- function(node) {
  while (treesitter::node_type(node) == "parenthesized_expression") {
    node <- treesitter::node_named_children(node)[[1L]]
  }
  treesitter::node_type(node) == "function_definition"
}

parser <- treesitter::parser(treesitter.r::language())
tree <- treesitter::parser_parse(parser, "(function(x) x) -> helper")
assignment <- treesitter::node_named_children(treesitter::tree_root_node(tree))[[1L]]
stopifnot(prototype_function_value(
  treesitter::node_child_by_field_name(assignment, "lhs")
))

# Local resolution always wins, independently of base/package inclusion.
prototype_needs_qualification <- function(local_binding, package_binding,
                                          base_binding, include_base,
                                          include_package) {
  if (local_binding) return(FALSE)
  if (package_binding) return(include_package)
  include_base || !base_binding
}
for (include_base in c(FALSE, TRUE)) {
  for (include_package in c(FALSE, TRUE)) {
    stopifnot(!prototype_needs_qualification(
      TRUE, FALSE, FALSE, include_base, include_package
    ))
  }
}
