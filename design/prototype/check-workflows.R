# Keep one baseline while composing pure transformations, then review once.
original <- c('before')
context <- list(contents = original)
planners <- list(function(x) c(x, 'qualified'), function(x) c(x, 'declared'),
  function(x) c(x, 'escaped'))
for (plan in planners) context$contents <- plan(context$contents)
review <- list(old = original, new = context$contents)
stopifnot(identical(review$old, 'before'),
  identical(review$new, c('before', 'qualified', 'declared', 'escaped')))
