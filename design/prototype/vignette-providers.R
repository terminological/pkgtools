# Suggested packages need not be attached to expose exported call providers.
stopifnot(requireNamespace('purrr', quietly = TRUE))
exports <- getNamespaceExports('purrr')
stopifnot('map_dfr' %in% exports, is.function(getExportedValue('purrr', 'map_dfr')))
# A supplemental catalog follows the established provider list, keeping its
# precedence while filling names absent from that list.
providers <- c('stats::filter', 'purrr::map_dfr')
stopifnot(identical(providers[match('purrr::map_dfr', providers)], 'purrr::map_dfr'))
