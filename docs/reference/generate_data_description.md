# Auto generate data documentation

## Usage

``` r
generate_data_description(
  data,
  title = sprintf("The `%s` dataset", name),
  description = sprintf("`%s` dataset description", name),
  url = "http://example.com",
  name = NULL
)
```

## Arguments

- data:

  an arbitrary R object

- title:

  the dataset title (default
  `` `sprintf("The `{description}{one or more paragraphs of description (blank lines separate paragraphs) (default  ```` `sprintf("`{url}{optional source URL (default  ```` `http://example.com` ``` [character])}{name}{the dataset name (defaults to the expression used for ``data``)} `` { the data description block formatted in markdown } { Generates a full roxygen2 documentation block (title, description, columns, usage tag, etc.) for an R object. Intended to be written to a ``.Rd`` file or pasted into a roxygen block. Works with data frames, named lists, and other R objects. } { # Generate docs for a simple data frame: generate_data_description( iris, title = "The myiris dataset", description = c("line 1 & test", "line 2", "", "para 2", paste(rep("asda ", 50), collapse = "")), url = "http://example.com", name = "myiris" )# Nest a larger dataset (requires ggplot2): if (requireNamespace("ggplot2", quietly = TRUE)) { nested <- ggplot2::diamonds %>% tidyr::nest(details = -c(cut, color, clarity)) generate_data_description( nested, title = "The nested diamonds dataset", description = "The ggplot2 diamonds data set nested", url = "http://example.com", name = "mydiamonds" ) } } {datasets} `
