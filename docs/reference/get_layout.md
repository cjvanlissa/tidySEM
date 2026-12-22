# Generate graph layout

Generate a tidy_layout for a SEM graph.

## Usage

``` r
# S3 method for class 'lavaan'
get_layout(x, ..., layout_algorithm = "sem")

get_layout(x, ...)

# Default S3 method
get_layout(x, ..., rows = NULL)
```

## Arguments

- x:

  An object for which a method exists; currently, methods exist for
  `character`, `lavaan`, and `mplus.model` objects.

- ...:

  Character arguments corresponding to layout elements. Use node names,
  empty strings (""), or NA values.

- layout_algorithm:

  Optional argument for fit model objects. Character string, indicating
  which `igraph` layout algorithm to apply to position the nodes.
  Defaults to `"sem"`; see details for more options.

- rows:

  Numeric, indicating the number of rows of the graph.

## Value

Object of class 'tidy_layout'

## Details

There are three ways to generate a layout:

1.  Specify the layout in the call to `get_layout()` by providing node
    names and the number of rows to create a layout matrix. Empty
    strings (`""`) or `NA` can be used for empty cells. See Example 1.

2.  Call `get_layout()` on a model object or `tidy_results` object. You
    can either use the argument `"sem"`, to generate a SEM-specific
    layout, or `"fr_grid"` to apply the Fruchterman-Reingold
    force-directed graph algorithm, or any layout function from the
    package `igraph` if it is installed. See Example 2.

3.  Instead of using `get_layout()`, just use a `matrix` or `data.frame`
    with your layout. For example, specify the layout in a spreadsheet
    program, and load it into R (see Example 3). Or, copy the layout to
    the clipboard from your spreadsheet program, and load it from the
    clipboard (see Example 4)

## Examples

``` r
# Example 1
get_layout("c", NA,  "d",
           NA,  "e", NA, rows = 2)
#>      [,1] [,2] [,3]
#> [1,] "c"  NA   "d" 
#> [2,] NA   "e"  NA  
#> attr(,"class")
#> [1] "layout_matrix" "matrix"        "array"        

# Example 2
library(lavaan)
fit <- cfa(' visual  =~ x1 + x2 + x3 ',
           data = HolzingerSwineford1939[1:50, ])
#> Warning: lavaan->lav_object_post_check():  
#>    some estimated ov variances are negative
get_layout(fit)
#>   x y   name
#> 1 2 2 visual
#> 2 0 0     x1
#> 3 2 0     x2
#> 4 4 0     x3
get_layout(fit, layout_algorithm = "fr_grid")
#>   x y   name
#> 1 1 1 visual
#> 2 1 0     x1
#> 3 0 1     x2
#> 4 0 0     x3
if(requireNamespace("igraph", quietly = TRUE)){
get_layout(fit, layout_algorithm = "layout_as_star")
}
#>   x y   name
#> 1 1 1 visual
#> 2 2 1     x1
#> 3 1 2     x2
#> 4 0 0     x3

if (FALSE) { # \dontrun{
# Example 3
# Here, we first write the layout to .csv, but you could create it in a
# spreadsheet program, and save the spreadsheet to .csv:
write.csv(matrix(c("c", "",  "d", "",  "e", ""), nrow = 2, byrow = TRUE),
          file = file.path(tempdir(), "example3.csv"), row.names = FALSE)
# Now, we load the .csv:
read.csv(file.path(tempdir(), "example3.csv"))

# Example 4
# For this example, make your layout in a spreadsheet program, select it, and
# copy to clipboard. Reading from the clipboard works differently in Windows
# and Mac. For this example, I used Microsoft Excel.
# On Windows, run:
# read.table("clipboard", sep = "\t")
# On Mac, run:
# read.table(pipe("pbpaste"), sep="\t")
} # }
```
