# Get variables with condition

get_vars_with_cdn() is a Get function that extracts data from an object.
Specifically, this function implements an algorithm to get variables
with condition. The function returns Variables (a character vector).

## Usage

``` r
get_vars_with_cdn(data_tb, cdn_fn)
```

## Arguments

- data_tb:

  Data (a tibble)

- cdn_fn:

  Condition (a function)

## Value

Variables (a character vector)
