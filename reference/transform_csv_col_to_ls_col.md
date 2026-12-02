# Transform comma separated variables file column to list column

transform_csv_col_to_ls_col() is a Transform function that edits an
object in such a way that core object attributes - e.g. shape,
dimensions, elements, type - are altered. Specifically, this function
implements an algorithm to transform comma separated variables file
column to list column. The function returns List column (a list).

## Usage

``` r
transform_csv_col_to_ls_col(csv_col_xx)
```

## Arguments

- csv_col_xx:

  Comma separated variables file column (an output object of multiple
  potential types)

## Value

List column (a list)
