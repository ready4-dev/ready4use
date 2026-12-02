# Transform raw dataframe

transform_raw_df() is a Transform function that edits an object in such
a way that core object attributes - e.g. shape, dimensions, elements,
type - are altered. Specifically, this function implements an algorithm
to transform raw dataframe. The function returns Dataset (a tibble).

## Usage

``` r
transform_raw_df(data_df, cases_start_at_1L_int = 1L)
```

## Arguments

- data_df:

  Data (a data.frame)

- cases_start_at_1L_int:

  Cases start at (an integer vector of length one), Default: 1

## Value

Dataset (a tibble)
