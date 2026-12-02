# Transform dates

transform_dates() is a Transform function that edits an object in such a
way that core object attributes - e.g. shape, dimensions, elements,
type - are altered. Specifically, this function implements an algorithm
to transform dates. The function returns Dates (a date vector).

## Usage

``` r
transform_dates(dates_chr, drop_time_1L_lgl = F)
```

## Arguments

- dates_chr:

  Dates (a character vector)

- drop_time_1L_lgl:

  Drop time (a logical vector of length one), Default: F

## Value

Dates (a date vector)
