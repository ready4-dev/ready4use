# Read import from comma separated variables file

read_import_from_csv() is a Read function that reads an R script into
memory. Specifically, this function implements an algorithm to read
import from comma separated variables file. The function returns Import
(a ready4 submodule).

## Usage

``` r
read_import_from_csv(file_ref_chr, is_url_1L_lgl = F)
```

## Arguments

- file_ref_chr:

  File reference (a character vector)

- is_url_1L_lgl:

  Is url (a logical vector of length one), Default: F

## Value

Import (a ready4 submodule)
