# Get ready4 submodule from dataverse comma separated variables file

get_r3_from_dv_csv() is a Get function that extracts data from an
object. Specifically, this function implements an algorithm to get
ready4 submodule from dataverse comma separated variables file. The
function returns Tibble ready4 submodule (a ready4 submodule extension
of tibble).

## Usage

``` r
get_r3_from_dv_csv(
  file_name_chr,
  data_repo_db_ui_chr,
  data_repo_ui_chr = NA_character_,
  r3_fn = ready4use_imports
)
```

## Arguments

- file_name_chr:

  File name (a character vector)

- data_repo_db_ui_chr:

  Data repository database user interface (a character vector)

- data_repo_ui_chr:

  Data repository user interface (a character vector), Default: 'NA'

- r3_fn:

  Ready4 submodule (a function), Default: ready4use_imports

## Value

Tibble ready4 submodule (a ready4 submodule extension of tibble)
