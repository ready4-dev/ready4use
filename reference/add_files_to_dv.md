# Add files to dataverse

add_files_to_dv() is an Add function that updates an object by adding
new values to new or empty fields. Specifically, this function
implements an algorithm to add files to dataverse. The function returns
File identities (an integer vector).

## Usage

``` r
add_files_to_dv(
  files_tb,
  data_dir_rt_1L_chr = ".",
  ds_url_1L_chr,
  key_1L_chr = Sys.getenv("DATAVERSE_KEY"),
  server_1L_chr = Sys.getenv("DATAVERSE_SERVER")
)
```

## Arguments

- files_tb:

  Files (a tibble)

- data_dir_rt_1L_chr:

  Data directory root (a character vector of length one), Default: '.'

- ds_url_1L_chr:

  Dataset url (a character vector of length one)

- key_1L_chr:

  Key (a character vector of length one), Default:
  Sys.getenv("DATAVERSE_KEY")

- server_1L_chr:

  Server (a character vector of length one), Default:
  Sys.getenv("DATAVERSE_SERVER")

## Value

File identities (an integer vector)
