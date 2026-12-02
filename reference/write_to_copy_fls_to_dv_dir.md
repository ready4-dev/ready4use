# Write to copy files to dataverse directory

write_to_copy_fls_to_dv_dir() is a Write function that writes a file to
a specified local directory. Specifically, this function implements an
algorithm to write to copy files to dataverse directory. The function is
called for its side effects and does not return a value.

## Usage

``` r
write_to_copy_fls_to_dv_dir(
  files_tb,
  local_dv_dir_1L_chr,
  consent_1L_chr = "",
  consent_indcs_int = 1L,
  options_chr = c("Y", "N")
)
```

## Arguments

- files_tb:

  Files (a tibble)

- local_dv_dir_1L_chr:

  Local dataverse directory (a character vector of length one)

- consent_1L_chr:

  Consent (a character vector of length one), Default: ”

- consent_indcs_int:

  Consent indices (an integer vector), Default: 1

- options_chr:

  Options (a character vector), Default: c("Y", "N")

## Value

No return value, called for side effects.
