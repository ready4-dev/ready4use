# Get colour codes

get_colour_codes() is a Get function that extracts data from an object.
Specifically, this function implements an algorithm to get colour codes.
The function returns Colour codes (a character vector).

## Usage

``` r
get_colour_codes(
  colour_1L_int = 1,
  manual_chr = c("#de2d26", "#fc9272"),
  pick_1L_int = integer(0),
  single_1L_lgl = FALSE,
  strict_1L_lgl = FALSE,
  style_1L_chr = get_styles(),
  type_1L_chr = c("ggsci", "manual", "unicol", "viridis"),
  validate_1L_lgl = TRUE
)
```

## Arguments

- colour_1L_int:

  Colour (an integer vector of length one), Default: 1

- manual_chr:

  Manual (a character vector), Default: c("#de2d26", "#fc9272")

- pick_1L_int:

  Pick (an integer vector of length one), Default: integer(0)

- single_1L_lgl:

  Single (a logical vector of length one), Default: FALSE

- strict_1L_lgl:

  Strict (a logical vector of length one), Default: FALSE

- style_1L_chr:

  Style (a character vector of length one), Default: get_styles()

- type_1L_chr:

  Type (a character vector of length one), Default: c("ggsci", "manual",
  "unicol", "viridis")

- validate_1L_lgl:

  Validate (a logical vector of length one), Default: TRUE

## Value

Colour codes (a character vector)
