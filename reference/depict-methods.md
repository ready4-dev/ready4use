# Depict (plot) features of model module data

depict method applied to Ready4useDyad

## Usage

``` r
# S4 method for class 'Ready4useDyad'
depict(
  x,
  x_vars_chr = character(0),
  y_vars_chr = character(0),
  z_vars_chr = character(0),
  arrange_1L_lgl = FALSE,
  arrange_args_ls = list(),
  as_percent_1L_lgl = FALSE,
  colours_chr = c("#de2d26", "#fc9272"),
  drop_legend_1L_lgl = FALSE,
  drop_missing_1L_lgl = FALSE,
  drop_ticks_1L_lgl = FALSE,
  fill_single_1L_lgl = FALSE,
  flip_1L_lgl = F,
  line_1L_chr = "black",
  position_xx = NULL,
  recode_lup_r3 = ready4show::ready4show_correspondences(),
  significance_1L_lgl = F,
  significance_args_ls = list(),
  strict_1L_lgl = FALSE,
  style_1L_chr = get_styles(),
  titles_chr = character(0),
  type_1L_chr = c("ggsci", "manual", "viridis"),
  validate_1L_lgl = TRUE,
  what_1L_chr = get_journal_plot_fn("names"),
  x_labels_chr = character(0),
  y_labels_chr = character(0),
  z_labels_chr = character(0),
  ...
)
```

## Arguments

- x:

  An object of class Ready4useDyad

- x_vars_chr:

  X variables (a character vector), Default: character(0)

- y_vars_chr:

  Y variables (a character vector), Default: character(0)

- z_vars_chr:

  Z variables (a character vector), Default: character(0)

- arrange_1L_lgl:

  Arrange (a logical vector of length one), Default: FALSE

- arrange_args_ls:

  Arrange arguments (a list), Default: list()

- as_percent_1L_lgl:

  As percent (a logical vector of length one), Default: FALSE

- colours_chr:

  Colours (a character vector), Default: c("#de2d26", "#fc9272")

- drop_legend_1L_lgl:

  Drop legend (a logical vector of length one), Default: FALSE

- drop_missing_1L_lgl:

  Drop missing (a logical vector of length one), Default: FALSE

- drop_ticks_1L_lgl:

  Drop ticks (a logical vector of length one), Default: FALSE

- fill_single_1L_lgl:

  Fill single (a logical vector of length one), Default: FALSE

- flip_1L_lgl:

  Flip (a logical vector of length one), Default: F

- line_1L_chr:

  Line (a character vector of length one), Default: 'black'

- position_xx:

  Position (an output object of multiple potential types), Default: NULL

- recode_lup_r3:

  Recode (a ready4 submodule extension of lookup table), Default:
  ready4show::ready4show_correspondences()

- significance_1L_lgl:

  Significance (a logical vector of length one), Default: F

- significance_args_ls:

  Significance arguments (a list), Default: list()

- strict_1L_lgl:

  Strict (a logical vector of length one), Default: FALSE

- style_1L_chr:

  Style (a character vector of length one), Default: get_styles()

- titles_chr:

  Titles (a character vector), Default: character(0)

- type_1L_chr:

  Type (a character vector of length one), Default: c("ggsci", "manual",
  "viridis")

- validate_1L_lgl:

  Validate (a logical vector of length one), Default: TRUE

- what_1L_chr:

  What (a character vector of length one), Default:
  get_journal_plot_fn("names")

- x_labels_chr:

  X labels (a character vector), Default: character(0)

- y_labels_chr:

  Y labels (a character vector), Default: character(0)

- z_labels_chr:

  Z labels (a character vector), Default: character(0)

- ...:

  Additional arguments

## Value

Plot (an output object of multiple potential types)
