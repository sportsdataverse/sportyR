# Draw Flag Football Field

Generate a `ggplot2` instance containing a flag football field for a
specified league. The field is drawn in yards, with the origin at the
center of midfield, the `+x` axis extending towards the right-hand end
zone, and the `+y` axis extending towards the sideline when viewing the
field in TV view

## Usage

``` r
geom_flag_football(
  league,
  display_range = "full",
  field_updates = list(),
  color_updates = list(),
  rotation = 0,
  x_trans = 0,
  y_trans = 0,
  field_units = NULL,
  xlims = NULL,
  ylims = NULL
)
```

## Arguments

- league:

  The league for which to draw the surface. This is case-insensitive

- display_range:

  A case-insensitive string indicating the display range to use for the
  plot. The default is `"full"`, which will be returned when either an
  invalid or no value is passed to the function.

  The possible display ranges are:

  `"full"`

  :   The full field. This is the default

  `"in_bounds_only"`

  :   The full in-bounds area of the field

  `"in bounds only"`

  :   The full in-bounds area of the field

  `"offense"`

  :   The TV-right half of the field

  `"offence"`

  :   The TV-right half of the field

  `"offensive_half_field"`

  :   The TV-right half of the field

  `"defense"`

  :   The TV-left half of the field

  `"defence"`

  :   The TV-left half of the field

  `"defensive_half_field"`

  :   The TV-left half of the field

- field_updates:

  A list of updates to the field's parameters. These will overwrite the
  parameters of the league

- color_updates:

  A list of updates to the field's default colors, which are set by
  [`flag_football_features_set_colors()`](https://sportyR.sportsdataverse.org/reference/flag_football_features_set_colors.md)

- rotation:

  An angle, given in degrees, through which the plot should be rotated

- x_trans:

  The amount that the `x` coordinates are to be shifted

- y_trans:

  The amount that the `y` coordinates are to be shifted

- field_units:

  The units with which to draw the field. The default is `NULL`, which
  will apply the rule-book specified units

- xlims:

  The limits on the final display in the `x` direction. The default is
  `NULL`, which will utilize the `xlims` specified by the
  `display_range` parameter

- ylims:

  The limits on the final display in the `y` direction. The default is
  `NULL`, which will utilize the `ylims` specified by the
  `display_range` parameter

## Value

A `ggplot2` instance with a full-surface representation of a flag
football field

## Details

The available leagues are:

- `"nfl_flag"`:

  NFL FLAG 5 on 5: a 50 yd by 30 yd field of play with 10 yd end zones,
  a midfield line to gain, and no-run zones 5 yd before each goal line
  and 5 yd on either side of midfield

- `"ifaf"`:

  IFAF 5 on 5: a 50 yd by 25 yd field of play with 10 yd end zones, a
  middle line, and no-run zones 5 yd before each goal line

- `"ifaf7"`:

  IFAF 7 on 7: the IFAF field widened to 30 yd

- `"nfhs_a"`, `"nfhs_b"`, `"nfhs_c"`, `"nfhs_d"`:

  NFHS field diagrams \#1 through \#4: 80 yd by 40 yd, 100 yd by 40 yd,
  100 yd by 53 1/3 yd, and 80 yd by 53 1/3 yd, respectively, each with
  10 yd end zones

## Examples

``` r
if (FALSE) { # \dontrun{
  geom_flag_football(league = "nfl_flag")
  geom_flag_football(league = "ifaf7", display_range = "offense")
  geom_flag_football(league = "nfhs_c", field_units = "ft")
} # }
```
