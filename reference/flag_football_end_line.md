# Flag Football End Line

The end line is the back boundary of the end zone. The feature is drawn
with its inner edge at the origin, and is anchored at the inside edge of
the end line when added to the plot

## Usage

``` r
flag_football_end_line(
  feature_thickness = 0,
  field_width = 0,
  boundary_thickness = 0
)
```

## Arguments

- feature_thickness:

  The thickness of the end line

- field_width:

  The width of the field

- boundary_thickness:

  The thickness of the sidelines, which the end line extends across so
  that the corners are filled in

## Value

A data frame of the bounding box of the end line
