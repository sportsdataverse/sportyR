# Flag Football Field Apron

The apron is the area surrounding the in-bounds area, which is drawn so
that all of the out-of-bounds features can be seen. It is drawn as the
half of the apron that lies on the offensive side of midfield (it is
reflected to the defensive side when added to the plot)

## Usage

``` r
flag_football_field_apron(
  field_length = 0,
  field_width = 0,
  endzone_length = 0,
  boundary_thickness = 0,
  extra_apron_padding = 0
)
```

## Arguments

- field_length:

  The length of the field between the goal lines

- field_width:

  The width of the field

- endzone_length:

  The length of each end zone

- boundary_thickness:

  The thickness of the end lines and sidelines

- extra_apron_padding:

  Any additional distance to add to the apron

## Value

A data frame of the bounding box of the half of the apron
