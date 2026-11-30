# Flag Football Sideline

The sidelines are the boundaries along the length of the field. The
feature is the sideline on the `+y` side, which runs from midfield to
the end line. It is reflected to the other side and the other half when
added to the plot

## Usage

``` r
flag_football_sideline(
  field_length = 0,
  endzone_length = 0,
  feature_thickness = 0
)
```

## Arguments

- field_length:

  The length of the field between the goal lines

- endzone_length:

  The length of each end zone

- feature_thickness:

  The thickness of the sideline

## Value

A data frame of the bounding box of half of the sideline
