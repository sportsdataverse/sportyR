skip_on_cran()

# ggplot2::is_ggplot() is only exported by ggplot2 >= 3.5.2
inherits_ggplot <- function(x) inherits(x, "ggplot")

# The bounding box of every polygon layer that carries x and y data (the yard
# number layers are ggfittext boxes without them)
layer_extents <- function(plot) {
  boxes <- lapply(plot$layers, function(layer) {
    d <- layer$data
    if (!is.data.frame(d) || !all(c("x", "y") %in% names(d))) {
      return(NULL)
    }
    data.frame(
      x_min = min(d$x), x_max = max(d$x), y_min = min(d$y), y_max = max(d$y)
    )
  })
  do.call(rbind, boxes)
}

# Whether any layer has exactly the given bounding box
has_layer_extent <- function(extents, x_min, x_max, y_min, y_max) {
  any(
    abs(extents$x_min - x_min) < 1e-6 & abs(extents$x_max - x_max) < 1e-6 &
      abs(extents$y_min - y_min) < 1e-6 & abs(extents$y_max - y_max) < 1e-6
  )
}

flag_football_leagues <- c(
  "nfl_flag", "ifaf", "ifaf7", "nfhs_a", "nfhs_b", "nfhs_c", "nfhs_d"
)

test_that(
  "geom_flag_football() returns a plot for every league", {
    for (league in flag_football_leagues) {
      expect_true(inherits_ggplot(geom_flag_football(league)))
    }
  }
)

# The x and y ranges of the panel a plot is drawn in
panel_ranges <- function(plot) {
  ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
}

test_that(
  "geom_flag_football() handles display ranges, rotation and units", {
    # Rotating a quarter turn swaps the extent of the x and y axes. The
    # offensive half field is symmetric about y = 0, so the swap is exact
    upright <- panel_ranges(
      geom_flag_football("nfl_flag", display_range = "offense")
    )
    rotated <- panel_ranges(
      geom_flag_football("nfl_flag", display_range = "offense", rotation = 90)
    )
    expect_equal(rotated$x.range, upright$y.range, tolerance = 1e-6)
    expect_equal(rotated$y.range, upright$x.range, tolerance = 1e-6)

    # Requesting feet scales every extent of the plot by 3 from yards
    in_yards <- panel_ranges(geom_flag_football("nfhs_c"))
    in_feet <- panel_ranges(geom_flag_football("nfhs_c", field_units = "ft"))
    expect_equal(in_feet$x.range, in_yards$x.range * 3, tolerance = 1e-6)
    expect_equal(in_feet$y.range, in_yards$y.range * 3, tolerance = 1e-6)

    # The in-bounds range is smaller than the full range, in any units
    in_bounds <- panel_ranges(
      geom_flag_football("ifaf7", display_range = "in_bounds_only",
                         field_units = "m")
    )
    full <- panel_ranges(geom_flag_football("ifaf7", field_units = "m"))
    expect_lt(diff(in_bounds$x.range), diff(full$x.range))
    expect_lt(diff(in_bounds$y.range), diff(full$y.range))
  }
)

test_that(
  "geom_flag_football() draws the NFL FLAG field to rule-book scale", {
    plot_limits <- ggplot2::ggplot_build(
      geom_flag_football("nfl_flag", display_range = "in_bounds_only")
    )$layout$panel_params[[1]]

    # 50 yd field of play plus two 10 yd end zones (plus the 4 in end lines)
    expect_equal(diff(plot_limits$x.range), 70 + 2 * 0.1111, tolerance = 1e-3)

    # 30 yd wide (plus the 4 in sidelines)
    expect_equal(diff(plot_limits$y.range), 30 + 2 * 0.1111, tolerance = 1e-3)

    # The limits come from the league dimensions, so also check what is drawn:
    # each half of the 50 x 30 yd field, and each 10 yd end zone
    extents <- layer_extents(geom_flag_football("nfl_flag"))
    expect_true(has_layer_extent(extents, 0, 25, -15, 15))
    expect_true(has_layer_extent(extents, -25, 0, -15, 15))
    expect_true(has_layer_extent(extents, 25, 35, -15, 15))
    expect_true(has_layer_extent(extents, -35, -25, -15, 15))
  }
)

test_that(
  "geom_flag_football() errors without a league or with an unknown league", {
    expect_error(geom_flag_football(), "league parameter must be supplied")
    expect_error(geom_flag_football("not a league"), "not a viable league")
  }
)

test_that(
  "the flag football leagues are in the surface dimensions", {
    expect_setequal(
      setdiff(names(surface_dimensions[["flag_football"]]), "custom"),
      flag_football_leagues
    )
  }
)

test_that(
  "a custom flag football field cannot be rescaled without rule-book units", {
    custom_dimensions <- list(
      field_length = 100,
      field_width = 50,
      endzone_length = 10
    )

    # Without units on the custom dimensions, converting would be a guess
    expect_error(
      geom_flag_football(
        "custom",
        field_updates = custom_dimensions,
        field_units = "ft"
      ),
      "no rule-book units"
    )

    # With units supplied, the field can be drawn and converted
    expect_no_error(
      geom_flag_football(
        "custom",
        field_updates = c(custom_dimensions, list(field_units = "yd")),
        field_units = "ft"
      )
    )
  }
)

test_that(
  "a flag football marking with no thickness is not drawn", {
    default_layers <- length(geom_flag_football("nfl_flag")$layers)
    no_lines_layers <- length(
      geom_flag_football(
        "nfl_flag",
        field_updates = list(line_thickness = 0)
      )$layers
    )

    # The goal lines, yard lines, dashes and try marks all vanish, but the
    # apron, field, end zones, sidelines and end lines remain
    expect_lt(no_lines_layers, default_layers)
    expect_gt(no_lines_layers, 0)

    # What remains that is thinner than 0.2 yd must be the six boundary lines
    # (four half sidelines, two end lines), so no thin marking type survives
    thin_layers <- function(plot) {
      extents <- layer_extents(plot)
      sum(pmin(
        extents$x_max - extents$x_min, extents$y_max - extents$y_min
      ) < 0.2)
    }
    expect_equal(
      thin_layers(
        geom_flag_football("nfl_flag", field_updates = list(line_thickness = 0))
      ),
      6
    )
    expect_gt(thin_layers(geom_flag_football("nfl_flag")), 6)
  }
)

test_that(
  "every flag football display range alias shows the right part of the field", {
    limits <- function(display_range) {
      panel <- ggplot2::ggplot_build(
        geom_flag_football("ifaf", display_range = display_range)
      )$layout$panel_params[[1]]
      list(x = panel$x.range, y = panel$y.range)
    }

    # The IFAF field is 50 x 25 yd with 10 yd end zones and 0.1111 yd boundary
    # lines. The full view adds 5 yd of apron, so the expected limits are
    # written out here rather than taken from the geom
    full <- limits("full")
    expect_equal(full$x, c(-40.1111, 40.1111), tolerance = 1e-4)
    expect_equal(full$y, c(-17.6111, 17.6111), tolerance = 1e-4)

    # Every in-bounds range keeps the full width of the field
    for (alias in c("offense", "offence", "offensive_half_field")) {
      # The TV-right half starts at midfield and ends where the full field does
      expect_equal(limits(alias)$x, c(0, full$x[2]), tolerance = 1e-6)
      expect_equal(limits(alias)$y, full$y, tolerance = 1e-6)
    }

    for (alias in c("defense", "defence", "defensive_half_field")) {
      expect_equal(limits(alias)$x, c(full$x[1], 0), tolerance = 1e-6)
      expect_equal(limits(alias)$y, full$y, tolerance = 1e-6)
    }

    # The in-bounds range is the full field without the apron, in both axes
    for (alias in c("in_bounds_only", "in bounds only")) {
      expect_equal(limits(alias)$x, c(-35.1111, 35.1111), tolerance = 1e-4)
      expect_equal(limits(alias)$y, c(-12.6111, 12.6111), tolerance = 1e-4)
    }

    # An unknown display range falls back to the full field
    expect_equal(limits("not a range"), full, tolerance = 1e-6)
  }
)

test_that(
  "geom_flag_football() honors user-supplied limits in the requested units", {
    # Limits are given in the units the plot is drawn in (here feet)
    p <- geom_flag_football(
      "nfl_flag",
      field_units = "ft",
      xlims = c(-30, 30),
      ylims = c(-15, 15)
    )
    panel <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]

    expect_equal(panel$x.range, c(-30, 30), tolerance = 1e-6)
    expect_equal(panel$y.range, c(-15, 15), tolerance = 1e-6)
  }
)

test_that("a custom flag football field without units marks yards by unit", {
  # The IFAF field with its units left out, and no units requested either
  dimensions <- surface_dimensions$flag_football$ifaf
  dimensions$field_units <- NULL

  unitless <- geom_flag_football("custom", field_updates = dimensions)
  in_yards <- geom_flag_football("ifaf")

  # Reading one unit as one yard draws the same field as the IFAF field in yards
  expect_equal(length(unitless$layers), length(in_yards$layers))
  expect_equal(layer_extents(unitless), layer_extents(in_yards))
})

test_that("markings centered on midfield are drawn once", {
  extents <- layer_extents(geom_flag_football("nfl_flag"))

  # The midfield line is its own reflection, so it must not be drawn twice. A
  # second copy would deepen the line when its color is translucent
  is_midfield_line <- abs(extents$x_min + 0.1111 / 2) < 1e-4 &
    abs(extents$x_max - 0.1111 / 2) < 1e-4 &
    abs(extents$y_min + 15) < 1e-6 &
    abs(extents$y_max - 15) < 1e-6
  expect_equal(sum(is_midfield_line), 1)
})

test_that("yard ticks and numbers follow yards for fields in other units", {
  # The IFAF field with every dimension written in feet
  feet <- rapply(
    surface_dimensions$flag_football$ifaf,
    function(x) x * 3,
    classes = "numeric",
    how = "replace"
  )
  feet$field_units <- "ft"

  yards <- geom_flag_football("ifaf")
  from_feet <- geom_flag_football(
    "custom",
    field_updates = feet,
    field_units = "yd"
  )

  # One tick per yard, not per foot, so the plots have the same layers
  expect_equal(length(from_feet$layers), length(yards$layers))
  expect_equal(layer_extents(from_feet), layer_extents(yards))

  # The numbers still read in yards
  number_labels <- function(plot) {
    unlist(lapply(plot$layers, function(layer) {
      if (is.data.frame(layer$data) && "marking" %in% names(layer$data)) {
        layer$data$marking
      }
    }))
  }
  expect_equal(number_labels(from_feet), number_labels(yards))
})
