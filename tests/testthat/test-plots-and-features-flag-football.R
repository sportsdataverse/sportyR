skip_on_cran()

# ggplot2::is_ggplot() is only exported by ggplot2 >= 3.5.2
inherits_ggplot <- function(x) inherits(x, "ggplot")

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

test_that(
  "geom_flag_football() handles display ranges, rotation and units", {
    expect_true(
      inherits_ggplot(
        geom_flag_football("nfl_flag", display_range = "offense", rotation = 90)
      )
    )
    expect_true(
      inherits_ggplot(
        geom_flag_football("ifaf7", display_range = "in_bounds_only",
                           field_units = "m")
      )
    )
    expect_true(
      inherits_ggplot(geom_flag_football("nfhs_c", field_units = "ft"))
    )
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
  }
)
