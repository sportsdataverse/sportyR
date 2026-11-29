skip_on_cran()

flag_football_leagues <- c(
  "nfl_flag", "ifaf", "ifaf7", "nfhs_a", "nfhs_b", "nfhs_c", "nfhs_d"
)

test_that(
  "geom_flag_football() returns a plot for every league", {
    for (league in flag_football_leagues) {
      expect_true(ggplot2::is_ggplot(geom_flag_football(league)))
    }
  }
)

test_that(
  "geom_flag_football() handles display ranges, rotation and units", {
    expect_true(
      ggplot2::is_ggplot(
        geom_flag_football("nfl_flag", display_range = "offense", rotation = 90)
      )
    )
    expect_true(
      ggplot2::is_ggplot(
        geom_flag_football("ifaf7", display_range = "in_bounds_only",
                           field_units = "m")
      )
    )
    expect_true(
      ggplot2::is_ggplot(geom_flag_football("nfhs_c", field_units = "ft"))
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
