skip_on_cran()

# Test the cani_plot functions to ensure that they work properly. They should
# each return a specific message about what leagues/sports are available to be
# plotted

test_that(
  "cani_plot_() functions are working correctly for multiple leagues/sports", {
  # Test to make sure proper messages are returned when multiple leagues/sports
  # are possible
  expect_message(
    cani_plot_league("ncaa"),
    fixed = TRUE,
    regexp = glue::glue(
      "NCAA can be used in the following functions: geom_baseball(), ",
      "geom_basketball(), geom_football(), geom_hockey(), geom_soccer(), ",
      "geom_softball(), geom_tennis(), or geom_volleyball()"
    )
  )
  expect_message(
    cani_plot_sport("basketball"),
    fixed = TRUE,
    regexp = glue::glue(
      "geom_basketball() can be used to plot for the following leagues: ",
      "FIBA, NBA, NBA G LEAGUE, NCAA, NFHS, WNBA"
    )
  )
})

test_that(
  "cani_plot_() functions return correct messages for no leagues/sports", {
  # Test to make sure proper messages are returned if no league/sport is
  # supplied
  expect_message(
    cani_plot_league("testleague"),
    fixed = TRUE,
    regexp = glue::glue(
      "Sorry, TESTLEAGUE is not a viable league to plot at this time. Please ",
      "create an issue on GitHub with the league's playing surface ",
      "specifications for the league to be added to the package"
    )
  )
  expect_message(
    cani_plot_sport("testsport"),
    fixed = TRUE,
    regexp = glue::glue(
      "Sorry, testsport is not a viable sport to plot at this time. Please ",
      "create an issue on GitHub with the sport's playing surface ",
      "specifications for the league to be added to the package"
    )
  )
})

test_that(
  "cani_plot_() functions return correct messages for single leagues/sports", {
  # Test to make sure proper messages are returned if no league/sport is
  # supplied
  expect_message(
    cani_plot_league("nfl"),
    fixed = TRUE,
    regexp = "A plot for NFL can be created via the geom_football() function"
  )
})

test_that("cani_color_league_features() returns message on success", {
  # Test to make sure that cani_color_league_features() returns a message for
  # each league
  expect_message(cani_color_league_features("nfl"))
})

test_that(
  glue::glue(
    "cani_color_league_features() returns error with league code NCAA and ",
    "either NULL or unavailable sport"
  ), {
    # Test to make sure that an error message is returned
    expect_error(cani_color_league_features("NCAA"))
  }
)

test_that(
  glue::glue(
    "cani_color_league_features() returns message with league code NCAA and ",
    "available sport"
  ), {
    # Test to make sure that an error message is returned
    expect_message(cani_color_league_features("NCAA", "basketball"))
  }
)

test_that("cani_color_league_features() works for every sport and league", {
  # nfl_flag is only plottable as flag football, so no sport name is needed
  expect_message(
    cani_color_league_features("nfl_flag"),
    "viable plotting features to color for NFL_FLAG flag_football"
  )
  expect_message(
    cani_color_league_features("ifaf"),
    "viable plotting features to color for IFAF flag_football"
  )

  # Every sport-league pair, so that each sport's branch of the feature lookup
  # is used. A league shared by several sports needs the sport name, while any
  # other league does not
  for (sport in names(surface_dimensions)) {
    for (league in setdiff(names(surface_dimensions[[sport]]), "custom")) {
      # The message names the league and sport, and lists every feature that
      # the sport's own color function defines
      feature_names <- names(get(paste0(sport, "_features_set_colors"))())
      message <- capture_messages(cani_color_league_features(league, sport))
      expect_match(
        message,
        paste0("color for ", toupper(league), " ", sport, ":"),
        fixed = TRUE,
        info = paste(sport, league)
      )
      for (feature_name in feature_names) {
        expect_match(
          message,
          paste0("\n", feature_name, "\n|\n", feature_name, "$"),
          info = paste(sport, league, feature_name)
        )
      }
    }
  }
})

test_that("cani_color_league_features() returns error with bad league", {
  # Test to make sure that proper error messages are returned when a bad league
  # code is supplied
  suppressMessages(
    expect_error(cani_color_league_features("badleague"))
  )
})

test_that("cani_plot_sport() returns correct message for a one-league sport", {
  # No sport in the shipped dimensions has exactly one league, so swap in a
  # single-league sport (plus the ignored "custom" entry) to reach that branch
  local_mocked_bindings(
    surface_dimensions = list(curling = list(wcf = list(), custom = list()))
  )
  expect_message(
    cani_plot_sport("curling"),
    fixed = TRUE,
    regexp = glue::glue(
      "A plot for curling can be created via the geom_curling() function ",
      "for the following league: WCF"
    )
  )
})

test_that("sport_feature_colors() returns NULL for an unsupported sport", {
  expect_null(sport_feature_colors("not_a_sport"))
})

test_that("cani_color_league_features() ignores the case of the sport", {
  expect_message(
    cani_color_league_features("NCAA", "Basketball"),
    "NCAA basketball"
  )
  expect_equal(
    names(sport_feature_colors("BASEBALL")),
    names(sport_feature_colors("baseball"))
  )
})
