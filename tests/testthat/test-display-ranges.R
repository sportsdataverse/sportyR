skip_on_cran()

# Every display range alias accepted by the geom_*() functions is its own
# branch of a switch() call in the function body. Rather than keeping a second
# copy of those aliases here, they are read from the function bodies so that a
# newly added alias is tested automatically

#' Find the display range aliases in a function
#'
#' @param expr A call, or a function body, to search
#'
#' @return A character vector of every alias used as a switch() branch name on
#'   display_range, without the unnamed default branch
display_range_aliases <- function(expr) {
  if (!is.call(expr)) {
    return(character(0))
  }

  # A switch() on display_range has its branch names as the call's names
  is_display_switch <- identical(expr[[1]], as.name("switch")) &&
    length(expr) > 2 &&
    grepl("display_range", paste(deparse(expr[[2]]), collapse = ""))

  aliases <- character(0)
  if (is_display_switch) {
    aliases <- names(expr)[-(1:2)]
  }

  # Recurse into every argument of the call
  for (i in seq_along(expr)) {
    if (!is.null(expr[[i]]) && !identical(expr[[i]], quote(expr = ))) {
      aliases <- c(aliases, display_range_aliases(expr[[i]]))
    }
  }

  unique(aliases[aliases != ""])
}

test_that("every display range alias plots for every sport", {
  sport_leagues <- list(
    baseball = "mlb",
    basketball = "nba",
    curling = "wcf",
    flag_football = "ifaf",
    football = "nfl",
    hockey = "nhl",
    lacrosse = "nll",
    soccer = "epl",
    softball = "ncaa",
    tennis = "itf",
    volleyball = "fivb"
  )

  for (sport in names(sport_leagues)) {
    geom_fn <- get(paste0("geom_", sport))
    aliases <- display_range_aliases(body(geom_fn))

    # A sport with no aliases would mean the search above is broken
    expect_gt(length(aliases), 0)

    full_limits <- geom_fn(sport_leagues[[sport]])$coordinates$limits

    # An unrecognised range is not an alias, and takes the default branch, which
    # shows the full surface
    unknown_plot <- geom_fn(
      sport_leagues[[sport]],
      display_range = "not_a_display_range"
    )
    expect_equal(unknown_plot$coordinates$limits, full_limits, info = sport)

    # Every alias shows a non-empty part of the full surface
    for (alias in aliases) {
      plot <- geom_fn(sport_leagues[[sport]], display_range = alias)
      expect_true(inherits(plot, "ggplot"), info = paste(sport, alias))

      limits <- plot$coordinates$limits

      # Only the full surface alias shows the full surface, so any other alias
      # that does has stopped cropping the plot
      if (alias != "full") {
        expect_false(
          isTRUE(all.equal(limits, full_limits)),
          label = paste(sport, alias, "shows the full surface")
        )
      }
      for (axis in c("x", "y")) {
        expect_gt(diff(limits[[axis]]), 0, label = paste(sport, alias, axis))
        expect_gte(
          min(limits[[axis]]),
          min(full_limits[[axis]]) - 1e-6,
          label = paste(sport, alias, axis)
        )
        expect_lte(
          max(limits[[axis]]),
          max(full_limits[[axis]]) + 1e-6,
          label = paste(sport, alias, axis)
        )
      }
    }
  }
})
