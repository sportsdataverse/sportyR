#' Draw Flag Football Field
#'
#' Generate a \code{ggplot2} instance containing a flag football field for a
#' specified league. The field is drawn in yards, with the origin at the center
#' of midfield, the \code{+x} axis extending towards the right-hand end zone,
#' and the \code{+y} axis extending towards the sideline when viewing the field
#' in TV view
#'
#' The available leagues are:
#'
#' \describe{
#'   \item{\code{"nfl_flag"}}{NFL FLAG 5 on 5: a 50 yd by 30 yd field of play with
#'     10 yd end zones, a midfield line to gain, and no-run zones 5 yd before
#'     each goal line and 5 yd on either side of midfield}
#'   \item{\code{"ifaf"}}{IFAF 5 on 5: a 50 yd by 25 yd field of play with 10 yd
#'     end zones, a middle line, and no-run zones 5 yd before each goal line}
#'   \item{\code{"ifaf7"}}{IFAF 7 on 7: the IFAF field widened to 30 yd}
#'   \item{\code{"nfhs_a"}, \code{"nfhs_b"}, \code{"nfhs_c"},
#'     \code{"nfhs_d"}}{NFHS field diagrams #1 through #4: 80 yd by 40 yd,
#'     100 yd by 40 yd, 100 yd by 53 1/3 yd, and 80 yd by 53 1/3 yd,
#'     respectively, each with 10 yd end zones}
#' }
#'
#' @param league The league for which to draw the surface. This is
#'   case-insensitive
#' @param display_range A case-insensitive string indicating the display range
#'   to use for the plot. The default is \code{"full"}, which will be returned
#'   when either an invalid or no value is passed to the function.
#'
#'   The possible display ranges are:
#'
#'   \describe{
#'     \item{\code{"full"}}{The full field. This is the default}
#'     \item{\code{"in_bounds_only"}}{The full in-bounds area of the field}
#'     \item{\code{"in bounds only"}}{The full in-bounds area of the field}
#'     \item{\code{"offense"}}{The TV-right half of the field}
#'     \item{\code{"offence"}}{The TV-right half of the field}
#'     \item{\code{"offensive_half_field"}}{The TV-right half of the field}
#'     \item{\code{"defense"}}{The TV-left half of the field}
#'     \item{\code{"defence"}}{The TV-left half of the field}
#'     \item{\code{"defensive_half_field"}}{The TV-left half of the field}
#'   }
#' @param field_updates A list of updates to the field's parameters. These will
#'   overwrite the parameters of the league
#' @param color_updates A list of updates to the field's default colors, which
#'   are set by [flag_football_features_set_colors()]
#' @param rotation An angle, given in degrees, through which the plot should be
#'   rotated
#' @param x_trans The amount that the \code{x} coordinates are to be shifted
#' @param y_trans The amount that the \code{y} coordinates are to be shifted
#' @param field_units The units with which to draw the field. The default is
#'   \code{NULL}, which will apply the rule-book specified units
#' @param xlims The limits on the final display in the \code{x} direction. The
#'   default is \code{NULL}, which will utilize the \code{xlims} specified by
#'   the \code{display_range} parameter
#' @param ylims The limits on the final display in the \code{y} direction. The
#'   default is \code{NULL}, which will utilize the \code{ylims} specified by
#'   the \code{display_range} parameter
#'
#' @return A \code{ggplot2} instance with a full-surface representation of a
#'   flag football field
#'
#' @export
#'
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#'   geom_flag_football(league = "nfl_flag")
#'   geom_flag_football(league = "ifaf7", display_range = "offense")
#'   geom_flag_football(league = "nfhs_c", field_units = "ft")
#' }
geom_flag_football <- function(league,
                               display_range = "full",
                               field_updates = list(),
                               color_updates = list(),
                               rotation = 0,
                               x_trans = 0,
                               y_trans = 0,
                               field_units = NULL,
                               xlims = NULL,
                               ylims = NULL) {
  # Input cleansing and data gathering -----------------------------------------

  # If no league is supplied, error and alert user
  if (missing(league)) {
    stop(
      glue::glue(
        "league parameter must be supplied. \"custom\" is a valid league if ",
        "you wish to specify your own field parameterization, but you must ",
        "use the field_updates parameter to do so"
      )
    )
  }

  # Force the league to be all lower case
  league <- tolower(league)

  # Get the dimensions for the specified league
  field_params <- surface_dimensions[["flag_football"]][[league]]

  # If the provided league is not currently supported, alert the user. This will
  # manifest by having the parameters list be NULL
  if (is.null(field_params)) {
    stop(
      glue::glue(
        "Sorry, {toupper(league)} is not a viable league to plot ",
        "at this time. Please create an issue on GitHub with the league's ",
        "playing surface specifications for the league to be added to the ",
        "package"
      )
    )
  }

  # Update the field parameters as necessary
  field_params <- utils::modifyList(field_params, field_updates)

  # Pull out the values used repeatedly
  half_length <- (field_params$field_length %or% 0) / 2
  field_width <- field_params$field_width %or% 0
  endzone_length <- field_params$endzone_length %or% 0
  line_thickness <- field_params$line_thickness %or% 0
  boundary_thickness <- field_params$boundary_line_thickness %or% 0
  apron_padding <- field_params$extra_apron_padding %or% 0

  # Distances (from the goal line) of the lines and marks that are repeated, as
  # plain numeric vectors. Leagues with none of a feature have an empty list
  yard_line_distances <- unlist(field_params$yard_line_distances)
  number_distances <- unlist(field_params$number_distances)
  no_run_zone_distances <- unlist(field_params$no_run_zone_distances)
  try_mark_distances <- unlist(field_params$try_mark_distances)

  # Yard lines may stop short of the sidelines, and the yard ticks sit the same
  # distance inside of the sidelines
  yard_line_gap <- field_params$yard_line_to_sideline %or% 0
  tick_length <- field_params$yard_tick_length %or% 0

  # The y-positions of the center of each dash of a no-run zone line. Dashes are
  # centered on y = 0 and reflected over the x axis, so only the non-negative
  # positions are needed. Only dashes that fit inside the field are kept
  dash_length <- field_params$no_run_dash_length %or% 0
  dash_pitch <- dash_length + (field_params$no_run_dash_breaks %or% 0)
  if (dash_pitch > 0) {
    dash_centers <- seq(0, field_width / 2, by = dash_pitch)
    dash_centers <- dash_centers[dash_centers + (dash_length / 2) <=
                                   field_width / 2]
  } else {
    dash_centers <- numeric(0)
  }

  # Feature initialization -----------------------------------------------------
  field_features <- list(
    field_apron = flag_football_field_apron(
      field_length = field_params$field_length %or% 0,
      field_width = field_width,
      endzone_length = endzone_length,
      boundary_thickness = boundary_thickness,
      extra_apron_padding = apron_padding
    ),
    half_field = flag_football_half_field(
      field_length = field_params$field_length %or% 0,
      field_width = field_width
    ),
    endzone = flag_football_endzone(
      endzone_length = endzone_length,
      field_width = field_width
    ),
    end_line = flag_football_end_line(
      feature_thickness = boundary_thickness,
      field_width = field_width,
      boundary_thickness = boundary_thickness
    ),
    sideline = flag_football_sideline(
      field_length = field_params$field_length %or% 0,
      endzone_length = endzone_length,
      feature_thickness = boundary_thickness
    ),
    goal_line = flag_football_goal_line(
      field_width = field_width,
      feature_thickness = line_thickness
    ),
    yard_line = flag_football_yard_line(
      field_width = field_width - (2 * yard_line_gap),
      feature_thickness = line_thickness
    ),
    yard_tick = flag_football_yard_tick(
      tick_length = tick_length,
      feature_thickness = line_thickness
    ),
    no_run_zone_dash = flag_football_no_run_zone_dash(
      dash_length = dash_length,
      feature_thickness = line_thickness
    ),
    try_mark = flag_football_try_mark(
      try_mark_width = field_params$try_mark_width %or% 0,
      feature_thickness = line_thickness
    )
  )

  # Coordinate Transformations -------------------------------------------------

  # The surface is drawn in the rule book's units and scaled to the requested
  # units at the end, so translations and limits are converted back here
  unit_factor <- unit_conversion_factor(
    from_unit = field_params$field_units %or% "yd",
    to_unit = field_units,
    surface = "field"
  )

  # Yard lines, ticks and numbers are marked every yard, whatever units a custom
  # field's dimensions are given in. Custom fields without units have no yards
  # to convert from, and mark one unit as one yard
  parameter_units <- field_params$field_units %or% ""
  yards_per_unit <- if (nzchar(parameter_units)) {
    unit_conversion_factor(from_unit = parameter_units, to_unit = "yd")
  } else {
    1
  }

  x_trans <- x_trans / unit_factor
  y_trans <- y_trans / unit_factor
  if (!is.null(xlims)) {
    xlims <- xlims / unit_factor
  }
  if (!is.null(ylims)) {
    ylims <- ylims / unit_factor
  }

  # Generate the Plot ----------------------------------------------------------

  # Get the colors to use, then update them as specified by the user
  feature_colors <- flag_football_features_set_colors()
  feature_colors <- utils::modifyList(feature_colors, color_updates)

  # Create the base of the plot
  field_plot <- create_plot_base(
    plot_background = feature_colors$plot_background
  )

  # Each feature below is drawn on the offensive (+x) side and reflected over
  # the y axis (reflect_x = TRUE) to the defensive side. Features that are also
  # reflected across the x axis (reflect_y = TRUE) are symmetric about both axes
  # Area fills (the apron, field and end zones) are outlined in their own color
  # so that no seams show between them. Markings are not, so that a line is
  # drawn at exactly the thickness the rule book gives it (and a line with no
  # thickness is not drawn at all)
  add_flag_feature <- function(plot,
                               feature,
                               color,
                               x_anchor = 0,
                               y_anchor = 0,
                               reflect_y = FALSE,
                               outline = FALSE,
                               reflect_x = TRUE) {
    add_feature(
      plot,
      x_anchor = x_anchor,
      y_anchor = y_anchor,
      feature_df = feature,
      feature_color = color,
      feature_outline_color = if (outline) color else "#ffffff00",
      reflect_x = reflect_x,
      reflect_y = reflect_y,
      x_trans = x_trans,
      y_trans = y_trans,
      rotation = rotation
    )
  }

  # A feature centered on midfield is its own reflection, so reflecting it would
  # draw a second polygon on top of the first. That deepens a translucent color
  off_midfield <- function(x_anchor) abs(x_anchor) > 1e-9

  #### Field Apron ####
  field_plot <- add_flag_feature(
    field_plot,
    field_features$field_apron,
    feature_colors$field_apron,
    outline = TRUE
  )

  #### Field ####
  field_plot <- add_flag_feature(
    field_plot,
    field_features$half_field,
    feature_colors$field,
    outline = TRUE
  )

  #### End Zones ####
  field_plot <- add_flag_feature(
    field_plot,
    field_features$endzone,
    feature_colors$endzone,
    x_anchor = half_length,
    outline = TRUE
  )

  #### Sidelines ####
  field_plot <- add_flag_feature(
    field_plot,
    field_features$sideline,
    feature_colors$sideline,
    y_anchor = field_width / 2,
    reflect_y = TRUE
  )

  #### End Lines ####
  field_plot <- add_flag_feature(
    field_plot,
    field_features$end_line,
    feature_colors$end_line,
    x_anchor = half_length + endzone_length
  )

  #### Goal Lines ####
  field_plot <- add_flag_feature(
    field_plot,
    field_features$goal_line,
    feature_colors$goal_line,
    x_anchor = half_length
  )

  #### Yard Lines ####
  # Distances are measured from the goal line, so a distance equal to half the
  # field length is the midfield line. Lines past midfield are skipped, since
  # they are the reflection of a line on the other half
  for (distance in yard_line_distances[yard_line_distances <= half_length]) {
    field_plot <- add_flag_feature(
      field_plot,
      field_features$yard_line,
      feature_colors$yard_line,
      x_anchor = half_length - distance,
      reflect_x = off_midfield(half_length - distance)
    )
  }

  #### Yard Ticks ####
  # One tick at every yard along each sideline and along the longitudinal axis
  # (only for leagues that specify a tick length)
  if (tick_length > 0) {
    # One tick every yard, converted to the units the dimensions are given in
    tick_distances <- seq_len(floor(half_length * yards_per_unit)) /
      yards_per_unit
    for (distance in tick_distances) {
      field_plot <- add_flag_feature(
        field_plot,
        field_features$yard_tick,
        feature_colors$yard_tick,
        x_anchor = half_length - distance,
        y_anchor = (field_width / 2) - yard_line_gap - tick_length,
        reflect_y = TRUE,
        reflect_x = off_midfield(half_length - distance)
      )
      field_plot <- add_flag_feature(
        field_plot,
        field_features$yard_tick,
        feature_colors$yard_tick,
        x_anchor = half_length - distance,
        y_anchor = -tick_length / 2,
        reflect_x = off_midfield(half_length - distance)
      )
    }
  }

  #### Yard Numbers ####
  # Each number is drawn in a box centered on its yard line, near each sideline.
  # The numbers by the +y sideline are upside down, as they are on the field.
  # The boxes are positioned, translated and rotated here (rather than by
  # add_feature()) because ggfittext fits the text to the box
  number_height <- field_params$number_height %or% 0
  number_width <- field_params$number_width %or% 0
  number_y_center <- (field_width / 2) -
    (field_params$number_to_sideline %or% 0) - (number_height / 2)
  for (distance in number_distances[number_distances <= half_length]) {
    for (x_side in c(-1, 1)) {
      for (y_side in c(-1, 1)) {
        number_box <- create_rectangle(
          x_min = (x_side * (half_length - distance)) - (number_width / 2),
          x_max = (x_side * (half_length - distance)) + (number_width / 2),
          y_min = (y_side * number_y_center) - (number_height / 2),
          y_max = (y_side * number_y_center) + (number_height / 2)
        )
        number_box["x"] <- number_box["x"] + x_trans
        number_box["y"] <- number_box["y"] + y_trans
        number_box <- rotate_coords(number_box, angle = rotation)
        number_df <- data.frame(
          x_min = min(number_box$x),
          x_max = max(number_box$x),
          y_min = min(number_box$y),
          y_max = max(number_box$y),
          marking = as.character(round(distance * yards_per_unit))
        )

        # An invisible polygon over the box keeps it part of the plot's extent
        field_plot <- field_plot +
          ggplot2::geom_polygon(
            data = number_box,
            ggplot2::aes(x = .data$x, y = .data$y),
            fill = "#ffffff00"
          ) +
          ggfittext::geom_fit_text(
            data = number_df,
            ggplot2::aes(
              xmin = .data$x_min,
              xmax = .data$x_max,
              ymin = .data$y_min,
              ymax = .data$y_max
            ),
            label = number_df$marking,
            angle = rotation + ifelse(y_side > 0, 180, 0),
            color = feature_colors$yard_number,
            grow = TRUE,
            fullheight = TRUE,
            padding.x = grid::unit(0, "mm"),
            padding.y = grid::unit(0, "mm")
          )
      }
    }
  }

  #### No-Run Zone Lines ####
  for (distance in no_run_zone_distances[no_run_zone_distances <= half_length]) {
    for (dash_center in dash_centers) {
      field_plot <- add_flag_feature(
        field_plot,
        field_features$no_run_zone_dash,
        feature_colors$no_run_zone_line,
        x_anchor = half_length - distance,
        y_anchor = dash_center,
        reflect_y = abs(dash_center) > 1e-9,
        reflect_x = off_midfield(half_length - distance)
      )
    }
  }

  #### Try Marks ####
  for (distance in try_mark_distances[try_mark_distances <= half_length]) {
    field_plot <- add_flag_feature(
      field_plot,
      field_features$try_mark,
      feature_colors$try_mark,
      x_anchor = half_length - distance,
      reflect_x = off_midfield(half_length - distance)
    )
  }

  # Set Display Range ----------------------------------------------------------
  in_bounds_half_length <- half_length + endzone_length + boundary_thickness
  in_bounds_half_width <- (field_width / 2) + boundary_thickness
  half_field_length <- in_bounds_half_length + apron_padding
  half_field_width <- in_bounds_half_width + apron_padding

  display_range <- tolower(display_range)

  if (is.null(xlims)) {
    xlims <- switch(
      display_range,
      "in_bounds_only" = c(-in_bounds_half_length, in_bounds_half_length),
      "in bounds only" = c(-in_bounds_half_length, in_bounds_half_length),
      "offense" = c(0, half_field_length),
      "offence" = c(0, half_field_length),
      "offensive_half_field" = c(0, half_field_length),
      "defense" = c(-half_field_length, 0),
      "defence" = c(-half_field_length, 0),
      "defensive_half_field" = c(-half_field_length, 0),
      c(-half_field_length, half_field_length)
    )

    # Adjust the x limits of the plot per the specified x translation
    xlims <- xlims + x_trans
  }

  if (is.null(ylims)) {
    ylims <- switch(
      display_range,
      "in_bounds_only" = c(-in_bounds_half_width, in_bounds_half_width),
      "in bounds only" = c(-in_bounds_half_width, in_bounds_half_width),
      c(-half_field_width, half_field_width)
    )

    # Adjust the y limits of the plot per the specified y translation
    ylims <- ylims + y_trans
  }

  # Rotate the limits of the plot. First, create the bounding box, then rotate
  # the vertices of the bounding box accordingly
  if (rotation != 0) {
    plot_lims <- rotate_coords(
      create_rectangle(
        x_min = min(xlims),
        x_max = max(xlims),
        y_min = min(ylims),
        y_max = max(ylims)
      ),
      angle = rotation
    )

    xlims <- c(min(plot_lims$x), max(plot_lims$x))
    ylims <- c(min(plot_lims$y), max(plot_lims$y))
  }

  # Scale the finished surface and its limits to the requested units
  field_plot <- scale_plot_units(field_plot, unit_factor)
  xlims <- xlims * unit_factor
  ylims <- ylims * unit_factor

  # Force the aspect ratio to be 1/1, and the x and y limits to be set
  field_plot <- field_plot +
    ggplot2::coord_fixed(
      xlim = xlims,
      ylim = ylims,
      expand = FALSE
    )

  # Return the ggplot2 instance
  return(field_plot)
}
