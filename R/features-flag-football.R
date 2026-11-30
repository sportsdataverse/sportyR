# Surface Base Features --------------------------------------------------------

#' Flag Football Field Colors
#'
#' Set the colors to be used for the plot. The values provided in the arguments
#' are the defaults. Hexadecimal values are passed by default, but string-named
#' values (e.g. \code{"dodgerblue"}) may also be used
#'
#' @param plot_background A hexadecimal string representing the color to use for
#'   this feature
#' @param field_apron A hexadecimal string representing the color to use for
#'   this feature
#' @param field A hexadecimal string representing the color to use for this
#'   feature
#' @param endzone A hexadecimal string representing the color to use for this
#'   feature
#' @param end_line A hexadecimal string representing the color to use for this
#'   feature
#' @param sideline A hexadecimal string representing the color to use for this
#'   feature
#' @param goal_line A hexadecimal string representing the color to use for this
#'   feature
#' @param yard_line A hexadecimal string representing the color to use for this
#'   feature
#' @param yard_tick A hexadecimal string representing the color to use for this
#'   feature
#' @param yard_number A hexadecimal string representing the color to use for
#'   this feature
#' @param no_run_zone_line A hexadecimal string representing the color to use
#'   for this feature
#' @param try_mark A hexadecimal string representing the color to use for this
#'   feature
#'
#' @return A list of hexadecimal colors to use to color the features on the
#'   resulting plot
#'
#' @keywords internal
flag_football_features_set_colors <- function(plot_background = NULL,
                                              field_apron = "#196f0c",
                                              field = "#196f0c",
                                              endzone = "#196f0c",
                                              end_line = "#ffffff",
                                              sideline = "#ffffff",
                                              goal_line = "#ffffff",
                                              yard_line = "#ffffff",
                                              yard_tick = "#ffffff",
                                              yard_number = "#ffffff",
                                              no_run_zone_line = "#ffffff",
                                              try_mark = "#ffffff") {
  feature_colors <- list(
    plot_background = plot_background,
    field_apron = field_apron,
    field = field,
    endzone = endzone,
    end_line = end_line,
    sideline = sideline,
    goal_line = goal_line,
    yard_line = yard_line,
    yard_tick = yard_tick,
    yard_number = yard_number,
    no_run_zone_line = no_run_zone_line,
    try_mark = try_mark
  )

  return(feature_colors)
}

#' Flag Football Field Apron
#'
#' The apron is the area surrounding the in-bounds area, which is drawn so that
#' all of the out-of-bounds features can be seen. It is drawn as the half of the
#' apron that lies on the offensive side of midfield (it is reflected to the
#' defensive side when added to the plot)
#'
#' @param field_length The length of the field between the goal lines
#' @param field_width The width of the field
#' @param endzone_length The length of each end zone
#' @param boundary_thickness The thickness of the end lines and sidelines
#' @param extra_apron_padding Any additional distance to add to the apron
#'
#' @return A data frame of the bounding box of the half of the apron
#'
#' @keywords internal
flag_football_field_apron <- function(field_length = 0,
                                      field_width = 0,
                                      endzone_length = 0,
                                      boundary_thickness = 0,
                                      extra_apron_padding = 0) {
  apron_df <- create_rectangle(
    x_min = 0,
    x_max = (field_length / 2) + endzone_length + boundary_thickness +
      extra_apron_padding,
    y_min = -((field_width / 2) + boundary_thickness + extra_apron_padding),
    y_max = (field_width / 2) + boundary_thickness + extra_apron_padding
  )

  return(apron_df)
}

#' Flag Football Half Field
#'
#' The area between the goal lines. This feature is the half of the field on
#' the offensive side of midfield, and is reflected to the other half when added
#' to the plot
#'
#' @param field_length The length of the field between the goal lines
#' @param field_width The width of the field
#'
#' @return A data frame of the bounding box of half of the field
#'
#' @keywords internal
flag_football_half_field <- function(field_length = 0, field_width = 0) {
  half_field_df <- create_rectangle(
    x_min = 0,
    x_max = field_length / 2,
    y_min = -field_width / 2,
    y_max = field_width / 2
  )

  return(half_field_df)
}

#' Flag Football End Zone
#'
#' The end zone is the area between the goal line and the end line. The goal
#' line is part of the end zone. The feature is drawn with its inner edge at
#' the origin and is anchored at the goal line when added to the plot
#'
#' @param endzone_length The length of the end zone
#' @param field_width The width of the field
#'
#' @return A data frame of the bounding box of the end zone
#'
#' @keywords internal
flag_football_endzone <- function(endzone_length = 0, field_width = 0) {
  endzone_df <- create_rectangle(
    x_min = 0,
    x_max = endzone_length,
    y_min = -field_width / 2,
    y_max = field_width / 2
  )

  return(endzone_df)
}

#' Flag Football End Line
#'
#' The end line is the back boundary of the end zone. The feature is drawn with
#' its inner edge at the origin, and is anchored at the inside edge of the end
#' line when added to the plot
#'
#' @param feature_thickness The thickness of the end line
#' @param field_width The width of the field
#' @param boundary_thickness The thickness of the sidelines, which the end line
#'   extends across so that the corners are filled in
#'
#' @return A data frame of the bounding box of the end line
#'
#' @keywords internal
flag_football_end_line <- function(feature_thickness = 0,
                                   field_width = 0,
                                   boundary_thickness = 0) {
  end_line_df <- create_rectangle(
    x_min = 0,
    x_max = feature_thickness,
    y_min = -((field_width / 2) + boundary_thickness),
    y_max = (field_width / 2) + boundary_thickness
  )

  return(end_line_df)
}

#' Flag Football Sideline
#'
#' The sidelines are the boundaries along the length of the field. The feature
#' is the sideline on the \code{+y} side, which runs from midfield to the end
#' line. It is reflected to the other side and the other half when added to the
#' plot
#'
#' @param field_length The length of the field between the goal lines
#' @param endzone_length The length of each end zone
#' @param feature_thickness The thickness of the sideline
#'
#' @return A data frame of the bounding box of half of the sideline
#'
#' @keywords internal
flag_football_sideline <- function(field_length = 0,
                                   endzone_length = 0,
                                   feature_thickness = 0) {
  sideline_df <- create_rectangle(
    x_min = 0,
    x_max = (field_length / 2) + endzone_length,
    y_min = 0,
    y_max = feature_thickness
  )

  return(sideline_df)
}

#' Flag Football Goal Line
#'
#' The goal line is the line that the ball must cross for a touchdown. The
#' interior edge of the goal line lies at the end of the field, and the line
#' itself extends into the end zone. The feature is drawn with its inner edge at
#' the origin
#'
#' @param field_width The width of the field
#' @param feature_thickness The thickness of the goal line
#'
#' @return A data frame of the bounding box of the goal line
#'
#' @keywords internal
flag_football_goal_line <- function(field_width = 0, feature_thickness = 0) {
  goal_line_df <- create_rectangle(
    x_min = 0,
    x_max = feature_thickness,
    y_min = -field_width / 2,
    y_max = field_width / 2
  )

  return(goal_line_df)
}

#' Flag Football Yard Line
#'
#' A line that spans the width of the field, centered on the origin. This is
#' used for the midfield line (the line to gain in 5 on 5 and 7 on 7 flag
#' football) and for the full-width yard lines in the NFHS diagrams
#'
#' @param field_width The width of the field
#' @param feature_thickness The thickness of the line
#'
#' @return A data frame of the bounding box of the line
#'
#' @keywords internal
flag_football_yard_line <- function(field_width = 0, feature_thickness = 0) {
  yard_line_df <- create_rectangle(
    x_min = -feature_thickness / 2,
    x_max = feature_thickness / 2,
    y_min = -field_width / 2,
    y_max = field_width / 2
  )

  return(yard_line_df)
}

#' Flag Football No-Run Zone Dash
#'
#' The no-run zones are marked with dashed lines (or disc markers) across the
#' field. This is one dash of that line, centered on the origin
#'
#' @param dash_length The length of the dash (in the y-direction)
#' @param feature_thickness The thickness of the dash
#'
#' @return A data frame of the bounding box of one dash
#'
#' @keywords internal
flag_football_no_run_zone_dash <- function(dash_length = 0,
                                           feature_thickness = 0) {
  dash_df <- create_rectangle(
    x_min = -feature_thickness / 2,
    x_max = feature_thickness / 2,
    y_min = -dash_length / 2,
    y_max = dash_length / 2
  )

  return(dash_df)
}

#' Flag Football Try Mark
#'
#' The try marks are the short lines from which the 1-point and 2-point
#' conversion attempts are run. The mark is centered on the origin
#'
#' @param try_mark_width The width (in the y-direction) of the try mark
#' @param feature_thickness The thickness of the try mark
#'
#' @return A data frame of the bounding box of the try mark
#'
#' @keywords internal
flag_football_try_mark <- function(try_mark_width = 0, feature_thickness = 0) {
  try_mark_df <- create_rectangle(
    x_min = -feature_thickness / 2,
    x_max = feature_thickness / 2,
    y_min = -try_mark_width / 2,
    y_max = try_mark_width / 2
  )

  return(try_mark_df)
}

#' Flag Football Yard Tick
#'
#' The short extensions of the yard lines that are marked every yard along the
#' sidelines and along the longitudinal axis of the field. The tick begins at
#' the origin and extends in the \code{+y} direction
#'
#' @param tick_length The length of the tick (in the y-direction)
#' @param feature_thickness The thickness of the tick
#'
#' @return A data frame of the bounding box of the tick
#'
#' @keywords internal
flag_football_yard_tick <- function(tick_length = 0, feature_thickness = 0) {
  yard_tick_df <- create_rectangle(
    x_min = -feature_thickness / 2,
    x_max = feature_thickness / 2,
    y_min = 0,
    y_max = tick_length
  )

  return(yard_tick_df)
}
