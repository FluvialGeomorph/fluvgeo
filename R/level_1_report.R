#' @title Level 1 Report
#'
#' @description  Creates a FluvialGeomorph Level 1 report.
#'
#' @export
#' @param stream             character; The stream name. The stream name must
#'                           match a stream name in `ReachName` field in the
#'                           other parameters.
#' @param flowline_fc        character; The path to a `flowline` feature class.
#' @param cross_section_fc   character; The path to a Level 1 cross section
#'                           dimensions feature class.
#' @param flowline_points_1  character; The path to a `flowline_points` feature
#'                           class for the first time period.
#' @param flowline_points_2  character; The path to a `flowline_points` feature
#'                           class for the second time period.
#' @param flowline_points_3  character; The path to a `flowline_points` feature
#'                           class for the third time period.
#' @param flowline_points_4  character; The path to a `flowline_points` feature
#'                           class for the fourth time period.
#' @param xs_points_1        character; The path to a `xs_points` feature
#'                           class for the first time period.
#' @param xs_points_2        character; The path to a `xs_points` feature
#'                           class for the second time period.
#' @param xs_points_3        character; The path to a `xs_points` feature
#'                           class for the third time period.
#' @param xs_points_4        character; The path to a `xs_points` feature
#'                           class for the fourth time period.
#' @param survey_name_1      character: The name or date of the first survey.
#' @param survey_name_2      character: The name or date of the second survey.
#' @param survey_name_3      character: The name or date of the third survey.
#' @param survey_name_4      character: The name or date of the fourth survey.
#' @param features_fc        character; The path to a `features` feature class.
#' @param dem                character; The path to the DEM raster.
#' @param show_xs_map        logical; Add the cross section maps to the report?
#' @param profile_units      character; The units to be used for the x-axis of
#'                           the longitudinal profile graphs. One of "feet",
#'                           "miles", "meters", "kilometers".
#' @param aerial             logical; Display an overview map with an aerial
#'                           photo background?
#' @param elevation          logical; Display an overview map with an elevation
#'                           background?
#' @param xs_label_freq      numeric; An integer indicating the frequency of
#'                           cross section labels.
#' @param exaggeration       numeric; The degree of terrain exaggeration.
#' @param extent_factor      numeric; The amount the extent is expanded around
#'                           the cross section feature class. Values greater
#'                           than one zoom out, values less than one zoom in.
#' @param output_dir         character; The path to the folder in which to
#'                           write the report.
#' @param output_format      character; The file format of the report. One of
#'                           "html_document", "word_document", "pdf_document".
#' @param vert_units Native elevation units of the supplied DEM and raw \code{Z} /
#'   \code{DEM_Z} fields: "ft" (default) or "m". Shared across all supplied surveys.
#'   Declares existing units; does not convert source elevations or recalculate
#'   dimensions. The metrics plot converts only its temporary copy of the
#'   feet-based \code{Z_smooth} field to metres when "m" is selected.
#' @param vertical_datum Datum/reference text for project elevation labels.
#'   Defaults to "NAVD88" for compatibility. Use NULL or "" to omit an unknown
#'   datum. This is a label only; no vertical-reference transformation is made.
#'
#' @details The caller must supply correctly calculated Level 1 dimensions
#'   with \code{Z_smooth} in feet, as returned by \code{\link{slope_sinuosity}}, even when
#'   smoothing is disabled. \code{profile_units} controls longitudinal distance only.
#'   These elevation settings apply to project data; the optional remotely
#'   fetched overview retains its separate feet-valued elevation source/legend.
#'
#' @return Produces a FluvialGeomorph Level 1 Report in the `output_dir` in the
#' requested file format.
#'
#' @importFrom stats setNames
#' @importFrom purrr discard map
#'
level_1_report <- function(stream, flowline_fc, cross_section_fc,
                           flowline_points_1, flowline_points_2,
                           flowline_points_3, flowline_points_4,
                           xs_points_1, xs_points_2, xs_points_3, xs_points_4,
                           survey_name_1, survey_name_2,
                           survey_name_3, survey_name_4,
                           features_fc, dem, show_xs_map = FALSE, profile_units,
                           aerial = TRUE, elevation = FALSE,
                           xs_label_freq = 5, exaggeration = 10,
                           extent_factor = 1.2,
                           output_dir, output_format,
                           vert_units = "ft", vertical_datum = "NAVD88") {
  .fg_level_1_elevation_labels(vert_units, vertical_datum)

  # Create list of survey paths
  flowline_points_paths <- list(flowline_points_1, flowline_points_2,
                                flowline_points_3, flowline_points_4)
  xs_points_paths       <- list(xs_points_1, xs_points_2,
                                xs_points_3, xs_points_4)

  # Name the survey paths list by their survey names
  survey_names <- c(survey_name_1, survey_name_2, survey_name_3, survey_name_4)
  flowline_points_paths <- stats::setNames(flowline_points_paths, survey_names)
  xs_points_paths       <- stats::setNames(xs_points_paths,       survey_names)

  # Eliminate empty surveys
  flowline_points_paths <- purrr::discard(flowline_points_paths, is.null)
  xs_points_paths       <- purrr::discard(xs_points_paths,       is.null)

  # Convert list of survey paths to list of sf objects
  flowline_pts_sf_list <- purrr::map(flowline_points_paths, fluvgeo::fc2sf)
  xs_pts_sf_list       <- purrr::map(xs_points_paths,       fluvgeo::fc2sf)

  # Convert feature classes to an sf objects
  flowline_sf      <- fluvgeo::fc2sf(flowline_fc)
  cross_section_sf <- fluvgeo::fc2sf(cross_section_fc)
  features_sf      <- fluvgeo::fc2sf(features_fc)

  # Check features

  # Set report parameters
  report_params <- list("stream" = stream,
                        "flowline_sf" = flowline_sf,
                        "cross_section_sf" = cross_section_sf,
                        "features_sf" = features_sf,
                        "flowline_pts_sf_list" = flowline_pts_sf_list,
                        "xs_points_sf_list" = xs_pts_sf_list,
                        "dem" = dem,
                        "show_xs_map" = show_xs_map,
                        "profile_units" = profile_units,
                        "vert_units" = vert_units,
                        "vertical_datum" = vertical_datum,
                        "aerial" = aerial,
                        "elevation" = elevation,
                        "xs_label_freq" = xs_label_freq,
                        "exaggeration" = exaggeration,
                        "extent_factor" = extent_factor,
                        "output_format" = output_format)

  report_template <- system.file("reports", "level_1_report.Rmd",
                                 package = "fluvgeo")

  # Construct output_file paths
  if (output_format == "html_document") {extension <- ".html"}
  if (output_format == "word_document") {extension <- ".docx"}
  if (output_format == "pdf_document")  {extension <- ".pdf"}
  stream_name <- gsub(" ", "_", stream, fixed = TRUE)
  temp_file   <- file.path(tempdir(),  paste0(stream_name,
                                              "_level_1_report", extension))
  output_file <- file.path(output_dir, paste0(stream_name,
                                              "_level_1_report", extension))

  # Render the report to temp_file
  rmarkdown::render(input = report_template,
                    output_format = output_format,
                    output_options = list(self_contained = TRUE),
                    params = report_params,
                    output_file = temp_file)

  # Copy temp_file to output_file and cleanup
  file.copy(from = temp_file, to = output_file, overwrite = TRUE)
  file.remove(temp_file)
}
