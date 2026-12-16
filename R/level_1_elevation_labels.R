# Internal presentation settings for native Level 1 elevations. This does not
# establish a vertical reference or authorize any conversion of source data.
.fg_level_1_elevation_labels <- function(vert_units, vertical_datum) {
  if (!is.character(vert_units) || length(vert_units) != 1L ||
      is.na(vert_units) || !vert_units %in% c("ft", "m"))
    stop("vert_units must be one of 'ft' or 'm'.", call. = FALSE)
  if (!is.null(vertical_datum) &&
      (!is.character(vertical_datum) || length(vertical_datum) != 1L ||
       is.na(vertical_datum)))
    stop("vertical_datum must be a single string or NULL.", call. = FALSE)
  datum <- if (is.null(vertical_datum)) character() else trimws(vertical_datum)
  datum <- datum[nzchar(datum)]
  unit <- if (vert_units == "ft") "feet" else "meters"
  label <- function(prefix, unit, sep = " ") {
    paste0(prefix, " (", paste(c(datum, unit), collapse = sep), ")")
  }
  list(full = label("Elevation", unit),
       short = label("Elevation", vert_units),
       smoothed = label("Smoothed Elevation", vert_units),
       map = paste0("Elevation \n(", paste(c(datum, vert_units), collapse = ", "), ")"))
}
