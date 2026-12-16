#' Trim a context Flowline to one owned interval
#' @param flowline One directed projected sf LINESTRING containing context.
#' @param ownership CRS-defined polygon sf defining the owned Stream interval.
#' @param required_interval Optional single LINESTRING sf on the context route.
#'   For reference-context selection only, retain the unique clipped interval
#'   covering this complete construction interval; other clipped context is fringe.
#' @return Flowline attributes with clipped geometry, retaining original direction.
#'   The original context geometry is unchanged. Multiple owned intervals error
#'   unless required_interval explicitly selects a unique reference-context part.
#' @details Uses native GEOS intersection. Context lengths must not be included
#'   in owned Reach measures; retain the original line separately for interpolation.
#'   Existing route measures are rejected: trim before stationing. If present,
#'   length_m is recalculated; other selection attributes retain source context.
#' @export
trim_flowline_support <- function(flowline,ownership,required_interval=NULL) {
  if(!inherits(flowline,"sf") || nrow(flowline)!=1L || sf::st_is_longlat(flowline) ||
      sf::st_geometry_type(flowline)!="LINESTRING" || !inherits(ownership,"sf"))
    stop("Supply one directed projected Flowline and ownership polygons.")
  if(any(c("from_measure","to_measure","POINT_M") %in% names(flowline)))
    stop("Trim unstationed context geometry before assigning owned measures.")
  geometry <- suppressWarnings(sf::st_intersection(sf::st_geometry(flowline),
    sf::st_union(sf::st_geometry(sf::st_transform(ownership,sf::st_crs(flowline))))))
  geometry <- suppressWarnings(sf::st_cast(geometry,"LINESTRING"))
  if(!is.null(required_interval)) {
    if(!inherits(required_interval,"sf") || nrow(required_interval)!=1L ||
        !isTRUE(sf::st_crs(required_interval)==sf::st_crs(flowline)) ||
        sf::st_geometry_type(required_interval)!="LINESTRING" || sf::st_is_empty(required_interval))
      stop("Supply one complete required construction interval in the context CRS.")
    tolerance<-as.numeric(units::set_units(units::set_units(1e-6,"m"),
      sf::st_crs(flowline)$ud_unit,mode="standard"))
    selected<-as.vector(sf::st_covered_by(required_interval,
      sf::st_buffer(geometry,tolerance),sparse=FALSE))
    if(sum(selected)!=1L)
      stop("No unique clipped context interval covers the complete required construction interval.")
    geometry<-geometry[selected]
  }
  if(length(geometry)!=1L || sf::st_is_empty(geometry))
    stop("The terrain path does not form one connected owned Stream interval. Review its support and boundaries.")
  xy <- sf::st_coordinates(geometry)[,1:2,drop=FALSE]
  endpoints <- sf::st_sfc(sf::st_point(xy[1,]),sf::st_point(xy[nrow(xy),]),crs=sf::st_crs(flowline))
  fractions <- vapply(seq_along(endpoints),function(i)
    .fg_flowline_fraction(sf::st_geometry(flowline),endpoints[i])$fraction,numeric(1))
  if(fractions[1]>fractions[2]) geometry <- sf::st_reverse(geometry)
  out <- sf::st_sf(sf::st_drop_geometry(flowline),geometry=geometry)
  if("length_m" %in% names(out)) out$length_m <- as.numeric(units::set_units(sf::st_length(out),"m"))
  out
}
