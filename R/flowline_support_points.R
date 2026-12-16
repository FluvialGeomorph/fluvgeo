#' Sample Stream context with explicit finite REM dependency evidence
#' @param flowline Complete projected canonical Stream context Flowline.
#' @param dem Its aligned single-band Hydro DEM SpatRaster.
#' @param reference_area Saved Stream reference-support polygon, not ownership.
#' @param station_distance Maximum physical-metre point spacing.
#' @param idw_radius Executed finite IDW radius in DEM coordinate units.
#' @param focal_cells Executed positive odd square focal-window width.
#' @return Finite interpolation-only points, excluded non-finite fringe samples,
#'   the conservative required source area and quantitative method evidence.
#' @details Missing elevations inside reference support buffered by the IDW
#'   radius plus the focal half-diagonal fail. Missing samples outside that bound
#'   cannot affect any requested REM cell: they are retained as exclusions, never
#'   filled or silently dropped from relevant support. Finite outer samples and
#'   their original context-route measures remain unchanged. Owned Flowline Points
#'   retain their existing strict finite-elevation contract.
#' @export
flowline_support_points <- function(flowline,dem,reference_area,station_distance=1,
                                    idw_radius=150,focal_cells=55L) {
  crs<-sf::st_crs(flowline)
  if(is.na(crs) || sf::st_is_longlat(flowline) || !inherits(dem,"SpatRaster") ||
      !isTRUE(sf::st_crs(dem)==crs) || !inherits(reference_area,"sf") || !nrow(reference_area) ||
      is.na(sf::st_crs(reference_area)) || any(sf::st_is_empty(reference_area)) ||
      any(!sf::st_is_valid(reference_area)) ||
      any(!sf::st_geometry_type(reference_area)%in%c("POLYGON","MULTIPOLYGON")))
    stop("Supply a projected context route, its Hydro DEM and saved reference-support polygons.")
  if(length(idw_radius)!=1L || !is.finite(idw_radius) || idw_radius<=0 ||
      length(focal_cells)!=1L || !is.finite(focal_cells) || focal_cells<1 || focal_cells%%2!=1)
    stop("Use the executed positive IDW radius and positive odd focal cell count.")
  margin<-idw_radius+sqrt(sum((terra::res(dem)*(focal_cells-1)/2)^2))
  # GEOS approximates round buffer arcs with chords. Circumscribe the exact
  # radial bound so that approximation cannot classify a needed point as fringe.
  buffer_margin<-margin/cos(pi/(4*30))
  required<-sf::st_sf(geometry=sf::st_buffer(sf::st_union(sf::st_geometry(
    sf::st_transform(reference_area,crs))),buffer_margin,nQuadSegs=30))
  points<-.fg_flowline_points(flowline,dem,station_distance,0,"km",required)
  excluded<-attr(points,"excluded_support_points")
  attr(points,"excluded_support_points")<-NULL
  if(is.null(excluded))excluded<-points[0,]
  points$support_role<-"INTERPOLATION_ONLY"
  excluded$support_role<-rep("OUTSIDE_FINITE_REM_DEPENDENCY",nrow(excluded))
  list(points=points,excluded_points=excluded,required_support=required,
    diagnostics=list(method="finite-rem-dependency-v1",idw_radius=idw_radius,
      focal_cells=as.integer(focal_cells),required_margin_m=as.numeric(units::set_units(
        units::set_units(margin,crs$ud_unit,mode="standard"),"m")),
      inspection_buffer_m=as.numeric(units::set_units(units::set_units(buffer_margin,crs$ud_unit,mode="standard"),"m")),
      finite_points=nrow(points),excluded_nonfinite_fringe_points=nrow(excluded),
      qualification="DEPENDENCY_EVIDENCE_ONLY"))
}
