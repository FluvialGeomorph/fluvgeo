#' Prepare an expanded channel-reference review candidate
#'
#' Separates the owned construction interval from its fixed processing context.
#' Only the unique channel component spanning that complete interval is used;
#' other processing-fringe components remain explicit evidence.
#' @param rem One projected single-layer relative-elevation SpatRaster.
#' @param flowline One simple downstream-to-upstream XY context LINESTRING sf.
#' @param owned_flowline One simple LINESTRING sf defining the complete owned
#'   construction interval, in the context CRS and direction.
#' @param channel_elevation One finite channel threshold in REM elevation units.
#' @param centerline_spacing_m Polygon-boundary sampling distance in metres.
#' @param smoothing_refinements Existing Douglas-Peucker/Chaikin recipe passes.
#' @return A review-only list with reference, raw_reference, channel,
#'   source_channel, components, owned_flowline, context_flowline and diagnostics.
#'   No owned stationing, frame acceptance or calibration is assigned.
#' @details Reuses the existing threshold, hole-filling, channel preparation and
#'   Voronoi route operations. A unique connected component must contain both
#'   owned construction endpoints and its complete derived reference must span
#'   their context-route measures. The smoothed Flowline may cut outside the
#'   polygon between endpoints; that guide-line evidence is retained. Endpoint
#'   coverage allows only one micrometre of numerical boundary error. Missing core,
#'   disconnected or partial skeleton routes fail. No largest-component or
#'   endpoint-snapping fallback is used. The fixed context and method must remain
#'   part of the candidate identity; more context does not establish invariant
#'   cartographic simplification or qualified computational support.
#'   Channel-only extraction does not require an unrelated overbank partition.
#'   Component-selection failures use a channel_reference_component_error condition
#'   carrying source_channel, owned_flowline and uncovered_flowline for review.
#' @export
channel_reference_candidate <- function(rem,flowline,owned_flowline,channel_elevation,
    centerline_spacing_m=2,smoothing_refinements=2L) {
  crs <- sf::st_crs(flowline)
  valid_line <- function(x) inherits(x,"sf") && nrow(x)==1L &&
    !is.na(sf::st_crs(x)) && isTRUE(sf::st_crs(x)==crs) &&
    identical(as.character(sf::st_geometry_type(x)),"LINESTRING") &&
    !sf::st_is_empty(x) && sf::st_is_valid(x) && sf::st_is_simple(x) &&
    identical(class(sf::st_geometry(x)[[1]])[1],"XY")
  if(is.na(crs) || isTRUE(sf::st_is_longlat(flowline)) ||
      !valid_line(flowline) || !valid_line(owned_flowline) ||
      !inherits(rem,"SpatRaster") || terra::nlyr(rem)!=1L ||
      !isTRUE(sf::st_crs(rem)==crs))
    stop("Supply a projected REM and simple XY context/owned Flowlines in the same CRS.",call.=FALSE)
  if(!is.numeric(channel_elevation) || length(channel_elevation)!=1L || !is.finite(channel_elevation))
    stop("Supply one finite channel REM elevation.",call.=FALSE)
  tolerance <- as.numeric(units::set_units(units::set_units(1e-6,"m"),crs$ud_unit,mode="standard"))
  if(!sf::st_covered_by(owned_flowline,sf::st_buffer(flowline,tolerance),sparse=FALSE)[1,1])
    stop("The complete owned Flowline must lie on its context route.",call.=FALSE)
  ends <- sf::st_sfc(lapply(c(1L,nrow(sf::st_coordinates(owned_flowline))),function(i)
    sf::st_point(as.numeric(sf::st_coordinates(owned_flowline)[i,1:2]))),crs=crs)
  m <- as.numeric(sf::st_line_project(sf::st_geometry(flowline),ends))
  if(m[1]>=m[2]) stop("Owned and context Flowlines must have the same upstream direction.",call.=FALSE)
  source <- .fg_water_surface_outer(.fg_water_surface_extent(rem,flowline,channel_elevation))
  endpoint_coverage<-sf::st_covered_by(ends,sf::st_buffer(source,tolerance),sparse=FALSE)
  selected <- if(ncol(endpoint_coverage))colSums(endpoint_coverage)==2L else logical()
  if(sum(selected)!=1L) {
    uncovered<-sf::st_sf(geometry=suppressWarnings(sf::st_difference(
      sf::st_geometry(owned_flowline),sf::st_union(sf::st_geometry(source)))))
    stop(structure(list(message=paste("No unique channel component spans the complete owned Reach endpoints.",
      "Review missing terrain, channel extent or owned-core continuity."),call=NULL,
      source_channel=source,owned_flowline=owned_flowline,uncovered_flowline=uncovered),
      class=c("channel_reference_component_error","error","condition")))
  }
  components <- source
  components$component_id <- seq_len(nrow(source))
  components$disposition <- ifelse(selected,"OWNED_CORE","PROCESSING_FRINGE")
  channel <- source[selected,,drop=FALSE]
  regions <- cross_section_regions(flowline,channel,channel,centerline_spacing_m,smoothing_refinements,channel_only=TRUE)
  d <- regions$diagnostics[regions$diagnostics$region=="channel",,drop=FALSE]
  reference <- regions$centerlines[regions$centerlines$region=="channel",,drop=FALSE]
  raw <- regions$raw_centerlines[regions$raw_centerlines$region=="channel",,drop=FALSE]
  if(nrow(d)!=1L || !isTRUE(d$centerline_available) || isTRUE(d$route_fragment_fallback) ||
      nrow(reference)!=1L || nrow(raw)!=1L)
    stop("Expanded channel evidence has no single complete reference route; partial skeletons cannot define a connected reference.",call.=FALSE)
  span<-range(as.numeric(sf::st_line_project(sf::st_geometry(flowline),
    suppressWarnings(sf::st_cast(sf::st_geometry(reference),"POINT")))))
  if(span[1]>m[1]+tolerance || span[2]<m[2]-tolerance)
    stop("The derived channel reference does not span the complete owned Reach interval.",call.=FALSE)
  guide_outside<-sf::st_sf(geometry=suppressWarnings(sf::st_difference(
    sf::st_geometry(owned_flowline),sf::st_union(sf::st_geometry(channel)))))
  outside_m<-sum(as.numeric(units::set_units(sf::st_length(guide_outside),"m")))
  id <- paste0("local-",as.character(openssl::sha256(serialize(list(
    geometry=sf::st_as_binary(sf::st_geometry(reference)),crs=crs$wkt,
    context=sf::st_as_binary(sf::st_geometry(flowline)),
    core=sf::st_as_binary(sf::st_geometry(owned_flowline)),
    channel=sf::st_as_binary(sf::st_geometry(source)),level=channel_elevation,
    spacing=centerline_spacing_m,smoothing=smoothing_refinements,
    method="supported-channel-reference-v3"),NULL,version=3))))
  reference$reference_geometry_id <- id
  reference$reference_family <- "BANKFULL_CENTERLINE"
  list(reference=reference,raw_reference=raw,channel=regions$channel_footprint,
    source_channel=source,components=components,owned_flowline=owned_flowline,
    construction_endpoints=sf::st_sf(boundary=c("downstream","upstream"),geometry=ends),
    guide_outside_channel=guide_outside,
    context_flowline=flowline,diagnostics=data.frame(method="supported-channel-reference-v3",
      component_selection="OWNED_ENDPOINTS_AND_COMPLETE_REFERENCE_SPAN",
      guide_outside_channel_m=outside_m,
      status="REVIEW_CANDIDATE",computational_support="UNQUALIFIED",
      postprocessing=if(smoothing_refinements>0)
        "EXISTING_DOUGLAS_PEUCKER_CHAIKIN_UNQUALIFIED_FOR_FRAME" else "RAW_VORONOI_UNQUALIFIED_FOR_FRAME",
      bankfull_evidence_status="ASSUMED_REM_THRESHOLD",channel_elevation=channel_elevation,
      centerline_spacing_m=centerline_spacing_m,smoothing_refinements=smoothing_refinements,
      fringe_components=sum(!selected),smoothing_rejected=d$smoothing_rejected,
      reference_length_m=as.numeric(units::set_units(sf::st_length(reference),"m"))))
}
