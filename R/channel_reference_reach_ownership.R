#' Partition a connected Stream reference among its ordered Reaches
#' @param reference One simple projected XY downstream-to-upstream sf LINESTRING
#'   after Stream junction reconciliation and tributary-tail removal.
#' @param flowlines Ordered construction Flowlines with reach_id, reach_order and
#'   ReachName. Their exact shared boundary points retain construction evidence;
#'   existing
#'   Flowline measures and lengths are not transferred.
#' @param reference_boundaries Optional ordered POINT sf cuts from the assembled
#'   pre-junction canonical reference. These preserve reconciled Reach controls
#'   when projecting onto the final Stream; construction points remain evidence.
#' @return Reach-owned reference lines with new physical-metre intervals and
#'   source/projected boundary evidence. An unqualified candidate, not a frame.
#' @details Uniquely projects each saved construction boundary onto the final
#'   canonical Stream reference, so junction reconstruction cannot leave stale
#'   Reach cuts. The exact junction endpoint is retained as the tributary origin.
#'   Missing, ambiguous, reversed or collapsed intervals fail explicitly.
#' @export
channel_reference_reach_ownership <- function(reference,flowlines,reference_boundaries=NULL) {
  crs<-sf::st_crs(reference)
  valid<-function(x)inherits(x,"sf") && nrow(x)>0L && isTRUE(sf::st_crs(x)==crs) &&
    all(sf::st_geometry_type(x)=="LINESTRING") && all(sf::st_is_simple(x)) &&
    !any(sf::st_is_empty(x)) && all(vapply(sf::st_geometry(x),function(g)class(g)[1]=="XY",logical(1)))
  if(is.na(crs) || sf::st_is_longlat(reference) || !valid(reference) || nrow(reference)!=1L ||
      !valid(flowlines) || !all(c("reach_id","reach_order","ReachName")%in%names(flowlines)) ||
      anyNA(flowlines$reach_id) || anyDuplicated(flowlines$reach_id))
    stop("Supply one canonical Stream reference and identified ordered construction Reach Flowlines.")
  flowlines<-flowlines[order(flowlines$reach_order),,drop=FALSE]
  n<-nrow(flowlines)
  if(!identical(as.integer(flowlines$reach_order),seq_len(n)))stop("Reach order must be consecutive.")
  xy<-function(x)sf::st_coordinates(x)[,1:2,drop=FALSE]
  controls<-lapply(seq_len(n-1L),function(i) {
    a<-utils::tail(xy(flowlines[i,]),1);b<-utils::head(xy(flowlines[i+1L,]),1)
    if(!identical(unname(a),unname(b)))stop("Construction Reaches must share exact boundary points.")
    sf::st_point(as.numeric(a))
  })
  controls<-sf::st_sfc(controls,crs=crs)
  reference_controls<-controls
  if(!is.null(reference_boundaries)) {
    if(!inherits(reference_boundaries,"sf") || nrow(reference_boundaries)!=n-1L ||
        !isTRUE(sf::st_crs(reference_boundaries)==crs) ||
        any(sf::st_geometry_type(reference_boundaries)!="POINT") || any(sf::st_is_empty(reference_boundaries)))
      stop("Supply one ordered pre-junction canonical point per internal Reach boundary.")
    reference_controls<-sf::st_geometry(reference_boundaries)
  }
  located<-lapply(seq_along(reference_controls),function(i).fg_flowline_fraction(sf::st_geometry(reference),reference_controls[i]))
  fractions<-vapply(located,`[[`,numeric(1),"fraction")
  if(any(fractions<=0 | fractions>=1) || is.unsorted(fractions,strictly=TRUE))
    stop("A Reach boundary reverses or collapses outside the retained Stream after junction ownership; review the saved Reach controls.")
  cuts<-c(0,fractions,1)
  pieces<-lapply(seq_len(n),function(i)lwgeom::st_linesubstring(sf::st_geometry(reference),cuts[i],cuts[i+1L]))
  geometry<-do.call(c,pieces)
  lengths<-as.numeric(units::set_units(sf::st_length(geometry),"m"))
  original_length<-as.numeric(units::set_units(sf::st_length(reference),"m"))
  unique_length<-as.numeric(units::set_units(sf::st_length(sf::st_union(geometry)),"m"))
  if(any(lengths<=0) || abs(sum(lengths)-original_length)>1e-6 || abs(sum(lengths)-unique_length)>1e-6)
    stop("Reach reference ownership must partition the canonical Stream once.")
  for(i in seq_len(n-1L))if(!identical(unname(utils::tail(xy(pieces[[i]]),1)),
      unname(utils::head(xy(pieces[[i+1L]]),1))))stop("Reach cuts must be exact shared endpoints.")
  offsets<-c(0,head(cumsum(lengths),-1L))
  owned<-sf::st_sf(reach_id=as.character(flowlines$reach_id),ReachName=as.character(flowlines$ReachName),
    reach_order=as.integer(flowlines$reach_order),from_distance_m=offsets,
    to_distance_m=cumsum(lengths),length_m=lengths,geometry=geometry)
  projected<-if(length(fractions))sf::st_line_interpolate(sf::st_geometry(reference),fractions,normalized=TRUE) else sf::st_sfc(crs=crs)
  list(reaches=owned,source_boundaries=sf::st_sf(geometry=controls),
    control_boundaries=sf::st_sf(geometry=reference_controls),
    boundaries=sf::st_sf(downstream_reach_id=head(as.character(flowlines$reach_id),-1L),
      upstream_reach_id=tail(as.character(flowlines$reach_id),-1L),
      projection_distance_m=as.numeric(units::set_units(sf::st_distance(controls,projected,by_element=TRUE),"m")),
      control_projection_distance_m=as.numeric(units::set_units(units::set_units(
        vapply(located,`[[`,numeric(1),"distance"),crs$ud_unit,mode="standard"),"m")),geometry=projected),
    diagnostics=data.frame(status="REVIEW_CANDIDATE",duplicate_length_m=sum(lengths)-unique_length,
      stream_length_m=original_length,owned_length_m=sum(lengths)))
}
