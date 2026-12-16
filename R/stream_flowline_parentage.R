#' Resolve Stream parentage without assigning a longitudinal frame
#' @param flowlines Named list of directed, ordered projected Reach Flowlines.
#' @param stream_corridors Saved polygons with stream_id and stream_name.
#' @return Stream/parent identifiers, names and the unique outlet flag. No
#'   confluence location, measure or endpoint snapping is inferred.
#' @details Uses the same saved-corridor membership rule as
#'   study_area_flowline_points(). Centerline preparation can use this topology
#'   before physical channel junctions are resolved. Competing parents, cycles
#'   and multiple outlets fail; proximity is not a substitute for parentage.
#' @export
stream_flowline_parentage <- function(flowlines,stream_corridors) {
  ids<-names(flowlines)
  if(!is.list(flowlines) || !length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
      !inherits(stream_corridors,"sf") || !all(c("stream_id","stream_name")%in%names(stream_corridors)) ||
      anyNA(stream_corridors[c("stream_id","stream_name")]) || anyDuplicated(stream_corridors$stream_id) ||
      !setequal(ids,as.character(stream_corridors$stream_id)))
    stop("Supply named Stream Flowlines and one saved named corridor per Stream.")
  crs<-sf::st_crs(flowlines[[1]])
  if(is.na(crs) || sf::st_is_longlat(flowlines[[1]]) ||
      !all(vapply(flowlines,function(x)inherits(x,"sf") && nrow(x)>0L &&
        isTRUE(sf::st_crs(x)==crs) && "reach_order"%in%names(x) &&
        all(sf::st_geometry_type(x)=="LINESTRING") && !any(sf::st_is_empty(x)),logical(1))))
    stop("Use directed ordered projected Stream Flowlines in one CRS.")
  corridors<-sf::st_transform(stream_corridors,crs)
  parents<-stats::setNames(rep(NA_character_,length(ids)),ids)
  for(id in ids) {
    xy<-ordered_flowline_coordinates(flowlines[[id]])
    point<-sf::st_sfc(sf::st_point(xy[1,]),crs=crs)
    candidates<-setdiff(ids,id)
    containing<-candidates[vapply(candidates,function(pid)
      lengths(sf::st_intersects(point,corridors[corridors$stream_id==pid,]))==1L,logical(1))]
    if(length(containing)>1L)stop("A Stream downstream endpoint lies in more than one possible downstream Stream corridor.")
    if(length(containing))parents[id]<-containing
  }
  roots<-ids[is.na(parents)]
  if(length(roots)!=1L)stop("A connected Study topology must have exactly one outlet Stream.")
  visited<-roots;pending<-setdiff(ids,roots)
  while(length(pending)) {
    ready<-pending[parents[pending]%in%visited]
    if(!length(ready))stop("Saved Stream parentage contains a cycle or disconnected path.")
    visited<-c(visited,ready);pending<-setdiff(pending,ready)
  }
  data.frame(stream_id=ids,stream_name=as.character(corridors$stream_name[match(ids,corridors$stream_id)]),
    downstream_stream_id=unname(parents),is_study_outlet=ids%in%roots)
}
