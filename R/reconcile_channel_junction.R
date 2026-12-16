#' Reconcile one parent/tributary channel-reference junction
#' @param parent,tributary Simple projected downstream-to-upstream XY LINESTRING sf.
#' @param parent_channel,tributary_channel Their independently prepared channel polygons.
#' @param centerline_spacing_m Positive skeleton boundary spacing in physical metres.
#' @return Original/reconciled references, one exact shared junction, shared channel,
#'   three incident arms and quantitative diagnostics. This is an unqualified
#'   topology review candidate; no accepted frame or cross-section station changes.
#' @details Uses the intersection of the two channel editions, never a Hydro
#'   mosaic or shared threshold. The parent entry/exit and tributary upstream
#'   exit control native Voronoi shortest paths. Their exact shared graph vertex
#'   defines the junction; duplicated downstream parent tail is removed from
#'   tributary ownership. Missing, fragmented or competing paths raise an error.
#'   A tributary's disposable downstream context may cross shared evidence more
#'   than once. Its unique most-upstream exit supplies the tributary control;
#'   earlier overlap parts are retained in the original context and counted.
#'   The parent must still cross one continuous shared interval.
#' @export
reconcile_channel_junction <- function(parent,tributary,parent_channel,tributary_channel,
                                       centerline_spacing_m=2) {
  crs<-sf::st_crs(parent)
  valid<-function(x,type,n=NULL)inherits(x,"sf") && (is.null(n) || nrow(x)==n) &&
    isTRUE(sf::st_crs(x)==crs) && all(sf::st_geometry_type(x)%in%type) &&
    all(sf::st_is_valid(x)) && !any(sf::st_is_empty(x))
  if(is.na(crs) || sf::st_is_longlat(parent) || !valid(parent,"LINESTRING",1L) ||
      !valid(tributary,"LINESTRING",1L) || !all(sf::st_is_simple(rbind(
        sf::st_sf(geometry=sf::st_geometry(parent)),sf::st_sf(geometry=sf::st_geometry(tributary))))) ||
      any(vapply(list(parent,tributary),function(x)class(sf::st_geometry(x)[[1]])[1]!="XY",logical(1))) ||
      !valid(parent_channel,c("POLYGON","MULTIPOLYGON")) || !valid(tributary_channel,c("POLYGON","MULTIPOLYGON")))
    stop("Supply simple projected XY parent/tributary references and valid matching channel polygons.")
  if(length(centerline_spacing_m)!=1L || !is.finite(centerline_spacing_m) || centerline_spacing_m<=0)
    stop("Use positive skeleton boundary spacing in metres.")
  unit<-function(m)as.numeric(units::set_units(units::set_units(m,"m"),crs$ud_unit,mode="standard"))
  metres<-function(x)as.numeric(units::set_units(sf::st_length(x),"m"))
  xy<-function(x)sf::st_coordinates(x)[,1:2,drop=FALSE]
  point<-function(x)sf::st_sfc(sf::st_point(as.numeric(x)),crs=crs)
  contained<-function(x,p)all(lengths(sf::st_covered_by(x,sf::st_buffer(p,unit(1e-6))))>0)
  lines<-lapply(list(parent,tributary),sf::st_geometry)
  channels<-lapply(list(parent_channel,tributary_channel),function(x)sf::st_union(sf::st_geometry(x)))
  if(!all(vapply(1:2,function(i)contained(lines[[i]],channels[[i]]),logical(1))))
    stop("Each incident reference must remain in its own channel evidence.")
  shared<-suppressWarnings(sf::st_cast(sf::st_collection_extract(
    sf::st_intersection(channels[[1]],channels[[2]]),"POLYGON"),"POLYGON"))
  shared<-shared[!sf::st_is_empty(shared) & as.numeric(sf::st_area(shared))>0]
  if(length(shared)!=1L || length(shared[[1]])!=1L)
    stop("One connected shared channel without competing holes is required at the junction.")
  interval<-function(line,tributary_context=FALSE) {
    clipped<-sf::st_union(suppressWarnings(sf::st_intersection(line,shared)))
    if(length(clipped)==1L && sf::st_geometry_type(clipped)=="GEOMETRYCOLLECTION")
      clipped<-sf::st_union(suppressWarnings(sf::st_collection_extract(clipped,"LINESTRING")))
    if(length(clipped)==1L && sf::st_geometry_type(clipped)=="MULTILINESTRING")clipped<-sf::st_line_merge(clipped)
    if(tributary_context && length(clipped)==1L && !sf::st_is_empty(clipped) &&
        sf::st_geometry_type(clipped)=="MULTILINESTRING") {
      parts<-sf::st_cast(clipped,"LINESTRING")
      ranges<-t(vapply(parts,function(part) {
        coords<-xy(part)
        sort(vapply(c(1L,nrow(coords)),function(i).fg_flowline_fraction(line,point(coords[i,]))$fraction,numeric(1)))
      },numeric(2)))
      last<-which(abs(ranges[,2]-max(ranges[,2]))<=1e-10)
      if(length(last)!=1L || any(ranges[-last,2]>ranges[last,1]+1e-10))
        stop("Tributary overlap does not have one unique upstream exit after its downstream context.")
      out<-ranges[last,];attr(out,"downstream_context_parts")<-length(parts)-1L
      return(out)
    }
    if(length(clipped)!=1L || sf::st_is_empty(clipped) || sf::st_geometry_type(clipped)!="LINESTRING")
      stop("Each incident route must cross shared junction evidence once continuously.")
    coords<-xy(clipped)
    sort(vapply(c(1L,nrow(coords)),function(i).fg_flowline_fraction(line,point(coords[i,]))$fraction,numeric(1)))
  }
  p<-interval(lines[[1]]);t<-interval(lines[[2]],tributary_context=TRUE)
  if(p[1]<=0 || p[2]>=1 || t[2]<=t[1])
    stop("Junction support must include parent controls beyond both overlap tails.")
  controls<-c(sf::st_line_interpolate(lines[[1]],p,normalized=TRUE),
    sf::st_line_interpolate(lines[[2]],t[2],normalized=TRUE))
  skeleton<-centerline::cnt_skeleton(sf::st_segmentize(shared,unit(centerline_spacing_m)),keep=1)
  skeleton<-suppressWarnings(sf::st_cast(sf::st_collection_extract(sf::st_intersection(skeleton,shared),"LINESTRING"),"LINESTRING"))
  skeleton<-skeleton[!sf::st_is_empty(skeleton) & metres(skeleton)>0]
  nodes<-unique(xy(skeleton))
  if(nrow(nodes)<3L)stop("Shared junction evidence has no usable branching skeleton.")
  node_points<-sf::st_sfc(lapply(seq_len(nrow(nodes)),function(i)sf::st_point(nodes[i,])),crs=crs)
  attachments<-lapply(1:3,function(i) {
    distance<-as.numeric(sf::st_distance(controls[i],node_points))
    nearest<-which(abs(distance-min(distance))<=unit(1e-7))
    if(length(nearest)!=1L)stop("A junction control has ambiguous skeleton attachment.")
    coords<-rbind(xy(controls[i]),nodes[nearest,,drop=FALSE])
    if(identical(unname(coords[1,]),unname(coords[2,])))return(NULL)
    edge<-sf::st_sfc(sf::st_linestring(coords),crs=crs)
    if(!contained(edge,shared))stop("A junction control cannot attach inside shared channel evidence.")
    edge
  })
  edges<-skeleton
  for(edge in attachments)if(!is.null(edge))edges<-c(edges,edge)
  edges<-suppressWarnings(sf::st_cast(sf::st_union(edges),"LINESTRING"))
  orient<-function(line,start) {
    coords<-xy(line)
    if(sum((coords[1,]-xy(start)[1,])^2)>sum((coords[nrow(coords),]-xy(start)[1,])^2))line<-sf::st_reverse(line)
    line
  }
  parent_path<-orient(centerline::cnt_path(edges,controls[1],controls[2]),controls[1])
  child_path<-orient(centerline::cnt_path(edges,controls[1],controls[3]),controls[1])
  for(i in 2:3) {
    path<-if(i==2)parent_path else child_path
    if(!identical(unname(xy(path)[1,]),unname(xy(controls[1])[1,])) ||
        !identical(unname(utils::tail(xy(path),1)),unname(xy(controls[i]))))
      stop("Native junction routing did not preserve exact controls.")
  }
  common<-sf::st_union(suppressWarnings(sf::st_intersection(parent_path,child_path)))
  if(length(common)==1L && sf::st_geometry_type(common)=="MULTILINESTRING")common<-sf::st_line_merge(common)
  if(length(common)!=1L || sf::st_is_empty(common) || sf::st_geometry_type(common)!="LINESTRING")
    stop("Incident paths do not define one shared downstream branch.")
  common<-orient(common,controls[1]);node<-point(utils::tail(xy(common),1))
  split<-function(path,upstream) {
    coords<-xy(path);index<-which(rowSums((coords-matrix(as.numeric(xy(node)),nrow(coords),2,byrow=TRUE))^2)==0)
    if(length(index)!=1L)stop("The junction is not one exact graph vertex on each incident path.")
    coords<-if(upstream)coords[index:nrow(coords),,drop=FALSE] else coords[1:index,,drop=FALSE]
    if(nrow(coords)<2L)stop("An incident junction arm collapsed.")
    sf::st_sfc(sf::st_linestring(coords),crs=crs)
  }
  arms<-c(split(parent_path,FALSE),split(parent_path,TRUE),split(child_path,TRUE))
  join<-function(a,b) {
    if(!identical(unname(utils::tail(xy(a),1)),unname(utils::head(xy(b),1))))stop("Inexact junction attachment.")
    sf::st_sfc(sf::st_linestring(rbind(xy(a),xy(b)[-1,,drop=FALSE])),crs=crs)
  }
  parent_new<-join(join(lwgeom::st_linesubstring(lines[[1]],0,p[1]),parent_path),
    lwgeom::st_linesubstring(lines[[1]],p[2],1))
  child_new<-arms[3]
  if(t[2]<1)child_new<-join(child_new,lwgeom::st_linesubstring(lines[[2]],t[2],1))
  result<-c(parent_new,child_new)
  duplicate<-sum(metres(result))-metres(sf::st_union(result))
  if(any(!sf::st_is_simple(result)) || abs(duplicate)>1e-6 || !contained(arms,shared) ||
      !contained(parent_new,channels[[1]]) || !contained(child_new,channels[[2]]))
    stop("Reconciled junction has missing containment, self crossings or duplicated ownership.")
  list(original=sf::st_sf(role=c("parent","tributary"),geometry=do.call(c,lines)),
    reconciled=sf::st_sf(role=c("parent","tributary"),geometry=result),
    arms=sf::st_sf(role=c("parent_downstream","parent_upstream","tributary"),geometry=arms),
    junction=sf::st_sf(geometry=node),shared_channel=sf::st_sf(geometry=shared),
    diagnostics=data.frame(method="shared-channel-junction-v2",status="REVIEW_CANDIDATE",
      discarded_downstream_overlap_parts=if(is.null(attr(t,"downstream_context_parts")))0L else attr(t,"downstream_context_parts"),
      computational_support="UNQUALIFIED",duplicate_length_m=duplicate,
      removed_tributary_tail_m=metres(tributary)-metres(child_new)))
}
