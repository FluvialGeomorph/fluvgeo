#' Construct a shared transition between adjacent Reach channel references
#'
#' Builds a review candidate inside the intersection of two Reach-specific
#' channel polygons. Each Reach retains its own channel level and reference
#' outside the overlap. This operation does not certify terrain/trend support,
#' accept a Study Area frame, or modify cross sections.
#'
#' @param downstream,upstream One simple projected XY LINESTRING sf reference
#'   per Reach, each directed downstream to upstream.
#' @param downstream_channel,upstream_channel Valid sf channel polygons in the
#'   reference CRS, extracted at each Reach's own selected level.
#' @param boundary One sf POINT representing the saved Reach ownership boundary.
#'   Its unique projection onto the transition divides ownership; the saved
#'   boundary itself is not changed.
#' @param centerline_spacing_m Positive polygon-boundary sampling distance in
#'   physical metres, independent of cross-section spacing.
#' @param owned_flowlines Optional list of downstream/upstream construction
#'   Flowlines defining the owned intervals of expanded references. They must
#'   share the exact supplied boundary. Unique endpoint projections trim outer
#'   processing context; overlap entry/exit trims context beyond shared evidence.
#' @param review_equal_cost Explicitly permit a reproducible displayed candidate
#'   when complete shortest transitions tie. All alternatives and the review flag
#'   remain evidence; the default rejects competing geometries.
#' @return A list with original references, reconciled Reach references, shared
#'   overlap polygon, transition, shared boundary POINT and diagnostics. Geometry
#'   is a local review candidate with unqualified computational support, not an
#'   accepted or calibrated Study Area reference. Missing, fragmented or ambiguous
#'   overlap raises an error rather than snapping endpoints across a gap.
#' @details The common channel intersection is conservative shared evidence,
#'   not a union that assigns either Reach's threshold to its neighbor. The
#'   transition retains already continuous shared linework; otherwise it uses
#'   centerline's native Voronoi skeleton and shortest-path operation.
#'   Exact input entry/exit anchors attach to nearest skeleton nodes
#'   only when the attachment is contained in the common polygon. Original
#'   equidistant-node alternatives are evaluated as complete native routes;
#'   only one shortest geometry is retained. Competing equal-cost complete
#'   geometries fail unless explicit equal-cost review is requested. That mode
#'   retains all alternatives, flags review and displays a geometry-hash-ordered
#'   candidate; it does not establish a preferred scientific route. Diagnostics
#'   retain attachment combinations and the complete-path length margin.
#'   overlap tails are replaced, then one shared cut partitions the transition
#'   without counting its length twice. Containment allows one micrometre of
#'   floating-point boundary error, not a physical gap snap. Holes require review.
#'   Method shared-channel-skeleton-v2 is a
#'   candidate method requiring project qualification before frame acceptance.
#'   With owned_flowlines the supported profile retains complete original
#'   references and returns only the connected owned intervals. Discarded context
#'   is included in replaced-tail accounting and reported separately. Exact
#'   contiguous GEOS overlay pieces are merged without snapping across gaps.
#' @export
reconcile_channel_references <- function(downstream, upstream,
    downstream_channel, upstream_channel, boundary, centerline_spacing_m = 2,
    owned_flowlines = NULL, review_equal_cost = FALSE) {
  if(!is.logical(review_equal_cost) || length(review_equal_cost)!=1L || is.na(review_equal_cost))
    stop("review_equal_cost must be one explicit logical value.",call.=FALSE)
  crs <- sf::st_crs(downstream)
  valid <- function(x, type, count = NULL) inherits(x,"sf") &&
    (is.null(count) || nrow(x)==count) && nrow(x)>0L &&
    !is.na(sf::st_crs(x)) && sf::st_crs(x)==crs &&
    all(as.character(sf::st_geometry_type(x)) %in% type) &&
    !any(sf::st_is_empty(x)) && all(sf::st_is_valid(x))
  if(is.na(crs) || isTRUE(sf::st_is_longlat(downstream)) ||
      !valid(downstream,"LINESTRING",1L) || !valid(upstream,"LINESTRING",1L) ||
      !all(sf::st_is_simple(downstream)) || !all(sf::st_is_simple(upstream)) ||
      class(sf::st_geometry(downstream)[[1]])[1]!="XY" || class(sf::st_geometry(upstream)[[1]])[1]!="XY")
    stop("Supply two simple projected XY reference lines in the same CRS.",call.=FALSE)
  if(!valid(downstream_channel,c("POLYGON","MULTIPOLYGON")) ||
      !valid(upstream_channel,c("POLYGON","MULTIPOLYGON")) ||
      !valid(boundary,"POINT",1L))
    stop("Supply valid channel polygons and one ownership boundary point in the reference CRS.",call.=FALSE)
  if(!is.numeric(centerline_spacing_m) || length(centerline_spacing_m)!=1L ||
      !is.finite(centerline_spacing_m) || centerline_spacing_m<=0)
    stop("centerline_spacing_m must be positive physical metres.",call.=FALSE)
  unit <- function(m) as.numeric(units::set_units(units::set_units(m,"m"),crs$ud_unit,mode="standard"))
  metres <- function(x) as.numeric(units::set_units(sf::st_length(x),"m"))
  # Native overlay/interpolation can place a computed boundary point a few
  # ulps outside its polygon. This is a numerical tolerance, never a gap snap.
  contained <- function(g,p) all(lengths(sf::st_covered_by(g,sf::st_buffer(p,unit(1e-6))))>0L)
  line <- function(x) sf::st_geometry(x)
  point <- function(x) sf::st_sfc(sf::st_point(as.numeric(x)),crs=crs)
  coordinates <- function(x) sf::st_coordinates(x)[,1:2,drop=FALSE]
  channels <- list(sf::st_union(line(downstream_channel)),sf::st_union(line(upstream_channel)))
  for(i in 1:2) if(!contained(line(list(downstream,upstream)[[i]]),channels[[i]]))
    stop("Each reference must be contained in its own channel polygon.",call.=FALSE)
  overlap <- suppressWarnings(sf::st_intersection(channels[[1]],channels[[2]]))
  overlap <- suppressWarnings(sf::st_collection_extract(overlap,"POLYGON"))
  overlap <- suppressWarnings(sf::st_cast(overlap,"POLYGON"))
  overlap <- overlap[!sf::st_is_empty(overlap) & as.numeric(sf::st_area(overlap))>0]
  if(length(overlap)!=1L)
    stop("A single positive-area shared channel overlap is required; missing or fragmented overlap needs review.",call.=FALSE)
  if(length(overlap[[1]])!=1L)
    stop("Shared overlap contains holes and potentially competing routes; explicit review is required.",call.=FALSE)
  # Multiple entries indicate a bend/cutoff or branch ambiguity. Do not choose
  # one by nearest distance or silently bridge unsupported channel evidence.
  clip_interval <- function(x) {
    y <- suppressWarnings(sf::st_intersection(line(x),overlap))
    # GEOS can split one continuous overlap at existing boundary vertices.
    # Union/merge reconnects exact endpoints only; it never closes a gap.
    y <- sf::st_union(y)
    if(length(y)==1L && sf::st_geometry_type(y)=="MULTILINESTRING")y<-sf::st_line_merge(y)
    if(length(y)!=1L || sf::st_is_empty(y) || sf::st_geometry_type(y)!="LINESTRING" || metres(y)<=0)
      stop("Each reference must enter the shared overlap once as a continuous line.",call.=FALSE)
    xy <- coordinates(y)
    fractions <- vapply(c(1L,nrow(xy)),function(i).fg_flowline_fraction(line(x),point(xy[i,]))$fraction,numeric(1))
    sort(fractions)
  }
  source_original <- sf::st_sf(reach_role=c("downstream","upstream"),
    geometry=c(line(downstream),line(upstream)))
  discarded_context <- 0
  if(!is.null(owned_flowlines)) {
    if(!is.list(owned_flowlines) || length(owned_flowlines)!=2L ||
        !all(vapply(owned_flowlines,function(x)valid(x,"LINESTRING",1L) && sf::st_is_simple(x) &&
          identical(class(sf::st_geometry(x)[[1]])[1],"XY"),logical(1))))
      stop("Supply the two simple owned construction Flowlines in reference order and CRS.",call.=FALSE)
    a<-coordinates(owned_flowlines[[1]]);b<-coordinates(owned_flowlines[[2]])
    if(!identical(unname(tail(a,1)),unname(head(b,1))) ||
        !identical(unname(tail(a,1)),unname(coordinates(boundary))))
      stop("Owned construction intervals must share the exact supplied Reach boundary.",call.=FALSE)
    ranges<-lapply(list(downstream,upstream),clip_interval)
    own<-lapply(seq_len(2L),function(i) {
      xy<-coordinates(owned_flowlines[[i]])
      vapply(c(1L,nrow(xy)),function(j).fg_flowline_fraction(
        line(list(downstream,upstream)[[i]]),point(xy[j,]))$fraction,numeric(1))
    })
    if(any(vapply(own,function(x)x[1]>=x[2],logical(1))) ||
        own[[1]][2]<ranges[[1]][1] || own[[1]][2]>ranges[[1]][2] ||
        own[[2]][1]<ranges[[2]][1] || own[[2]][1]>ranges[[2]][2])
      stop("Owned intervals must increase upstream and meet inside shared reference support.",call.=FALSE)
    sf::st_geometry(downstream)<-lwgeom::st_linesubstring(line(downstream),own[[1]][1],ranges[[1]][2])
    sf::st_geometry(upstream)<-lwgeom::st_linesubstring(line(upstream),ranges[[2]][1],own[[2]][2])
    discarded_context<-sum(metres(source_original))-metres(downstream)-metres(upstream)
  }
  clipped <- lapply(list(downstream,upstream),clip_interval)
  if(abs(clipped[[1]][2]-1)>1e-10 || abs(clipped[[2]][1])>1e-10)
    stop("Overlap must contain the adjacent reference ends; check line direction and support.",call.=FALSE)
  anchors <- list(sf::st_line_interpolate(line(downstream),clipped[[1]][1],normalized=TRUE),
    sf::st_line_interpolate(line(upstream),clipped[[2]][2],normalized=TRUE))
  # Preserve already continuous shared linework. Reconstruct only when the
  # independently extracted paths actually need a transition.
  transition <- sf::st_union(c(
    suppressWarnings(sf::st_intersection(line(downstream),overlap)),
    suppressWarnings(sf::st_intersection(line(upstream),overlap))))
  if(sf::st_geometry_type(transition)=="MULTILINESTRING")transition<-sf::st_line_merge(transition)
  existing_path <- length(transition)==1L && sf::st_geometry_type(transition)=="LINESTRING" && sf::st_is_simple(transition)
  attachment_combinations<-1L;attachment_margin_m<-NA_real_;alternatives<-NULL
  if(existing_path) {
    ends<-vapply(anchors,function(p).fg_flowline_fraction(transition,p)$fraction,numeric(1))
    if(ends[1]==ends[2])stop("Shared reference anchors collapse to one point.",call.=FALSE)
    transition<-lwgeom::st_linesubstring(transition,min(ends),max(ends))
  }
  if(!existing_path) {
    sk <- centerline::cnt_skeleton(sf::st_segmentize(overlap,unit(centerline_spacing_m)),keep=1)
    # Voronoi output can include short exterior tips. Clip before selecting
    # attachment nodes, rather than allowing an exterior nearest node to win.
    sk <- suppressWarnings(sf::st_intersection(sk,overlap))
    sk <- suppressWarnings(sf::st_collection_extract(sk,"LINESTRING"))
    sk <- suppressWarnings(sf::st_cast(sk,"LINESTRING"))
    sk <- sk[!sf::st_is_empty(sk) & metres(sk)>0]
    nodes <- unique(coordinates(sk))
    if(nrow(nodes)<2L)stop("Shared channel evidence has no usable skeleton.",call.=FALSE)
    node_points <- sf::st_sfc(lapply(seq_len(nrow(nodes)),function(i)sf::st_point(nodes[i,])),crs=crs)
    attachment_options <- lapply(anchors,function(p) {
      distances <- as.numeric(sf::st_distance(p,node_points))
      nearest <- which(abs(distances-min(distances))<=unit(1e-7))
      options<-lapply(nearest,function(index) {
        xy <- rbind(coordinates(p),nodes[index,,drop=FALSE])
        if(sum((xy[1,]-xy[2,])^2)==0)return(list(valid=TRUE,line=NULL))
        g <- sf::st_sfc(sf::st_linestring(xy),crs=crs)
        list(valid=contained(g,overlap),line=g)
      })
      options<-Filter(function(option)isTRUE(option$valid),options)
      if(!length(options))
        stop("A skeleton attachment leaves shared channel evidence; more support or explicit reconciliation is required.",call.=FALSE)
      options
    })
    combinations<-expand.grid(a=seq_along(attachment_options[[1]]),b=seq_along(attachment_options[[2]]))
    attachment_combinations<-nrow(combinations)
    paths<-lapply(seq_len(nrow(combinations)),function(i) {
      edges<-sk
      for(g in list(attachment_options[[1]][[combinations$a[i]]]$line,
                    attachment_options[[2]][[combinations$b[i]]]$line))if(!is.null(g))edges<-c(edges,g)
      edges<-suppressWarnings(sf::st_cast(sf::st_union(edges),"LINESTRING"))
      path<-tryCatch(suppressWarnings(centerline::cnt_path(edges,anchors[[1]],anchors[[2]])),error=function(e)NULL)
      if(is.null(path) || length(path)!=1L || sf::st_is_empty(path) ||
          sf::st_geometry_type(path)!="LINESTRING" || !sf::st_is_simple(path) || !contained(path,overlap))return(NULL)
      path
    })
    paths<-Filter(Negate(is.null),paths)
    transition<-NULL
    if(length(paths)) {
      lengths<-vapply(paths,metres,numeric(1))
      best<-which(abs(lengths-min(lengths))<=1e-7)
      competing<-length(best)>1L && any(!vapply(best[-1],function(i)
          sf::st_equals(paths[[best[1]]],paths[[i]],sparse=FALSE)[1,1],logical(1)))
      if(competing) {
        alternatives<-sf::st_sf(alternative=seq_along(best),length_m=lengths[best],geometry=do.call(c,paths[best]))
        if(!review_equal_cost)stop(structure(list(message="Shared channel evidence admits competing complete shortest transitions; review the incident routes.",
          call=NULL,alternatives=sf::st_sf(alternative=seq_along(best),length_m=lengths[best],
            geometry=do.call(c,paths[best])),shared_channel=sf::st_sf(geometry=overlap),
          source_boundary=boundary,anchors=sf::st_sf(geometry=do.call(c,anchors))),
          class=c("channel_reference_transition_error","error","condition")))
        ids<-vapply(paths[best],function(path)unclass(as.character(openssl::sha256(sf::st_as_binary(path)[[1]]))),character(1))
        selected<-order(ids)[1]
        alternatives$alternative_id<-ids
        alternatives$selected<-seq_along(best)==selected
        best<-best[c(selected,setdiff(seq_along(best),selected))]
      }
      transition<-paths[[best[1]]]
      if(length(lengths)>1L)attachment_margin_m<-diff(sort(lengths)[1:2])
    }
  }
  if(is.null(transition) || length(transition)!=1L || sf::st_is_empty(transition) ||
      sf::st_geometry_type(transition)!="LINESTRING" || !sf::st_is_simple(transition) ||
      !contained(transition,overlap))
    stop("No single contained skeleton transition connects the two Reach anchors.",call.=FALSE)
  xy <- coordinates(transition)
  if(sum((xy[1,]-coordinates(anchors[[2]])[1,])^2)<sum((xy[1,]-coordinates(anchors[[1]])[1,])^2))xy <- xy[nrow(xy):1,,drop=FALSE]
  if(!isTRUE(all.equal(unname(xy[1,]),unname(coordinates(anchors[[1]])[1,]),tolerance=1e-12)) ||
      !isTRUE(all.equal(unname(xy[nrow(xy),]),unname(coordinates(anchors[[2]])[1,]),tolerance=1e-12)))
    stop("Native routing did not preserve exact transition anchors.",call.=FALSE)
  transition <- sf::st_sfc(sf::st_linestring(xy),crs=crs)
  cut <- .fg_flowline_fraction(transition,line(boundary))
  if(cut$fraction<=0 || cut$fraction>=1)
    stop("The ownership boundary must project uniquely inside the shared transition.",call.=FALSE)
  shared <- sf::st_line_interpolate(transition,cut$fraction,normalized=TRUE)
  join <- function(a,b) {
    xy <- rbind(coordinates(a),coordinates(b)[-1,,drop=FALSE])
    sf::st_sfc(sf::st_linestring(xy),crs=crs)
  }
  first <- lwgeom::st_linesubstring(transition,0,cut$fraction)
  if(clipped[[1]][1]>0)first<-join(
    lwgeom::st_linesubstring(line(downstream),0,clipped[[1]][1]),first)
  second <- lwgeom::st_linesubstring(transition,cut$fraction,1)
  if(clipped[[2]][2]<1)second<-join(second,
    lwgeom::st_linesubstring(line(upstream),clipped[[2]][2],1))
  connected <- join(first,second)
  if(!sf::st_is_simple(connected) ||
      !identical(unname(tail(coordinates(first),1)),unname(head(coordinates(second),1))))
    stop("Reconciliation produced a crossing or inexact shared endpoint.",call.=FALSE)
  original <- source_original
  reconciled <- sf::st_sf(reach_role=c("downstream","upstream"),geometry=c(first,second))
  reconciled$length_m <- metres(reconciled)
  reconciled$from_distance_m <- c(0,reconciled$length_m[1])
  reconciled$to_distance_m <- cumsum(reconciled$length_m)
  list(original=original,reconciled=reconciled,attachment_alternatives=alternatives,
    overlap=sf::st_sf(geometry=overlap),transition=sf::st_sf(geometry=transition),
    boundary=sf::st_sf(geometry=shared),source_boundary=boundary,
    diagnostics=data.frame(method=if(is.null(owned_flowlines))"shared-channel-skeleton-v2" else
      "supported-shared-channel-skeleton-v2",status="REVIEW_CANDIDATE",
      attachment_combinations=attachment_combinations,attachment_path_margin_m=attachment_margin_m,
      equal_cost_review_required=!is.null(alternatives),
      computational_support="UNQUALIFIED",centerline_spacing_m=centerline_spacing_m,
      transition_source=if(existing_path)"EXISTING_LINEWORK" else "SHARED_VORONOI",
      containment_tolerance_m=1e-6,
      original_endpoint_gap_m=metres(sf::st_nearest_points(
        point(tail(coordinates(downstream),1)),point(head(coordinates(upstream),1)))),
      original_length_m=sum(metres(original)),reconciled_length_m=sum(metres(reconciled)),
      discarded_context_length_m=discarded_context,
      replaced_tail_length_m=discarded_context+metres(downstream)*(1-clipped[[1]][1])+metres(upstream)*clipped[[2]][2],
      transition_length_m=metres(transition),boundary_projection_distance_m=cut$distance*unit(1)^-1,
      shared_overlap_area_m2=as.numeric(units::set_units(sf::st_area(overlap),"m^2"))))
}
