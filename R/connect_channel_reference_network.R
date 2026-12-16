#' Connect declared Study Stream reference topology
#' @param references,channels Named lists keyed by Stream ID, containing one
#'   canonical simple reference and its own channel evidence per Stream.
#'   Tributaries may retain downstream processing context until the physical
#'   junction is resolved; only the reconciled result is owned reference length.
#' @param connections Data frame with stream_id and downstream_stream_id.
#'   Exactly one missing parent identifies the Study outlet. Parentage comes from
#'   the saved Study topology; Flowline confluence measures are never reused.
#' @param centerline_spacing_m Positive native skeleton boundary spacing in metres.
#' @return Reconciled Stream references, junction evidence and newly derived
#'   physical-metre offsets/lengths. An unqualified topology review candidate,
#'   not a governed frame, calibration or a change to any legacy measure field.
#' @details Every declared Stream must be supplied. Missing parents, multiple
#'   outlets, cycles, non-simple routes and overlapping junction neighborhoods
#'   fail explicitly. Overlapping neighborhoods require a joint all-incident
#'   derivation rather than sequential binary junctions.
#' @export
connect_channel_reference_network <- function(references,channels,connections,centerline_spacing_m=2) {
  ids<-names(references)
  if(!is.list(references) || !length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
      !is.list(channels) || !setequal(ids,names(channels)) ||
      !all(c("stream_id","downstream_stream_id")%in%names(connections)) ||
      anyDuplicated(connections$stream_id) || !setequal(ids,as.character(connections$stream_id)))
    stop("Supply exactly one reference/channel and saved topology row for every Stream.")
  parent<-stats::setNames(as.character(connections$downstream_stream_id),as.character(connections$stream_id))[ids]
  if(any(!is.na(parent) & !parent%in%ids) || any(parent==ids,na.rm=TRUE) || sum(is.na(parent))!=1L)
    stop("Saved topology must have one outlet and known distinct parent Streams.")
  root<-ids[is.na(parent)];order<-root;pending<-setdiff(ids,root)
  crs<-sf::st_crs(references[[1]])
  if(is.na(crs) || sf::st_is_longlat(references[[1]]) ||
      !all(vapply(references,function(x)inherits(x,"sf") && nrow(x)==1L &&
        isTRUE(sf::st_crs(x)==crs) && identical(as.character(sf::st_geometry_type(x)),"LINESTRING") &&
        all(sf::st_is_simple(x)) && !any(sf::st_is_empty(x)) &&
        identical(class(sf::st_geometry(x)[[1]])[1],"XY"),logical(1))))
    stop("Every Stream requires one simple projected XY reference in the same CRS.")
  tolerance<-as.numeric(units::set_units(units::set_units(1e-6,"m"),crs$ud_unit,mode="standard"))
  for(id in ids) {
    channel<-channels[[id]]
    if(!inherits(channel,"sf") || !isTRUE(sf::st_crs(channel)==crs) ||
        !all(sf::st_geometry_type(channel)%in%c("POLYGON","MULTIPOLYGON")) ||
        any(!sf::st_is_valid(channel)) || any(sf::st_is_empty(channel)) ||
        !all(lengths(sf::st_covered_by(references[[id]],sf::st_buffer(sf::st_union(channel),tolerance)))>0))
      stop("Every Stream reference must be covered by its own valid channel evidence.")
  }
  while(length(pending)) {
    ready<-pending[parent[pending]%in%order]
    if(!length(ready))stop("Saved Stream topology contains a cycle or disconnected path.")
    order<-c(order,ready);pending<-setdiff(pending,ready)
  }
  originals<-references;results<-list()
  for(id in setdiff(order,root)) {
    pid<-parent[[id]]
    label<-function(key) {
      name<-if("stream_name"%in%names(connections))as.character(connections$stream_name[match(key,connections$stream_id)]) else key
      if(length(name)!=1L || is.na(name) || !nzchar(name))key else name
    }
    result<-tryCatch(reconcile_channel_junction(references[[pid]],references[[id]],channels[[pid]],channels[[id]],centerline_spacing_m),
      error=function(e)stop(paste0(label(id)," / ",label(pid)," junction: ",conditionMessage(e)),call.=FALSE))
    # A second operation must not invalidate an earlier shared graph vertex.
    incident<-unique(c(pid,id))
    for(previous in results)if(any(c(previous$parent_id,previous$stream_id)%in%incident) &&
        any(as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(
          result$shared_channel,previous$shared_channel))))>0))
      stop("Junction neighborhoods overlap; derive all incident branches jointly before assigning ownership.")
    references[[pid]]<-result$reconciled[result$reconciled$role=="parent",,drop=FALSE]
    references[[id]]<-result$reconciled[result$reconciled$role=="tributary",,drop=FALSE]
    result$stream_id<-id;result$parent_id<-pid;results[[id]]<-result
  }
  offset<-stats::setNames(rep(NA_real_,length(ids)),ids);offset[root]<-0
  parent_measure<-offset;parent_measure[root]<-0
  for(id in setdiff(order,root)) {
    pid<-parent[[id]];node<-sf::st_geometry(results[[id]]$junction)
    located<-.fg_flowline_fraction(sf::st_geometry(references[[pid]]),node)
    tolerance<-as.numeric(units::set_units(units::set_units(1e-6,"m"),sf::st_crs(references[[pid]])$ud_unit,mode="standard"))
    if(located$distance>tolerance || !identical(unname(sf::st_coordinates(references[[id]])[1,1:2]),
        unname(sf::st_coordinates(node)[1,1:2])))stop("A reconciled incident endpoint lost its exact junction.")
    parent_measure[id]<-located$fraction*as.numeric(units::set_units(sf::st_length(references[[pid]]),"m"))
    offset[id]<-offset[pid]+parent_measure[id]
  }
  combined<-sf::st_sfc(lapply(references,function(x)sf::st_geometry(x)[[1]]),crs=sf::st_crs(references[[1]]))
  lengths<-as.numeric(units::set_units(sf::st_length(combined),"m"))
  duplicate<-sum(lengths)-as.numeric(units::set_units(sf::st_length(sf::st_union(combined)),"m"))
  if(abs(duplicate)>1e-6)stop("Connected Study references duplicate owned length.")
  list(original=originals,references=references,junctions=results,
    measures=data.frame(stream_id=ids,downstream_stream_id=unname(parent),
      mouth_offset_m=unname(offset),parent_junction_measure_m=unname(parent_measure),length_m=lengths),
    diagnostics=data.frame(method="declared-channel-reference-network-v1",status="REVIEW_CANDIDATE",
      computational_support="UNQUALIFIED",duplicate_length_m=duplicate))
}

#' Assemble ordered supported Reach references without duplicate context
#' @param references,channels,owned_flowlines Ordered lists of expanded reference,
#'   own channel and exact owned construction interval per Reach.
#' @param centerline_spacing_m Shared skeleton boundary spacing in physical metres.
#' @param review_equal_cost Explicitly retain equal-cost seam alternatives and
#'   one reproducible review candidate; defaults to rejecting competing routes.
#' @return Owned Reach references, one complete Stream reference and seam evidence.
#'   downstream_context_reference additionally retains the first reference's
#'   downstream context for subsequent tributary-junction resolution.
#'   This does not accept a frame or alter cross-section stations.
#' @details Adjacent seams are derived from the original fixed contexts. Interior
#'   pieces join through an existing common vertex. Fragmented overlays use the
#'   unchanged canonical interval between the two incident transition anchors,
#'   verified against both seam results within one micrometre.
#'   Interacting or ambiguous seams fail rather than replacing one another silently.
#' @export
reconcile_channel_reach_sequence <- function(references,channels,owned_flowlines,centerline_spacing_m=2,review_equal_cost=FALSE) {
  n<-length(references)
  if(n<1L || length(channels)!=n || length(owned_flowlines)!=n)
    stop("Supply matching ordered reference, channel and ownership lists.")
  crs<-sf::st_crs(references[[1]])
  xy<-function(x)sf::st_coordinates(x)[,1:2,drop=FALSE]
  point<-function(coords)sf::st_sfc(sf::st_point(as.numeric(coords)),crs=crs)
  project<-function(line,p).fg_flowline_fraction(sf::st_geometry(line),p)$fraction
  line<-function(x)sf::st_geometry(x)
  join<-function(a,b) {
    if(!identical(unname(utils::tail(xy(a),1)),unname(utils::head(xy(b),1))))stop("Inexact Reach attachment.")
    sf::st_sfc(sf::st_linestring(rbind(xy(a),xy(b)[-1,,drop=FALSE])),crs=crs)
  }
  seams<-if(n==1L)list() else lapply(seq_len(n-1L),function(i) {
    boundary<-sf::st_sf(geometry=point(utils::tail(xy(owned_flowlines[[i]]),1)))
    tryCatch(reconcile_channel_references(references[[i]],references[[i+1L]],channels[[i]],channels[[i+1L]],
      boundary,centerline_spacing_m,owned_flowlines=list(owned_flowlines[[i]],owned_flowlines[[i+1L]]),review_equal_cost=review_equal_cost),
      error=function(e) {
        if(inherits(e,"channel_reference_transition_error")) {
          e$downstream_reach<-as.character(owned_flowlines[[i]]$ReachName[1])
          e$upstream_reach<-as.character(owned_flowlines[[i+1L]]$ReachName[1])
        }
        stop(e)
      })
  })
  canonical_interiors<-integer()
  pieces<-lapply(seq_len(n),function(i) {
    if(n==1L) {
      coords<-xy(owned_flowlines[[i]]);range<-vapply(c(1L,nrow(coords)),function(j)project(references[[i]],point(coords[j,])),numeric(1))
      if(range[1]>=range[2])stop("Owned reference endpoints must increase upstream.")
      return(sf::st_sf(geometry=lwgeom::st_linesubstring(line(references[[i]]),range[1],range[2])))
    }
    if(i==1L)return(seams[[1]]$reconciled[1,,drop=FALSE])
    if(i==n)return(seams[[n-1L]]$reconciled[2,,drop=FALSE])
    lower<-seams[[i-1L]]$reconciled[2,,drop=FALSE];upper<-seams[[i]]$reconciled[1,,drop=FALSE]
    common<-sf::st_union(suppressWarnings(sf::st_intersection(line(lower),line(upper))))
    if(length(common)==1L && sf::st_geometry_type(common)=="GEOMETRYCOLLECTION")
      common<-sf::st_union(suppressWarnings(sf::st_collection_extract(common,"LINESTRING")))
    if(length(common)==1L && sf::st_geometry_type(common)=="MULTILINESTRING")common<-sf::st_line_merge(common)
    if(length(common)==1L && !sf::st_is_empty(common) && sf::st_geometry_type(common)=="MULTILINESTRING") {
      # Reconstructed end transitions can incidentally cross the original path.
      # Exclude those neighborhoods explicitly, rather than requiring the union
      # of every incidental overlap fragment to form one line.
      controls<-c(point(utils::tail(xy(seams[[i-1L]]$transition),1)),
        point(utils::head(xy(seams[[i]]$transition),1)))
      located<-lapply(seq_along(controls),function(j).fg_flowline_fraction(line(references[[i]]),controls[j]))
      tolerance<-as.numeric(units::set_units(units::set_units(1e-6,"m"),crs$ud_unit,mode="standard"))
      fractions<-vapply(located,`[[`,numeric(1),"fraction")
      if(any(vapply(located,`[[`,numeric(1),"distance")>tolerance) || fractions[1]>=fractions[2])
        stop("Adjacent seam neighborhoods lack one unchanged common interior route.")
      core<-lwgeom::st_linesubstring(line(references[[i]]),fractions[1],fractions[2])
      unchanged<-vapply(list(lower,upper),function(part) {
        ends<-lapply(seq_along(controls),function(j).fg_flowline_fraction(line(part),controls[j]))
        f<-vapply(ends,`[[`,numeric(1),"fraction")
        if(any(vapply(ends,`[[`,numeric(1),"distance")>tolerance) || f[1]>=f[2])return(FALSE)
        segment<-lwgeom::st_linesubstring(line(part),f[1],f[2])
        sf::st_covered_by(segment,sf::st_buffer(core,tolerance),sparse=FALSE)[1,1] &&
          sf::st_covered_by(core,sf::st_buffer(segment,tolerance),sparse=FALSE)[1,1]
      },logical(1))
      if(!all(unchanged))
        stop("Adjacent seam neighborhoods lack one unchanged common interior route.")
      coords<-xy(core);anchor<-point(coords[max(1L,ceiling(nrow(coords)/2)),])
      canonical_interiors<<-c(canonical_interiors,i)
    } else {
    if(length(common)!=1L || sf::st_is_empty(common) || sf::st_geometry_type(common)!="LINESTRING")
      stop("Adjacent seam neighborhoods lack one unchanged common interior route.")
    coords<-xy(common);anchor<-point(coords[max(1L,ceiling(nrow(coords)/2)),])
    }
    a<-project(lower,anchor);b<-project(upper,anchor)
    if(a<=0)return(upper)
    if(b>=1)return(lower)
    first<-lwgeom::st_linesubstring(line(lower),0,a);second<-lwgeom::st_linesubstring(line(upper),b,1)
    # Overlay point and substring interpolation may differ by floating-point
    # roundoff. Use the existing exact common vertex, never a physical gap snap.
    tolerance<-as.numeric(units::set_units(units::set_units(1e-6,"m"),crs$ud_unit,mode="standard"))
    if(as.numeric(sf::st_distance(point(utils::tail(xy(first),1)),anchor))>tolerance ||
        as.numeric(sf::st_distance(point(utils::head(xy(second),1)),anchor))>tolerance)
      stop("Seam pieces do not meet at their common route vertex.")
    aa<-xy(first);bb<-xy(second);aa[nrow(aa),]<-xy(anchor);bb[1,]<-xy(anchor)
    sf::st_sf(geometry=join(sf::st_sfc(sf::st_linestring(aa),crs=crs),sf::st_sfc(sf::st_linestring(bb),crs=crs)))
  })
  combined<-line(pieces[[1]])
  if(n>1L)for(i in 2:n)combined<-join(combined,line(pieces[[i]]))
  if(!sf::st_is_simple(combined))stop("Assembled Stream reference crosses itself.")
  # A polygon ownership cap need not be the physical tributary junction. Keep
  # the canonical downstream context for the all-incident junction operation;
  # it is removed/reassigned there, never counted as owned Stream length here.
  context<-combined
  first<-line(references[[1]])
  fraction<-.fg_flowline_fraction(first,point(utils::head(xy(combined),1)))$fraction
  if(fraction>0) {
    lower<-lwgeom::st_linesubstring(first,0,fraction)
    coords<-xy(lower);anchor<-utils::head(xy(combined),1)
    tolerance<-as.numeric(units::set_units(units::set_units(1e-6,"m"),crs$ud_unit,mode="standard"))
    if(as.numeric(sf::st_distance(point(utils::tail(coords,1)),point(anchor)))>tolerance)
      stop("Downstream processing context lacks an exact owned-reference attachment.")
    coords[nrow(coords),]<-anchor
    context<-join(sf::st_sfc(sf::st_linestring(coords),crs=crs),combined)
  }
  if(!sf::st_is_simple(context))stop("Downstream reference context crosses the owned Stream route.")
  list(reaches=pieces,reference=sf::st_sf(geometry=combined),seams=seams,
    canonical_interior_joins=canonical_interiors,
    downstream_context_reference=sf::st_sf(geometry=context))
}
