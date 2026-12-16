#' Inspect whole-route and terminal computational coverage
#' @param route One projected XY construction LINESTRING sf, downstream to upstream.
#' @param reference_area,source_area Requested polygon support domains in its CRS.
#' @param dem File-backed source DEM SpatRaster.
#' @param directory Existing empty directory for file-backed coverage diagnostics.
#' @param reference_context_m Requested route context in physical metres.
#' @param context_route Optional retained full construction route, in the same CRS.
#' @param source_margin_m Recorded additional source margin in metres; zero when
#'   inspecting only a reference domain. Source terminal windows include it.
#' @return Whole-domain and terminal coverage tables and terminal geometries.
#'   Complete terrain coverage alone does not qualify a reference or its REM.
#' @details Uses the exact requested support polygons and native rasterization on
#'   the DEM grid. Terminal windows are the requested domains intersected with
#'   endpoint buffers of the recorded reference context; they are not new ownership.
#'   Requested cells outside the DEM extent are counted as missing. No extrapolation,
#'   source pooling, topology inference or universal support distance is introduced.
#' @export
channel_reference_support <- function(route,reference_area,source_area,dem,directory,
                                      reference_context_m,context_route=route,source_margin_m=0) {
  crs<-sf::st_crs(route)
  normalize_area<-function(area) {
    if(isTRUE(sf::st_crs(area)==crs))return(area)
    source<-terra::sources(dem)[1]
    definition<-if(length(source)==1L && nzchar(source) && file.exists(source)).fg_vertical_observe(source)$projjson else NULL
    if(!identical(definition$type,"CompoundCRS"))return(area)
    horizontal<-Filter(function(x)x$type%in%c("ProjectedCRS","GeographicCRS"),definition$components)
    if(length(horizontal)==1L && isTRUE(sf::st_crs(area)==sf::st_crs(as.character(
        jsonlite::toJSON(horizontal[[1]],auto_unbox=TRUE,digits=NA,null="null"))))) {
      # Logical XY support carries no elevation axis. The verified horizontal
      # plane is identical; this performs no coordinate or datum transformation.
      area<-suppressWarnings(sf::st_set_crs(area,crs))
    }
    area
  }
  reference_area<-normalize_area(reference_area);source_area<-normalize_area(source_area)
  if(!inherits(route,"sf") || nrow(route)!=1L || is.na(crs) || sf::st_is_longlat(route) ||
      !identical(as.character(sf::st_geometry_type(route)),"LINESTRING") || !sf::st_is_simple(route) ||
      !isTRUE(sf::st_crs(dem)==crs) || !isTRUE(sf::st_crs(reference_area)==crs) ||
      !isTRUE(sf::st_crs(source_area)==crs) || !isTRUE(sf::st_crs(context_route)==crs))
    stop("Supply one simple projected route, matching support polygons and DEM.")
  if(length(reference_context_m)!=1L || !is.finite(reference_context_m) || reference_context_m<=0)
    stop("Use the recorded positive reference context in metres.")
  if(length(source_margin_m)!=1L || !is.finite(source_margin_m) || source_margin_m<0)
    stop("Use a non-negative recorded source margin in metres.")
  if(!dir.exists(directory) || length(list.files(directory,all.files=TRUE,no..=TRUE)))stop("Use an empty coverage output directory.")
  unit<-function(m)as.numeric(units::set_units(units::set_units(m,"m"),crs$ud_unit,mode="standard"))
  xy<-sf::st_coordinates(route)[,1:2,drop=FALSE]
  ends<-sf::st_sfc(sf::st_point(xy[1,]),sf::st_point(xy[nrow(xy),]),crs=crs)
  terminal<-sf::st_buffer(ends,unit(reference_context_m))
  # Native crop/extend preserves origin and resolution, including cells beyond
  # the current DEM. Native file-backed operations avoid materializing rasters.
  coverage<-function(area,label) {
    grid<-terra::crop(dem,terra::vect(area),snap="out",extend=TRUE)
    mask<-terra::rasterize(terra::vect(area),grid,field=1,background=NA,
      filename=file.path(directory,paste0(label,"-requested.tif")))
    available<-terra::mask(!is.na(grid),mask,filename=file.path(directory,paste0(label,"-coverage.tif")))
    requested<-terra::global(mask,"sum",na.rm=TRUE)[1,1]
    valid<-terra::global(available,"sum",na.rm=TRUE)[1,1]
    data.frame(domain=label,requested_cells=requested,valid_cells=valid,
      missing_cells=requested-valid,status=if(requested>0 && requested==valid)"TERRAIN_COMPLETE" else "MISSING_TERRAIN")
  }
  rows<-list(coverage(reference_area,"reference"),coverage(source_area,"source"))
  for(i in 1:2)for(role in c("reference","source")) {
    window<-sf::st_buffer(ends[i],unit(reference_context_m+if(role=="source")source_margin_m else 0))
    area<-sf::st_intersection(window,sf::st_union(sf::st_geometry(if(role=="reference")reference_area else source_area)))
    if(!length(area) || all(sf::st_is_empty(area)))stop("A requested terminal domain is empty.")
    rows[[length(rows)+1L]]<-coverage(area,paste(c("downstream","upstream")[i],role,sep="-"))
  }
  if(!sf::st_covered_by(route,sf::st_buffer(context_route,unit(1e-6)),sparse=FALSE)[1,1])
    stop("The retained route does not cover the complete owned route.")
  projected<-lapply(1:2,function(i).fg_flowline_fraction(sf::st_geometry(context_route),ends[i]))
  fractions<-vapply(projected,`[[`,numeric(1),"fraction")
  length_m<-as.numeric(units::set_units(sf::st_length(context_route),"m"))
  margins<-c(fractions[1],1-fractions[2])*length_m
  terminals<-sf::st_sf(end=c("downstream","upstream"),available_route_context_m=margins,
    requested_context_m=reference_context_m,route_context_status=ifelse(margins+1e-6>=reference_context_m,
      "REQUESTED_ROUTE_CONTEXT_PRESENT","SHORT_ROUTE_CONTEXT"),geometry=terminal)
  list(coverage=do.call(rbind,rows),terminals=terminals,
    qualification="COVERAGE_EVIDENCE_ONLY; REM_KERNEL_AND_REFERENCE_TOPOLOGY_NOT_ACCEPTED")
}
