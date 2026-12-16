#' Calculate REM with explicit processing support
#' @param dem Single-band file-backed DEM in the same projected CRS and elevation
#'   units as the supplied Flowline points.
#' @param flowline_points sf points with POINT_X, POINT_Y and Z. Supply the complete
#'   relevant Stream route, not points clipped to the output Reach.
#' @param reference_mask Path to an aligned One/NoData output-domain GeoTIFF.
#' @param directory Existing empty output directory.
#' @param idw_radius Positive search radius in DEM coordinate units.
#' @param focal_cells Positive odd square smoothing-window width in cells.
#' @return File paths and support diagnostics. NoData and incomplete neighborhoods
#'   remain explicit; successful computation is not scientific qualification.
#' @details Interpolates on an expanded grid before focal smoothing, then masks
#'   to the requested reference domain. No source DEM values or legacy detrend()
#'   defaults are changed. Native file-backed terra operations handle large grids.
#' @export
detrend_supported <- function(dem,flowline_points,reference_mask,directory,
                              idw_radius=150,focal_cells=55L) {
  mask <- terra::rast(reference_mask)
  mask_crs <- sf::st_crs(mask); dem_crs <- sf::st_crs(dem)
  same_horizontal <- isTRUE(mask_crs==dem_crs)
  if(!same_horizontal) {
    source <- terra::sources(dem)[1]
    if(length(source)==1L && nzchar(source) && file.exists(source)) {
      definition <- .fg_vertical_observe(source)$projjson
      if(identical(definition$type,"CompoundCRS")) {
        components <- Filter(function(z) z$type %in% c("ProjectedCRS","GeographicCRS"),definition$components)
        if(length(components)==1L) same_horizontal <- isTRUE(mask_crs==sf::st_crs(as.character(
          jsonlite::toJSON(components[[1]],auto_unbox=TRUE,digits=NA,null="null"))))
      }
    }
  }
  if(!inherits(dem,"SpatRaster") || terra::nlyr(dem)!=1L || terra::is.lonlat(dem) ||
      !same_horizontal || !terra::compareGeom(dem,mask,crs=FALSE,ext=FALSE,rowcol=FALSE,res=TRUE,stopOnError=FALSE) ||
      !isTRUE(all.equal(terra::origin(dem),terra::origin(mask)))) stop("REM inputs must share a projected aligned grid.")
  if(!inherits(flowline_points,"sf") || !(isTRUE(sf::st_crs(flowline_points)==mask_crs) ||
      isTRUE(sf::st_crs(flowline_points)==dem_crs)) ||
      !all(c("POINT_X","POINT_Y","Z") %in% names(flowline_points)) ||
      !nrow(flowline_points) || any(!is.finite(as.matrix(sf::st_drop_geometry(flowline_points)[,c("POINT_X","POINT_Y","Z")]))))
    stop("Supply complete finite Flowline support points in the DEM CRS.")
  if(length(idw_radius)!=1L || !is.finite(idw_radius) || idw_radius<=0 ||
      length(focal_cells)!=1L || !is.finite(focal_cells) || focal_cells<1 || focal_cells%%2!=1)
    stop("Use a positive IDW radius and positive odd focal cell count.")
  if(!dir.exists(directory) || length(list.files(directory,all.files=TRUE,no..=TRUE))) stop("Use an empty REM output directory.")
  # A logical mask has no elevation axis; use the verified common horizontal
  # plane with the DEM's full metadata for native operations, without a transform.
  terra::crs(mask) <- terra::crs(dem)
  halo <- (focal_cells-1)/2
  ext <- as.vector(terra::ext(mask))+rep(terra::res(mask)*halo,each=2)*c(-1,1,-1,1)
  grid <- terra::rast(nrows=nrow(mask)+2*halo,ncols=ncol(mask)+2*halo,ext=ext,crs=terra::crs(mask))
  raw <- terra::interpIDW(grid,as.matrix(sf::st_drop_geometry(flowline_points)[,c("POINT_X","POINT_Y","Z")]),
    radius=idw_radius,filename=file.path(directory,"idw.tif"))
  trend <- terra::focal(raw,focal_cells,fun="mean",na.rm=TRUE,filename=file.path(directory,"trend-support.tif"))
  trend <- terra::mask(terra::crop(trend,mask),mask,filename=file.path(directory,"trend-window.tif"))
  terra::units(trend) <- terra::units(dem)
  trend <- terra::writeRaster(trend,file.path(directory,"trend.tif"))
  terrain <- terra::extend(terra::crop(dem,mask,snap="near"),mask)
  rem <- terra::mask(terrain-trend+100,mask,filename=file.path(directory,"rem-values.tif"))
  terra::units(rem) <- terra::units(dem)
  rem <- terra::writeRaster(rem,file.path(directory,"rem.tif"))
  count <- terra::focal(!is.na(raw),focal_cells,fun="sum",fillvalue=0,filename=file.path(directory,"neighborhood.tif"))
  count <- terra::mask(terra::crop(count,mask),mask)
  requested <- terra::global(mask,"sum",na.rm=TRUE)[1,1]
  available <- terra::global(!is.na(rem),"sum",na.rm=TRUE)[1,1]
  complete <- terra::global(count==focal_cells^2,"sum",na.rm=TRUE)[1,1]
  list(rem=terra::sources(rem)[1],trend=terra::sources(trend)[1],
    support=list(schema="SUPPORTED_REM_1",halo_cells=halo,idw_radius=idw_radius,
      focal_cells=focal_cells,requested_cells=requested,available_cells=available,
      complete_neighborhood_cells=complete,missing_output_cells=requested-available,
      qualification="COMPUTED_NOT_QUALIFIED"))
}
