#' Inspect terrain and REM support on a retained reference
#' @param reference Projected XY reference lines or channel polygons. Cells touched
#'   by their union are counted once, separately from processing-fringe coverage.
#' @param dem,rem,neighborhood Aligned single-band SpatRasters in the reference CRS.
#'   neighborhood contains finite-IDW-cell counts from the executed focal recipe.
#' @param focal_cells Recorded positive odd square focal-window width.
#' @param directory Existing empty directory for file-backed cell evidence.
#' @return Cell counts and file paths. These describe the retained geometry's
#'   terrain, REM and complete-neighborhood support; they do not accept a frame,
#'   establish universal coverage thresholds or qualify reference postprocessing.
#' @export
channel_reference_core_support <- function(reference,dem,rem,neighborhood,focal_cells,directory) {
  crs<-sf::st_crs(reference)
  rasters<-list(dem,rem,neighborhood)
  if(!inherits(reference,"sf") || !nrow(reference) || is.na(crs) || sf::st_is_longlat(reference) ||
      any(sf::st_is_empty(reference)) || any(!sf::st_is_valid(reference)) ||
      any(!sf::st_geometry_type(reference)%in%c("LINESTRING","MULTILINESTRING","POLYGON","MULTIPOLYGON")) ||
      !all(vapply(rasters,function(r)inherits(r,"SpatRaster") && terra::nlyr(r)==1L &&
        isTRUE(sf::st_crs(r)==crs),logical(1))))
    stop("Supply retained projected reference geometry and matching terrain/REM/neighborhood rasters.")
  if(!all(vapply(rasters[-2],function(r)terra::compareGeom(r,rem,crs=FALSE,ext=FALSE,
      rowcol=FALSE,res=TRUE,stopOnError=FALSE) &&
      isTRUE(all.equal(terra::origin(r),terra::origin(rem))),logical(1))))
    stop("Core support rasters must use the executed REM grid.")
  if(length(focal_cells)!=1L || !is.finite(focal_cells) || focal_cells<1 || focal_cells%%2!=1)
    stop("Use the executed positive odd focal cell count.")
  if(!dir.exists(directory) || length(list.files(directory,all.files=TRUE,no..=TRUE)))
    stop("Use an empty core-support output directory.")
  # Pad the read window by one cell, including for axis-aligned test lines.
  # Only touched cells of the original geometry enter the denominator.
  area<-sf::st_buffer(sf::st_union(sf::st_geometry(reference)),max(terra::res(rem)))
  grid<-terra::crop(rem,terra::vect(area),snap="out",extend=TRUE)
  mask<-terra::rasterize(terra::vect(reference),grid,field=1,background=NA,touches=TRUE,
    filename=file.path(directory,"retained-cells.tif"))
  aligned<-lapply(rasters,function(r)terra::mask(terra::extend(terra::crop(r,grid,
    snap="near",extend=TRUE),grid),mask))
  terrain<-is.finite(aligned[[1]])
  output<-is.finite(aligned[[2]])
  complete<-aligned[[3]]==focal_cells^2 & output
  evidence<-terra::writeRaster(c(terrain,output,complete),file.path(directory,"coverage.tif"))
  count<-function(x)as.numeric(terra::global(x,"sum",na.rm=TRUE)[1,1])
  requested<-count(mask);valid_terrain<-count(evidence[[1]]);valid_rem<-count(evidence[[2]])
  complete_cells<-count(evidence[[3]])
  list(coverage=data.frame(retained_cells=requested,terrain_cells=valid_terrain,
    missing_terrain_cells=requested-valid_terrain,rem_cells=valid_rem,
    missing_rem_cells=requested-valid_rem,complete_neighborhood_cells=complete_cells,
    incomplete_or_missing_neighborhood_cells=requested-complete_cells,
    focal_cells=as.integer(focal_cells),qualification="RETAINED_CELL_EVIDENCE_ONLY"),
    files=c(retained_cells=terra::sources(mask)[1],coverage=terra::sources(evidence)[1]))
}
