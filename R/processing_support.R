.fg_support_profile <- function(settings) {
  fields <- c("reference_context_m", "source_margin_m")
  if (!any(fields %in% names(settings))) return(NULL)
  if (!all(fields %in% names(settings))) stop("Incomplete processing support settings.")
  values <- unlist(settings[fields], use.names=FALSE)
  if (!is.numeric(values) || length(values)!=2L || any(!is.finite(values)) || any(values<=0))
    stop("Processing support distances must be positive finite metres.")
  list(schema="PROCESSING_SUPPORT_1", reference_context_m=as.numeric(values[1]),
    source_margin_m=as.numeric(values[2]), qualification="REQUESTED_NOT_QUALIFIED")
}

#' Construct separate Event processing-support polygons
#' @param context Saved Study context GeoPackage.
#' @param group Saved Survey Event acquisition-group GeoPackage.
#' @param profile Optional reference_context_m/source_margin_m list for a
#'   read-only proposal inspection. Does not revise the Event or qualify assets.
#' @return NULL for a legacy Event, otherwise a list with profile and areas.
#'   Areas is an sf table keyed by role, level and id, in the Event CRS.
#' @details Buffers are explicitly saved metre distances, converted to the Event
#'   coordinate unit. Each child is buffered before parent unions are constructed;
#'   no support polygon is intersected with an ownership polygon. Reference and
#'   source support are requested computational domains, not coverage claims.
#' @export
event_processing_support <- function(context, group, profile=NULL) {
  ctx <- read_study_context(context); g <- read_survey_acquisition_group(group)
  profile <- if(is.null(profile)) .fg_support_profile(g$settings) else .fg_support_profile(as.data.frame(profile))
  if (is.null(profile)) return(NULL)
  wkt <- g$settings$wkt
  streams <- ctx$streams[ctx$streams$stream_id %in% g$streams$stream_id,,drop=FALSE]
  reaches <- ctx$reaches
  if (!is.null(reaches)) reaches <- reaches[reaches$stream_id %in% streams$stream_id,,drop=FALSE]
  if (!inherits(streams,"sf") || (!is.null(reaches) && nrow(reaches) && !inherits(reaches,"sf")))
    stop("Save Stream and Reach polygons before preparing processing support.")
  unit_m <- as.numeric(units::set_units(sf::st_crs(wkt)$ud_unit,"m"))
  rows <- list()
  for (role in c("reference", "source")) {
    distance <- profile$reference_context_m + if(role=="source") profile$source_margin_m else 0
    buffer <- function(area) sf::st_union(sf::st_buffer(sf::st_geometry(
      sf::st_transform(area,wkt,partial=FALSE,allow_ballpark=FALSE)),distance/unit_m))
    children <- if(is.null(reaches)) list() else lapply(seq_len(nrow(reaches)),function(i) buffer(reaches[i,]))
    parents <- lapply(seq_len(nrow(streams)),function(i) {
      own <- buffer(streams[i,]); included <- which(reaches$stream_id==streams$stream_id[i])
      sf::st_union(do.call(c,c(list(own),children[included])))
    })
    study <- sf::st_union(do.call(c,c(list(buffer(ctx$study_area)),parents)))
    geometries <- c(list(study),parents,children)
    rows[[role]] <- sf::st_sf(role=role,
      level=c("Study Area",rep("Stream",nrow(streams)),rep("Reach",length(children))),
      id=c(ctx$study_area$study_area_id,streams$stream_id,reaches$reach_id),
      stream_id=c(NA_character_,streams$stream_id,reaches$stream_id),
      geometry=do.call(c,geometries))
  }
  list(profile=profile,areas=do.call(rbind,rows))
}

.fg_write_support_masks <- function(x, directory) {
  support <- event_processing_support(x$paths[["context"]],x$paths[["group"]])
  if (is.null(support)) return(NULL)
  areas <- support$areas
  areas <- areas[areas$level=="Study Area" | areas$stream_id %in% x$stream_id,,drop=FALSE]
  products <- lapply(seq_len(nrow(areas)),function(i) {
    area <- areas[i,]; plan <- .fg_dem_grid_plan(area,x$crs$wkt,x$settings$cell_size)
    file <- sprintf("support-%04d.tif",i); path <- file.path(directory,file)
    .fg_mask_write(area,plan,x$crs$wkt,path)
    count <- .fg_mask_verify(path,plan,x$crs$wkt)
    list(role=area$role,level=area$level,id=area$id,file=file,plan=plan,
      valid_cells=count,bytes=unname(file.info(path)$size),sha256=.fg_dem_hash(path))
  })
  list(schema="PROCESSING_SUPPORT_MASKS_1",profile=support$profile,products=products)
}

.fg_read_support_masks <- function(m,directory,verify) {
  support <- m$processing_support
  if(is.null(support)) return(invisible(NULL))
  if(!identical(support$schema,"PROCESSING_SUPPORT_MASKS_1")) stop("Unsupported processing support schema.")
  .fg_support_profile(as.data.frame(support$profile[c("reference_context_m","source_margin_m")]))
  keys <- character()
  expected <- unlist(lapply(c("reference","source"),function(role)
    vapply(m$products,function(p) paste(role,p$level,p$id),character(1))),use.names=FALSE)
  for(i in seq_along(support$products)) {
    p <- support$products[[i]]
    key <- paste(p$role,p$level,p$id)
    if(!p$role %in% c("reference","source") || !p$level %in% c("Study Area","Stream","Reach") ||
        key %in% keys || !identical(p$file,sprintf("support-%04d.tif",i))) stop("Invalid support product identity.")
    keys <- c(keys,key)
    path <- file.path(directory,p$file); .fg_dem_inside(path,directory)
    r <- terra::rast(path); plan <- lapply(p$plan,unlist)
    if(!terra::compareGeom(r,.fg_mask_template(plan,m$grid$wkt),stopOnError=FALSE) ||
        !identical(terra::datatype(r),"INT1U") || !isTRUE(file.info(path)$size==p$bytes) ||
        (isTRUE(verify) && !identical(.fg_dem_hash(path),p$sha256))) stop("Saved processing support differs from its manifest.")
  }
  if(!setequal(keys,expected)) stop("Saved processing support products are incomplete.")
  invisible(NULL)
}
