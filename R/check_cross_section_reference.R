#' Validate cross-section reference provenance and local positions
#'
#' @param sections Cross-section lines carrying type, reference family, local
#'   distance in metres and a content-qualified local reference identifier.
#' @param reference One exact projected reference LINESTRING, with the same
#'   identifier and reference family. It is not a governed FGDB frame by itself.
#' @param positions Optional POINT evidence at the declared local reference
#'   distances, keyed by candidate_id. Deleted sections may leave unused points.
#' @return TRUE, invisibly. Inconsistent or missing evidence raises an error.
#' @export
check_cross_section_reference <- function(sections, reference, positions = NULL) {
  fail <- function(message) stop(message,call.=FALSE)
  required <- c("cross_section_type","reference_family","reference_geometry_id",
    "reference_scope","reference_distance_units","distance_m","candidate_id",
    "reference_x","reference_y","reference_position_status")
  if(!inherits(sections,"sf") || !all(required %in% names(sections)))
    fail("Cross-section method and reference metadata are required.")
  for(field in setdiff(required,c("distance_m","reference_x","reference_y")))
    if(!is.character(sections[[field]]) || length(sections[[field]])!=nrow(sections) ||
        anyNA(sections[[field]]) || any(!nzchar(sections[[field]])))
      fail(paste(field,"must contain nonmissing text metadata."))
  if(anyDuplicated(sections$candidate_id))fail("Reference candidates require unique identities.")
  if("layout_method" %in% names(sections) &&
      any(sections$layout_method=="polygon-centerline-v12" & sections$cross_section_type!="RAS_STYLE"))
    fail("Method v12 requires the RAS-style method family.")
  pair <- c(RAS_STYLE="BANKFULL_CENTERLINE",SIMPLE_LEGACY="FLOWLINE")
  if(anyNA(sections$cross_section_type) ||
      any(!sections$cross_section_type %in% names(pair)) ||
      anyNA(sections$reference_family) ||
      any(unname(pair[sections$cross_section_type]) != sections$reference_family))
    fail("Cross-section type and reference family do not agree.")
  if(!inherits(reference,"sf") || nrow(reference)!=1L ||
      is.na(sf::st_crs(reference)) || isTRUE(sf::st_is_longlat(reference)) ||
      sf::st_crs(reference)!=sf::st_crs(sections) ||
      sf::st_geometry_type(reference)!="LINESTRING" ||
      sf::st_is_empty(reference) || !sf::st_is_simple(reference) ||
      !all(c("reference_geometry_id","reference_family") %in% names(reference)))
    fail("Supply the exact single projected reference geometry and identity.")
  if(!is.character(reference$reference_geometry_id) || anyNA(reference$reference_geometry_id) ||
      !nzchar(reference$reference_geometry_id) ||
      anyNA(sections$reference_geometry_id) ||
      any(sections$reference_geometry_id!=reference$reference_geometry_id) ||
      anyNA(reference$reference_family) ||
      any(sections$reference_family!=reference$reference_family))
    fail("Reference geometry identity/family does not match the sections.")
  if(anyNA(sections$reference_scope) || any(sections$reference_scope!="REACH_LOCAL") ||
      anyNA(sections$reference_distance_units) || any(sections$reference_distance_units!="m"))
    fail("Declare Reach-local metre stationing; calibrated frames require their own binding.")
  length_m <- as.numeric(units::set_units(sf::st_length(reference),"m"))
  if(!is.double(sections$distance_m) || any(!is.finite(sections$distance_m)) ||
      any(sections$distance_m<0 | sections$distance_m>length_m))
    fail("Local reference distances must be finite metres within the reference.")
  expected <- sf::st_cast(sf::st_line_sample(sf::st_geometry(reference),
    sample=sections$distance_m/length_m),"POINT")
  anchor_xy <- cbind(sections$reference_x,sections$reference_y)
  if(!is.double(sections$reference_x) || !is.double(sections$reference_y) ||
      any(!is.finite(anchor_xy)) ||
      any(abs(anchor_xy-sf::st_coordinates(expected)[,1:2,drop=FALSE])>1e-7))
    fail("Reference anchor coordinates disagree with declared chainage.")
  if(anyNA(sections$reference_position_status) ||
      any(!sections$reference_position_status %in% c("LAYOUT_ANCHOR","REVIEW_REQUIRED")))
    fail("Declare whether edited channel geometry still crosses its reference anchor.")
  if(all(c("left_bank_vertex","right_bank_vertex") %in% names(sections))) {
    lines <- sf::st_sfc(lapply(seq_len(nrow(sections)),function(i) {
      xy <- sf::st_coordinates(sections[i,])[,1:2,drop=FALSE]
      sf::st_linestring(xy[sections$left_bank_vertex[i]:sections$right_bank_vertex[i],,drop=FALSE])
    }),crs=sf::st_crs(sections))
    gap <- as.numeric(units::set_units(sf::st_distance(lines,expected,by_element=TRUE),"m"))
    status <- ifelse(gap<=.001,"LAYOUT_ANCHOR","REVIEW_REQUIRED")
    if(any(sections$reference_position_status!=status))
      fail("Reference position status disagrees with current channel geometry.")
  }
  if(!is.null(positions)) {
    if(!inherits(positions,"sf") || sf::st_crs(positions)!=sf::st_crs(reference) ||
        any(sf::st_geometry_type(positions)!="POINT") ||
        !all(c("candidate_id","reference_geometry_id","distance_m") %in% names(positions)) ||
        anyNA(positions$candidate_id) || anyDuplicated(positions$candidate_id))
      fail("Supply uniquely keyed reference position POINT evidence.")
    index <- match(sections$candidate_id,positions$candidate_id)
    if(anyNA(index))fail("Reference positions must include every current candidate identity.")
    p <- positions[index,,drop=FALSE]
    if(anyNA(p$reference_geometry_id) ||
        any(p$reference_geometry_id!=sections$reference_geometry_id) ||
        any(!is.finite(p$distance_m)) || any(abs(p$distance_m-sections$distance_m)>1e-8))
      fail("Reference position identities and distances must match sections.")
    error <- as.numeric(units::set_units(sf::st_distance(sf::st_geometry(p),expected,by_element=TRUE),"m"))
    if(any(!is.finite(error)) || any(error>1e-6))
      fail("Reference position geometry disagrees with declared chainage.")
  }
  invisible(TRUE)
}
