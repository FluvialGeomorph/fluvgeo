reference_support_fixture <- function() {
  r <- terra::rast(nrows=80,ncols=220,xmin=-10,xmax=210,ymin=-40,ymax=40,crs="EPSG:26915")
  xy <- terra::xyFromCell(r,seq_len(terra::ncell(r)))
  terra::values(r) <- ifelse((xy[,1]>=0 & xy[,1]<=120 & abs(xy[,2])<5) |
    (xy[,1]>=150 & xy[,1]<=200 & xy[,2]>20 & xy[,2]<30),100,110)
  line <- function(x)sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(x),crs=26915))
  list(rem=r,flowline=line(rbind(c(0,0),c(140,0),c(160,25),c(200,25))),
    owned_flowline=line(rbind(c(20,0),c(100,0))),channel_elevation=103)
}

test_that("a unique entire owned core selects its component and retains processing fringe", {
  f <- reference_support_fixture()
  z <- do.call(channel_reference_candidate,f)
  expect_setequal(z$components$disposition,c("OWNED_CORE","PROCESSING_FRINGE"))
  expect_equal(z$diagnostics$fringe_components,1)
  expect_identical(z$diagnostics$status,"REVIEW_CANDIDATE")
  expect_identical(z$diagnostics$computational_support,"UNQUALIFIED")
  expect_true(sf::st_covered_by(f$owned_flowline,z$channel,sparse=FALSE)[1,1])
  expect_true(all(sf::st_is_simple(z$reference)))
  expect_match(z$reference$reference_geometry_id,"^local-[0-9a-f]{64}$")
  expect_identical(sf::st_as_binary(sf::st_geometry(z$owned_flowline)),
    sf::st_as_binary(sf::st_geometry(f$owned_flowline)))
  expect_false(any(c("km_to_mouth","from_measure","to_measure") %in% names(z$reference)))
})

test_that("core gaps, reversed direction and different routes fail rather than selecting largest", {
  f <- reference_support_fixture()
  sf::st_geometry(f$owned_flowline) <- sf::st_sfc(sf::st_linestring(rbind(c(20,0),c(140,0))),crs=26915)
  expect_error(do.call(channel_reference_candidate,f),"complete owned Reach")
  issue<-tryCatch(do.call(channel_reference_candidate,f),channel_reference_component_error=identity)
  expect_s3_class(issue,"channel_reference_component_error")
  expect_s3_class(issue$source_channel,"sf")
  expect_gt(as.numeric(sf::st_length(issue$uncovered_flowline)),0)
  expect_identical(sf::st_as_binary(sf::st_geometry(issue$owned_flowline)),
    sf::st_as_binary(sf::st_geometry(f$owned_flowline)))
  f <- reference_support_fixture()
  xy <- terra::xyFromCell(f$rem,seq_len(terra::ncell(f$rem)))
  f$rem[xy[,1]>50 & xy[,1]<55] <- NA
  expect_error(do.call(channel_reference_candidate,f),"complete owned Reach")
  f <- reference_support_fixture()
  sf::st_geometry(f$owned_flowline) <- sf::st_reverse(sf::st_geometry(f$owned_flowline))
  expect_error(do.call(channel_reference_candidate,f),"same upstream direction")
  f <- reference_support_fixture()
  sf::st_geometry(f$owned_flowline) <- sf::st_sfc(sf::st_linestring(rbind(c(20,1),c(100,1))),crs=26915)
  expect_error(do.call(channel_reference_candidate,f),"context route")
  f <- reference_support_fixture();f$channel_elevation<-NA_real_
  expect_error(do.call(channel_reference_candidate,f),"finite channel")
})

test_that("zero smoothing records an unsmoothed reference rather than a cartographic recipe", {
  f<-reference_support_fixture();f$smoothing_refinements<-0L
  z<-do.call(channel_reference_candidate,f)
  expect_identical(z$diagnostics$postprocessing,"RAW_VORONOI_UNQUALIFIED_FOR_FRAME")
  expect_identical(sf::st_as_binary(sf::st_geometry(z$reference)),
    sf::st_as_binary(sf::st_geometry(z$raw_reference)))
})

test_that("a continuous channel can span a Reach when its smoothed guide shortcuts a bend", {
  r<-terra::rast(nrows=130,ncols=130,xmin=-10,xmax=120,ymin=-10,ymax=120,crs="EPSG:26915")
  xy<-terra::xyFromCell(r,seq_len(terra::ncell(r)))
  terra::values(r)<-ifelse((xy[,1]>=0 & xy[,1]<=110 & abs(xy[,2])<10) |
    (xy[,1]>90 & xy[,1]<110 & xy[,2]>=0 & xy[,2]<=100),100,110)
  line<-function(x)sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(x),crs=26915))
  route<-line(rbind(c(0,0),c(60,0),c(100,40),c(100,100)))
  owned<-line(rbind(c(20,0),c(60,0),c(100,40),c(100,80)))
  z<-channel_reference_candidate(r,route,owned,103)
  expect_gt(z$diagnostics$guide_outside_channel_m,0)
  expect_identical(z$diagnostics$component_selection,"OWNED_ENDPOINTS_AND_COMPLETE_REFERENCE_SPAN")
  expect_false(sf::st_covered_by(owned,z$source_channel,sparse=FALSE)[1,1])
  expect_true(all(sf::st_covered_by(z$construction_endpoints,z$source_channel,sparse=FALSE)))
  expect_true(sf::st_is_simple(z$reference))
  expect_identical(z$diagnostics$computational_support,"UNQUALIFIED")
})
