test_that("RAS layout samples the prepared channel centerline, retaining old caller behavior", {
  line <- sf::st_sf(ReachName="R1",geometry=sf::st_sfc(sf::st_linestring(
    rbind(c(0,0),c(40,3),c(80,-3),c(120,3),c(160,-3),c(200,0))),crs=26915))
  channel <- sf::st_sf(geometry=sf::st_sfc(sf::st_polygon(list(rbind(
    c(0,-5),c(200,-5),c(200,5),c(0,5),c(0,-5)))),crs=26915))
  floodplain <- sf::st_sf(geometry=sf::st_buffer(sf::st_geometry(channel),20))
  artifacts <- cross_section_regions(line,channel,floodplain)
  legacy <- cross_section_layout(line,channel,floodplain,region_artifacts=artifacts)
  ras <- cross_section_layout(line,channel,floodplain,region_artifacts=artifacts,
    station_reference="channel_centerline")
  expect_identical(legacy$parameters$method,"polygon-centerline-v11")
  expect_null(legacy$station_reference)
  expect_identical(ras$parameters$method,"polygon-centerline-v12")
  expect_true(all(ras$sections$cross_section_type=="RAS_STYLE"))
  expect_true(all(ras$sections$reference_family=="BANKFULL_CENTERLINE"))
  expect_true(all(ras$sections$reference_scope=="REACH_LOCAL"))
  expect_true(check_cross_section_reference(ras$sections,ras$station_reference,ras$reference_positions))
  wider <- sf::st_sf(geometry=sf::st_buffer(sf::st_geometry(channel),30))
  other_layout <- cross_section_layout(line,channel,wider,spacing_m=40,
    station_reference="channel_centerline")
  expect_identical(sf::st_as_binary(sf::st_geometry(ras$station_reference)),
    sf::st_as_binary(sf::st_geometry(other_layout$station_reference)))
  expect_identical(ras$parameters$reference_geometry_id,other_layout$parameters$reference_geometry_id)
  expect_equal(diff(ras$sections$distance_m),rep(20,nrow(ras$sections)-1L))
  expect_equal(ras$sections$distance_m[1],10)
  expected <- sf::st_cast(sf::st_line_sample(sf::st_geometry(ras$station_reference),
    sample=ras$sections$distance_m/as.numeric(sf::st_length(ras$station_reference))),"POINT")
  expect_equal(sf::st_coordinates(expected),sf::st_coordinates(ras$reference_positions),ignore_attr=TRUE)
  flow_points <- sf::st_cast(sf::st_line_sample(sf::st_geometry(line),
    sample=ras$sections$distance_m/as.numeric(sf::st_length(line))),"POINT")
  expect_gt(max(as.numeric(sf::st_distance(expected,flow_points,by_element=TRUE))),1)
  bad <- ras$sections;bad$reference_family <- "FLOWLINE"
  expect_error(check_cross_section_reference(bad,ras$station_reference),"type and reference family")
  bad <- ras$sections;bad$reference_geometry_id <- "another-edition"
  expect_error(check_cross_section_reference(bad,ras$station_reference),"identity/family")
  bad <- ras$sections;bad$distance_m <- bad$distance_m*1000
  expect_error(check_cross_section_reference(bad,ras$station_reference),"finite metres")
  bad <- ras$reference_positions
  sf::st_geometry(bad)[[1]] <- sf::st_point(c(70,0))
  expect_error(check_cross_section_reference(ras$sections,ras$station_reference,bad),"geometry disagrees")
  edited <- ras$sections
  xy <- sf::st_coordinates(edited[1,])[,1:2]
  xy[edited$left_bank_vertex[1]:edited$right_bank_vertex[1],1] <-
    xy[edited$left_bank_vertex[1]:edited$right_bank_vertex[1],1]+1
  sf::st_geometry(edited)[[1]] <- sf::st_linestring(xy)
  edited$edited[1] <- TRUE
  edited <- cross_section_layout_review(edited,floodplain)
  expect_identical(edited$reference_position_status[1],"REVIEW_REQUIRED")
  expect_identical(edited$distance_m,ras$sections$distance_m)
  expect_true(check_cross_section_reference(edited,ras$station_reference,ras$reference_positions))
  bad <- artifacts;bad$diagnostics$route_fragment_fallback[bad$diagnostics$region=="channel"] <- TRUE
  expect_error(cross_section_layout(line,channel,floodplain,region_artifacts=bad,
    station_reference="channel_centerline"),"partial skeleton route")
  bad <- artifacts;bad$centerlines <- bad$centerlines[bad$centerlines$region!="channel",]
  expect_error(cross_section_layout(line,channel,floodplain,region_artifacts=bad,
    station_reference="channel_centerline"),"one connected")
  bad <- artifacts
  bad$regions <- rbind(bad$regions,bad$regions[bad$regions$region=="channel",])
  expect_error(cross_section_layout(line,channel,floodplain,region_artifacts=bad,
    station_reference="channel_centerline"),"one connected")
})

test_that("reference positions use physical metres in a projected foot CRS", {
  line <- sf::st_sf(ReachName="R1",geometry=sf::st_sfc(sf::st_linestring(
    rbind(c(3000000,10000000),c(3000600,10000000))),crs=2277))
  channel <- sf::st_sf(geometry=sf::st_buffer(sf::st_geometry(line),15,endCapStyle="FLAT"))
  floodplain <- sf::st_sf(geometry=sf::st_buffer(sf::st_geometry(line),60,endCapStyle="FLAT"))
  z <- cross_section_layout(line,channel,floodplain,station_reference="channel_centerline")
  expect_true(check_cross_section_reference(z$sections,z$station_reference,z$reference_positions))
  expect_equal(diff(z$sections$distance_m),rep(20,nrow(z$sections)-1L))
  measures <- as.numeric(sf::st_line_project(sf::st_geometry(z$station_reference),
    sf::st_geometry(z$reference_positions)))
  metres_per_unit <- as.numeric(units::set_units(sf::st_length(z$station_reference),"m")) /
    as.numeric(sf::st_length(z$station_reference))
  expect_equal(diff(measures)*metres_per_unit,rep(20,length(measures)-1L),tolerance=1e-5)
})
