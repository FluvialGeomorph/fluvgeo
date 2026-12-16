test_that("coverage counts missing source cells beyond existing terrain and records terminal context", {
  root<-withr::local_tempdir()
  r<-terra::rast(ncols=100,nrows=40,xmin=0,xmax=100,ymin=-20,ymax=20,crs="EPSG:26915")
  terra::values(r)<-100
  route<-sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(10,0),c(90,0))),crs=26915))
  context<-sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(0,0),c(100,0))),crs=26915))
  area<-sf::st_buffer(route,15)
  x<-channel_reference_support(route,area,area,r,root,15,context)
  expect_true(all(x$coverage$missing_cells>0))
  expect_equal(x$terminals$available_route_context_m,c(10,10))
  expect_true(all(x$terminals$route_context_status=="SHORT_ROUTE_CONTEXT"))
  expect_match(x$qualification,"COVERAGE_EVIDENCE_ONLY")
})
