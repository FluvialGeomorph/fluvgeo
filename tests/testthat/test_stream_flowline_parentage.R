test_that("parentage precedes physical junction and common Flowline stationing", {
  line<-function(id,coords)sf::st_sf(reach_id=id,ReachName=id,reach_order=1L,
    geometry=sf::st_sfc(sf::st_linestring(matrix(coords,ncol=2,byrow=TRUE)),crs=26915))
  parent<-line("p",c(0,0,1000,0));child<-line("c",c(500,70,500,300))
  corridors<-rbind(sf::st_buffer(parent,100),sf::st_buffer(child,30))
  corridors$stream_id<-c("p","c");corridors$stream_name<-c("Parent","Child")
  x<-stream_flowline_parentage(list(p=parent,c=child),corridors)
  expect_identical(x$downstream_stream_id,c(NA_character_,"p"))
  expect_identical(x$is_study_outlet,c(TRUE,FALSE))
  expect_false(any(grepl("measure|offset|distance",names(x))))
  dem<-terra::rast(nrows=400,ncols=1100,xmin=-50,xmax=1050,ymin=-50,ymax=350,crs="EPSG:26915")
  terra::values(dem)<-100
  expect_error(study_area_flowline_points(list(p=parent,c=child),list(p=dem,c=dem),corridors),"too far")
})
