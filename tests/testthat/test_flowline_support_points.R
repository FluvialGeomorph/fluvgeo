test_that("only missing samples outside the finite REM dependency can be excluded", {
  dem<-terra::rast(nrows=10,ncols=50,xmin=0,xmax=50,ymin=0,ymax=10,crs="EPSG:26915")
  terra::values(dem)<-100
  line<-sf::st_sf(ReachName="Context",geometry=sf::st_sfc(sf::st_linestring(rbind(c(.5,5.5),c(49.5,5.5))),crs=26915))
  area<-sf::st_sf(geometry=sf::st_as_sfc(sf::st_bbox(c(xmin=24,ymin=4,xmax=26,ymax=6),crs=sf::st_crs(line))))
  full<-flowline_support_points(line,dem,area,idw_radius=2,focal_cells=3)
  missing<-dem;missing[terra::cellFromXY(dem,matrix(c(.5,5.5),ncol=2))]<-NA
  x<-flowline_support_points(line,missing,area,idw_radius=2,focal_cells=3)
  expect_equal(nrow(x$excluded_points),1)
  expect_equal(x$excluded_points$POINT_X,.5)
  expect_true(all(is.finite(x$points$Z)))
  expect_identical(x$points$POINT_M,full$points$POINT_M[-1])
  expect_equal(x$diagnostics$required_margin_m,2+sqrt(2))
  expect_error(flowline_points(line,missing,1,measure_units="km"),"non-finite DEM")
  inside<-missing;inside[terra::cellFromXY(dem,matrix(c(25.5,5.5),ncol=2))]<-NA
  expect_error(flowline_support_points(line,inside,area,idw_radius=2,focal_cells=3),"inside the executed REM dependency")
  root<-withr::local_tempdir()
  mask<-terra::crop(dem,terra::vect(area));terra::values(mask)<-1
  mask_path<-file.path(root,"reference.tif");terra::writeRaster(mask,mask_path)
  first<-file.path(root,"full");second<-file.path(root,"excluded");dir.create(first);dir.create(second)
  a<-detrend_supported(dem,full$points,mask_path,first,idw_radius=2,focal_cells=3)
  b<-detrend_supported(missing,x$points,mask_path,second,idw_radius=2,focal_cells=3)
  expect_equal(terra::values(terra::rast(a$rem)),terra::values(terra::rast(b$rem)))
  expect_equal(unname(unlist(terra::global(terra::rast(b$rem),range,na.rm=TRUE)[1,])),c(100,100))
})
