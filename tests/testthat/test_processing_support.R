test_that("support buffers cross ownership caps and keep legacy masks intact", {
  root <- withr::local_tempdir(); args <- preflight_fixture(root); args$sources <- NULL
  args$directory <- file.path(root,"legacy")
  legacy <- do.call(write_event_masks,args)
  # Add explicitly selected support settings to a new Event snapshot.
  group <- read_survey_acquisition_group(args$group)
  group$settings$reference_context_m <- 4
  group$settings$source_margin_m <- 2
  next_group <- file.path(root,"supported.gpkg")
  for(layer in names(group)) sf::st_write(group[[layer]],next_group,layer,quiet=TRUE)
  args$group <- next_group; args$directory <- file.path(root,"supported")
  m <- do.call(write_event_masks,args)
  expect_identical(lapply(m$products,`[[`,"sha256"),lapply(legacy$products,`[[`,"sha256"))
  expect_false(identical(m$recipe_key,legacy$recipe_key))
  expect_length(m$processing_support$products,6)
  reopened <- read_event_masks(args$directory)
  expect_identical(reopened$processing_support$profile$schema,"PROCESSING_SUPPORT_1")
  support <- event_processing_support(args$context,args$group)
  area <- support$areas
  reach <- area[area$level=="Reach" & area$role=="reference",]
  owned <- read_study_context(args$context)$reaches
  expect_gt(as.numeric(sf::st_area(reach)),as.numeric(sf::st_area(owned)))
  expect_true(all(lengths(sf::st_covered_by(owned,reach))==1L))
  p <- Filter(function(x)x$level=="Stream" && x$role=="source",m$processing_support$products)[[1]]
  expect_gt(p$valid_cells,m$products[[2]]$valid_cells)
  expect_error(.fg_support_profile(data.frame(reference_context_m=3)),"Incomplete")
  expect_error(.fg_support_profile(data.frame(reference_context_m=0,source_margin_m=2)),"positive")
  path <- file.path(args$directory,p$file)
  r <- terra::rast(path); terra::writeRaster(r*2,paste0(path,".bad.tif"))
  file.copy(paste0(path,".bad.tif"),path,overwrite=TRUE)
  expect_error(read_event_masks(args$directory),"differs")
})

test_that("supported REM uses the full smoothing halo before trimming", {
  root <- withr::local_tempdir()
  dem <- terra::rast(nrows=120,ncols=120,xmin=0,xmax=120,ymin=0,ymax=120,crs="EPSG:26915")
  terra::values(dem) <- 110
  mask <- terra::crop(dem,terra::ext(40,80,40,80));terra::values(mask) <- 1
  path <- file.path(root,"mask.tif");terra::writeRaster(mask,path,datatype="INT1U",NAflag=255)
  xy <- expand.grid(POINT_X=seq(0,120,10),POINT_Y=seq(0,120,10));xy$Z <- xy$POINT_Y/10+90
  pts <- sf::st_as_sf(xy,coords=c("POINT_X","POINT_Y"),crs=26915,remove=FALSE)
  out <- file.path(root,"out");dir.create(out)
  result <- detrend_supported(dem,pts,path,out,idw_radius=25,focal_cells=11)
  full <- terra::interpIDW(dem,as.matrix(xy),radius=25)
  expected <- terra::crop(terra::focal(full,11,fun="mean",na.rm=TRUE),mask)
  expect_equal(as.vector(terra::values(terra::rast(result$trend))),as.vector(terra::values(expected)),tolerance=1e-5)
  expect_equal(result$support$halo_cells,5)
  expect_equal(result$support$missing_output_cells,0)
  expect_equal(result$support$complete_neighborhood_cells,1600)
  expect_true(terra::compareGeom(terra::rast(result$rem),mask))
  expect_error(detrend_supported(dem,pts,path,out),"empty")
  compound <- paste0('COMPOUNDCRS["Terrain with feet",',sf::st_crs(26915)$wkt,',',sf::st_crs(8228)$wkt,']')
  terra::crs(dem) <- compound;terra::units(dem)<-"ft"
  dem_path <- file.path(root,"compound.tif");terra::writeRaster(dem,dem_path)
  out2 <- file.path(root,"compound-rem");dir.create(out2)
  result2 <- detrend_supported(terra::rast(dem_path),pts,path,out2,idw_radius=25,focal_cells=11)
  expect_true(sf::st_crs(terra::rast(result2$rem))==sf::st_crs(compound))
  expect_equal(terra::units(terra::rast(result2$rem)),"ft")
})

test_that("context Flowlines trim to ownership without reversing or counting tails", {
  route <- sf::st_sf(label="context",length_m=10,geometry=sf::st_sfc(sf::st_linestring(
    matrix(c(10,0,0,0),ncol=2,byrow=TRUE)),crs=26915))
  domain <- sf::st_sf(geometry=sf::st_as_sfc(sf::st_bbox(c(xmin=2,ymin=-1,xmax=8,ymax=1),crs=26915)))
  out <- trim_flowline_support(route,domain)
  expect_equal(unname(sf::st_coordinates(out)[,1]),c(8,2))
  expect_equal(as.numeric(sf::st_length(out)),6)
  expect_equal(as.numeric(sf::st_length(route)),10)
  expect_identical(out$label,"context")
  expect_equal(out$length_m,6)
  fringe<-sf::st_sf(geometry=sf::st_union(sf::st_geometry(domain),
    sf::st_geometry(sf::st_sf(geometry=sf::st_as_sfc(sf::st_bbox(c(xmin=9,ymin=-1,xmax=11,ymax=1),crs=26915))))))
  required<-sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(7,0),c(3,0))),crs=26915))
  expect_error(trim_flowline_support(route,fringe),"one connected owned")
  selected<-trim_flowline_support(route,fringe,required_interval=required)
  expect_equal(sf::st_as_binary(sf::st_geometry(selected)),sf::st_as_binary(sf::st_geometry(out)))
  expect_equal(selected$length_m,6)
  expect_error(trim_flowline_support(route,fringe,required_interval=route),"No unique clipped context")
  route$from_measure <- 0
  expect_error(trim_flowline_support(route,domain),"before assigning owned measures")
})

test_that("supported Hydro rejects incomplete cutline dependencies", {
  root <- withr::local_tempdir()
  r <- terra::rast(ncols=10,nrows=10,xmin=0,xmax=10,ymin=0,ymax=10,crs="EPSG:26915")
  terra::values(r) <- 1:100; source <- file.path(root,"dem.tif");terra::writeRaster(r,source)
  lines <- sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(matrix(c(-1,5,5,5),ncol=2,byrow=TRUE)),crs=26915))
  expect_error(burn_hydro_cutlines(source,lines,file.path(root,"hydro.tif"),require_complete=TRUE),"Complete Hydro cutline support")
  expect_false(file.exists(file.path(root,"hydro.tif")))
})

test_that("outlet search reports metre distances on foot grids without a service query", {
  root <- withr::local_tempdir()
  r <- terra::rast(ncols=20,nrows=20,xmin=-10,xmax=10,ymin=-10,ymax=10,crs="EPSG:2277")
  terra::values(r)<-seq_len(400);path<-file.path(root,"feet.tif");terra::writeRaster(r,path)
  reference <- sf::st_sf(source_id="100",geometry=sf::st_sfc(sf::st_linestring(
    matrix(c(0,1,0,0),ncol=2,byrow=TRUE)),crs=2277))
  no_continuation <- reference[0,]
  result <- locate_stream_outlet(path,reference,search_radius_m=3.048,crossing_radius_m=.3048,
    downstream_lines=no_continuation,navigation_distance_km=2)
  expected <- sqrt((result$x-result$crossing_x)^2+(result$y-result$crossing_y)^2)*1200/3937
  expect_equal(result$crossing_distance_m,expected)
})
