test_that("retained-cell inspection separates terrain, output and kernel gaps", {
  r<-terra::rast(nrows=3,ncols=5,xmin=0,xmax=50,ymin=0,ymax=30,crs="EPSG:26915")
  terra::values(r)<-100
  rem<-r;counts<-r;terra::values(counts)<-55^2
  # Three cell centres; each cell must be counted only once despite duplicate lines.
  line<-sf::st_sf(geometry=rep(sf::st_sfc(sf::st_linestring(rbind(c(5,15),c(25,15))),crs=26915),2))
  r[7]<-NA;rem[8]<-NA;counts[6]<-55^2-1
  out<-withr::local_tempdir()
  x<-channel_reference_core_support(line,r,rem,counts,55,out)
  expect_equal(x$coverage$retained_cells,3)
  expect_equal(x$coverage$terrain_cells,2)
  expect_equal(x$coverage$rem_cells,2)
  expect_equal(x$coverage$complete_neighborhood_cells,1)
  expect_equal(x$coverage$incomplete_or_missing_neighborhood_cells,2)
  expect_identical(x$coverage$qualification,"RETAINED_CELL_EVIDENCE_ONLY")
  expect_true(all(file.exists(x$files)))
  shifted<-terra::shift(counts,dx=1)
  expect_error(channel_reference_core_support(line,r,rem,shifted,55,withr::local_tempdir()),"executed REM grid")
  expect_error(channel_reference_core_support(line,r,rem,counts,54,withr::local_tempdir()),"odd focal")
})
