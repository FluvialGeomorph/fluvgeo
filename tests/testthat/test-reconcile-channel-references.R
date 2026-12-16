seam_fixture <- function(crs=26915,scale=1) {
  line <- function(x) sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(x*scale),crs=crs))
  box <- function(xmin,xmax,ymin,ymax) sf::st_sf(geometry=sf::st_as_sfc(sf::st_bbox(
    c(xmin=xmin*scale,ymin=ymin*scale,xmax=xmax*scale,ymax=ymax*scale),crs=sf::st_crs(crs))))
  list(downstream=line(rbind(c(0,0),c(52,0))),upstream=line(rbind(c(48,1),c(100,1))),
    downstream_channel=box(-5,60,-5,5),upstream_channel=box(40,105,-4,6),
    boundary=sf::st_sf(geometry=sf::st_sfc(sf::st_point(c(50,0)*scale),crs=crs)))
}

test_that("Reach-specific channels produce a contained shared transition with one cut", {
  f <- seam_fixture();z<-do.call(reconcile_channel_references,f)
  expect_identical(z$diagnostics$status,"REVIEW_CANDIDATE")
  expect_identical(z$diagnostics$computational_support,"UNQUALIFIED")
  expect_true(sf::st_covered_by(z$transition,z$overlap,sparse=FALSE)[1,1])
  a<-sf::st_coordinates(z$reconciled[1,])[,1:2];b<-sf::st_coordinates(z$reconciled[2,])[,1:2]
  expect_identical(unname(tail(a,1)),unname(head(b,1)))
  expect_equal(z$reconciled$from_distance_m[2],z$reconciled$to_distance_m[1])
  expect_equal(sum(z$reconciled$length_m),z$diagnostics$original_length_m-
    z$diagnostics$replaced_tail_length_m+z$diagnostics$transition_length_m,tolerance=1e-8)
  expect_equal(as.numeric(sf::st_length(sf::st_union(z$reconciled))),sum(z$reconciled$length_m),tolerance=1e-8)
  expect_equal(unname(a[1,]),c(0,0))
  expect_equal(unname(tail(b,1)),matrix(c(100,1),nrow=1),ignore_attr=TRUE)
  expect_identical(sf::st_as_binary(sf::st_geometry(z$original)),
    sf::st_as_binary(c(sf::st_geometry(f$downstream),sf::st_geometry(f$upstream))))
  expect_true(sf::st_covered_by(z$reconciled[1,],f$downstream_channel,sparse=FALSE)[1,1])
  expect_true(sf::st_covered_by(z$reconciled[2,],f$upstream_channel,sparse=FALSE)[1,1])
})

test_that("local attachment ties require one unique complete shortest transition", {
  skeleton<-function(equal=FALSE) {
    a<-sf::st_linestring(rbind(c(40,1),c(60,1)))
    b<-sf::st_linestring(if(equal)rbind(c(41,0),c(41,1),c(60,1)) else rbind(c(41,0),c(60,1)))
    sf::st_sfc(a,b,crs=26915)
  }
  equal<-FALSE
  with_mocked_bindings({
    z<-do.call(reconcile_channel_references,seam_fixture())
    expect_equal(z$diagnostics$attachment_combinations,2)
    expect_gt(z$diagnostics$attachment_path_margin_m,0)
    expect_true(sf::st_covered_by(z$transition,z$overlap,sparse=FALSE)[1,1])
    equal<-TRUE
    expect_error(do.call(reconcile_channel_references,seam_fixture()),"competing complete shortest")
    flagged<-do.call(reconcile_channel_references,c(seam_fixture(),list(review_equal_cost=TRUE)))
    again<-do.call(reconcile_channel_references,c(seam_fixture(),list(review_equal_cost=TRUE)))
    expect_true(flagged$diagnostics$equal_cost_review_required)
    expect_equal(nrow(flagged$attachment_alternatives),2)
    expect_equal(sum(flagged$attachment_alternatives$selected),1)
    expect_identical(sf::st_as_binary(sf::st_geometry(flagged$transition)),sf::st_as_binary(sf::st_geometry(again$transition)))
  },cnt_skeleton=function(...)skeleton(equal),.package="centerline")
})

test_that("reconciliation uses physical metres in projected-foot CRSs", {
  scale<-as.numeric(units::set_units(units::set_units(1,"m"),"US_survey_foot"))
  a<-do.call(reconcile_channel_references,seam_fixture())
  b<-do.call(reconcile_channel_references,seam_fixture(2277,scale))
  expect_equal(a$diagnostics$original_endpoint_gap_m,b$diagnostics$original_endpoint_gap_m,tolerance=1e-6)
  expect_equal(a$diagnostics$shared_overlap_area_m2,b$diagnostics$shared_overlap_area_m2,tolerance=1e-6)
  expect_equal(a$diagnostics$reconciled_length_m,b$diagnostics$reconciled_length_m,tolerance=.1)
})

test_that("unsupported gaps, wrong direction and missing overlap cannot silently snap", {
  f<-seam_fixture();sf::st_geometry(f$upstream_channel)<-sf::st_geometry(f$upstream_channel)+c(30,0)
  sf::st_crs(f$upstream_channel)<-26915
  expect_error(do.call(reconcile_channel_references,f),"own channel")
  f<-seam_fixture();sf::st_geometry(f$upstream_channel)<-sf::st_buffer(sf::st_geometry(f$upstream),1)
  sf::st_geometry(f$downstream_channel)<-sf::st_buffer(sf::st_geometry(f$downstream),.1)
  sf::st_geometry(f$upstream)<-sf::st_sfc(sf::st_linestring(rbind(c(54,1),c(100,1))),crs=26915)
  expect_error(do.call(reconcile_channel_references,f),"overlap")
  f<-seam_fixture();sf::st_geometry(f$upstream)<-sf::st_reverse(sf::st_geometry(f$upstream))
  expect_error(do.call(reconcile_channel_references,f),"direction and support")
  f<-seam_fixture();sf::st_geometry(f$boundary)<-sf::st_sfc(sf::st_point(c(-50,0)),crs=26915)
  expect_error(do.call(reconcile_channel_references,f),"boundary")
  f<-seam_fixture();suppressWarnings(sf::st_crs(f$upstream)<-4326)
  expect_error(do.call(reconcile_channel_references,f),"projected XY")
})

test_that("fragmented shared evidence and competing corridors are explicit failures", {
  f<-seam_fixture()
  island<-sf::st_as_sfc(sf::st_bbox(c(xmin=10,ymin=20,xmax=20,ymax=30),crs=sf::st_crs(26915)))
  for(name in c("downstream_channel","upstream_channel"))
    sf::st_geometry(f[[name]])<-sf::st_union(c(sf::st_geometry(f[[name]]),island))
  expect_error(do.call(reconcile_channel_references,f),"fragmented overlap")
  f<-seam_fixture()
  hole<-sf::st_as_sfc(sf::st_bbox(c(xmin=45,ymin=2,xmax=47,ymax=3),crs=sf::st_crs(26915)))
  sf::st_geometry(f$downstream_channel)<-sf::st_difference(sf::st_geometry(f$downstream_channel),hole)
  expect_error(do.call(reconcile_channel_references,f),"holes")
})

test_that("already continuous overlap retains its existing path without length churn", {
  f<-seam_fixture();sf::st_geometry(f$upstream)<-sf::st_sfc(
    sf::st_linestring(rbind(c(48,0),c(100,0))),crs=26915)
  z<-do.call(reconcile_channel_references,f)
  expect_identical(z$diagnostics$transition_source,"EXISTING_LINEWORK")
  expect_equal(sum(z$reconciled$length_m),100,tolerance=1e-8)
  expect_equal(z$reconciled$to_distance_m,c(50,100),tolerance=1e-8)
  expect_equal(sf::st_coordinates(z$boundary)[1,1:2],c(X=50,Y=0))
})

test_that("fully shared expanded references partition once without exterior tails", {
  f<-seam_fixture()
  sf::st_geometry(f$upstream)<-sf::st_sfc(sf::st_linestring(rbind(c(48,0),c(100,0))),crs=26915)
  area<-sf::st_as_sfc(sf::st_bbox(c(xmin=-5,ymin=-5,xmax=105,ymax=6),crs=sf::st_crs(26915)))
  sf::st_geometry(f$downstream_channel)<-area
  sf::st_geometry(f$upstream_channel)<-area
  z<-do.call(reconcile_channel_references,f)
  expect_equal(z$reconciled$length_m,c(50,50),tolerance=1e-8)
  expect_identical(z$diagnostics$transition_source,"EXISTING_LINEWORK")
  expect_equal(as.numeric(sf::st_length(sf::st_union(z$reconciled))),100,tolerance=1e-8)
  expect_identical(unname(tail(sf::st_coordinates(z$reconciled[1,])[,1:2],1)),
    unname(head(sf::st_coordinates(z$reconciled[2,])[,1:2],1)))
})

test_that("exact overlay pieces along a shared boundary remain one continuous reference", {
  f<-seam_fixture()
  sf::st_geometry(f$upstream)<-sf::st_sfc(sf::st_linestring(rbind(c(48,0),c(100,0))),crs=26915)
  sf::st_geometry(f$downstream_channel)<-sf::st_sfc(sf::st_polygon(list(rbind(
    c(-5,0),c(40,0),c(50,0),c(60,0),c(60,5),c(-5,5),c(-5,0)))),crs=26915)
  sf::st_geometry(f$upstream_channel)<-sf::st_sfc(sf::st_polygon(list(rbind(
    c(40,0),c(45,0),c(55,0),c(105,0),c(105,6),c(40,6),c(40,0)))),crs=26915)
  z<-do.call(reconcile_channel_references,f)
  expect_equal(z$reconciled$to_distance_m,c(50,100),tolerance=1e-8)
  expect_identical(z$diagnostics$transition_source,"EXISTING_LINEWORK")
})

test_that("expanded context is removed using explicit owned intervals and shared support", {
  f<-seam_fixture()
  line<-function(a,b)sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(a,0),c(b,0))),crs=26915))
  area<-function(a,b)sf::st_sf(geometry=sf::st_as_sfc(sf::st_bbox(
    c(xmin=a,ymin=-5,xmax=b,ymax=5),crs=sf::st_crs(26915))))
  f$downstream<-line(-20,80);f$upstream<-line(-40,120)
  f$downstream_channel<-area(-25,85);f$upstream_channel<-area(-45,125)
  f$owned_flowlines<-list(line(0,50),line(50,100))
  z<-do.call(reconcile_channel_references,f)
  expect_equal(z$reconciled$length_m,c(50,50),tolerance=1e-8)
  expect_equal(as.numeric(sf::st_length(z$original)),c(100,160))
  expect_identical(z$diagnostics$method,"supported-shared-channel-skeleton-v2")
  expect_gt(z$diagnostics$discarded_context_length_m,0)
  expect_equal(z$diagnostics$original_length_m-z$diagnostics$replaced_tail_length_m+
    z$diagnostics$transition_length_m,sum(z$reconciled$length_m),tolerance=1e-8)
  f$owned_flowlines[[2]]<-line(51,100)
  expect_error(do.call(reconcile_channel_references,f),"exact supplied Reach boundary")
  f$owned_flowlines[[2]]<-sf::st_sf(geometry=sf::st_sfc(
    sf::st_linestring(rbind(c(50,0,0),c(100,0,0))),crs=26915))
  expect_error(do.call(reconcile_channel_references,f),"simple owned construction Flowlines")
})
