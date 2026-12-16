reference_junction_fixture<-function() {
  line<-function(x)sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(matrix(x,ncol=2,byrow=TRUE)),crs=26915))
  parent<-line(c(0,0,1000,0));child<-line(c(200,0,500,0,700,400))
  shared<-sf::st_sf(geometry=sf::st_sfc(sf::st_polygon(list(matrix(c(200,-22,800,-18,802,21,533,23,636,236,599,255,488,26,198,18,200,-22),ncol=2,byrow=TRUE))),crs=26915))
  parent_channel<-sf::st_union(sf::st_buffer(parent,20),shared)
  child_channel<-sf::st_union(shared,sf::st_buffer(line(c(500,0,700,400)),20))
  list(parent=parent,child=child,parent_channel=parent_channel,child_channel=child_channel)
}
test_that("a native junction removes the parent tail and retains one exact shared vertex", {
  f<-reference_junction_fixture()
  x<-reconcile_channel_junction(f$parent,f$child,f$parent_channel,f$child_channel,5)
  expect_equal(x$diagnostics$duplicate_length_m,0,tolerance=1e-6)
  expect_gt(x$diagnostics$removed_tributary_tail_m,200)
  expect_identical(unname(sf::st_coordinates(x$reconciled[2,])[1,1:2]),
    unname(sf::st_coordinates(x$junction)[1,1:2]))
  expect_true(all(sf::st_is_simple(x$reconciled)))
  expect_identical(x$original[1,]$geometry,f$parent$geometry)
})

test_that("disposable tributary context can leave and reenter shared parent evidence", {
  f<-reference_junction_fixture()
  child<-sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(100,-70),c(200,0),
    c(300,-70),c(400,0),c(500,0),c(700,400))),crs=26915))
  channel<-sf::st_sf(geometry=sf::st_union(sf::st_geometry(f$child_channel),sf::st_geometry(sf::st_buffer(child,20))))
  x<-reconcile_channel_junction(f$parent,child,f$parent_channel,channel,5)
  expect_gt(x$diagnostics$discarded_downstream_overlap_parts,0)
  expect_equal(x$diagnostics$duplicate_length_m,0,tolerance=1e-6)
  expect_identical(unname(sf::st_coordinates(x$reconciled[2,])[1,1:2]),
    unname(sf::st_coordinates(x$junction)[1,1:2]))
  expect_identical(sf::st_as_binary(sf::st_geometry(x$original[2,])),sf::st_as_binary(sf::st_geometry(child)))
})
test_that("declared topology derives new measures without inheriting Flowline offsets", {
  f<-reference_junction_fixture()
  connections<-data.frame(stream_id=c("child","parent"),downstream_stream_id=c("parent",NA),
    confluence_measure_km=c(999,0))
  x<-connect_channel_reference_network(list(parent=f$parent,child=f$child),
    list(parent=f$parent_channel,child=f$child_channel),connections,5)
  expect_equal(x$measures$mouth_offset_m[1],0)
  expect_lt(x$measures$mouth_offset_m[2],1000)
  expect_gt(x$measures$mouth_offset_m[2],400)
  expect_equal(x$diagnostics$duplicate_length_m,0,tolerance=1e-6)
  connections$downstream_stream_id<-c("parent","child")
  expect_error(connect_channel_reference_network(list(parent=f$parent,child=f$child),
    list(parent=f$parent_channel,child=f$child_channel),connections,5),"outlet")
})

test_that("three Reach seams retain both incident cuts and count each interval once", {
  line<-function(a,b)sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(a,0),c(b,0))),crs=26915))
  reference<-line(0,300);channel<-sf::st_buffer(reference,10)
  x<-reconcile_channel_reach_sequence(rep(list(reference),3),rep(list(channel),3),
    list(line(0,100),line(100,200),line(200,300)),5)
  expect_length(x$seams,2)
  expect_equal(as.numeric(sf::st_length(x$reference)),300,tolerance=1e-6)
  expect_equal(sum(vapply(x$reaches,function(r)as.numeric(sf::st_length(r)),numeric(1))),300,tolerance=1e-6)
  expect_identical(unname(utils::tail(sf::st_coordinates(x$reaches[[1]]),1)),
    unname(utils::head(sf::st_coordinates(x$reaches[[2]]),1)))
  one<-reconcile_channel_reach_sequence(list(reference),list(channel),list(line(20,280)))
  expect_equal(as.numeric(sf::st_length(one$reference)),260,tolerance=1e-6)
  expect_equal(as.numeric(sf::st_length(one$downstream_context_reference)),280,tolerance=1e-6)
})

test_that("missing and cyclic declared topology cannot be guessed from proximity", {
  f<-reference_junction_fixture();references<-list(parent=f$parent,child=f$child,third=f$child)
  channels<-list(parent=f$parent_channel,child=f$child_channel,third=f$child_channel)
  con<-data.frame(stream_id=names(references),downstream_stream_id=c(NA,"third","child"))
  expect_error(connect_channel_reference_network(references,channels,con),"cycle")
  con$downstream_stream_id<-c(NA,"unknown","parent")
  expect_error(connect_channel_reference_network(references,channels,con),"known")
  expect_error(connect_channel_reference_network(references,channels,con[-1,]),"every Stream")
  expect_error(connect_channel_reference_network(list(parent=f$parent),list(parent=sf::st_buffer(f$child,1)),
    data.frame(stream_id="parent",downstream_stream_id=NA_character_)),"own valid channel")
})

test_that("two distinct tributaries retain both junctions and measures on the final parent", {
  f<-reference_junction_fixture()
  shifted<-function(x) {
    geometry<-sf::st_geometry(x)+c(1500,0)
    sf::st_sf(geometry=sf::st_set_crs(geometry,sf::st_crs(x)))
  }
  root<-sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(rbind(c(0,0),c(3000,0))),crs=26915))
  channel<-sf::st_sf(geometry=sf::st_union(c(sf::st_geometry(sf::st_buffer(root,20)),
    sf::st_geometry(f$parent_channel),sf::st_geometry(shifted(f$parent_channel)))))
  x<-connect_channel_reference_network(list(root=root,a=f$child,b=shifted(f$child)),
    list(root=channel,a=f$child_channel,b=shifted(f$child_channel)),
    data.frame(stream_id=c("b","root","a"),downstream_stream_id=c("root",NA,"root")),5)
  expect_length(x$junctions,2)
  expect_equal(x$diagnostics$duplicate_length_m,0,tolerance=1e-6)
  expect_equal(x$measures$mouth_offset_m[1],0)
  expect_gt(x$measures$mouth_offset_m[3]-x$measures$mouth_offset_m[2],1000)
  for(id in c("a","b"))expect_identical(unname(sf::st_coordinates(x$references[[id]])[1,1:2]),
    unname(sf::st_coordinates(x$junctions[[id]]$junction)[1,1:2]))
})

test_that("numeric overlay fragments preserve complete interiors but physical divergences fail", {
  line<-function(x)sf::st_sf(geometry=sf::st_sfc(sf::st_linestring(x),crs=26915))
  straight<-function(a,b)line(rbind(c(a,0),c(b,0)))
  reference<-straight(0,300);channel<-sf::st_buffer(reference,10)
  owned<-list(straight(0,100),straight(100,200),straight(200,300))
  delta<-1e-9;calls<-0L
  with_mocked_bindings({
    x<-reconcile_channel_reach_sequence(rep(list(reference),3),rep(list(channel),3),owned)
    expect_identical(x$canonical_interior_joins,2L)
    expect_true(sf::st_is_simple(x$reference))
    expect_equal(as.numeric(sf::st_length(x$reference)),300,tolerance=1e-6)
    expect_identical(unname(tail(sf::st_coordinates(x$reaches[[1]]),1)),
      unname(head(sf::st_coordinates(x$reaches[[2]]),1)))
    calls<-0L;delta<-1e-3
    expect_error(reconcile_channel_reach_sequence(rep(list(reference),3),rep(list(channel),3),owned),
      "unchanged common interior")
  },reconcile_channel_references=function(...) {
    calls<<-calls+1L
    if(calls==1L)list(reconciled=rbind(owned[[1]],line(rbind(c(100,0),c(120,0),c(150,delta),c(180,0),c(200,0)))),transition=straight(90,120))
    else list(reconciled=rbind(owned[[2]],owned[[3]]),transition=straight(180,210))
  })
})
