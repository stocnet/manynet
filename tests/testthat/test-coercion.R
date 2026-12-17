lossless_roundtrip <- function(obj, to_class) {
  from_class <- class(obj)[1]
  if(to_class %in% names(manynet_class_functions))
    to_class <- manynet_class_functions[[to_class]]
  if(from_class %in% names(manynet_class_functions))
    from_class <- manynet_class_functions[[from_class]]
  to_fun     <- get(paste0("as_", to_class))
  back_fun   <- get(paste0("as_", from_class))
  
  obj2 <- back_fun(to_fun(obj))
  
  identical(as_matrix(obj), as_matrix(obj2))
}

for(ms in manynet_classes){
  to_classes <- setdiff(manynet_classes, ms)
  
  test_that(paste("coercion from", ms, "to other classes is lossless where expected"), {
    mat <- matrix(c(0,1,1,0,0,1,1,1,0), 3, 3)
    obj <- switch(ms,
                  "matrix" = mat,
                  "igraph" = igraph::graph_from_adjacency_matrix(mat),
                  "graphAM" = methods::new("graphAM", adjMat = mat, edgemode = "directed"),
                  "tbl_graph" = tidygraph::as_tbl_graph(mat),
                  "network" = network::network(mat),
                  "stocnet" = as_stocnet(mat)
    )
    
    for (to in to_classes) {
      expect_true(
        lossless_roundtrip(obj, to),
        info = paste("Lossy coercion:", ms, "(obj) →", to, "(obj2)")
      )
    }
  })
}

test_that("stocnet <-> network round-trip retains multiplex/multi-wave ties", {
  sn <- make_stocnet(nodes = data.frame(label = as.character(1:4)),
    ties = data.frame(from = c(1,2,3,1,2,4), to = c(2,3,1,3,4,1),
                      layer = "net", weight = 1, time = c(1,1,1,2,2,2)))
  nw <- as_network(sn)
  # The network representation should carry the tie attributes, not just 'na'.
  expect_true(all(c("layer", "time") %in% network::list.edge.attributes(nw)))
  # Reading the network back should not error and should recover the ties.
  back <- as_stocnet(nw)
  expect_s3_class(back, "stocnet")
  expect_true(all(c("layer", "time") %in% names(back$ties)))
  expect_equal(nrow(back$ties), nrow(sn$ties))
  expect_equal(sort(back$ties$time), sort(sn$ties$time))
  expect_identical(as_matrix(sn), as_matrix(back))
})

test_that("a network with multiple edges coerces on to every other class", {
  # `as_network()` writes each layer, wave, or sign of a dyad as an edge of
  # its own, which a sociomatrix cannot hold.
  for (x in list(irps_wwi, ison_lawfirm, ison_algebra, fict_marvel)) {
    nw <- as_network(x)
    expect_equal(net_ties(as_igraph(nw)), net_ties(x), ignore_attr = TRUE)
    expect_equal(net_ties(as_tidygraph(nw)), net_ties(x), ignore_attr = TRUE)
    expect_equal(is_multiplex(as_igraph(nw)), is_multiplex(x))
    expect_equal(is_signed(as_igraph(nw)), is_signed(x))
    expect_equal(nrow(as_edgelist(nw)), nrow(as_edgelist(x)))
  }
})

test_that("stocnet <-> networkDynamic keeps spells, panels, and changes", {
  skip_if_not_installed("networkDynamic")
  nd <- networkDynamic::networkDynamic(
    edge.spells = data.frame(onset = c(1, 3, 2, 0), terminus = c(2, 5, 4, 6),
                             tail = c(1, 1, 2, 3), head = c(2, 2, 3, 4)),
    vertex.spells = data.frame(onset = c(0, 1, 0, 0), terminus = c(6, 6, 3, 6),
                               vertex.id = 1:4), verbose = FALSE)
  sn <- as_stocnet(nd)
  expect_true(all(c("begin", "end") %in% names(sn$ties)))
  expect_equal(nrow(sn$ties), 4)
  expect_true("active" %in% sn$changes$var)
  back <- as_networkDynamic(sn)
  expect_s3_class(back, "networkDynamic")
  spells <- function(x) {
    s <- networkDynamic::get.edge.activity(x, as.spellList = TRUE)[1:4]
    s[order(s$tail, s$head, s$onset), ]
  }
  expect_equal(spells(back), spells(nd), ignore_attr = TRUE)
  # A panel is held as observation spells, and comes back as waves.
  panel <- as_stocnet(as_networkDynamic(ison_classmates))
  expect_equal(table(panel$ties$layer, panel$ties$time),
               table(ison_classmates$ties$layer, ison_classmates$ties$time))
  # A network with no time comes back without any.
  static <- as_stocnet(as_networkDynamic(ison_adolescents))
  expect_false(any(c("begin", "end", "time") %in% names(static$ties)))
  expect_equal(net_ties(static), net_ties(ison_adolescents), ignore_attr = TRUE)
})

test_that("as_networkDynamic keeps the moments and activity of every node", {
  skip_if_not_installed("networkDynamic")
  # a tie that begins and has no end is active from its beginning only
  open <- make_stocnet(info = list(directed = TRUE),
    ties = dplyr::tibble(from = 1L, to = 2L, begin = 3),
    nodes = dplyr::tibble(label = c("a", "b")))
  y <- as_networkDynamic(open)
  expect_false(networkDynamic::is.active(y, at = 1, e = 1))
  expect_true(networkDynamic::is.active(y, at = 4, e = 1))
  # named moments are numbered on one scale, so spells keep their length
  named <- make_stocnet(info = list(directed = TRUE),
    ties = dplyr::tibble(from = c(1L, 2L), to = c(2L, 1L),
                         begin = c("wave1", "wave2"), end = c("wave2", "wave3")),
    nodes = dplyr::tibble(label = c("a", "b")))
  s <- networkDynamic::get.edge.activity(as_networkDynamic(named), as.spellList = TRUE)
  expect_equal(s$terminus - s$onset, c(1, 1))
  # a node inactive from the start stays inactive
  idle <- make_stocnet(info = list(directed = TRUE),
    nodes = dplyr::tibble(label = c("a", "b"), active = c(TRUE, FALSE),
                          score = c(1, 2)),
    ties = dplyr::tibble(from = 1L, to = 2L, time = 1L))
  idle$changes <- dplyr::tibble(time = 2L, node = 1L, var = "score", value = list(5))
  expect_false(networkDynamic::is.active(as_networkDynamic(idle), at = 1, v = 2))
  # the changes of a two-mode network stay with their nodes after sorting
  tm <- make_stocnet(info = list(directed = FALSE, modes = c("people", "events")),
    nodes = dplyr::tibble(label = c("p1", "e1", "p2"),
                          mode = c("people", "events", "people")),
    ties = dplyr::tibble(from = c(1L, 3L), to = c(2L, 2L)))
  tm$changes <- dplyr::tibble(time = 2, node = 2L, var = "active", value = list(FALSE))
  y <- as_networkDynamic(tm)
  sp <- networkDynamic::get.vertex.activity(y, as.spellList = TRUE)
  expect_equal(network::get.vertex.attribute(y, "vertex.names")[
    sp$vertex.id[is.finite(sp$terminus)]], "e1")
  # two spells of an undirected tie come back as two ties, not four
  spells <- make_stocnet(info = list(directed = c(a = FALSE, b = TRUE), layers = c("a", "b")),
    ties = dplyr::tibble(from = c(1L, 1L, 1L), to = c(2L, 2L, 2L), layer = c("a", "a", "b"),
                         begin = c(1, 3, 1), end = c(2, 4, 2)),
    nodes = dplyr::tibble(label = c("p", "q")))
  expect_equal(sum(as_stocnet(as_networkDynamic(spells))$ties$layer == "a"), 2)
})

test_that("as_stocnet.networkDynamic keeps when vertices and attributes start and end", {
  skip_if_not_installed("networkDynamic")
  late <- networkDynamic::networkDynamic(
    edge.spells = data.frame(onset = 1, terminus = 2, tail = 1, head = 2),
    vertex.spells = data.frame(onset = c(0, 1), terminus = c(6, 6), vertex.id = 1:2),
    verbose = FALSE)
  expect_false(.node_state(as_stocnet(late), "active", c(0, 1), TRUE)[2, 1])
  # `{networkDynamic}` warns that a network with no edges has no edge data.
  g <- suppressWarnings(networkDynamic::networkDynamic(
    base.net = network::network.initialize(2), verbose = FALSE))
  g <- suppressWarnings(networkDynamic::activate.vertex.attribute(
    g, "x", 1, onset = 1, terminus = 2, v = 1))
  g <- networkDynamic::activate.vertex.attribute(g, "x", 2, onset = 4, terminus = 5, v = 1)
  ch <- as_stocnet(g)$changes
  ch <- ch[ch$var == "x", ]
  expect_equal(ch$time, c(1, 2, 4, 5))
  expect_equal(unlist(ch$value), c(1, NA, 2, NA))
})

test_that("stocnet <-> diffnet keeps the graphs and times of adoption", {
  skip_if_not_installed("netdiffuseR")
  set.seed(1)
  pd <- play_diffusion(ison_adolescents, steps = 5)
  dn <- as_netdiffuser(pd)
  expect_s3_class(dn, "diffnet")
  adopted <- pd$changes[pd$changes$var == "diffusion", ]
  expect_equal(sum(!is.na(dn$toa)), length(unique(adopted$node)))
  back <- as_stocnet(dn)
  expect_equal(net_ties(back), net_ties(pd), ignore_attr = TRUE)
  expect_equal(sort(back$changes$time[back$changes$var == "diffusion"]),
               sort(tapply(adopted$time, adopted$node, min)), ignore_attr = TRUE)
  again <- as_netdiffuser(back)
  expect_identical(as.integer(again$toa), as.integer(dn$toa))
  # The former name still works, with a warning.
  expect_warning(old <- as_diffnet(pd), class = "deprecatedWarning")
  expect_identical(as.integer(old$toa), as.integer(dn$toa))
})

test_that("as_netdiffuser holds every period of an interval network", {
  skip_if_not_installed("netdiffuseR")
  x <- make_stocnet(info = list(directed = FALSE),
    ties = dplyr::tibble(from = c(1L, 2L), to = c(2L, 3L),
                         begin = c(1, 3), end = c(2, 5)),
    nodes = dplyr::tibble(label = c("a", "b", "c")))
  x$changes <- dplyr::tibble(time = 1, node = 1L, var = "diffusion", value = list("I"))
  d <- as_netdiffuser(x)
  expect_equal(as.numeric(d$meta$pers), 1:4)
  expect_equal(sum(as.matrix(d$graph[[4]])), 2)
  # a tie that begins and has no end is held to the last period
  x$ties$end <- NULL
  d <- as_netdiffuser(x)
  expect_equal(sum(as.matrix(d$graph[[length(d$graph)]])), 4)
  # a value that stops being missing is a change too
  set.seed(1)
  dn <- netdiffuseR::rdiffnet(n = 5, t = 3, seed.graph = "small-world",
                              seed.p.adopt = .2)
  dn[["att"]] <- list(data.frame(att = c(NA, 1, 1, 1, 1)),
                      data.frame(att = c(5, 1, 1, 1, 1)),
                      data.frame(att = c(6, 1, 1, 1, 1)))
  ch <- as_stocnet(dn)$changes
  expect_equal(unlist(ch$value[ch$var == "att"]), c(5, 6))
})

test_that("two-mode stocnet <-> network round-trip retains ties and attributes", {
  # A two-mode network with a tie attribute (date/wave) including a repeated
  # dyad across waves, which requires a multi-edge bipartite network.
  sn <- make_stocnet(
    nodes = data.frame(label = c("a1","a2","a3","e1","e2"),
                       mode  = c("actor","actor","actor","event","event")),
    ties  = data.frame(from = c("a1","a2","a1","a3"),
                       to   = c("e1","e2","e1","e1"),
                       time = c(1,1,2,2)))
  expect_true(is_twomode(sn))
  nw <- as_network(sn)
  expect_true(network::is.bipartite(nw))
  expect_true("time" %in% network::list.edge.attributes(nw))
  back <- as_stocnet(nw)
  expect_s3_class(back, "stocnet")
  expect_true(is_twomode(back))
  expect_equal(nrow(back$ties), nrow(sn$ties))
  expect_true("time" %in% names(back$ties))
  expect_equal(sort(back$ties$time), sort(sn$ties$time))
  expect_identical(as_matrix(sn), as_matrix(back))
})

# Tests for the as_ conversion methods
mat1 <- matrix(c(0,1,0,0,1,0,1,0,0,1,0,1,0,0,0,0),4,4, byrow = TRUE)
rownames(mat1) <- LETTERS[1:4]
colnames(mat1) <- LETTERS[1:4]
mat2 <- matrix(c(0,1,0,0,2,0,3,0,0,4,0,5,0,0,0,0),4,4, byrow = TRUE)
rownames(mat2) <- LETTERS[1:4]
colnames(mat2) <- LETTERS[1:4]
# Unweighted test
data1 <- dplyr::arrange(data.frame(from = c("A","B","B","C","C"),
                    to = c("B","C","A","D","B")),
                    from, to)
# Weighted test
data2 <- data1
data2$weight <- 1:5

# Data 3: misnamed weight col
data3 <- data1
data3$hello <- 1:5

test_that("as_edgelist converts correctly", {
  expect_s3_class(as_edgelist(as_igraph(data2)), "tbl_df")
  expect_equal(as_edgelist(as_igraph(data2)), dplyr::as_tibble(data2))
  expect_equal(as_edgelist(as_igraph(data1)), dplyr::as_tibble(data1))
  expect_equal(as_edgelist(as_tidygraph(data2)), dplyr::as_tibble(data2))
  expect_equal(as_edgelist(as_tidygraph(data1)), dplyr::as_tibble(data1))
  expect_equal(as_edgelist(as_network(data1)), dplyr::as_tibble(data1))
  expect_equal(as_edgelist(as_network(data2)), dplyr::as_tibble(data2))
})

test_that("data frame converted to matrix correctly",{
  expect_equal(as_matrix(data1), mat1)
  expect_equal(as_matrix(data2), mat2)
})

test_that("as_matrix converts correctly",{
  expect_vector(as_matrix(mat1))
  expect_vector(as_matrix(ison_southern_women))
  expect_vector(ison_southern_women |> as_matrix())
  expect_equal(as_matrix(as_network(ison_southern_women)),
               as_matrix(ison_southern_women))
})

test_that("make_stocnet reads directedness from ties that do not declare it", {
  nodes <- data.frame(label = letters[1:3])
  mixed <- make_stocnet(ties = data.frame(from = c(1L, 2L, 2L), to = c(2L, 1L, 3L)),
                        nodes = nodes)
  expect_true(mixed$info$directed)
  expect_false(isSymmetric(unname(as_matrix(mixed))))
  cycle <- data.frame(from = 1:3, to = c(2L, 3L, 1L))
  op <- options(snet_verbosity = "normal")
  on.exit(options(op))
  expect_message(once <- make_stocnet(ties = cycle, nodes = nodes),
                 "undirected")
  expect_false(once$info$directed)
  expect_equal(is_directed(once), is_directed(cycle))
  expect_true(is_directed(make_stocnet(info = list(directed = TRUE),
                                       ties = cycle, nodes = nodes)))
  # A tie returned in another layer is not returned
  layered <- data.frame(from = c(1L, 2L, 2L), to = c(2L, 1L, 3L),
                        layer = c("x", "y", "x"))
  expect_message(make_stocnet(ties = layered, nodes = nodes), "undirected")
})

test_that("a two-mode network with a tie covariate stays rectangular", {
  sw <- ison_southern_women
  expect_equal(dim(as_matrix(mutate_ties(sw, w = 1))), dim(as_matrix(sw)))
  expect_equal(dim(as_matrix(as_tidygraph(mutate_ties(sw, w = 1)))),
               dim(as_matrix(sw)))
  ig <- igraph::set_edge_attr(as_igraph(matrix(c(1, 0, 1, 1, 0, 1), 2, 3)),
                              "w", value = 1)
  expect_equal(dim(as_matrix(ig)), c(2L, 3L))
  # Layers still need the square matrix of every node
  layered <- igraph::set_edge_attr(ig, "layer", value = c("a", "b", "a", "b"))
  expect_equal(dim(as_matrix(layered)), c(5L, 5L))
})

test_that("as_igraph converts correctly",{
  expect_s3_class(as_igraph(mat1), "igraph")
  expect_s3_class(as_igraph(ison_southern_women), "igraph")
  expect_s3_class(as_igraph(as_network(ison_southern_women)), "igraph")
  expect_error(as_igraph(data3, weight = T))
  expect_equal(igraph::vcount(as_igraph(as_network(data2))),
               igraph::vcount(as_igraph(data2)))
  # NB: ordering of edges is a little different when converting from network
  # to igraph. Should not matter though.
})

test_that("as_graphAM converts correctly",{
  expect_s4_class(as_graphAM(mat1), "graphAM")
  expect_s4_class(as_graphAM(ison_southern_women), "graphAM")
  expect_s4_class(as_graphAM(as_network(ison_southern_women)), "graphAM")
  expect_equal(as_graphAM(as_network(data2))@edgemode, "directed")
})

test_that("as_tidygraph converts correctly",{
  expect_s3_class(as_tidygraph(mat1), "tbl_graph")
  expect_s3_class(as_tidygraph(ison_southern_women), "tbl_graph")
  expect_s3_class(as_tidygraph(as_network(mat1)), "tbl_graph")
  expect_s3_class(as_tidygraph(as_network(ison_southern_women)),
                  "tbl_graph")
})

test_that("as_network converts correctly",{
  expect_s3_class(as_network(mat1), "network")
  expect_s3_class(as_network(ison_southern_women), "network")
  expect_equal(as_network(as_network(data2)), as_network(data2))
  # The two routes build the edge list in different orders, which a 'network'
  # object records but which says nothing about the network, so what the two
  # agree on is compared rather than the objects themselves.
  via <- as_network(as_igraph(ison_southern_women))
  direct <- as_network(ison_southern_women)
  expect_equal(as_matrix(via), as_matrix(direct))
  expect_equal(sort(network::list.network.attributes(via)),
               sort(network::list.network.attributes(direct)))
  expect_equal(sort(network::list.vertex.attributes(via)),
               sort(network::list.vertex.attributes(direct)))
  expect_equal(igraph::vcount(as_igraph(as_network(dplyr::as_tibble(data2)))),
               igraph::vcount(as_igraph(as_network(data2))))
  expect_equal(is_directed(ison_southern_women),
               is_directed(as_network(ison_southern_women)))
  # NB: ordering of edges is a little different when converting from network
  # to igraph. Should not matter though.
})

# test conversion of siena objects
test_that("stocnet <-> sienadata coercion is lossless", {
  skip_if_not_installed("RSiena")
  set.seed(42)
  n <- 7; w <- 3
  arr <- array(sample(0:1, n * n * w, replace = TRUE, prob = c(.7, .3)),
               dim = c(n, n, w))
  for (i in seq_len(w)) diag(arr[, , i]) <- 0
  dimnames(arr) <- list(paste0("A", seq_len(n)), paste0("A", seq_len(n)), NULL)
  fr <- RSiena::sienaDependent(arr)
  sm <- RSiena::sienaDependent(matrix(sample(1:5, n * w, replace = TRUE), n, w),
                               type = "behavior")
  ag <- RSiena::coCovar(c(1, 2, NA, 4, 5, 6, 7))
  alc <- RSiena::varCovar(matrix(stats::rnorm(n * (w - 1)), n, w - 1))
  prox <- RSiena::coDyadCovar(matrix(stats::rnorm(n * n), n, n))
  vd <- RSiena::varDyadCovar(array(stats::rnorm(n * n * (w - 1)),
                                   dim = c(n, n, w - 1)))
  orig <- RSiena::sienaDataCreate(fr, sm, ag, alc, prox, vd)

  sn <- as_stocnet(orig)
  expect_s3_class(sn, "stocnet")
  # dependent networks and behaviours are recorded as focal
  expect_setequal(sn$info$focal, c("fr", "sm"))
  # covariate centering is carried in a named logical vector
  expect_type(sn$info$centered, "logical")

  back <- as_siena(sn)
  expect_s3_class(back, "sienadata")
  expect_equal(back$observations, orig$observations)
  expect_equal(names(orig$depvars), names(back$depvars))
  expect_equal(names(orig$cCovars), names(back$cCovars))
  expect_equal(names(orig$vCovars), names(back$vCovars))
  expect_equal(names(orig$dycCovars), names(back$dycCovars))
  expect_equal(names(orig$dyvCovars), names(back$dyvCovars))
  # values round-trip exactly (including missing and node labels)
  expect_equal(as.vector(orig$depvars$fr), as.vector(back$depvars$fr))
  expect_equal(as.vector(orig$depvars$sm), as.vector(back$depvars$sm))
  expect_equal(as.vector(orig$cCovars$ag), as.vector(back$cCovars$ag))
  expect_equal(as.vector(orig$vCovars$alc), as.vector(back$vCovars$alc))
  expect_equal(as.vector(orig$dycCovars$prox), as.vector(back$dycCovars$prox))
  expect_equal(as.vector(orig$dyvCovars$vd), as.vector(back$dyvCovars$vd))
  expect_equal(dimnames(orig$depvars$fr)[[1]], dimnames(back$depvars$fr)[[1]])
})

test_that("missing ties survive the stocnet <-> sienadata round trip", {
  skip_if_not_installed("RSiena")
  set.seed(7)
  n <- 6; w <- 2
  arr <- array(sample(0:1, n * n * w, replace = TRUE, prob = c(.7, .3)),
               dim = c(n, n, w))
  for (i in seq_len(w)) diag(arr[, , i]) <- 0
  arr[1, 2, 2] <- NA
  arr[3, 4, 2] <- NA
  fr <- RSiena::sienaDependent(arr)
  orig <- RSiena::sienaDataCreate(fr)

  sn <- as_stocnet(orig)
  # a tie recorded as missing is neither a row of the ties nor the absence of
  # one, which would record an observed non-tie
  expect_equal(nrow(as_missinglist(sn)), 2)
  expect_false(any(is.na(sn$ties[["weight"]])))
  # scattered over the ties as they are, they stay in the registry
  expect_equal(nrow(sn$missings), 2)
  # the network is no more weighted for holding them
  expect_false(is_weighted(sn))
  expect_false(is_weighted(as_igraph(sn)))
  # a matrix holds them as missing cells
  expect_true(anyNA(as_matrix(sn)))
  expect_equal(net_tie_missing(as_matrix(sn)), 2 / (n * n))

  back <- as_siena(sn)
  expect_equal(as.vector(orig$depvars$fr), as.vector(back$depvars$fr))
  expect_equal(sum(is.na(back$depvars$fr)), 2)
  # treating them as absent ties clears the record and adds no tie
  zeroed <- impute_ties(sn, "zero")
  expect_null(as_missinglist(zeroed))
  expect_equal(nrow(zeroed$ties), nrow(sn$ties))
  expect_false(anyNA(as_matrix(zeroed)))
})

test_that("a matrix holding missing ties coerces to every other class", {
  m <- as_matrix(ison_adolescents)
  m[2, 3] <- NA; m[3, 2] <- NA
  # igraph refuses an adjacency matrix holding a missing value, so the tie is
  # made and its weight set missing rather than the coercion erroring
  g <- as_igraph(m)
  expect_equal(sum(is.na(igraph::E(g)$weight)), 1)
  expect_false(is_weighted(g))
  expect_equal(as_matrix(g), m)
  expect_equal(as_matrix(as_network(m)), m)
  expect_equal(as_matrix(as_stocnet(m)), m)
  # a directed matrix keeps the direction its missing tie was recorded in
  d <- matrix(c(0, 1, NA, 0, 0, 1, 1, 0, 0), 3, 3, byrow = TRUE)
  expect_equal(as_matrix(as_igraph(d)), d)
  # as does a two-mode one
  tm <- as_matrix(ison_southern_women)
  tm[1, 2] <- NA
  expect_equal(as_matrix(as_igraph(tm)), tm)
})

test_that("as_stocnet() keeps a network's isolates", {
  # an isolate appears in no tie, so it is lost unless the nodes record it
  g <- igraph::disjoint_union(as_igraph(create_ring(5)),
                              igraph::make_empty_graph(2, directed = FALSE))
  sn <- as_stocnet(g)
  expect_equal(as.numeric(net_nodes(sn)), 7)
  expect_equal(igraph::vcount(as_igraph(sn)), 7)
  expect_false(is_labelled(sn))
  expect_equal(as_matrix(sn), as_matrix(g))
})

test_that("as_stocnet() keeps what it cannot use out of its way", {
  # a 'grand' attribute is one of several, not a replacement for the rest
  g <- igraph::set_graph_attr(as_igraph(create_ring(3)), "grand",
                              list(name = "A network"))
  g <- igraph::set_graph_attr(g, "creator", "Gephi")
  expect_equal(as_infolist(g)$creator, "Gephi")
  expect_equal(as_infolist(g)$name, "A network")
  # a file can record anything at the network level, including a name that is
  # not a character string, which must not break the functions that follow
  h <- igraph::set_graph_attr(as_igraph(create_ring(3)), "name", 2019)
  sn <- as_stocnet(h)
  expect_null(sn$info$name)
  expect_s3_class(make_stocnet(info = sn$info, nodes = sn$nodes,
                               ties = sn$ties), "stocnet")
})

test_that("ison_classmates records the pupils who did not report", {
  x <- ison_classmates
  # three pupils did not answer at a wave, each logged as a change of their
  # response and a change back at the wave they answer again
  na <- x$changes[x$changes$var == "na", ]
  expect_equal(nrow(na), 6)
  expect_equal(na$node, c(2L, 2L, 16L, 19L, 16L, 19L))
  expect_equal(unlist(na$value), c(TRUE, FALSE, TRUE, TRUE, FALSE, FALSE))
  # the pupil who leaves the class is a change of activity instead
  active <- x$changes[x$changes$var == "active", ]
  expect_equal(nrow(active), 1)
  expect_equal(active$time, 3)
  expect_false(is_weighted(x))
})

test_that("ties recorded as missing are not ties", {
  x <- ison_classmates
  # the ties hold the ties, so nothing counts them that should not
  expect_equal(nrow(x$ties), 546)
  expect_equal(c(net_ties(x)), 546)
  expect_equal(c(net_ties(as_igraph(x))), 546)
  expect_equal(sum(layer_ties(x)), 546)
  expect_match(describe_ties(x), "460 friendship arcs")
  # 73 nominations were not observed: 25 at wave 2 and 48 at wave 3
  miss <- as_missinglist(x)
  expect_equal(nrow(miss), 73)
  expect_equal(sum(miss$time == 2), 25)
  expect_equal(sum(miss$time == 3), 48)
  expect_setequal(miss$from, c(2, 16, 19))
  # the pupil who is not in the class from wave 3 misses nothing then, since
  # there was nothing there to miss, but is a receiver while still present
  expect_equal(sum(miss$time == 3 & miss$to == 21), 0)
  expect_equal(sum(miss$time == 2 & miss$to == 21), 1)
  # a network recording no missing ties is unaffected
  expect_equal(c(net_ties(ison_adolescents)), 10)
  expect_null(as_missinglist(ison_adolescents))
})

test_that("every class carries the missing ties its own way", {
  x <- ison_classmates
  # igraph cannot mark an edge as missing, so they travel beside the edges
  g <- as_igraph(x)
  expect_equal(igraph::ecount(g), 546)
  expect_equal(nrow(as_missinglist(g)), 73)
  # a network object marks them among its edges, as {ergm} expects, and its
  # own count omits them
  nw <- as_network(x)
  expect_equal(network::network.edgecount(nw), 546)
  expect_equal(network::network.edgecount(nw, na.omit = FALSE), 619)
  expect_equal(c(net_ties(nw)), 546)
  expect_equal(nrow(as_missinglist(nw)), 73)
  # a matrix marks them as missing cells
  expect_equal(sum(is.na(as_matrix(x))), 73)
  # and each is read back into the same records
  for (back in list(as_stocnet(g), as_stocnet(nw))) {
    expect_equal(nrow(back$ties), 546)
    expect_equal(nrow(as_missinglist(back)), 73)
    expect_equal(sum(back$changes$var == "na"), 6)
    expect_null(back$missings)
  }
})

test_that("net_tie_missing counts the ties a network could have observed", {
  # 73 missing nominations over 26 pupils and the five layer-waves recorded,
  # so 26*25 ties on each of those five occasions
  expect_equal(net_tie_missing(ison_classmates), 73 / (26 * 25 * 5))
  # a matrix holds one cell per dyad, so it cannot hold the several ties a
  # longitudinal multiplex network holds for each, and reports more missing
  expect_gt(net_tie_missing(as_matrix(ison_classmates)),
            net_tie_missing(ison_classmates))
  expect_equal(net_tie_missing(ison_adolescents), 0)
})

test_that("a stocnet holds six components, of which every table is plural", {
  expect_named(ison_classmates,
               c("info", "nodes", "ties", "changes", "globals", "missings"))
  # the missings component holds the ties no node's non-response implies
  sn <- make_stocnet(nodes = data.frame(label = LETTERS[1:4]),
                     ties = data.frame(from = c("A", "A", "B"),
                                       to = c("B", "C", "C"),
                                       na = c(TRUE, FALSE, FALSE)))
  expect_equal(nrow(sn$missings), 1)
  # a missing tie is not a node's non-response, so the nodes gain no 'na'
  expect_false("na" %in% names(sn$nodes))
  expect_equal(nrow(as_missinglist(sn)), 1)
  # and takes node labels, which are indexed as the ties are
  sn2 <- make_stocnet(nodes = data.frame(label = LETTERS[1:4]),
                      ties = data.frame(from = "A", to = "C"),
                      missings = data.frame(from = "A", to = "B"))
  expect_equal(sn2$missings$from, 1L)
  expect_equal(sn2$missings$to, 2L)
  expect_equal(nrow(as_stocnet(as_igraph(sn2))$missings), 1)
})

test_that("globals survive the round trip through every class", {
  sn <- mutate_globals(as_stocnet(ison_algebra),
                       time = 1, var = "term", value = 1)
  expect_named(sn$globals, c("time", "var", "value"))
  expect_true("globals" %in% igraph::graph_attr_names(as_igraph(sn)))
  expect_equal(nrow(as_stocnet(as_igraph(sn))$globals), 1)
  expect_equal(nrow(as_stocnet(as_network(sn))$globals), 1)
  # the attribute was called 'global' before the component was renamed
  old <- igraph::set_graph_attr(as_igraph(ison_algebra), "global", sn$globals)
  expect_equal(nrow(as_globallist(old)), 1)
})

test_that("make_stocnet compresses a ties table marking its missing ties", {
  # handing over one row per missing tie is a reasonable way to give the data,
  # and is how the other classes hold it, so it is accepted and compressed
  sn <- make_stocnet(
    nodes = data.frame(label = LETTERS[1:4]),
    ties = data.frame(from = c("A", "A", "A", "B"), to = c("B", "C", "D", "C"),
                      na = c(TRUE, TRUE, TRUE, FALSE)))
  expect_equal(nrow(sn$ties), 1)
  expect_true(sn$nodes$na[1])
  expect_false(any(sn$nodes$na[2:4]))
  expect_null(sn$missings)
  expect_equal(nrow(as_missinglist(sn)), 3)
})

test_that("as_siena renders the classmates' missing nominations as missing", {
  skip_if_not_installed("RSiena")
  d <- as_siena(ison_classmates)
  expect_equal(sum(is.na(d$depvars$friends[, , 2])), 25)
  expect_equal(sum(is.na(d$depvars$friends[, , 3])), 48)
  expect_false(is.null(d$compositionChange))
})

test_that("as_siena writes undirected layers as symmetric matrices", {
  skip_if_not_installed("RSiena")
  waves <- array(0, c(4, 4, 2))
  waves[1, 2, 1] <- waves[2, 1, 1] <- 1
  waves[1, 2, 2] <- waves[2, 1, 2] <- waves[3, 4, 2] <- waves[4, 3, 2] <- 1
  distance <- matrix(c(0, 2, 3, 4, 2, 0, 5, 6, 3, 5, 0, 7, 4, 6, 7, 0), 4)
  d <- as_stocnet(waves, over = "time") |>
    join_ties(distance, "distance") |>
    as_siena(focal = "ties")
  expect_equal(unname(as.vector(d$depvars$ties[, , 1:2])), as.vector(waves))
  expect_equal(unname(as.vector(d$dycCovars$distance)), as.vector(distance))
})

test_that("as_stocnet holds each undirected SIENA tie once", {
  skip_if_not_installed("RSiena")
  waves <- array(0, c(4, 4, 2))
  waves[1, 2, ] <- waves[2, 1, ] <- 1
  waves[3, 4, 2] <- waves[4, 3, 2] <- 1
  waves[1, 3, 2] <- waves[3, 1, 2] <- 10
  distance <- matrix(c(0, 2, 3, 4, 2, 0, 5, 6, 3, 5, 0, 7, 4, 6, 7, 0), 4)
  sd <- RSiena::sienaDataCreate(net = RSiena::sienaDependent(waves),
                                distance = RSiena::coDyadCovar(distance))
  sn <- as_stocnet(sd)
  expect_equal(sum(sn$ties$layer == "net"), 3)
  expect_equal(sum(sn$ties$layer == "distance"), 6)
  expect_equal(sum(sn$missings$fixed), 1)
  expect_false(any(layer_is_directed(sn)))
  # and as_siena() writes them back in both cells
  back <- as_siena(sn, focal = "net")
  expect_equal(unname(as.vector(back$depvars$net[, , 1:2])), as.vector(waves))
  expect_equal(unname(as.vector(back$dycCovars$distance)),
               unname(as.vector(sd$dycCovars$distance)))
  # a layer keeps only its own missing and fixed ties
  expect_equal(unname(as_matrix(to_layer(sn, "distance"))), distance)
  expect_null(to_layer(sn, "distance")$missings)
  expect_equal(nrow(to_layer(sn, "net")$missings), 1)
})

test_that("as_siena takes the dependent variables from focal = or info$focal", {
  skip_if_not_installed("RSiena")
  # by default, info$focal gives friends, delinquency, and alcohol
  d <- as_siena(ison_classmates)
  expect_setequal(names(d$depvars), c("friends", "delinquency", "alcohol"))
  expect_true("primary" %in% names(d$dycCovars))
  # focal = replaces info$focal, so delinquency becomes a varying covariate
  d <- as_siena(ison_classmates, focal = c("friends", "alcohol"))
  expect_setequal(names(d$depvars), c("friends", "alcohol"))
  expect_true("delinquency" %in% names(d$vCovars))
  expect_true("sex" %in% names(d$cCovars))
  expect_error(as_siena(ison_classmates, focal = "enemies"), "not in the network")
  # a constant attribute cannot be a dependent behaviour
  expect_warning(d <- as_siena(ison_classmates, focal = c("friends", "age")),
                 "constant covariate")
  expect_true("age" %in% names(d$cCovars))
})

test_that("as_siena asks for the dependent variables", {
  replies <- function(...) { got <- c(...); function() { out <- got[1]; got <<- got[-1]; out } }
  ask <- function(answer) suppressMessages(
    .siena_ask_focal(c("friends", "primary"), c("alcohol", "delinquency"), answer))
  expect_equal(ask(replies("")), "friends")
  expect_equal(ask(replies("1, 3")), c("friends", "alcohol"))
  expect_equal(ask(replies("friends delinquency")), c("friends", "delinquency"))
  # a number or name not in the list asks again
  expect_equal(ask(replies("9", "0 enemies", "2")), "primary")
})

test_that("as_siena passes ... to sienaDependent", {
  skip_if_not_installed("RSiena")
  allow_only <- function(d) attr(d$depvars$friends, "allowOnly")
  expect_true(allow_only(as_siena(ison_classmates, focal = "friends")))
  expect_false(allow_only(as_siena(ison_classmates, focal = "friends",
                                   allowOnly = FALSE)))
  # ... reaches sienaDependent through the default method too
  d <- as_siena(as_igraph(ison_classmates), focal = "friends", allowOnly = FALSE)
  expect_false(attr(d$depvars$friends, "allowOnly"))
})

test_that("sienadata coerces through the wider coercion family", {
  skip_if_not_installed("RSiena")
  set.seed(1); n <- 6; w <- 2
  a <- array(sample(0:1, n * n * w, replace = TRUE), dim = c(n, n, w))
  for (i in seq_len(w)) diag(a[, , i]) <- 0
  d <- RSiena::sienaDataCreate(RSiena::sienaDependent(a))
  expect_s3_class(as_igraph(d), "igraph")
  expect_s3_class(as_tidygraph(d), "tbl_graph")
  expect_s3_class(as_network(d), "network")
})

test_that("as_siena errors clearly for a single-wave network", {
  skip_if_not_installed("RSiena")
  expect_error(as_siena(as_stocnet(generate_random(6))), "at least two waves")
  expect_error(as_siena(ison_adolescents), "at least two waves")
})

test_that("as_siena routes any coercible object through stocnet", {
  skip_if_not_installed("RSiena")
  # a longitudinal manynet network (waves encoded as a 'wave' tie attribute)
  # reaches SIENA through the stocnet path
  d <- as_siena(fict_potter)
  expect_s3_class(d, "sienadata")
  expect_gt(d$observations, 1)
  expect_false(is.null(d$compositionChange))
  # valued/signed dependent networks are refused with a helpful message
  expect_error(as_siena(ison_monks), "binary")
})

fixed_panel <- function()
  make_stocnet(nodes = data.frame(label = letters[1:4]),
               ties = data.frame(from = c("a", "b", "c", "a", "b"),
                                 to = c("b", "c", "d", "b", "d"),
                                 time = c(1, 1, 1, 2, 2),
                                 fixed = c(TRUE, FALSE, FALSE, TRUE, FALSE)),
               info = list(directed = TRUE))

test_that("a fixed tie is SIENA's structural one, there and back", {
  skip_if_not_installed("RSiena")
  d <- as_siena(fixed_panel())
  arr <- d$depvars[[1]]
  expect_equal(arr[1, 2, ], c(11, 11))
  expect_equal(arr[2, 3, 1], 1)
  back <- as_stocnet(d)$ties
  expect_equal(back$fixed, c(TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_true(all(back$weight == 1))
})

test_that("a structural zero is SIENA's 10, there and back (#195)", {
  skip_if_not_installed("RSiena")
  a <- array(0, c(4, 4, 2))
  a[1, 2, ] <- 1; a[3, 4, ] <- 10
  d <- RSiena::sienaDataCreate(net = RSiena::sienaDependent(a, allowOnly = FALSE))
  expect_no_warning(out <- as_stocnet(d))
  # it is not a tie, and not a missing tie, but a fixed row of the missings
  expect_false(any(out$ties$from == 3 & out$ties$to == 4))
  expect_equal(out$missings$from, c(3L, 3L))
  expect_equal(out$missings$to, c(4L, 4L))
  expect_true(all(out$missings$fixed))
  expect_null(as_missinglist(out))
  # a layer without structural ones gets no 'fixed' column
  expect_false("fixed" %in% names(out$ties))
  back <- as_siena(out)$depvars[[1]]
  expect_equal(back[3, 4, ], c(10, 10))
  expect_equal(back[1, 2, ], c(1, 1))
})

test_that("the structural zeros of an absent actor come from the composition", {
  skip_if_not_installed("RSiena")
  a <- array(0, c(4, 4, 3))
  a[1, 2, ] <- 1; a[3, 4, ] <- 10
  # the fourth actor leaves before the third wave
  a[4, , 3] <- 10; a[, 4, 3] <- 10; diag(a[, , 3]) <- 0
  cc <- RSiena::sienaCompositionChange(list(c(1, 3), c(1, 3), c(1, 3), c(1, 2.5)))
  d <- RSiena::sienaDataCreate(net = RSiena::sienaDependent(a, allowOnly = FALSE), cc)
  x <- as_stocnet(d)
  # only the zeros that the composition does not imply are held as rows
  expect_equal(x$missings$time, c(1L, 2L))
  expect_equal(sum(.expand_fixed(x)$time == 3), 6)
  arr <- as_siena(x)$depvars[[1]]
  expect_equal(arr[3, 4, ], c(10, 10, 0))
})

test_that("a fixed tie keeps its mark through the other classes", {
  x <- fixed_panel()
  expect_false(is_multiplex(as_igraph(x)))
  expect_equal(as_stocnet(as_igraph(x))$ties$fixed, x$ties$fixed)
  expect_equal(as_stocnet(as_tidygraph(x))$ties$fixed, x$ties$fixed)
  expect_equal(as_stocnet(as_network(x))$ties$fixed, x$ties$fixed)
})

test_that("conversion of diff_model object works correctly", {
  skip_on_cran()
  skip_on_ci()
  expect_warning(diff <- play_diffusion(ison_centrality, old_version = TRUE))
  tidy_diff <- as_tidygraph(diff)
  expect_values(net_nodes(tidy_diff), net_nodes(ison_centrality))
  expect_values(net_ties(tidy_diff), net_ties(ison_centrality))
  expect_values(net_nodes(tidy_diff), max(diff$I))
})

test_that("networks are described correctly", {
  expect_match(describe_network(ison_adolescents), "labelled, undirected")
  expect_match(describe_nodes(ison_adolescents), "8 adolescents")
  expect_match(describe_ties(ison_adolescents), "10 friendship")
  expect_null(describe_changes(ison_adolescents))
  skip_if(format(Sys.time(), "%H") >= "09", message = "Avoid verbose output tests during the day")
  expect_output(print(ison_adolescents), "A tibble")
})

# test_that("network dynamic converts correctly",{
#   skip_if_not(requireNamespace("networkDynamic", quietly = TRUE)) 
#   networkDynamic <- get("networkDynamic", asNamespace("networkDynamic"))
#   onset <- 7168
#   terminus <- 19843
#   nodeID <- c( 1,2,13,29,31,34,44,59,67,82,89,115,121,122,128,146,156,181,190,191,
#                197,211,223,274,288,289,301,302,334,351,393,394,396,418)
#   ndf <- data.frame(onset, terminus, nodeID)
#   start_time <- c(19517, 19794, 19138, 19425, 19837, 19805, 19438, 19462, 19507,
#                   19796, 19832, 19514, 19808, 19252, 19266, 19711, 19783, 19178,
#                   19348, 19508)
#   end_time <- c(19517, 19795, 19139, 19426, 19838, 19805, 19439, 19462, 19508,
#                 19796, 19836, 19515, 19809, 19254, 19266, 19712, 19783, 19178,
#                 19348, 19509)
#   from <- c(1, 418, 34, 396, 34, 223, 13, 334, 34, 191, 181, 2, 2, 211, 31, 156, 288, 289, 122, 156)
#   to <- c(156, 393, 351, 394, 146, 115, 274, 121, 29, 190, 89, 128, 44, 67, 302, 59, 34,301, 82, 197)
#   edf <- data.frame(start_time, end_time, from, to)
#   sample_net <- networkDynamic(vertex.spells = ndf[ ,c(1,2,3)],
#                                edge.spells = edf[ ,c(1,2,3,4)])
#   network::set.network.attribute(sample_net, 'net.obs.period', list(observations = list(c(7168,19843)), mode = "discrete", time.increment = 1, time.unit = 'day'))
#   class(sample_net)
#   expect_no_failure(as_igraph(sample_net))
# })

test_that("a directed multilevel network round trips through igraph", {
  net <- make_stocnet(
    info = list(modes = c("states", "IGOs"),
                layers = c("trade", "membership"),
                directed = c(trade = TRUE, membership = FALSE)),
    nodes = tibble::tibble(label = c("a", "b", "x"),
                           mode = c("states", "states", "IGOs")),
    ties = tibble::tibble(from = c(1L, 2L, 1L), to = c(2L, 1L, 3L),
                          weight = c(5, 9, 1),
                          layer = c("trade", "trade", "membership"))
  )
  ig <- as_igraph(net)
  # the network holds arcs, so it does not reach igraph as an undirected graph
  expect_true(igraph::is_directed(ig))
  # the undirected layer travels as a reciprocated pair, and collapses again
  expect_equal(igraph::ecount(ig), 4)
  back <- as_stocnet(ig)
  expect_equal(back$ties$from, net$ties$from)
  expect_equal(back$ties$to, net$ties$to)
  expect_equal(back$info$directed, net$info$directed)
})

test_that("a network of three modes keeps them through igraph", {
  net <- make_stocnet(
    info = list(modes = c("A", "B", "C")),
    nodes = tibble::tibble(label = c("a", "b", "x", "z"),
                           mode = c("A", "A", "B", "C")),
    ties = tibble::tibble(from = c(1L, 1L, 3L), to = c(2L, 3L, 4L))
  )
  ig <- as_igraph(net)
  # igraph records two modes as 'type' and more as 'lvl', which is what
  # net_modes() and is_multilevel() read; a bare 'mode' attribute is read by
  # neither, so the modes would be lost
  expect_true("lvl" %in% igraph::vertex_attr_names(ig))
  expect_false("mode" %in% igraph::vertex_attr_names(ig))
  expect_equal(net_modes(ig), 3)
  expect_equal(mode_nodes(ig), c(2L, 1L, 1L))
  expect_true(is_multilevel(ig))
  expect_equal(as_stocnet(ig)$nodes$mode, net$nodes$mode)
})

test_that("coercing to a network keeps what the network knows about itself", {
  sw <- as_stocnet(ison_southern_women)
  direct <- as_network(sw)
  # the graph attributes used to be dropped on the way through igraph
  expect_equal(sort(network::list.network.attributes(as_network(as_igraph(sw)))),
               sort(network::list.network.attributes(direct)))
  expect_equal(sort(network::list.network.attributes(as_network(as_tidygraph(sw)))),
               sort(network::list.network.attributes(direct)))
  # and the names 'network' reserves for itself are not overwritten by them
  via <- as_network(as_igraph(sw))
  for (f in c("n", "mnext", "directed", "bipartite", "hyper", "loops", "multiple"))
    expect_equal(network::get.network.attribute(via, f),
                 network::get.network.attribute(direct, f))
})

test_that("a cognitive social structure coerces to an array of every node", {
  arr <- css_array()
  css <- as_stocnet(arr, over = "by")
  expect_equal(as_matrix(css), arr)
  # the reporters are named in every class
  expect_setequal(as_edgelist(css)$by, c("A", "B", "C", "D"))
  for(net in list(as_igraph(css), as_tidygraph(css), as_network(css)))
    expect_equal(as_matrix(net), arr)
  expect_equal(as_stocnet(as_igraph(css))$ties, css$ties)
  # an isolate, and a reporter with an empty report, keep their place
  more <- add_nodes(css, 1, list(name = "E"))
  expect_equal(dim(as_matrix(more)), c(5, 5, 5))
  expect_equal(sum(as_matrix(more)[, , "E"]), 0)
  # reporters given as labels are matched to the nodes
  labelled <- make_stocnet(nodes = data.frame(label = c("A", "B", "C")),
                           ties = data.frame(from = "A", to = "B", by = "C"))
  expect_equal(labelled$ties$by, 3L)
  expect_error(make_stocnet(nodes = data.frame(label = c("A", "B")),
                            ties = data.frame(from = "A", to = "B", by = "Z")),
               "do not match")
  # an edgelist of reporters keeps them as reporters, and not as weights
  el <- data.frame(from = "A", to = "B", by = "C")
  expect_named(as_edgelist(el), c("from", "to", "by"))
})

test_that("an array coerces to a stocnet once it says what its slices hold", {
  arr <- css_array()
  expect_error(as_stocnet(arr), "over")
  expect_equal(as_matrix(as_stocnet(arr, over = "by")), arr)
  expect_equal(as_matrix(as_stocnet(arr, over = "about")), arr)
  expect_error(as_stocnet(arr[, , 1:3], over = "by"), "one slice for each")
  # waves are assumed where the slices cannot be one for each node
  waves <- arr[, , 1:3]
  dimnames(waves)[[3]] <- c("1", "2", "3")
  panel <- as_stocnet(waves)
  expect_equal(sort(unique(panel$ties$time)), c(1, 2, 3))
  expect_true(all(vapply(1:3, function(w)
    all(as_matrix(to_time(panel, w)) == waves[, , w]), logical(1))))
  layered <- waves
  dimnames(layered)[[3]] <- c("x", "y", "z")
  multi <- as_stocnet(layered, over = "layer")
  expect_equal(multi$info$layers, c("x", "y", "z"))
  for(layer in c("x", "y", "z"))
    expect_equal(as_matrix(to_layer(multi, layer)), layered[, , layer])
})

test_that("a node that did not report misses its whole report", {
  arr <- css_array()
  arr[, , "C"] <- NA
  diag(arr[, , "C"]) <- 0
  css <- as_stocnet(arr, over = "by")
  expect_equal(css$nodes$na, c(FALSE, FALSE, TRUE, FALSE))
  expect_null(css$missings)
  missing <- as_missinglist(css)
  expect_equal(nrow(missing), 12)
  expect_true(all(missing$by == 3))
  expect_equal(as_matrix(css), arr)
  # the record survives a round trip through a class that lists each tie
  expect_equal(as_stocnet(as_igraph(css))$nodes$na, css$nodes$na)
  expect_equal(as_matrix(as_igraph(css)), arr)
})

test_that("a stocnet describes the third node its ties name", {
  css <- as_stocnet(css_array(), over = "by")
  expect_match(describe_network(css), "cognitive social structure$")
  expect_match(describe_ties(css), "from 4 reporters$")
  gossip <- as_stocnet(css_array(), over = "about")
  expect_match(describe_network(gossip), "gossip network$")
  expect_match(describe_ties(gossip), "about 4 targets$")
  expect_equal(describe_network(ison_adolescents), "A labelled, undirected network")
})

test_that("the validator reserves 'about' and no longer offers 'by' to brokers", {
  ties <- data.frame(from = 1:2, to = 2:3)
  expect_warning(make_stocnet(ties = cbind(ties, observer = 1L),
                              nodes = dplyr::tibble(.rows = 3)), "by")
  expect_warning(make_stocnet(ties = cbind(ties, referent = 1L),
                              nodes = dplyr::tibble(.rows = 3)), "about")
  expect_no_warning(make_stocnet(ties = cbind(ties, tertius = 1L),
                                 nodes = dplyr::tibble(.rows = 3)))
  expect_error(make_stocnet(ties = cbind(ties, about = 7L),
                            nodes = dplyr::tibble(.rows = 3)), "about")
})

test_that("a silent reporter is found even where nobody reported a tie", {
  nodes <- c("A", "B", "C")
  arr <- array(0, dim = c(3, 3, 3), dimnames = list(nodes, nodes, nodes))
  arr[, , "B"] <- NA
  diag(arr[, , "B"]) <- 0
  css <- as_stocnet(arr, over = "by")
  # only B did not report, and not every node whose ties are missing
  expect_equal(css$nodes$na, c(FALSE, TRUE, FALSE))
  expect_null(css$missings)
  expect_true(is_cognitive(css))
  expect_true(all(as_missinglist(css)$by == 2))
  expect_equal(as_matrix(css), arr)
})

test_that("a multilevel network keeps its within-mode reports in an array", {
  ml <- make_stocnet(
    nodes = data.frame(label = c("p", "q", "x"),
                       mode = c("people", "people", "events")),
    ties = data.frame(from = c("p", "q", "p"), to = c("q", "p", "x"),
                      by = c("p", "p", "q")),
    info = list(directed = TRUE, modes = c("people", "events")))
  expect_true(is_multilevel(ml))
  arr <- as_matrix(ml)
  expect_equal(dim(arr), c(3, 3, 3))
  expect_equal(sum(arr), 3)
  expect_equal(arr["q", "p", "p"], 1)
})

test_that("an array of more than three dimensions is refused", {
  expect_error(as_stocnet(array(0, dim = c(2, 2, 2, 2))), "4 dimensions")
})

test_that("an array warns of a wave that holds no ties", {
  # Such a wave cannot be recorded, which is said rather than hidden
  lull <- array(0, dim = c(3, 3, 2))
  lull[1, 2, 1] <- 1
  expect_warning(as_stocnet(lull, over = "time"), "no ties")
})

test_that("an array in which nobody reported a tie stays an array of reports", {
  nodes <- c("A", "B", "C")
  empty <- array(0, dim = c(3, 3, 3), dimnames = list(nodes, nodes, nodes))
  css <- as_stocnet(empty, over = "by")
  expect_true(is_cognitive(css))
  expect_equal(as_matrix(css), empty)
  gossip <- as_stocnet(empty, over = "about")
  expect_true(is_gossip(gossip))
  expect_equal(as_matrix(gossip), empty)
})

test_that("a reporter column that names nobody is not read as a weight", {
  expect_equal(as_matrix(data.frame(from = 1, to = 2, by = NA)),
               as_matrix(data.frame(from = 1, to = 2)))
})

test_that("an edgelist of indices counts its reporters and targets as nodes", {
  css <- as_stocnet(data.frame(from = 1, to = 2, by = 3))
  expect_equal(as.numeric(net_nodes(css)), 3)
  expect_true(is_cognitive(css))
  gossip <- as_stocnet(data.frame(from = 1, to = 2, about = 3))
  expect_equal(as.numeric(net_nodes(gossip)), 3)
  # an edgelist without them is read as it always was
  expect_null(as_stocnet(data.frame(from = 1:2, to = 2:3))$nodes)
})

test_that("a network without nodes gives an empty array", {
  empty <- make_stocnet(ties = dplyr::tibble(from = integer(0), to = integer(0),
                                             by = integer(0)),
                        info = list(observation = "cognitive"))
  expect_equal(dim(as_matrix(empty)), c(0, 0, 0))
  expect_null(as_missinglist(empty))
})

test_that("a silent ego misses its own report", {
  ego <- make_stocnet(
    nodes = data.frame(label = c("e1", "a", "b", "e2", "c"),
                       na = c(FALSE, FALSE, FALSE, TRUE, FALSE)),
    ties = data.frame(from = c("e1", "e1"), to = c("a", "b"),
                      by = c("e1", "e1")),
    info = list(observation = "egocentric", directed = TRUE))
  expect_true(all(as_missinglist(ego)$by == 4))
  arr <- as_matrix(ego)
  expect_true(all(is.na(arr["e2", c("e1", "a", "b", "c"), "e2"])))
  expect_equal(as_stocnet(as_igraph(ego))$nodes$na, ego$nodes$na)
})

test_that("an array of layers keeps the direction of each layer", {
  nodes <- c("a", "b", "c")
  layered <- array(0, dim = c(3, 3, 2),
                   dimnames = list(nodes, nodes, c("sym", "asym")))
  layered["a", "b", "sym"] <- layered["b", "a", "sym"] <- 1
  layered["a", "c", "asym"] <- 1
  multi <- as_stocnet(layered, over = "layer")
  expect_equal(multi$info$directed, c(sym = FALSE, asym = TRUE))
  expect_equal(sum(multi$ties$layer == "sym"), 1)
  for(layer in c("sym", "asym"))
    expect_equal(as_matrix(to_layer(multi, layer)), layered[, , layer])
})

test_that("a reporter column survives other names for the ends", {
  el <- data.frame(sender = "A", receiver = "B", by = "C")
  expect_named(as_edgelist(el), c("from", "to", "by"))
  css <- make_stocnet(nodes = data.frame(label = c("A", "B", "C")),
                      ties = data.frame(from = "A", to = "C", by = "B"))
  bound <- bind_ties(css, el)
  expect_setequal(bound$ties$by, c(2L, 3L))
  expect_false("weight" %in% names(bound$ties))
})

test_that("a layer of records is a report only where the design names it", {
  mixed <- make_stocnet(
    nodes = data.frame(label = c("a", "b", "c"), na = c(FALSE, FALSE, TRUE)),
    ties = data.frame(from = c("a", "a"), to = c("b", "b"), by = c("a", NA),
                      layer = c("advice", "reports")),
    info = list(layers = c("advice", "reports"), directed = TRUE,
                observation = "cognitive"))
  # a design for the whole network leaves the records as records
  missing <- as_missinglist(mixed)
  expect_true(all(is.na(missing$by[missing$layer == "reports"])))
  expect_true(all(missing$from[missing$layer == "reports"] == 3))
  # a design that names the layer makes its missing ties a whole report
  named <- mutate_info(mixed, observation = c(advice = "cognitive",
                                              reports = "cognitive"))
  missing <- as_missinglist(named)
  expect_equal(sum(missing$layer == "reports"), 6)
  expect_true(all(missing$by[missing$layer == "reports"] == 3))
})

test_that("each layer's own design decides what a silent node misses", {
  mixed <- make_stocnet(
    nodes = data.frame(label = c("e1", "a", "e2", "b"),
                       na = c(FALSE, FALSE, TRUE, FALSE)),
    ties = data.frame(from = c("e1", "e1", "a"), to = c("a", "e2", "b"),
                      by = "e1", layer = c("names", "advice", "advice")),
    info = list(layers = c("names", "advice"), directed = TRUE,
                observation = c(names = "egocentric", advice = "cognitive")))
  missing <- as_missinglist(mixed)
  # the silent ego misses its own ties in the egocentric layer
  names <- missing[missing$layer == "names", ]
  expect_equal(nrow(names), 3)
  expect_true(all(names$from == 3 & names$by == 3))
  # and its whole report in the cognitive layer
  expect_equal(sum(missing$layer == "advice"), 12)
  back <- as_stocnet(as_igraph(mixed))
  expect_equal(back$nodes$na, mixed$nodes$na)
  expect_null(back$missings)
  expect_equal(nrow(as_missinglist(back)), nrow(missing))
})

test_that("from_reporters joins reports as the array route reads them", {
  arr <- css_array()
  reports <- lapply(seq_len(4), function(o) as_stocnet(arr[, , o]))
  names(reports) <- dimnames(arr)[[3]]
  css <- from_reporters(reports)
  expect_true(is_cognitive(css))
  # reports built on their own may be undirected, but the join is directed
  expect_equal(as_matrix(css), arr)
  direct <- as_stocnet(arr, over = "by")
  sorted <- function(x) x$ties[do.call(order, x$ties), ]
  expect_equal(sorted(css), sorted(direct), ignore_attr = TRUE)
  expect_equal(css$nodes, direct$nodes)
  # each class of report is joined into that class
  expect_s3_class(from_reporters(lapply(reports, as_igraph)), "igraph")
  expect_equal(from_reporters(lapply(setNames(seq_len(4), dimnames(arr)[[3]]),
                                     function(o) arr[, , o])), arr)
  expect_error(from_reporters(list(Z = reports[[1]])), "do not name nodes")
})

test_that("from_reporters returns a full array with missing reporter slices", {
  arr <- css_array()
  reports <- list(A = arr[, , "A"], C = arr[, , "C"])
  # A node that did not report misses every tie but its loops (#189, #190)
  expected <- array(NA_real_, dim = dim(arr), dimnames = dimnames(arr))
  for(k in seq_len(dim(arr)[3])) diag(expected[, , k]) <- 0
  expected[, , "A"] <- reports$A
  expected[, , "C"] <- reports$C

  matrices <- from_reporters(reports)
  expect_identical(dim(matrices), dim(arr))
  expect_identical(dimnames(matrices)[[3]], dimnames(arr)[[3]])
  expect_equal(matrices, expected)

  networks <- from_reporters(lapply(reports, as_stocnet))
  expect_equal(as_matrix(networks), expected)
  expect_equal(as_matrix(from_reporters(lapply(reports, as_igraph))), expected)
})

test_that("from_reporters records a node not in the list as not reporting", {
  arr <- css_array()
  css <- from_reporters(lapply(list(A = arr[, , "A"], C = arr[, , "C"]),
                               as_stocnet))
  # held as the nodes' nonresponse, not as one missing tie per cell
  expect_identical(css$nodes$na, c(FALSE, TRUE, FALSE, TRUE))
  expect_null(css$missings)
  expect_equal(as_matrix(from_reporters(to_reporters(css))), as_matrix(css))
})

test_that("from_reporters gives unlabelled and two-mode reports a slice per node", {
  arr <- unname(css_array())
  reports <- list(`1` = arr[, , 1], `3` = arr[, , 3])
  matrices <- from_reporters(reports)
  expect_null(dimnames(matrices))
  expect_identical(dim(matrices), dim(arr))
  expect_equal(unname(as_matrix(from_reporters(lapply(reports, as_stocnet)))),
               matrices)
  inc <- matrix(c(1, 0, 1, 0, 1, 1), 2, 3, byrow = TRUE,
                dimnames = list(c("x", "y"), c("p", "q", "r")))
  twomode <- from_reporters(list(x = inc))
  expect_identical(dim(twomode), c(2L, 3L, 5L))
  expect_true(all(is.na(twomode[, , "y"])))
  expect_equal(as_matrix(from_reporters(list(x = as_stocnet(inc)))), twomode)
})

# Directed two-mode networks (#157) --------------------------------------------

test_that("ison_southern_women is undirected in every class", {
  sw <- ison_southern_women
  for (x in list(sw, as_igraph(sw), as_tidygraph(sw), as_network(sw),
                 as_matrix(sw), as_edgelist(sw)))
    expect_false(is_directed(x))
})

test_that("a directed two-mode network keeps its direction across classes", {
  d <- suppressMessages(to_directed(ison_southern_women))
  expect_true(is_directed(d))
  expect_true(is_twomode(d))
  for (cl in c("as_igraph", "as_tidygraph", "as_network", "as_stocnet")) {
    x <- get(cl)(d)
    expect_true(is_directed(x), label = cl)
    expect_true(is_twomode(x), label = cl)
    expect_equal(as.numeric(net_ties(x)), 89, label = cl)
  }
  back <- as_igraph(as_network(as_igraph(d)))
  expect_true(igraph::is_directed(back))
  expect_true(is_directed(as_stocnet(as_network(d))))
})

test_that("a two-mode matrix or one-way edgelist cannot record direction", {
  d <- suppressMessages(to_directed(ison_southern_women))
  expect_false(is_directed(as_matrix(d)))
  expect_false(is_directed(as_edgelist(d)))
})

test_that("to_directed orients two-mode ties from the first mode", {
  d <- suppressMessages(to_directed(ison_southern_women))
  el <- as_edgelist(d)
  mode <- node_is_mode(d)
  labels <- node_names(d)
  expect_true(all(!mode[match(el$from, labels)] & mode[match(el$to, labels)]))
  el <- as_edgelist(to_redirected(d))
  expect_true(all(mode[match(el$from, labels)] & !mode[match(el$to, labels)]))
})

# Node vectors into dyadic matrices (#161) --------------------------------------

test_that("as_matrix compares the values of a node measure", {
  net <- add_node_attribute(create_ring(4), "name", LETTERS[1:4])
  x <- make_node_measure(c(1, 3, NA, 6), net)
  expect_equal(as_matrix(x)["A", "D"], 5)
  expect_equal(as_matrix(x, compare = "diff")["A", "D"], -5)
  expect_equal(as_matrix(x, compare = "diff")["D", "A"], 5)
  expect_equal(as_matrix(x, compare = "sender")["B", "D"], 3)
  expect_equal(as_matrix(x, compare = "receiver")["B", "D"], 6)
  expect_true(is.na(as_matrix(x)["A", "C"]))
  expect_equal(unname(diag(as_matrix(x))), rep(0, 4))
  expect_error(as_matrix(x, compare = "same"), "membership")
})

test_that("as_matrix compares the groups of a node membership", {
  net <- add_node_attribute(create_ring(4), "name", LETTERS[1:4])
  g <- make_node_member(c(1, 1, 2, 2), net)
  expect_equal(unname(as_matrix(g)),
               matrix(c(0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0), 4, 4))
  expect_equal(unname(as_matrix(g, twomode = TRUE)),
               matrix(c(1, 1, 0, 0, 0, 0, 1, 1), 4, 2))
  expect_error(as_matrix(g, compare = "absdiff"), "same")
})

test_that("comparisons of a two-mode vector pair the first mode with the second", {
  x <- make_node_measure(seq_len(32), ison_southern_women)
  expect_equal(dim(as_matrix(x, compare = "sender")), c(18, 14))
  expect_true(is_twomode(as_stocnet(x)))
  # Modes of equal size give a square matrix, which is two-mode all the same
  even <- create_lattice(c(4, 4))
  y <- make_node_measure(seq_len(8), even)
  expect_equal(dim(as_matrix(y)), c(4, 4))
  expect_true(is_twomode(as_stocnet(y)))
  expect_true(is_twomode(as_stocnet(y, compare = "sender")))
  expect_true(is_twomode(as_stocnet(make_node_member(rep(1:2, 4), even))))
})

test_that("as_stocnet gives the direction that the comparison implies", {
  net <- add_node_attribute(create_ring(4), "name", LETTERS[1:4])
  expect_false(is_directed(as_stocnet(make_node_measure(c(1, 3, 2, 6), net))))
  diffs <- as_stocnet(make_node_measure(c(1, 3, 2, 6), net), compare = "diff")
  expect_true(is_directed(diffs))
  expect_equal(as.numeric(net_ties(diffs)), 12)
  # equal values would give a symmetric matrix, but a sender comparison is
  # directed all the same
  same <- as_stocnet(make_node_measure(c(2, 2, 2, 2), net), compare = "sender")
  expect_true(is_directed(same))
  expect_equal(as.numeric(net_ties(same)), 12)
  expect_equal(as.numeric(net_ties(as_stocnet(make_node_member(c(1, 1, 2, 2),
                                                               net)))), 2)
})

test_that("the comparisons agree with the matrices that migraph builds", {
  # migraph's `ego()`, `alter()`, `same()`, and `dist()` terms build these
  # matrices inline, and its regression then drops the diagonal
  age <- node_attribute(ison_lawfirm, "age")
  x <- make_node_measure(age, ison_lawfirm)
  n <- length(age)
  off <- !diag(n)
  rows <- matrix(age, n, n)
  cols <- matrix(age, n, n, byrow = TRUE)
  expect_equal(unname(as_matrix(x, compare = "sender"))[off], rows[off])
  expect_equal(unname(as_matrix(x, compare = "receiver"))[off], cols[off])
  expect_equal(unname(as_matrix(x, compare = "absdiff"))[off],
               abs(rows - cols)[off])
  office <- node_attribute(ison_lawfirm, "office")
  g <- make_node_member(office, ison_lawfirm)
  rows <- matrix(office, n, n)
  cols <- matrix(office, n, n, byrow = TRUE)
  expect_equal(unname(as_matrix(g))[off], ((rows == cols) * 1)[off])
})

test_that("as_network() counts the modes of a stocnet listed out of order", {
  # `add_nodes()` puts a node of the first mode after the second mode
  sw <- add_nodes(ison_southern_women, 1, list(name = "Nobody", type = FALSE))
  nw <- as_network(sw)
  expect_equal(network::get.network.attribute(nw, "bipartite"), 19)
  expect_equal(as_matrix(nw), as_matrix(sw))
  expect_equal(net_ties(as_stocnet(nw)), net_ties(sw))
})

test_that("as_matrix() squares a two-mode 'stocnet' where asked", {
  sw <- ison_southern_women
  n <- net_nodes(sw)
  # The default still reads the modes from the network itself
  expect_equal(dim(as_matrix(sw)), c(18, 14))
  expect_equal(dim(as_matrix(sw, twomode = TRUE)), c(18, 14))
  # `twomode = FALSE` asks for both modes in one square matrix,
  # as it does for an igraph, where `to_multilevel()` keeps the modes marked
  square <- as_matrix(sw, twomode = FALSE)
  expect_equal(dim(square), c(n, n))
  expect_equal(square, as_matrix(as_igraph(sw), twomode = FALSE))
  # A one-mode network is square either way
  expect_equal(dim(as_matrix(ison_adolescents, twomode = FALSE)),
               dim(as_matrix(ison_adolescents)))
})

# Text matrices -------------------------------------------------------------------

test_that("as_stocnet() reads a tm matrix without tm", {
  # a 'simple_triplet_matrix' is a list, so it can be built by hand
  dtm <- structure(list(i = c(1L, 1L, 2L), j = c(1L, 2L, 2L), v = c(2, 1, 3),
                        nrow = 2L, ncol = 2L,
                        dimnames = list(Docs = c("d1", "d2"),
                                        Terms = c("peace", "war"))),
                   class = c("DocumentTermMatrix", "simple_triplet_matrix"))
  out <- as_stocnet(dtm)
  expect_true(is_twomode(out))
  expect_equal(out$info$modes, c("documents", "terms"))
  expect_equal(as_edgelist(out)$weight, c(2, 1, 3))
  expect_false("time" %in% names(out$ties))
  tdm <- dtm
  tdm[c("i", "j")] <- dtm[c("j", "i")]
  tdm[c("nrow", "ncol")] <- dtm[c("ncol", "nrow")]
  tdm$dimnames <- rev(dtm$dimnames)
  class(tdm) <- c("TermDocumentMatrix", "simple_triplet_matrix")
  expect_equal(as_stocnet(tdm), out)
  expect_equal(node_labels(to_mode(out, "terms")), c("peace", "war"))
})

test_that("bibliometrix records are read as a network by every function", {
  records <- data.frame(
    SR = c("SMITH J, 2001, SCIENTOMETRICS", "JONES K, 2003, SCIENTOMETRICS"),
    AU = c("SMITH J;JONES K", "JONES K"), PY = c(2001, 2003),
    SO = "SCIENTOMETRICS", DE = c("NETWORK", "NETWORK; CITATION"),
    TC = c(12, 3),
    CR = c("PRICE DJD, 1965, SCIENCE", "SMITH J, 2001, SCIENTOMETRICS, V50, P1"))
  class(records) <- c("bibliometrixDB", "data.frame")
  out <- as_stocnet(records)
  expect_equal(out, collect_bibliography(records))
  expect_equal(out$nodes$citations[1:3], c(12L, 3L, NA))
  expect_s3_class(as_igraph(records), "igraph")
  expect_s3_class(as_tidygraph(records), "tbl_graph")
  expect_equal(as_edgelist(records), as_edgelist(out))
  # functions with a method for data frames read the records as a network
  expect_equal(net_nodes(records), net_nodes(out))
  expect_true(is_multiplex(records))
  expect_false(is_twomode(records))
  # and give back a stocnet, since the records cannot be rebuilt
  expect_s3_class(to_layer(records, "cites"), "stocnet")
  expect_s3_class(to_undirected(records), "stocnet")
  # the first and second authors of one work, weighted by their positions
  expect_equal(as_matrix(to_mode(records, "authors", through = "works"))[
    "SMITH J", "JONES K"], 1/2)
})

test_that("as_monan rebuilds the mobility data of MoNAn", {
  skip_if_not_installed("MoNAn")
  data("mobilityEdgelist", "orgRegion", "indSex", package = "MoNAn",
       envir = environment())
  n <- nrow(mobilityEdgelist)
  k <- length(orgRegion)
  net <- make_stocnet(
    info = list(directed = FALSE, update = "replace"),
    nodes = dplyr::tibble(label = c(paste0("p", 1:n), paste0("o", 1:k)),
                          mode = rep(c("people", "places"), c(n, k)),
                          sex = c(indSex, rep(NA, k)),
                          region = c(rep(NA, n), orgRegion)),
    ties = dplyr::tibble(from = rep(1:n, 2),
                         to = n + c(mobilityEdgelist[, 1],
                                    mobilityEdgelist[, 2]),
                         time = rep(1:2, each = n)))
  state <- as_monan(net)
  expect_s3_class(state, "processState.monan")
  expect_equal(state$dep.var, "moves")
  expect_equal(unname(state$moves$data), unname(mobilityEdgelist + 0))
  expect_equal(state$sex$data, indSex)
  expect_equal(state$region$data, orgRegion)
  expect_equal(length(state$places$ids), k)
  # the moves are also the ties of the mobility network
  expect_equal(as.numeric(net_ties(to_mobility(net))),
               sum(mobilityEdgelist[, 1] != mobilityEdgelist[, 2]))
})

test_that("as_monan removes a place that no person holds", {
  skip_if_not_installed("MoNAn")
  net <- make_stocnet(
    info = list(directed = FALSE, update = "replace"),
    nodes = data.frame(label = c("Ann", "Bob", "X", "Y", "Z"),
                       mode = rep(c("people", "places"), c(2, 3))),
    ties = data.frame(from = c(1, 1, 2, 2), to = c(3, 4, 3, 3),
                      time = c(1, 2, 1, 2)))
  state <- as_monan(net)
  expect_equal(length(state$places$ids), 2)
  expect_equal(unname(state$moves$data), matrix(c(1, 1, 2, 1), 2))
})

test_that("a time column of an edgelist is not read as a weight", {
  ties <- data.frame(from = c("A", "B", "C"), to = c("B", "C", "D"),
                     time = c(0, 4, 8))
  expect_equal(net_tie_attributes(as_tidygraph(ties)), "time")
  expect_equal(as_stocnet(as_tidygraph(ties))$ties$time, c(0, 4, 8))
})

test_that("as_networkDynamic takes any network and stops on increments", {
  skip_if_not_installed("networkDynamic")
  nd <- expect_no_warning(as_networkDynamic(create_ring(4)))
  expect_s3_class(nd, "networkDynamic")
  expect_identical(as_networkDynamic(nd), nd)
  inc <- make_stocnet(info = list(directed = TRUE, update = "increment"),
    ties = dplyr::tibble(from = c(1L, 2L), to = c(2L, 1L), time = c(1L, 2L)),
    nodes = dplyr::tibble(label = c("a", "b")))
  expect_error(as_networkDynamic(inc), "increments")
})

test_that("as_stocnet.networkDynamic drops unit weights and warns of timed tie attributes", {
  skip_if_not_installed("networkDynamic")
  g <- networkDynamic::networkDynamic(
    edge.spells = data.frame(onset = c(1, 2), terminus = c(3, 4),
                             tail = c(1, 2), head = c(2, 3)),
    verbose = FALSE)
  network::set.edge.attribute(g, "weight", 1)
  expect_false("weight" %in% names(as_stocnet(g)$ties))
  g <- networkDynamic::activate.edge.attribute(g, "strength", 5,
                                               onset = 1, terminus = 2, e = 1)
  expect_warning(as_stocnet(g), "timed tie attributes")
})

test_that("as_netdiffuser takes any network and checks what a diffnet can hold", {
  skip_if_not_installed("netdiffuseR")
  d <- as_netdiffuser(as_stocnet(play_diffusion(create_ring(6), seeds = 1, steps = 3)))
  expect_s3_class(d, "diffnet")
  expect_identical(as_netdiffuser(d), d)
  expect_error(as_netdiffuser(create_ring(4)), "no times of adoption")
  expect_error(as_netdiffuser(ison_southern_women), "one-mode")
  expect_error(as_netdiffuser(ison_algebra), "one relation")
  adopt <- dplyr::tibble(time = 1, node = 1L, var = "diffusion", value = list("I"))
  inc <- make_stocnet(info = list(directed = TRUE, update = "increment"),
    ties = dplyr::tibble(from = c(1L, 2L), to = c(2L, 1L), time = c(1L, 2L)),
    nodes = dplyr::tibble(label = c("a", "b")))
  inc$changes <- adopt
  expect_error(as_netdiffuser(inc), "increments")
  one <- make_stocnet(info = list(directed = FALSE),
    ties = dplyr::tibble(from = 1L, to = 2L),
    nodes = dplyr::tibble(label = c("a", "b", "c")))
  one$changes <- adopt
  expect_error(as_netdiffuser(one), "at least two periods")
  one$changes$time <- 1.5
  expect_error(as_netdiffuser(one), "integers")
})

test_that("as_netdiffuser carries each wave of a panel forward", {
  skip_if_not_installed("netdiffuseR")
  pan <- make_stocnet(info = list(directed = FALSE),
    ties = dplyr::tibble(from = c(1L, 2L), to = c(2L, 3L), time = c(2L, 4L)),
    nodes = dplyr::tibble(label = c("a", "b", "c")))
  pan$changes <- dplyr::tibble(time = 1, node = 1L, var = "diffusion", value = list("I"))
  d <- as_netdiffuser(pan)
  expect_equal(as.numeric(d$meta$pers), 1:4)
  # Before the first wave, the first wave holds; the tie of wave 2 holds until wave 4.
  ab <- vapply(d$graph, function(g) as.matrix(g)[1, 2], numeric(1))
  bc <- vapply(d$graph, function(g) as.matrix(g)[2, 3], numeric(1))
  expect_equal(unname(ab), c(1, 1, 1, 0))
  expect_equal(unname(bc), c(0, 0, 0, 1))
})

test_that("as_stocnet keeps the isolates of a network without node attributes", {
  net <- network::network.initialize(3)
  net <- network::add.edge(net, 1, 2)
  expect_equal(as.numeric(net_nodes(as_stocnet(net))), 3)
  expect_equal(as.numeric(net_nodes(as_stocnet(network::network.initialize(2)))), 2)
})
