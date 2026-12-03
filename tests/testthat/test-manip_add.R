# object without nodal attributes
net_node1 <- as_tidygraph(data.frame(
  from = c("A", "B", "C", "D","E"),
  to = c("B", "C", "D", "E", "A")))

# object with nodal attributes
net_node2 <- net_node1 |> 
  dplyr::mutate(attribute = c("friend", "family", "friend", "friend", "family"))

# object without edge attributes
net_edge1 <- data.frame(
  from = c("A", "B", "C", "D","E"),
  to = c("C", "D", "A", "A", "B"))

test_that("add_node_attribute works", {
  # Test on one mode network
  expect_equal(as_tidygraph(add_node_attribute(net_node1, "attribute", 
                                                c("friend", "family", "friend", "friend", "family"))), 
               net_node2)
  # On two mode network
  # First nodeset
  south1 <- add_node_attribute(ison_southern_women, "Age", rep(25, 18))
  expect_equal(as.numeric(node_attribute(south1, "Age")),
               c(rep(25, 18), rep(NA, 14)))
  # Second nodeset
  south2 <- add_node_attribute(ison_southern_women, "Budget", rep(100, 14))
  expect_equal(igraph::vertex_attr(as_igraph(south2),  "Budget"),
               c(rep(NA, 18), rep(100, 14)))
  # Test error when wrong number of attributes
  expect_error(add_node_attribute(ison_southern_women, "Budget", rep(100, 15)))
})

test_that("bind_node_attributes works", {
  expect_equal(as_tidygraph(bind_node_attributes(net_node1, net_node2)), 
               net_node2)
  # Test error when different number of dimensions
  net_node3 <- as_tidygraph(data.frame(
    from = c("A", "B", "C"),
    to = c("B", "C", "D")))
  expect_error(bind_node_attributes(net_node1, net_node3))
})

test_that("add_tie_attribute works", {
  expect_equal(unname(unlist(add_tie_attribute(net_edge1, "weight", c(1,2,1,2,1))[,"weight"])),
               c(1,2,1,2,1))
  expect_s3_class(add_tie_attribute(net_edge1, "weight", c(1,2,1,2,1)), "data.frame")
})

test_that("delete_node_attribute works", {
  net <- ison_adolescents |> mutate_nodes(age = 11:18, sex = rep("F", 8))
  expect_true(all(c("age", "sex") %in% net_node_attributes(net)))
  # Removes a single attribute
  expect_false("age" %in% net_node_attributes(delete_node_attribute(net, "age")))
  expect_true("sex" %in% net_node_attributes(delete_node_attribute(net, "age")))
  # Removes several at once
  expect_equal(net_node_attributes(delete_node_attribute(net, c("age", "sex"))), "label")
  # Returns the same class it was given
  expect_s3_class(delete_node_attribute(net, "age"), class(net)[1])
  expect_s3_class(delete_node_attribute(as_igraph(net), "age"), "igraph")
  # Same result as the tidyverse-style NULL assignment
  expect_equal(net_node_attributes(delete_node_attribute(net, "age")),
               net_node_attributes(mutate_nodes(net, age = NULL)))
})

test_that("delete_tie_attribute works", {
  net <- ison_adolescents |> mutate_ties(weight = 1:10, kind = rep("x", 10))
  expect_true(all(c("weight", "kind") %in% net_tie_attributes(net)))
  expect_false("weight" %in% net_tie_attributes(delete_tie_attribute(net, "weight")))
  expect_equal(net_tie_attributes(delete_tie_attribute(net, c("weight", "kind"))),
               character(0))
  expect_s3_class(delete_tie_attribute(net, "weight"), class(net)[1])
})

test_that("join_ties works", {
  testmutateedges <- join_ties(as_tidygraph(ison_southern_women),
                               create_filled(c(3,4)))
  expect_s3_class(testmutateedges, c("tbl_graph", "igraph"))
})

test_that("join_ties adds a layer to a stocnet, with its values and waves", {
  waves <- array(0, c(4, 4, 2))
  waves[1, 2, 1] <- waves[2, 1, 1] <- 1
  waves[1, 2, 2] <- waves[2, 1, 2] <- waves[3, 4, 2] <- waves[4, 3, 2] <- 1
  panel <- as_stocnet(waves, over = "time")
  distance <- matrix(c(0, 2, 3, 4, 2, 0, 5, 6, 3, 5, 0, 7, 4, 6, 7, 0), 4,
                     dimnames = list(NULL, paste0("V", 1:4)))
  joined <- join_ties(panel, distance, "distance")
  expect_s3_class(joined, "stocnet")
  expect_equal(as.numeric(net_nodes(joined)), 4)
  expect_equal(joined$info$layers, c("panel", "distance"))
  expect_equal(joined$ties$weight[joined$ties$layer == "panel"], rep(1, 3))
  expect_equal(sort(joined$ties$weight[joined$ties$layer == "distance"]),
               c(2, 3, 4, 5, 6, 7))
  # an array is read as waves
  covar <- join_ties(joined, waves, "alliance")
  expect_equal(sort(unique(covar$ties$time[covar$ties$layer == "alliance"])),
               c(1, 2))
  expect_error(join_ties(joined, matrix(0, 3, 3), "small"), "3 nodes")
  expect_error(join_ties(joined, distance, "distance"), "already has a layer")
})

test_that("join_ties names the new layer after attr_name", {
  a <- make_stocnet(info = list(directed = TRUE),
                    ties = dplyr::tibble(from = 1L, to = 2L),
                    nodes = dplyr::tibble(label = c("p", "q")))
  b <- make_stocnet(info = list(directed = TRUE, layers = "source"),
                    ties = dplyr::tibble(from = 2L, to = 1L, layer = "source"),
                    nodes = dplyr::tibble(label = c("p", "q")))
  expect_equal(sort(unique(join_ties(a, b, "distance")$ties$layer)), c("a", "distance"))
  expect_error(join_ties(a, ison_algebra, "algebra"), "layers")
  # Without attr_name, a named object names the layer.
  other <- a
  expect_equal(unique(join_ties(a, other)$ties$layer), c("a", "other"))
  expect_error(join_ties(a, create_ring(2)), "attr_name")
  expect_error(join_ties(a, other, 2), "one name")
})

test_that("mutate_ties and filter_ties works", {
  orig <- ison_southern_women |> mutate_ties(year = 1:89)
  filt <- orig |> filter_ties(year > 5)
  filt1 <- filter_ties(orig, year > 5)
  expect_equal(1:89, igraph::edge_attr(as_igraph(orig), "year"))
  expect_equal(igraph::edge_attr(as_igraph(filt), "year"),
               igraph::edge_attr(as_igraph(filt1), "year"))
})

test_that("summarise_ties works", {
  set.seed(1234)
  orig <- from_ties(bloop = as_tidygraph(ison_southern_women),
                    bleep = as_tidygraph(ison_southern_women)) |>
    mutate_ties(year = sample(1:3, 178, replace = TRUE))
  sum <- summarise_ties(orig, mean = mean(year))
  expect_length(igraph::edge_attr(sum, "weight"), 89)
})

test_that("delete_nodes works", {
  expect_equal(as.numeric(net_nodes(ison_adolescents)), 8)
  expect_equal(as.numeric(net_nodes(delete_nodes(ison_adolescents, "Betty"))), 7)
})

test_that("add_ties accepts an even vector of nodes", {
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents, c("Betty", "Tina")))), 11)
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents, c(1, 5)))), 11)
  expect_equal(as_edgelist(add_ties(ison_adolescents, c("Betty", "Tina")))[11,],
               dplyr::tibble(from = "Betty", to = "Tina"))
  expect_error(add_ties(ison_adolescents, c(1, 2, 3)), "even vector")
  expect_error(add_ties(ison_adolescents, c("Betty", "Nobody")), "not found")
})

test_that("add_ties accepts explicit tie syntax", {
  expect_equal(as_edgelist(add_ties(ison_adolescents, Betty -+ Tina))[11,],
               dplyr::tibble(from = "Betty", to = "Tina"))
  # numbers are interpreted as node indices
  expect_equal(as_edgelist(add_ties(ison_adolescents, 1 -+ 3))[11,],
               dplyr::tibble(from = "Betty", to = "Alice"))
  # several ties can be added at once, and node sets linked
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents,
                                 c(Betty -+ Tina, Sue -+ Pam)))), 12)
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents, Betty:Sue -+ Tina))), 12)
  # one-sided formulae are equivalent
  expect_equal(as_edgelist(add_ties(ison_adolescents, ~ Betty -- Tina))[11,],
               dplyr::tibble(from = "Betty", to = "Tina"))
  # in a directed network, mutual syntax adds both arcs
  dir <- to_directed(create_ring(4))
  expect_equal(as.numeric(net_ties(add_ties(dir, 1 -+ 3))), as.numeric(net_ties(dir)) + 1)
  expect_equal(as.numeric(net_ties(add_ties(dir, 1 +-+ 3))), as.numeric(net_ties(dir)) + 2)
  # subtraction is still arithmetic, not tie syntax
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents, c(4 - 3, 5)))), 11)
})

test_that("add_ties adds a number of ties at random", {
  set.seed(123)
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents, 3))), 13)
  expect_equal(as.numeric(net_ties(add_ties(ison_adolescents, 0))), 10)
  expect_true(is_twomode(add_ties(ison_southern_women, 5)))
  expect_equal(as.numeric(net_ties(add_ties(ison_southern_women, 5))), 94)
  # no more ties can be added than there are dyads left untied
  expect_error(add_ties(create_filled(4), 1), "not already tied")
  expect_error(add_ties(ison_adolescents, 2.5), "non-negative integer")
})

test_that("add_ties accepts a two-column matrix or edgelist", {
  expect_equal(as_edgelist(add_ties(ison_adolescents,
                                    matrix(c(1, 3, 2, 4), 2)))[11:12,],
               dplyr::tibble(from = c("Betty", "Alice"),
                             to = c("Sue", "Jane")))
  expect_error(add_ties(ison_adolescents, matrix(1:9, 3)), "two columns")
})

test_that("add_ties works across classes and keeps new ties weighted", {
  wtd <- add_tie_attribute(ison_adolescents, "weight", 1:10)
  for (cl in c("tidygraph", "igraph", "matrix", "network", "edgelist")) {
    x <- get(paste0("as_", cl))(wtd)
    expect_equal(as.numeric(net_ties(add_ties(x, c(1, 5)))), 11,
                 label = paste0("add_ties() on ", cl))
  }
  # new ties are given a weight of 1 rather than a missing weight
  expect_false(anyNA(as_matrix(add_ties(as_matrix(wtd), c(1, 5)))))
  expect_equal(as.numeric(tie_attribute(add_ties(wtd, c(1, 5)), "weight"))[11], 1)
  expect_equal(as.numeric(tie_attribute(add_ties(wtd, c(1, 5),
                                                 list(weight = 7)), "weight"))[11], 7)
})

test_that("as_network() keeps a single node attribute per node", {
  out <- as_network(add_node_attribute(ison_adolescents, "group",
                                       rep(c("A", "B"), 4)))
  expect_equal(network::get.vertex.attribute(out, "group"),
               rep(c("A", "B"), 4))
})

test_that("add_node_attribute takes a vector as long as one mode", {
  sw <- as_stocnet(ison_southern_women)
  # 18 women and 14 events: a vector as long as either mode lands on that mode
  women <- as.numeric(node_attribute(
    add_node_attribute(sw, "Age", rep(25, 18)), "Age"))
  expect_equal(women[1], 25)
  expect_true(all(is.na(women[19:32])))
  events <- as.numeric(node_attribute(
    add_node_attribute(sw, "Cost", rep(9, 14)), "Cost"))
  expect_true(all(is.na(events[1:18])))
  expect_equal(events[19], 9)
  # a length matching neither mode nor the network is still an error
  expect_error(add_node_attribute(sw, "X", rep(1, 7)), "as long as")
})

test_that("add_node_attribute takes a mode-length vector above two modes", {
  # `infer_dims()`, which the igraph method reads, counts only two modes
  three <- make_stocnet(
    info = list(modes = c("A", "B", "C")),
    nodes = dplyr::tibble(label = c("a", "b", "x", "y", "z"),
                          mode = c("A", "A", "B", "C", "C")),
    ties = dplyr::tibble(from = c(1L, 1L, 3L), to = c(2L, 3L, 4L)))
  # mode B alone has one node, so a vector of one lands on it
  out <- add_node_attribute(three, "size", 7)
  expect_equal(as.numeric(node_attribute(out, "size")), c(NA, NA, 7, NA, NA))
  # a length two modes share is ambiguous, so it is an error rather than a guess
  expect_error(add_node_attribute(three, "pair", c(1, 2)), "as long as")
})

test_that("summarise_ties keeps every node of a stocnet", {
  moments <- sort(unique(tie_attribute(irps_nuclear, "time")))
  first <- summarise_ties(filter_ties(irps_nuclear, time <= moments[2]),
                          sum(weight))
  expect_equal(net_nodes(first), net_nodes(irps_nuclear))
  expect_true(all(first$ties$to > net_dims(irps_nuclear)[1]))
  expect_true("weight" %in% net_tie_attributes(first))
})
