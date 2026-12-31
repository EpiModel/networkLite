inherited_method_network <- function(directed = TRUE, bipartite = FALSE) {
  nw <- network.initialize(4, directed = directed, bipartite = bipartite)
  add.edges(nw, c(1, 2), c(3, 4))
  nw %e% "weight" <- c(2, 3)
  nw %v% "group" <- c("a", "a", "b", "b")
  nw
}

test_that("inherited network predicates and counts agree with network", {
  for (directed in c(TRUE, FALSE)) {
    for (bipartite in list(FALSE, 2L)) {
      nw <- inherited_method_network(directed, bipartite)
      nw %e% "na" <- c(FALSE, TRUE)
      lite <- as.networkLite(nw)

      expect_identical(is.directed(lite), directed)
      expect_identical(is.bipartite(lite), bipartite > 0)
      expect_equal(network.size(lite), 4L)
      for (na.omit in c(TRUE, FALSE)) {
        expect_equal(network.dyadcount(lite, na.omit = na.omit),
                     network.dyadcount(nw, na.omit = na.omit))
        expect_equal(network.density(lite, na.omit = na.omit, discount.bipartite = TRUE),
                     network.density(nw, na.omit = na.omit, discount.bipartite = TRUE))
      }
    }
  }
})

test_that("inherited network operators agree with network", {
  nw <- inherited_method_network()
  other <- network.initialize(4)
  add.edges(other, c(1, 3), c(3, 4))
  other %e% "weight" <- c(5, 7)
  lite <- as.networkLite(nw)
  other_lite <- as.networkLite(other)

  adjacency <- function(x, attrname = NULL) {
    as.matrix(x, matrix.type = "adjacency", attrname = attrname)
  }
  expect_equal(adjacency(!lite), adjacency(!nw))
  expect_equal(adjacency(lite & other_lite), adjacency(nw & other))
  expect_equal(adjacency(lite | other_lite), adjacency(nw | other))
  expect_equal(adjacency(lite * other_lite), adjacency(nw * other))
  expect_equal(adjacency(lite %c% other_lite), adjacency(nw %c% other))
  expect_equal(adjacency(sum(lite, other_lite, attrname = "weight"), "weight"),
               adjacency(sum(nw, other, attrname = "weight"), "weight"))
  expect_equal(adjacency(prod(lite, other_lite, attrname = "weight"), "weight"),
               adjacency(prod(nw, other, attrname = "weight"), "weight"))
})

test_that("plot uses the supplied coordinates for a networkLite", {
  nw <- inherited_method_network()
  lite <- as.networkLite(nw)
  coords <- cbind(c(0, 1, 0, 1), c(0, 0, 1, 1))
  grDevices::pdf(file = NULL)
  on.exit(grDevices::dev.off())

  result <- plot(lite, coord = coords, jitter = FALSE)
  expect_equal(result, plot(nw, coord = coords, jitter = FALSE))
  expect_equal(unname(result), coords)
})

test_that("the legacy as.tibble entry point forwards to as_tibble", {
  nw <- inherited_method_network()
  lite <- as.networkLite(nw)
  # The current tibble wrapper delegates to the explicit as_tibble method.
  result <- suppressWarnings(tibble::as.tibble(lite, attrnames = "weight"))
  expect_identical(result, tibble::as_tibble(lite, attrnames = "weight"))
  expect_equal(result, suppressWarnings(tibble::as.tibble(nw, attrnames = "weight")))
})

test_that("summary creates a summary.network but printing requires network storage", {
  nw <- inherited_method_network()
  lite <- as.networkLite(nw)
  result <- summary(lite, na.omit = FALSE, print.adj = FALSE)

  expect_s3_class(result, "summary.network")
  expect_s3_class(result, "networkLite")
  expect_false(result %n% "summary.na.omit")
  expect_false(result %n% "summary.print.adj")
  expect_error(capture.output(print(result)), "no applicable method for 'get.edge.attribute'")
  expect_identical(capture.output(print(to_network_networkLite(result))),
                   capture.output(print(summary(nw, na.omit = FALSE, print.adj = FALSE))))
})

test_that("add.edge requires network storage", {
  nw <- inherited_method_network()
  lite <- as.networkLite(nw)
  converted <- to_network_networkLite(lite)

  expect_error(add.edge(lite, 3, 4), "unimplemented type in enlargeList")
  expect_false(is.adjacent(lite, 3, 4))
  add.edge(converted, 3, 4, names.eval = "weight", vals.eval = list(7))
  add.edge(nw, 3, 4, names.eval = "weight", vals.eval = list(7))
  expect_equal(as.edgelist(converted, attrname = "weight"),
               as.edgelist(nw, attrname = "weight"))
})

test_that("edge and neighborhood queries require network storage", {
  nw <- inherited_method_network()
  lite <- as.networkLite(nw)
  converted <- to_network_networkLite(lite)

  expect_error(get.edgeIDs(lite, 1, alter = 3), "VECTOR_ELT")
  expect_error(get.edges(lite, 1, alter = 3), "VECTOR_ELT")
  expect_error(get.neighborhood(lite, 1), "VECTOR_ELT")
  expect_equal(get.edgeIDs(converted, 1, alter = 3), get.edgeIDs(nw, 1, alter = 3))
  expect_equal(get.edges(converted, 1, alter = 3), get.edges(nw, 1, alter = 3))
  expect_equal(get.neighborhood(converted, 1), get.neighborhood(nw, 1))
})

test_that("as.data.frame requires network storage for attributed networks", {
  nw <- inherited_method_network()
  lite <- as.networkLite(nw)
  converted <- to_network_networkLite(lite)

  # The default edge call can silently return an empty frame for a populated graph.
  expect_equal(nrow(as.data.frame(lite)), 0L)
  expect_error(as.data.frame(lite, unit = "vertices"), "subscript out of bounds")
  expect_equal(as.data.frame(converted), as.data.frame(nw))
  expect_equal(as.data.frame(converted, unit = "vertices"),
               as.data.frame(nw, unit = "vertices"))
})
