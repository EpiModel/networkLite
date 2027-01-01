inherited_method_network <- function(directed = TRUE, bipartite = FALSE, loops = FALSE) {
  nw <- network.initialize(4, directed = directed, bipartite = bipartite, loops = loops)
  if (loops) {
    add.edges(nw, c(1, 1, 2, 2), c(1, 3, 2, 4))
    nw %e% "weight" <- c(4, 2, 6, 3)
  } else {
    add.edges(nw, c(1, 2), c(3, 4))
    nw %e% "weight" <- c(2, 3)
  }
  nw %v% "group" <- c("a", "a", "b", "b")
  nw
}

test_that("inherited network predicates and counts agree with network", {
  for (directed in c(TRUE, FALSE)) {
    for (bipartite in list(FALSE, 2L)) {
      for (loops in if (bipartite) FALSE else c(FALSE, TRUE)) {
        nw <- inherited_method_network(directed, bipartite, loops)
        nw %e% "na" <- if (loops) c(FALSE, FALSE, TRUE, TRUE) else c(FALSE, TRUE)
        lite <- as.networkLite(nw)

        expect_identical(is.directed(lite), directed)
        expect_identical(is.bipartite(lite), bipartite > 0)
        expect_identical(has.loops(lite), loops)
        expect_equal(network.size(lite), 4L)
        expect_equal(network.naedgecount(lite), network.naedgecount(nw))
        for (na.omit in c(TRUE, FALSE)) {
          if (!na.omit)
            expect_equal(network.naedgecount(lite),
                         network.naedgecount(nw))
          expect_equal(network.dyadcount(lite, na.omit = na.omit),
                       network.dyadcount(nw, na.omit = na.omit))
          expect_equal(network.density(lite, na.omit = na.omit, discount.bipartite = TRUE),
                       network.density(nw, na.omit = na.omit, discount.bipartite = TRUE))
        }
      }
    }
  }
})

test_that("inherited network operators agree with network", {
  adjacency <- function(x, attrname = NULL) {
    as.matrix(x, matrix.type = "adjacency", attrname = attrname)
  }

  for (loops in c(FALSE, TRUE)) {
    nw <- inherited_method_network(loops = loops)
    other <- network.initialize(4, loops = loops)
    if (loops) {
      add.edges(other, c(1, 1, 3, 3), c(1, 3, 3, 4))
      other %e% "weight" <- c(8, 5, 9, 7)
    } else {
      add.edges(other, c(1, 3), c(3, 4))
      other %e% "weight" <- c(5, 7)
    }
    lite <- as.networkLite(nw)
    other_lite <- as.networkLite(other)

    expect_equal(adjacency(!lite), adjacency(!nw))
    expect_equal(adjacency(lite & other_lite), adjacency(nw & other))
    expect_equal(adjacency(lite | other_lite), adjacency(nw | other))
    expect_equal(adjacency(lite * other_lite), adjacency(nw * other))
    expect_equal(adjacency(lite %c% other_lite), adjacency(nw %c% other))
    expect_equal(adjacency(sum(lite, other_lite, attrname = "weight"), "weight"),
                 adjacency(sum(nw, other, attrname = "weight"), "weight"))
    expect_equal(adjacency(prod(lite, other_lite, attrname = "weight"), "weight"),
                 adjacency(prod(nw, other, attrname = "weight"), "weight"))
  }
})

test_that("plot uses the supplied coordinates for a networkLite", {
  coords <- cbind(c(0, 1, 0, 1), c(0, 0, 1, 1))
  grDevices::pdf(file = NULL)
  on.exit(grDevices::dev.off())

  for (loops in c(FALSE, TRUE)) {
    nw <- inherited_method_network(loops = loops)
    lite <- as.networkLite(nw)
    result <- plot(lite, coord = coords, jitter = FALSE)
    expect_equal(result, plot(nw, coord = coords, jitter = FALSE))
    expect_equal(unname(result), coords)
  }
})

test_that("the legacy as.tibble entry point forwards to as_tibble", {
  for (loops in c(FALSE, TRUE)) {
    nw <- inherited_method_network(loops = loops)
    lite <- as.networkLite(nw)
    # The current tibble wrapper delegates to the explicit as_tibble method.
    result <- suppressWarnings(tibble::as.tibble(lite, attrnames = "weight"))
    expect_identical(result, tibble::as_tibble(lite, attrnames = "weight"))
    expect_equal(result, suppressWarnings(tibble::as.tibble(nw, attrnames = "weight")))
  }
})

test_that("print.network, summary.network, and print.summary.network work", {
  for (loops in c(FALSE, TRUE)) {
    nw <- inherited_method_network(loops = loops)
    lite <- as.networkLite(nw)
    result <- summary(lite)

    expect_s3_class(result, "summary.network")
    expect_s3_class(result, "networkLite")
    expect_true(result %n% "summary.na.omit")
    expect_true(result %n% "summary.print.adj")
    # Identical except for the header:
    expect_identical(capture.output(print(lite)),
                     c(NETWORKLITE_PRINT_HEADER,
                       capture.output(print(nw))))
    expect_identical(capture.output(print(result)),
                     c(NETWORKLITE_PRINT_HEADER,
                       capture.output(print(summary(nw)))))
  }
})

test_that("edge queries require network storage", {
  for (loops in c(FALSE, TRUE)) {
    nw <- inherited_method_network(loops = loops)
    lite <- as.networkLite(nw)
    converted <- to_network_networkLite(lite)

    for (alter in if (loops) c(1, 3) else 3) {
      expect_error(get.edgeIDs(lite, 1, alter = alter), "VECTOR_ELT")
      expect_error(get.edges(lite, 1, alter = alter), "VECTOR_ELT")
      expect_equal(get.edgeIDs(converted, 1, alter = alter), get.edgeIDs(nw, 1, alter = alter))
      expect_equal(get.edges(converted, 1, alter = alter), get.edges(nw, 1, alter = alter))
    }
  }
})

test_that("as.data.frame requires network storage for attributed networks", {
  for (loops in c(FALSE, TRUE)) {
    nw <- inherited_method_network(loops = loops)
    lite <- as.networkLite(nw)
    converted <- to_network_networkLite(lite)

    # The default edge call can silently return an empty frame for a populated graph.
    expect_equal(nrow(as.data.frame(lite)), 0L)
    expect_error(as.data.frame(lite, unit = "vertices"), "subscript out of bounds")
    expect_equal(as.data.frame(converted), as.data.frame(nw))
    expect_equal(as.data.frame(converted, unit = "vertices"),
                 as.data.frame(nw, unit = "vertices"))
  }
})
