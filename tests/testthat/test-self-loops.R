test_that("self-loops require opt-in in edge lists and edge insertion", {
  el <- cbind(c(1L, 1L), c(1L, 2L))
  expect_error(networkLite(el, net_attr = list(n = 3)), "Loops require")
  expect_error(networkLite(el, net_attr = list(n = 3, bipartite = 1, loops = TRUE)),
               "Loops require")

  x <- networkLite(3)
  expect_false(has.loops(x))
  expect_error(add.edges(x, el[, 1], el[, 2]), "Loops require")
  expect_equal(network.edgecount(x), 0)

  bipartite <- networkLite(3, bipartite = 1, loops = TRUE)
  expect_error(add.edge(bipartite, 1, 1), "Loops require")

  for (directed in c(FALSE, TRUE)) {
    attrs <- list(n = 3, directed = directed, loops = TRUE)
    from_matrix <- networkLite(el, net_attr = attrs)
    from_tibble <- networkLite(as.edgelist(from_matrix, output = "tibble"))
    expect_identical(as.edgelist(from_tibble), as.edgelist(from_matrix))

    x <- networkLite_initialize(3, directed = directed, loops = TRUE)
    add.edges(x, el[, 1], el[, 2])
    add.edge(x, 3, 3)
    add.edge(x, 3, 3)
    expect_error(add.edge(x, 3, 3, edge.check = TRUE), "already exists")
    expect_equal(network.edgecount(x), 3)
    expect_true(is.adjacent(x, 1, 1))
    expect_identical(get.neighborhood(x, 3), 3L)

    one_loop <- networkLite(3, directed = directed, loops = TRUE)
    add.edge(one_loop, 2, 2)
    expect_equal(unname(as.matrix(one_loop)), diag(c(0, 1, 0)))
  }
})

test_that("matrix replacement retains diagonals in networks that allow loops", {
  m <- diag(c(2, 0, -3))
  m[1, 2] <- 4
  m[2, 1] <- 5
  for (directed in c(FALSE, TRUE)) {
    x <- networkLite(3, directed = directed, loops = TRUE)
    x[,] <- m
    expect_equal(unname(diag(as.matrix(x))), c(1, 0, 1))
    x[, , names.eval = "weight", add.edges = TRUE] <- m
    expected <- m
    if (!directed) {
      expected[2, 1] <- expected[1, 2]
    }
    expect_equal(unname(as.matrix(x, attrname = "weight")), expected)

    no_loops <- networkLite(3, directed = directed)
    no_loops[,] <- m
    expect_equal(unname(diag(as.matrix(no_loops))), numeric(3))
    no_loops[, , names.eval = "weight", add.edges = TRUE] <- m
    diag(expected) <- 0
    expect_equal(unname(as.matrix(no_loops, attrname = "weight")), expected)
  }
})

test_that("loop conversion and incidence matrices agree with network", {
  for (directed in c(FALSE, TRUE)) {
    nw <- network.initialize(3, directed = directed, loops = TRUE)
    add.edges(nw, c(1, 1, 3), c(1, 2, 3), edge.check = TRUE)
    nw %e% "weight" <- c(2, 3, 4)
    nw %e% "na" <- c(FALSE, FALSE, TRUE)
    x <- as.networkLite(nw)
    round_trip <- to_network_networkLite(x)

    expect_true(has.loops(round_trip))
    expect_identical(as.edgelist(round_trip, "weight", na.rm = FALSE),
                     as.edgelist(nw, "weight", na.rm = FALSE))
    expect_equal(network.dyadcount(x), network.dyadcount(nw))
    expect_equal(network.density(x), network.density(nw))
    expect_identical(as.matrix(x, "incidence", "weight"),
                     as.matrix(nw, "incidence", "weight"))
    expect_true(is.na(is.adjacent(x, 3, 3)))
  }
})

test_that("derived networks preserve the appropriate loop setting", {
  x <- networkLite(3, loops = TRUE)
  y <- networkLite(3)
  add.edges(x, c(1, 2), c(1, 2))

  expect_true(has.loops(y + x))
  expect_true(is.adjacent(y + x, 1, 1))
  expect_true(has.loops(x - x))
  expect_equal(network.edgecount(x - x), 0)
  expect_false(has.loops(y - x))

  x %v% "group" <- rep("a", 3)
  expect_equal(as.numeric(mixingmatrix(x, "group")), 2)

  x %e% "na" <- c(FALSE, TRUE)
  missing_edges <- is.na(x)
  expect_true(has.loops(missing_edges))
  expect_identical(is.adjacent(missing_edges, 1:2, 1:2), c(FALSE, TRUE))
})
