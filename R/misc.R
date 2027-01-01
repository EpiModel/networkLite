
#' @rdname edgecount
#'
#' @title Count Edges in a `networkLite`
#'
#' @param x A `networkLite` object.
#' @param na.omit logical; omit missing edges from edge count?
#' @param ... additional arguments
#'
#' @return The number of edges (of the appropriate type) in `x`.
#'
#' @details The `network.edgecount` method provides a count of the number
#' of edges in the `networkLite`, including missing edges if
#' `na.omit = FALSE` and omitting them if `na.omit = TRUE`.
#' The `network.naedgecount` method provides a count of the
#' number of missing edges in the `networkLite`.
#'
#' @export
#'
network.edgecount.networkLite <- function(x, na.omit = TRUE, ...) {
  if (na.omit == TRUE) {
    NROW(x$el) - network.naedgecount(x)
  } else {
    NROW(x$el)
  }
}

NETWORKLITE_PRINT_HEADER <- "networkLite with properties:"

#' @rdname print
#'
#' @title Print Basic Summary of a `networkLite`
#'
#' @param x A `networkLite` object.
#' @param ... additional arguments passed to [print.network()] and
#'   [summary.network()].
#'
#' @return `print.networkLite()` returns `networkLite` invisibly.
#'
#' @export
print.networkLite <- function(x, ...) {
  cat(NETWORKLITE_PRINT_HEADER, "\n", sep = "")
  NextMethod()
}

#' @rdname print
#' @return `summary.networkLite()` returns a `summary.network` object.
#' @export
summary.networkLite <- function(x, ...) {
  o <- NextMethod()
  structure(o, class = c("summary.networkLite", class(o)))
}

#' @noRd
#' @export
print.summary.networkLite <- function(x, ...) {
  cat(NETWORKLITE_PRINT_HEADER, "\n", sep = "")
  NextMethod()
}

#' @rdname is.na
#'
#' @title Extract `networkLite` with Missing Edges Only
#'
#' @param x A `networkLite`.
#'
#' @return
#' A `networkLite` with the same network size, directedness, 
#' bipartiteness, and self-loop setting as `x`, whose edges are precisely those edges in
#' `x` that are missing in `x`. Edges in the returned
#' `networkLite` are marked as not missing.
#'
#' @export
#'
is.na.networkLite <- function(x) {
  y <- networkLite(network.size(x),
                   directed = x %n% "directed",
                   bipartite = x %n% "bipartite",
                   loops = has.loops(x))
  el <- as.edgelist(x, na.rm = FALSE)
  elna <- el[NVL(x %e% "na", logical(NROW(el))), , drop = FALSE]
  add.edges(y, elna[, 1], elna[, 2])
  y
}

#' @rdname operators
#'
#' @title Add and Subtract `networkLite`s
#'
#' @param e1,e2 `networkLite` objects
#' @return
#' For the `+` method, a `networkLite` whose edges are those
#' in either `e1` or `e2`. For the `-` method, a
#' `networkLite` whose edges are those in `e1` and not in
#' `e2`.
#' The sum allows loops if either input allows them. The difference
#' keeps the loop setting of `e1`.
#'
#' @export
#'
`+.networkLite` <- function(e1, e2) {
  if (!identical(e1 %n% "n", e2 %n% "n") ||
        !identical(e1 %n% "directed", e2 %n% "directed") ||
        !identical(e1 %n% "bipartite", e2 %n% "bipartite")) {
    stop("cannot add networkLites of differing network size, directedness, or",
         " bipartiteness")
  }

  if (any(NVL(e1 %e% "na", FALSE)) || any(NVL(e2 %e% "na", FALSE))) {
    stop("adding networkLites with missing edges is not currently supported")
  }

  if (network.edgecount(e2, na.omit = FALSE) > 0) {
    edgelist <- tibble(.tail = c(e1$el$.tail, e2$el$.tail),
                       .head = c(e1$el$.head, e2$el$.head))
    edgelist <- edgelist[!duplicated(edgelist), ]
    edgelist <- edgelist[order(edgelist$.tail, edgelist$.head), ]
  } else {
    edgelist <- tibble(.tail = e1$el$.tail, .head = e1$el$.head)
  }
  out <- networkLite(e1 %n% "n", e1 %n% "directed", e1 %n% "bipartite",
                     loops = has.loops(e1) || has.loops(e2))
  add.edges(out, edgelist$.tail, edgelist$.head)
  out
}

#' @rdname operators
#' @export
`-.networkLite` <- function(e1, e2) {
  if (!identical(e1 %n% "n", e2 %n% "n") ||
        !identical(e1 %n% "directed", e2 %n% "directed") ||
        !identical(e1 %n% "bipartite", e2 %n% "bipartite")) {
    stop("cannot subtract networkLites of differing network size,",
         " directedness, or bipartiteness")
  }

  if (any(NVL(e1 %e% "na", FALSE)) || any(NVL(e2 %e% "na", FALSE))) {
    stop("subtracting networkLites with missing edges is not currently",
         " supported")
  }

  if (network.edgecount(e2, na.omit = FALSE) > 0) {
    edgelist <- tibble(.tail = c(e2$el$.tail, e1$el$.tail),
                       .head = c(e2$el$.head, e1$el$.head))
    nd <- !duplicated(edgelist)
    edgelist <- e1$el[nd[-seq_len(network.edgecount(e2, na.omit = FALSE))], ]
    edgelist <- edgelist[order(edgelist$.tail, edgelist$.head), ]
  } else {
    edgelist <- tibble(.tail = e1$el$.tail, .head = e1$el$.head)
  }
  out <- networkLite(e1 %n% "n", e1 %n% "directed", e1 %n% "bipartite",
                     loops = has.loops(e1))
  add.edges(out, edgelist$.tail, edgelist$.head)
  out
}

#' @rdname valid.eids
#'
#' @title valid.eids
#'
#' @param x A `networkLite` object.
#' @param ... additional arguments.
#'
#' @return
#' The sequence `seq_len(network.edgecount(x, na.omit = FALSE))`.
#'
#' @details
#' Returns `seq_len(network.edgecount(x, na.omit = FALSE))`, to
#' support the edge attribute assignment operator `\%e\%<-`. Note
#' that the edge id of an edge in `x` is simply its row index
#' within `x$el`.
#'
#' @export
#'
valid.eids.networkLite <- function(x, ...) {
  seq_len(network.edgecount(x, na.omit = FALSE))
}

#' Test whether the object is a [`networkLite`]
#'
#' @param x an object
#'
#' @export
is.networkLite <- function(x) {
  inherits(x, "networkLite")
}

#' Determine if specified vertices of a network have any edges (are
#' not isolates)
#'
#' @param net a `networkLite`
#' @param v numeric vector of vertices to query
#' @param ... additional arguments, currently unused
#'
#' @export
has.edges.networkLite <- function(net, v = seq_len(network.size(net)), ...) {
  if ((n <- network.size(net)) == 0) {
    return(logical(0))
  }
  if (any(v < 1) || any(v > network.size(net)))
    stop("'v' argument must be a valid vertex id in has.edges")
  ins <- tabulate(net$el$.head, n)[v]
  outs <- tabulate(net$el$.tail, n)[v]

  #' @importFrom stats setNames
  setNames(ins + outs != 0, v)
}

#' Determine Whether Vertices Are Adjacent in a `networkLite`
#'
#' @param x A `networkLite` object.
#' @param vi,vj Vectors of vertex IDs. The shorter vector is recycled to the
#'   length of the longer one.
#' @param na.omit Logical. Should edges marked as missing be treated as absent?
#' @param ... Additional arguments.
#'
#' @return A logical vector giving the adjacency of each pair. A missing or
#'   out-of-range vertex ID gives `NA`. An edge marked as missing gives `NA`
#'   unless `na.omit = TRUE`, in which case it gives `FALSE`.
#' @details For directed networks, `vi` is the tail and `vj` is the head.
#'   For undirected networks, the order of the vertex IDs does not matter.
#' @seealso [network::is.adjacent()]
#' @export
is.adjacent.networkLite <- function(x, vi, vj, na.omit = FALSE, ...) {
  len <- max(length(vi), length(vj))
  vi <- rep_len(as.integer(vi), len)
  vj <- rep_len(as.integer(vj), len)
  size <- network.size(x)
  invalid <- is.na(vi) | is.na(vj) | vi < 1L | vj < 1L | vi > size | vj > size

  el <- x$el
  # Store the two vertex IDs as the real and imaginary parts of each key.
  if (is.directed(x)) {
    query <- complex(real = vi, imaginary = vj)
    edges <- complex(real = el$.tail, imaginary = el$.head)
  } else {
    query <- complex(real = pmin(vi, vj), imaginary = pmax(vi, vj))
    edges <- complex(real = pmin(el$.tail, el$.head),
                     imaginary = pmax(el$.tail, el$.head))
  }

  edge_na <- if (is.null(el[["na"]])) {
    logical(length(edges))
  } else {
    as.logical(get.edge.attribute(x, "na", null.na = TRUE))
  }
  missing_edge <- is.na(edge_na) | edge_na
  adjacent <- query %in% edges[!missing_edge]
  if (!na.omit && any(missing_edge)) {
    adjacent[!adjacent & query %in% edges[missing_edge]] <- NA
  }
  adjacent[invalid] <- NA
  adjacent
}

#' Obtain the Neighborhood of a Vertex in a `networkLite`
#'
#' @param x A `networkLite` object.
#' @param v A vertex ID.
#' @param type The neighborhood to compute for directed networks. Use `"out"`
#'   for outgoing edges, `"in"` for incoming edges, or `"combined"` for both.
#'   Undirected networks always use both endpoints.
#' @param na.omit Logical. Should edges marked as missing be ignored?
#' @param ... Additional arguments.
#' @return A vector of unique neighboring vertex IDs. An out-of-range or
#'   missing vertex ID gives an empty vector.
#' @seealso [network::get.neighborhood()]
#' @export
get.neighborhood.networkLite <- function(x, v, type = c("out", "in", "combined"),
                                         na.omit = TRUE, ...) {
  v <- as.integer(v)
  if (length(v) != 1L) {
    stop("`v` must specify one vertex in get.neighborhood")
  }
  if (is.na(v) || v < 1L || v > network.size(x)) {
    return(numeric(0))
  }
  type <- if (is.directed(x)) match.arg(type) else "combined"

  el <- x$el
  present <- TRUE
  if (na.omit && !is.null(el[["na"]])) {
    edge_na <- as.logical(el[["na"]])
    present <- !is.na(edge_na) & !edge_na
  }

  incoming <- if (type != "out") el$.tail[which(el$.head == v & present)]
  outgoing <- if (type != "in") el$.head[which(el$.tail == v & present)]
  unique(as.integer(c(incoming, outgoing)))
}
