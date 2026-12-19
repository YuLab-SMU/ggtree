## Tests for ggnetwork() and geom_hybrid_edge().
## These need the dev tidytree::tidynetwork() and treelayout::network_layout();
## skip cleanly when an older installed version does not provide them.

.ggnetwork_has_prereqs <- function() {
    if (!requireNamespace("tidytree", quietly = TRUE) ||
        !exists("tidynetwork", envir = asNamespace("tidytree"), inherits = FALSE))
        return(FALSE)
    if (!requireNamespace("treelayout", quietly = TRUE) ||
        !exists("network_layout", envir = asNamespace("treelayout"), inherits = FALSE))
        return(FALSE)
    TRUE
}

skip_network_prereqs <- function() {
    if (!.ggnetwork_has_prereqs())
        testthat::skip("tidytree::tidynetwork / treelayout::network_layout unavailable")
}

## Realistic split fixture from phangorn::neighborNet, converted locally so the
## tests do not depend on the dev treeio as.tidynetwork() method.
split_network_from_neighborNet <- function(seed = 1, n = 8) {
    testthat::skip_if_not_installed("phangorn")
    set.seed(seed)
    m <- matrix(stats::runif(n * n), n, n)
    m <- (m + t(m)) / 2
    diag(m) <- 0
    netw <- phangorn::neighborNet(stats::as.dist(m))

    ntips <- length(netw$tip.label)
    nnode <- netw$Nnode
    ids <- seq_len(as.integer(ntips + nnode))
    node_label <- rep(NA_character_, length(ids))
    node_label[seq_len(ntips)] <- as.character(netw$tip.label)
    if (!is.null(netw$node.label))
        node_label[seq_len(nnode) + ntips] <- as.character(netw$node.label)
    nodes <- data.frame(node = ids, label = node_label,
                        isTip = ids <= ntips,
                        is_hybrid = rep(FALSE, length(ids)))
    edge <- netw$edge
    edges <- data.frame(
        from = as.integer(edge[, 1L]),
        to = as.integer(edge[, 2L]),
        length = if (is.null(netw$edge.length)) rep(NA_real_, nrow(edge))
                 else as.numeric(netw$edge.length),
        gamma = rep(NA_real_, nrow(edge)),
        edge_type = rep("split", nrow(edge))
    )
    if (!is.null(netw$splitIndex))
        edges$split_id <- as.integer(netw$splitIndex)
    tidytree::tidynetwork(nodes, edges, type = "split",
                          rooted = FALSE, directed = FALSE,
                          splits = netw$splits)
}

## non-canonical node ids, root last among internals, one hybrid node
one_hybrid_network <- function() {
    nodes <- data.frame(
        node  = c(101L, 102L, 103L, 201L, 202L, 203L, 301L, 999L),
        label = c("t101", "t102", "t103", "i201", "i202", "i203", "h301", "root")
    )
    edges <- data.frame(
        from      = c(999L, 201L, 201L, 202L, 202L, 301L, 203L, 201L),
        to        = c(201L, 101L, 202L, 102L, 301L, 103L, 301L, 203L),
        length    = c(1, 2, 1, 3, 1, 2, 4, 1),
        gamma     = c(NA, NA, NA, NA, 0.7, NA, 0.3, NA),
        edge_type = c("tree", "tree", "tree", "tree", "hybrid_major",
                      "tree", "hybrid_minor", "tree")
    )
    tidytree::tidynetwork(nodes, edges)
}

tree_only_network <- function() {
    nodes <- data.frame(node = c(101L, 102L, 201L, 999L),
                        label = c("t101", "t102", "i201", "root"))
    edges <- data.frame(from = c(999L, 201L, 201L),
                        to   = c(201L, 101L, 102L),
                        length = c(1, 2, 3))
    tidytree::tidynetwork(nodes, edges)
}

two_hybrid_network <- function() {
    nodes <- data.frame(
        node  = c(101L, 102L, 103L, 104L,
                  201L, 202L, 203L, 204L, 301L, 302L, 999L),
        label = c("t101", "t102", "t103", "t104",
                  "i201", "i202", "i203", "i204", "h301", "h302", "root")
    )
    edges <- data.frame(
        from = c(999L, 201L, 201L, 202L, 202L, 203L, 201L, 301L,
                 202L, 204L, 201L, 302L),
        to   = c(201L, 101L, 202L, 102L, 301L, 301L, 203L, 103L,
                 302L, 302L, 204L, 104L),
        length = c(1, 2, 1, 3, 1, 4, 1, 2, 1, 4, 1, 2),
        gamma = c(NA, NA, NA, NA, 0.7, 0.3, NA, NA,
                  0.6, 0.4, NA, NA),
        edge_type = c("tree", "tree", "tree", "tree", "hybrid_major",
                      "hybrid_minor", "tree", "tree",
                      "hybrid_major", "hybrid_minor", "tree", "tree")
    )
    tidytree::tidynetwork(nodes, edges)
}

split_network <- function() {
    nodes <- data.frame(node = 1:4, label = c("a", "b", "c", "d"))
    edges <- data.frame(from = c(1L, 2L, 3L), to = c(3L, 3L, 4L))
    tidytree::tidynetwork(nodes, edges, type = "split", rooted = FALSE,
                          directed = FALSE, splits = list(c(1L, 2L)))
}

## geom_curve layers in the plot / in ggplot_build()$data
hybrid_layer_indices <- function(p) {
    which(vapply(p$layers,
                 function(ly) inherits(ly$geom, "GeomCurve"),
                 logical(1)))
}

hybrid_built_data <- function(p) {
    b <- ggplot2::ggplot_build(p)
    b$data[hybrid_layer_indices(p)]
}

split_layer_indices <- function(p) {
    which(vapply(p$layers,
                 function(ly) inherits(ly$geom, "GeomSegment"),
                 logical(1)))
}

## ggplot2 4.0 implements coord_fixed() as a CoordCartesian with ratio = 1.
uses_fixed_coord <- function(p) {
    inherits(p$coordinates, "CoordFixed") ||
        (inherits(p$coordinates, "CoordCartesian") &&
         isTRUE(p$coordinates$ratio == 1))
}

test_that("ggnetwork builds a one-hybrid network with non-canonical ids", {
    skip_network_prereqs()
    net <- one_hybrid_network()
    p <- ggnetwork(net)

    expect_true(inherits(p, "ggplot"))
    expect_true(inherits(p, "ggnetwork"))
    expect_true(is.data.frame(p$data))
    expect_true(all(c("node", "parent", "x", "y", "isTip", "label") %in%
                    names(p$data)))
    expect_identical(attr(p$data, "layout"), "rectangular")
    expect_identical(treelayout::get_layout(p), "rectangular")

    b <- ggplot2::ggplot_build(p)
    expect_true(inherits(b, "ggplot_built"))

    nl <- treelayout::network_layout(net)
    minor <- nl$edges[nl$edges$edge_type == "hybrid_minor", ]
    expect_equal(nrow(minor), 1L)

    hdata <- hybrid_built_data(p)
    expect_equal(length(hdata), 1L)
    d <- hdata[[1]]
    expect_equal(nrow(d), nrow(minor))
    expect_equal(d$x, minor$from_x)
    expect_equal(d$y, minor$from_y)
    expect_equal(d$xend, minor$to_x)
    expect_equal(d$yend, minor$to_y)
})

test_that("tree-only network (zero hybrids) builds without error", {
    skip_network_prereqs()
    net <- tree_only_network()
    expect_true(all(!net$nodes$is_hybrid))

    p <- ggnetwork(net)
    expect_true(inherits(p, "ggplot"))
    expect_true(inherits(ggplot2::ggplot_build(p), "ggplot_built"))

    hdata <- hybrid_built_data(p)
    expect_equal(length(hdata), 1L)
    expect_equal(nrow(hdata[[1]]), 0L)
})

test_that("all hybrid_minor edges appear for multiple hybrids", {
    skip_network_prereqs()
    net <- two_hybrid_network()
    p <- ggnetwork(net)

    nl <- treelayout::network_layout(net)
    minor <- nl$edges[nl$edges$edge_type == "hybrid_minor", ]
    expect_equal(nrow(minor), 2L)

    hdata <- hybrid_built_data(p)
    expect_equal(length(hdata), 1L)
    d <- hdata[[1]]
    expect_equal(nrow(d), nrow(minor))
    expect_setequal(round(d$x, 8), round(minor$from_x, 8))
    expect_setequal(round(d$y, 8), round(minor$from_y, 8))
    expect_setequal(round(d$xend, 8), round(minor$to_x, 8))
    expect_setequal(round(d$yend, 8), round(minor$to_y, 8))
})

test_that("geom_hybrid_edge can be re-added with custom styling", {
    skip_network_prereqs()
    net <- one_hybrid_network()
    p <- ggnetwork(net)

    ## no data argument: the edge table is recovered from the plot, even after
    ## another layer was added first
    p2 <- p + ggplot2::geom_point() +
          geom_hybrid_edge(colour = "red", curvature = 0.3)
    b <- ggplot2::ggplot_build(p2)
    expect_true(inherits(b, "ggplot_built"))

    idx <- hybrid_layer_indices(p2)
    expect_equal(length(idx), 2L)
    expect_equal(p2$layers[[idx[2]]]$geom_params$curvature, 0.3)

    d <- b$data[[idx[2]]]
    expect_equal(nrow(d), 1L)
    expect_true(all(d$colour == "red"))
    minor <- treelayout::network_layout(net)$edges
    minor <- minor[minor$edge_type == "hybrid_minor", ]
    expect_equal(d$x, minor$from_x)
    expect_equal(d$y, minor$from_y)
    expect_equal(d$xend, minor$to_x)
    expect_equal(d$yend, minor$to_y)

    ## explicitly supplied data takes precedence over the stored table
    edges <- treelayout::network_layout(net)$edges
    minor <- edges[edges$edge_type == "hybrid_minor", ]
    p3 <- ggplot2::ggplot(p$data, ggplot2::aes(x, y)) +
          geom_hybrid_edge(data = minor, colour = "blue")
    d3 <- ggplot2::ggplot_build(p3)$data[[1]]
    expect_equal(nrow(d3), 1L)
    expect_true(all(d3$colour == "blue"))
})

test_that("existing ggtree geoms layer on and build", {
    skip_network_prereqs()
    p <- ggnetwork(one_hybrid_network())
    b <- ggplot2::ggplot_build(p + geom_tiplab() + geom_tippoint())
    expect_true(inherits(b, "ggplot_built"))
})

test_that("invalid inputs fail clearly", {
    skip_network_prereqs()
    expect_error(ggnetwork(ape::rtree(5)), "tidynetwork")

    net <- one_hybrid_network()
    expect_error(ggnetwork(net, layout = "circular"), "layout")
    expect_error(ggnetwork(net, branch.length = "bad"), "branch.length")
    expect_error(ggnetwork(split_network()), "split_id")

    base <- ggplot2::ggplot(data.frame(x = 1, y = 1), ggplot2::aes(x, y))
    expect_error(base + geom_hybrid_edge(), "edge table")
    expect_error(base + geom_split_edge(), "edge table")
})

test_that("branch.length is forwarded and changes x coordinates", {
    skip_network_prereqs()
    net <- one_hybrid_network()
    p1 <- ggnetwork(net, branch.length = "length")
    p2 <- ggnetwork(net, branch.length = "none")

    expect_false(identical(p1$data$x, p2$data$x))
    expect_true(inherits(ggplot2::ggplot_build(p2), "ggplot_built"))
})

test_that("slanted layout is supported", {
    skip_network_prereqs()
    net <- one_hybrid_network()
    p <- ggnetwork(net, layout = "slanted")

    expect_true(inherits(p, "ggplot"))
    expect_true(inherits(p, "ggnetwork"))
    expect_identical(attr(p$data, "layout"), "slanted")
    expect_identical(treelayout::get_layout(p), "slanted")

    b <- ggplot2::ggplot_build(p)
    expect_true(inherits(b, "ggplot_built"))

    nl <- treelayout::network_layout(net, layout = "slanted")
    expect_equal(p$data$x, nl$nodes$x)
    expect_equal(p$data$y, nl$nodes$y)

    ## in the slanted layout the default hybrid layer is straight
    idx <- hybrid_layer_indices(p)
    expect_equal(p$layers[[idx[1]]]$geom_params$curvature, 0)
})

test_that("split network builds and draws all split edges", {
    skip_network_prereqs()
    net <- split_network_from_neighborNet()
    p <- ggnetwork(net)

    expect_true(inherits(p, "ggplot"))
    expect_true(inherits(p, "ggnetwork"))
    expect_true(is.data.frame(p$data))
    expect_identical(attr(p$data, "layout"), "equal_angle")
    expect_identical(treelayout::get_layout(p), "equal_angle")
    expect_true(all(is.finite(p$data$x)))
    expect_true(all(is.finite(p$data$y)))
    expect_true(uses_fixed_coord(p))

    b <- ggplot2::ggplot_build(p)
    expect_true(inherits(b, "ggplot_built"))

    nl <- treelayout::network_layout(net)
    idx <- split_layer_indices(p)
    expect_equal(length(idx), 1L)
    d <- b$data[[idx]]
    expect_equal(nrow(d), nrow(nl$edges))
    expect_equal(d$x, nl$edges$from_x)
    expect_equal(d$y, nl$edges$from_y)
    expect_equal(d$xend, nl$edges$to_x)
    expect_equal(d$yend, nl$edges$to_y)

    p_none <- ggnetwork(net, branch.length = "none")
    expect_true(inherits(ggplot2::ggplot_build(p_none), "ggplot_built"))
    expect_false(identical(p$data$x, p_none$data$x))
})

test_that("geom_split_edge can be re-added with custom styling", {
    skip_network_prereqs()
    net <- split_network_from_neighborNet()
    p <- ggnetwork(net)

    p2 <- p + ggplot2::geom_point() + geom_split_edge(colour = "red")
    b <- ggplot2::ggplot_build(p2)
    expect_true(inherits(b, "ggplot_built"))

    idx <- split_layer_indices(p2)
    expect_equal(length(idx), 2L)
    d <- b$data[[idx[2]]]
    edges <- treelayout::network_layout(net)$edges
    expect_equal(nrow(d), nrow(edges))
    expect_true(all(d$colour == "red"))
    expect_equal(d$x, edges$from_x)
    expect_equal(d$y, edges$from_y)
    expect_equal(d$xend, edges$to_x)
    expect_equal(d$yend, edges$to_y)

    p3 <- ggplot2::ggplot(p$data, ggplot2::aes(x, y)) +
        geom_split_edge(data = edges, colour = "blue")
    d3 <- ggplot2::ggplot_build(p3)$data[[1]]
    expect_equal(nrow(d3), nrow(edges))
    expect_true(all(d3$colour == "blue"))
})

test_that("split network works with ggtree geoms and validates layout", {
    skip_network_prereqs()
    net <- split_network_from_neighborNet()
    p <- ggnetwork(net)

    b <- ggplot2::ggplot_build(p + geom_tiplab() + geom_tippoint())
    expect_true(inherits(b, "ggplot_built"))

    expect_error(ggnetwork(net, layout = "rectangular"), "equal_angle")
    expect_error(ggnetwork(net, layout = "slanted"), "equal_angle")
})
