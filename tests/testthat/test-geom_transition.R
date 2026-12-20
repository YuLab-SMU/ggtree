transition_plot <- function(layout = "rectangular") {
    tree <- ape::read.tree(text = "((A:1,B:1):1,(C:1,D:1):1);")
    p <- ggtree(tree, layout = layout)
    p$data$state <- 1
    c_tip <- which(p$data$isTip & p$data$label == "C")
    p$data$state[c_tip] <- 2
    cd_parent <- p$data$parent[c_tip]
    p$data$state[p$data$node == cd_parent] <- 2
    p
}

transition_layer_data <- function(p) {
    for (l in p$layers) {
        if (is.data.frame(l$data) && all(c(".from", ".to") %in% names(l$data))) {
            return(l$data)
        }
    }
    NULL
}

test_that("geom_transition draws one segment per state change", {
    p <- transition_plot()
    q <- p + geom_transition("state")
    d <- transition_layer_data(q)
    expect_equal(nrow(d), 2)
    expect_setequal(paste(d$.from, d$.to, sep = "->"),
                    c("1->2", "2->1"))
})

test_that("geom_transition builds on circular, fan and inward_circular layouts", {
    for (layout in c("circular", "fan", "inward_circular")) {
        p <- transition_plot(layout)
        q <- p + geom_transition("state")
        expect_silent(ggplot2::ggplot_build(q))
    }
})

test_that("geom_transition rejects unsupported layouts and non-ggtree data", {
    p <- ggtree(ape::rtree(4), layout = "tidy")
    p$data$state <- "A"
    expect_error(p + geom_transition("state"),
                 "supports rectangular, circular, fan and inward_circular layouts")
    expect_error(ggplot2::ggplot() + geom_transition("state"),
                 "should be a ggtree plot object")
})

test_that("geom_transition filters on prob and min_prob", {
    p <- transition_plot()
    p$data$support <- 1
    d_tip <- which(p$data$isTip & p$data$label == "D")
    p$data$support[d_tip] <- 0.2

    q_all <- p + geom_transition("state", prob = "support", min_prob = 0)
    expect_equal(nrow(transition_layer_data(q_all)), 2)

    q_hi <- p + geom_transition("state", prob = "support", min_prob = 0.5)
    d <- transition_layer_data(q_hi)
    expect_equal(nrow(d), 1)
    expect_equal(d$.from, 1)
    expect_equal(d$.to, 2)

    expect_error(p + geom_transition("state", prob = "missing"),
                 "was not found in the tree data")
    expect_error(p + geom_transition("missing"),
                 "was not found in the tree data")
})

test_that("geom_transition with geom = 'curve' and label = TRUE", {
    p <- transition_plot()
    q <- p + geom_transition("state", geom = "curve", label = TRUE)
    geoms <- vapply(q$layers, function(l) class(l$geom)[1], character(1))
    expect_true("GeomCurve" %in% geoms)
    expect_true("GeomText" %in% geoms)
    expect_silent(ggplot2::ggplot_build(q))
})

test_that("transition_summary counts, proportions and matrix agree", {
    p <- transition_plot()
    s <- transition_summary(p, "state")
    expect_equal(names(s), c("from", "to", "count", "proportion"))
    expect_equal(nrow(s), 2)
    expect_equal(sum(s$count), 2)
    expect_equal(sum(s$proportion), 1)
    expect_equal(s$count[1], 1L)

    m <- transition_summary(p, "state", as_matrix = TRUE)
    expect_true(is.matrix(m))
    expect_equal(m["1", "2"], 1)
    expect_equal(m["2", "1"], 1)
    expect_equal(as.numeric(m), c(0, 1, 1, 0))
})

test_that("transition_summary accepts treedata, ggtree and data.frame inputs", {
    p <- transition_plot()
    df <- p$data
    s_df <- transition_summary(df, "state")
    s_gg <- transition_summary(p, "state")

    tree <- ape::read.tree(text = "((A:1,B:1):1,(C:1,D:1):1);")
    td <- treeio::as.treedata(tree)
    nd <- data.frame(node = p$data$node, state = p$data$state)
    td@data <- tidytree::as_tibble(nd)
    s_td <- transition_summary(td, "state")

    expect_equal(s_df, s_gg)
    expect_equal(s_df, s_td)
    expect_error(transition_summary(p, "missing"),
                 "was not found in the tree data")
    expect_error(transition_summary(list(), "state"),
                 "should be a treedata object")
})
