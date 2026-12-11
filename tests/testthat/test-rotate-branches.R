## rotate() must not leave internal nodes without y, which dropped branches

test_that("rotating an internal clade keeps every branch connected", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    for (lay in c("rectangular", "fan", "circular", "daylight")) {
        p <- ggtree(tr, layout = lay)
        r <- rotate(p, 5)
        expect_false(anyNA(r$data$y), info = lay)
        expect_silent(ggplot2::ggplot_build(r))
    }
})

test_that("rotating a deep clade fills all internal y values", {
    set.seed(42)
    tr <- ape::rtree(30)
    p <- ggtree(tr)
    node <- tr$edge[which.max(ape::node.depth(tr, method = 2)), 1]
    r <- rotate(p, node)
    expect_false(anyNA(r$data$y))
    expect_equal(sort(r$data$y[r$data$isTip]), seq_len(ape::Ntip(tr)))
    expect_silent(ggplot2::ggplot_build(r))
})

test_that("rotating a clade whose parent is the root keeps the root y correct", {
    set.seed(1)
    tr <- ape::rtree(30)
    p <- ggtree(tr)
    node <- 32
    pnode <- p$data$parent[p$data$node == node]
    expect_equal(pnode, p$data$node[p$data$parent == p$data$node])
    r <- rotate(p, node)
    kids <- r$data$parent == pnode & r$data$node != pnode
    expect_equal(r$data$y[r$data$node == pnode], mean(r$data$y[kids]))
})

test_that("rotating a clade leaves pre-existing blank rows outside it alone", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr)
    p$data$y[p$data$node == 7] <- NA
    r <- rotate(p, 6)
    expect_true(is.na(r$data$y[r$data$node == 7]))
    expect_false(anyNA(r$data$y[r$data$node %in% offspring(p, 6)$node]))
})

test_that("rotated tip order is still reversed", {
    tr <- ape::read.tree(text = "((a:1,b:1):1,(c:1,d:1):1);")
    p <- ggtree(tr)
    r <- rotate(p, 5)
    ty <- r$data$y[r$data$isTip]
    expect_equal(ty, c(4, 3, 2, 1))
})
