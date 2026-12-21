## dendrogram layout must keep calendar-year labels on the reversed axis (#584)

test_that("dendrogram keeps calendar-year labels for a time-scaled tree", {
    tr <- ape::read.tree(text = "((a:1,b:2):3,(c:4,d:5):6);")
    p <- ggtree(tr, mrsd = "2013-01-01") + layout_dendrogram()
    labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
    labels <- labels[!is.na(labels)]
    expect_true(any(grepl("^20[0-9]{2}$", labels)))
    expect_false(any(grepl("^-", labels)))
})

test_that("dendrogram keeps calendar-year labels when x is a Date", {
    tr <- ape::read.tree(text = "((a:1,b:2):3,(c:4,d:5):6);")
    p <- ggtree(tr, mrsd = "2013-01-01", as.Date = TRUE) + layout_dendrogram()
    labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
    labels <- labels[!is.na(labels)]
    expect_true(any(grepl("^20[0-9]{2}$", labels)))
})

test_that("dendrogram distances are unchanged for hclust and plain trees", {
    hc <- stats::hclust(stats::dist(matrix(rnorm(20), ncol = 2)))
    p <- ggtree(hc) + layout_dendrogram()
    labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
    labels <- labels[!is.na(labels)]
    expect_false(any(grepl("^20[0-9]{2}$", labels)))
})

test_that("a treedata converted from hclust keeps the hclust height convention", {
    hc <- stats::hclust(stats::dist(matrix(1:20, ncol = 2)))
    td <- treeio::as.treedata(hc)
    p <- ggtree(td, layout = "dendrogram", ladderize = FALSE)
    expect_equal(attr(p, "meta")$bl_scale, "hclust_height")
    expect_equal(sort(as.phylo(p)$edge.length),
                 sort(ape::as.phylo(hc)$edge.length))
})
