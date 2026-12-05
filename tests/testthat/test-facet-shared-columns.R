test_that('facet plots prefer supplied data for duplicated annotation columns', {
    tr <- ape::read.tree(text = '((a:1,b:1):1,(c:1,d:1):1);')
    md <- data.frame(genome = tr$tip.label, score = seq_len(4))
    dd <- transform(md, score = score + 10)
    p <- ggtree(tr) %<+% md
    q <- facet_plot(p, panel = 'trait', data = dd, geom = ggplot2::geom_point,
                    mapping = ggplot2::aes(x = score))
    layer <- ggplot2::ggplot_build(q)$data[[length(q$layers)]]
    expect_equal(sort(layer$x), sort(dd$score))
})
