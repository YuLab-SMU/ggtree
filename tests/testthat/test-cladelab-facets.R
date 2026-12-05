test_that('clade labels in a multi-tree plot use their own tree and facet', {
    set.seed(1)
    lg <- dplyr::full_join(ape::rtree(5), data.frame(node = c(7, 9), clade = c('A', 'B')),
                           by = 'node')
    sm <- dplyr::full_join(ape::rtree(3), data.frame(node = 5, clade = 'C'),
                           by = 'node')
    trees <- structure(list(lg = lg, sm = sm), class = 'treedataList')
    p <- ggtree(trees) +
        geom_cladelab(data = td_filter(!is.na(clade)),
                      mapping = ggplot2::aes(node = node, label = clade)) +
        ggplot2::facet_wrap(~ .id)
    built <- ggplot2::ggplot_build(p)
    text_layers <- Filter(function(layer) 'label' %in% names(layer), built$data)
    labels <- do.call(rbind, lapply(text_layers, function(layer) layer[c('label', 'PANEL')]))
    expect_setequal(labels$label, c('A', 'B', 'C'))
    expect_equal(length(unique(labels$PANEL)), 2L)

    single <- ggtree(ape::rtree(3)) + geom_cladelab(node = 5, label = 'single')
    expect_s3_class(ggplot2::ggplot_build(single), 'ggplot_built')
})
