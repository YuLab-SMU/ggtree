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
    panels <- built$layout$layout
    expect_equal(as.character(panels$.id[match(labels$PANEL, panels$PANEL)]),
                 c(A = 'lg', B = 'lg', C = 'sm')[labels$label] |> unname())

    base <- ggtree(trees)
    named <- data.frame(.id = 'sm', node_id = 5, text = 'Small only')
    attached <- base +
        geom_cladelab(data = named, mapping = ggplot2::aes(node = node_id, label = text)) +
        ggplot2::facet_wrap(~ .id)
    new_layers <- attached$layers[seq.int(length(base$layers) + 1L, length(attached$layers))]
    expect_length(new_layers, 2L)
    expect_true(all(vapply(new_layers, function(layer) all(layer$data$.id == 'sm'), logical(1))))
    expect_no_error(ggplot2::ggplot_build(attached))

    single <- ggtree(ape::rtree(3)) + geom_cladelab(node = 5, label = 'single')
    expect_s3_class(ggplot2::ggplot_build(single), 'ggplot_built')
})
