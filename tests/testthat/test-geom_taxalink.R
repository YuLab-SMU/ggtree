test_that("geom_taxalink identifies missing taxa from both input modes", {
    tree <- ape::read.tree(text = "((a:1,b:1):1,c:1);")
    p <- ggtree(tree)
    expect_error(p + geom_taxalink(taxa1 = "absent", taxa2 = "a"), "The taxa: absent")
    links <- data.frame(from = "b", to = "missing")
    expect_error(p + geom_taxalink(data = links, mapping = aes(taxa1 = from, taxa2 = to)),
                 "The taxa: missing")
    expect_error(p + geom_taxalink(taxa1 = factor("absent"), taxa2 = "missing"),
                 "The taxa: absent, missing")
    valid <- data.frame(from = "a", to = "b")
    linked <- p + geom_taxalink(data = valid, mapping = aes(taxa1 = from, taxa2 = to))
    expect_gt(length(linked$layers), length(p$layers))
    expect_gt(length((p + geom_taxalink(taxa1 = "a", taxa2 = "b"))$layers), length(p$layers))
    expect_gt(length((p + geom_taxalink(taxa1 = 1, taxa2 = 2))$layers), length(p$layers))
})
