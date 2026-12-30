# Run from the repository root after installing this branch and bench.
library(ggtree)
library(ggplot2)
old <- new.env(parent=asNamespace("ggtree"))
source(textConnection(system("git show 5c2dc73:R/gheatmap.R",intern=TRUE)),local=old)
set.seed(728)
tr <- ape::rtree(1000)
p <- ggtree(tr)
m <- matrix(runif(40000),1000,dimnames=list(tr$tip.label,paste0("v",1:40)))
build_heatmap <- function(f) suppressMessages(suppressWarnings(f(p,m,colnames=FALSE)))
tiles <- function(q) {
    z <- tail(ggplot_build(q)$data,1)[[1]]
    z <- z[order(z$x,z$y),c("x","y","fill","xmin","xmax","ymin","ymax")]
    rownames(z) <- NULL
    z
}
stopifnot(isTRUE(all.equal(tiles(build_heatmap(old$gheatmap)),tiles(build_heatmap(gheatmap)))))
print(bench::mark(base=build_heatmap(old$gheatmap),pr=build_heatmap(gheatmap),
    iterations=10,memory=FALSE,filter_gc=FALSE,check=FALSE)[,1:5])
sessionInfo()
