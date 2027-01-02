#' display root edge layer for a tree
#'
#' `geom_rootedge` is used to create a rootedge as ggtree doesn’t plot the root edge by default. 
#' 
#' @title geom_rootedge
#' @param rootedge length of rootedge; use phylo$root.edge if rootedge = NULL (default).
#' @param data providing a tidytree data frame to specify the rootedge.
#' @param ... additional parameters
#' 
#' Additional parameters can be referred to the following parameters:
#'
#' * `size`: control the width of rootedge, defaults to 0.5.
#' * `colour`: color of rootedge, defaults to black.
#' * `linetype`: the type of line, defaults to 1.
#' * `alpha`: modify colour transparency, defaults to 1.
#'
#
#' @return ggtree rootedge layer
#' @export
#' @author Guangchuang Yu
#' @references
#' 1. G Yu, DK Smith, H Zhu, Y Guan, TTY Lam (2017). ggtree: an R package for
#' visualization and annotation of phylogenetic trees with their covariates and
#' other associated data. Methods in Ecology and Evolution, 8(1):28-36.
#' <https://doi.org/10.1111/2041-210X.12628>
#' 
#' @export 
#' @examples 
#'
#' library(ggtree)
#' set.seed(123)
#' ## with root edge = 1
#' tree1 <- read.tree(text='((A:1,B:2):3,C:2):1;')
#' ggtree(tree1) + geom_tiplab() + geom_rootedge()
#' 
#' ## without root edge
#' tree2 <- read.tree(text='((A:1,B:2):3,C:2);')
#' ggtree(tree2) + geom_tiplab() + geom_rootedge()
#' 
#' ## setting root edge
#' tree2$root.edge <- 2
#' ggtree(tree2) + geom_tiplab() + geom_rootedge()
#' 
#' ## specify length of root edge for just plotting
#' ## this will ignore tree$root.edge
#' ggtree(tree2) + geom_tiplab() + geom_rootedge(rootedge = 3)
#' 
#' 
#' ## For more detailed demonstration of this function, please refer to chapter A.4.5 of 
#' ## *Data Integration, Manipulation and Visualization of Phylogenetic Trees*
#' ## <http://yulab-smu.top/treedata-book/index.html> by Guangchuang Yu.
#' 
geom_rootedge <- function(rootedge = NULL, data = NULL, ...) {
    # add isTip for checking whether the x of tree is reversed.
    mapping <- aes(x = !!sym("x"), y = !!sym("y"), xend = !!sym("x"), yend = !!sym("y"),
                    node = !!sym("node"), parent = !!sym("parent"), isTip=!!sym("isTip"))
    ## `branch.length` is only consulted when `rootedge` is not supplied, i.e.
    ## when the root edge length has to be read off the tree. Mapping it
    ## unconditionally breaks `branch.length = "none"` with a `treedata` input:
    ## `set_branch_length(., "none")` drops the edge lengths, the fortified data
    ## has no such column at all, and ggplot2 aborts with
    ## "object 'branch.length' not found" (#648). A plain `phylo` keeps the
    ## column, which is why the same call works there.
    if (is.null(rootedge)) {
        mapping <- modifyList(mapping, aes(branch.length = !!sym("branch.length")))
    }
    layer(
        stat = StatRootEdge,
        data = data,
        mapping = mapping,
        geom = "segment",
        position = "identity",
        show.legend = NA,
        params = list(rootedge = rootedge, ...),
        check.aes = FALSE,
        inherit.aes = FALSE
    )

}



StatRootEdge <- ggproto("StatRootEdge", Stat,
                        # compute_group will split subgroup according to isTip, 
                        # but the whole data should be return, so it is replaced by compute_panel.
                        compute_panel = function(self, data, scales, params, rootedge) {
                            # check whether the x of tree is reversed.
                            reverseflag <- check_reverse(data)
                            d <- data[data$parent == data$node, , drop = FALSE]
                            if (is.null(rootedge)) {
                                rootedge <- d$branch.length
                            }
                            if (is.null(rootedge) || length(rootedge) == 0L) {
                                xend <- d$x
                            } else {
                                rootedge <- rep_len(rootedge, nrow(d))
                                no_len <- is.na(rootedge)
                                xend <- d$x
                                if (any(!no_len)) {
                                    # check whether the x of tree is reversed.
                                    if (reverseflag){
                                        xend[!no_len] <- d$x[!no_len] + rootedge[!no_len]
                                    }else{
                                        xend[!no_len] <- d$x[!no_len] - rootedge[!no_len]
                                    }
                                }
                            }

                            data.frame(x = d$x, y = d$y,
                                       xend = xend, yend = d$y)

                        },
                        required_aes = c("x", "y", "xend", "yend")
                        )
