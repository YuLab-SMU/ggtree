##' drawing phylogenetic tree from phylo object
##'
##'
##' @title ggtree
##' @inheritParams geom_tree
##' @param tr phylo object
##' @param open.angle opening angle of the fan in degrees, a single number in
##' `[0, 360)`, only used when `layout = "fan"`. See [open_tree()] for how the
##' opening is bounded by the widest gap between adjacent tips.
##' @param mrsd most recent sampling date
##' @param as.Date logical whether using Date class in time tree
##' @param yscale y scale
##' @param yscale_mapping yscale mapping for category variable
##' @param ladderize logical (default `TRUE`). Should the tree be re-organized to have a 'ladder'
##' aspect?
##' @param right logical. If `ladderize = TRUE`, should the ladder have the smallest clade on the
##' right-hand side? See [ape::ladderize()] for more information. 
##' @param branch.length variable for scaling branch, if 'none' draw cladogram
##' @param root.position position of the root node (default = 0)
##' @param xlim x limits, only works for 'inward_circular' layout
##' @param layout.params list, the parameters of layout, when layout is a function.
##' \code{as.graph=TRUE} and \code{layout} is a function, the coordinate will be re-calculated 
##' as a \code{igraph} object, if \code{as.graph=FALSE} and \code{layout}, the coordinate will be
##' re-calculated keep original object \code{phylo} or \code{treedata}. 
##' @param hang numeric The fraction of the tree plot height by which labels should hang 
##' below the rest of the plot. A negative value will cause the labels to hang down from 0. This
##' parameter only work with the 'dendrogram' layout for 'hclust' like class, default is 0.1.
##' @param turns number of revolutions, only used when `layout = "spiral"`, see
##' [ggfun::coord_spiral()]
##' @param pitch radial distance gained per revolution in units of the tree
##' height, only used when `layout = "spiral"`; 1 puts one tree height between
##' two whorls
##' @param crown.ratio radius of the semicircular crown as a fraction of the
##' layout height, only used when `layout = "crown"`, see [coord_crown()]
##' @return tree
##' @importFrom ggplot2 ggplot
##' @importFrom ggplot2 xlab
##' @importFrom ggplot2 ylab
##' @importFrom ggplot2 annotate
##' @importFrom ggplot2 scale_x_reverse
##' @importFrom ggplot2 ylim
##' @importFrom ggplot2 coord_flip
##' @importFrom ggplot2 coord_polar
##' @export
##' @author Yu Guangchuang
##' @seealso [geom_tree()]
##' @references 1. G Yu, TTY Lam, H Zhu, Y Guan (2018). Two methods for mapping and visualizing associated data
##' on phylogeny using ggtree. Molecular Biology and Evolution, 35(2):3041-3043.
##' <https://doi.org/10.1093/molbev/msy194>
##'
##' 2. G Yu, DK Smith, H Zhu, Y Guan, TTY Lam (2017). ggtree: an R package for
##' visualization and annotation of phylogenetic trees with their covariates and
##' other associated data. Methods in Ecology and Evolution, 8(1):28-36.
##' <https://doi.org/10.1111/2041-210X.12628>
##'     
##' For more information, please refer to 
##' *Data Integration, Manipulation and Visualization of Phylogenetic Trees*
##' <http://yulab-smu.top/treedata-book/index.html> by Guangchuang Yu.
##' @examples
##' require(ape) 
##' tr <- rtree(10)
##' ggtree(tr)
ggtree <- function(tr,
                   mapping        = NULL,
                   layout         = "rectangular",
                   open.angle     = 0,
                   mrsd           = NULL,
                   as.Date        = FALSE,
                   yscale         = "none",
                   yscale_mapping = NULL,
                   ladderize      = TRUE,
                   right          = FALSE,
                   branch.length  = "branch.length",
                   root.position  = 0,
                   xlim = NULL,
                   layout.params = list(as.graph = TRUE),
                   hang = .1,
                   turns = 3,
                   pitch = 1.15,
                   crown.ratio = 0.3,
                   ...) {

    # "spiral" is not a layout of its own: the coordinates are the rectangular
    # ones and the winding is done by coord_spiral() at the end, so every
    # layer that is added later is drawn on the spiral as well.
    spiral_layout <- is.character(layout) && length(layout) == 1 &&
                     identical(layout, "spiral")
    if (spiral_layout) {
        layout <- "rectangular"
    }
    crown_layout <- is.character(layout) && length(layout) == 1 &&
                    identical(layout, "crown")
    if (crown_layout) {
        layout <- "rectangular"
    }

    # Validate a layout name. A function is not an error here: it is how an
    # external layout (igraph, ...) is passed in, see .check.graph.layout().
    # The list of valid names lives in treelayout, which also validates
    # `layout` again in fortify(); this check only exists to keep the
    # "invalid name" error on the ggtree() call itself.
    trash <- try(silent = TRUE,
                 expr = {
                   layout %<>% match.arg(choices = treelayout::layout_names())
                  }
             )

    dd <- .check.graph.layout(tr, trash, layout, layout.params)
    if (inherits(trash, "try-error") && !is.null(dd)){
        ## An external layout supplied its own coordinates, which replace the
        ## x/y from fortify() below. Fortify is called with "rectangular" --
        ## passing the layout function would forward ggtree's own arguments
        ## (hang, yscale_mapping, ...) to it. The coordinates are thrown away,
        ## so only the node/parent/label columns matter here.
        layout <- "rectangular"
    }

    if (layout == "unrooted") {
        layout <- "daylight"
        message('"daylight" method was used as default layout for unrooted tree.')
    }

    if(yscale != "none") {
        ## for 2d tree
        layout <- "slanted"
    }

    if (is.null(mapping)) {
        mapping <- aes(!!sym("x"), !!sym("y"))
    } else {
        mapping <- modifyList(aes(!!sym("x"), !!sym("y")), mapping)
    }
    
    p <- suppressWarnings(ggplot(tr,
                mapping       = mapping,
                layout        = layout,
                mrsd          = mrsd,
                as.Date       = as.Date,
                yscale        = yscale,
                yscale_mapping= yscale_mapping,
                ladderize     = ladderize,
                right         = right,
                branch.length = branch.length,
                root.position = root.position,
                hang          = hang
         ))

    if (!is.null(dd)){
        message_wrap("The tree object will be displayed with external layout function
                     since layout argument was specified the graph layout or other layout
                     function.")
        p$data <- dplyr::left_join(
                    p$data %>% select(-c("x", "y")), 
                    dd, 
                    by = "node"
        )
        ## The coordinates come from the external layout function, so there is
        ## no layout name to switch on from here on. The tree is drawn with
        ## the straight-segment slanted family; `attr(p$data, "layout")` was
        ## already set to "external" by fortify() and must not be overwritten
        ## (it used to become "equal_angle" here and "rectangular" after the
        ## fortify() call, so get_layout() could not report what happened).
        geom_layout <- "equal_angle"
        ## fortify() ran with "rectangular", so both the data attribute and
        ## plot_env say "rectangular". Record what actually happened so
        ## get_layout() can report it.
        attr(p$data, "layout") <- "external"
        p$plot_env <- build_new_plot_env(p$plot_env)
        assign("layout", "external", envir = p$plot_env)
    } else {
        geom_layout <- layout
    }

    if (is(tr, "multiPhylo")) {
        multiPhylo <- TRUE
    } else {
        multiPhylo <- FALSE
    }

    p <- p + geom_tree(layout=geom_layout, multiPhylo=multiPhylo, ...)


    p <- p + theme_tree()

    if (layout == "circular" || layout == "radial") {
        p <- p + layout_circular()
        if (layout == "radial") {
            p$plot_env <- build_new_plot_env(p$plot_env)
            assign("layout", "radial", envir = p$plot_env)
        }
    } else if (layout == 'inward_circular') {
        p <- p + layout_inward_circular(xlim = xlim)
    } else if (layout == "fan") {
        p <- p + layout_fan(open.angle)
    } else if (layout == "dendrogram") {
        p <- p + layout_dendrogram()
    } else if (spiral_layout) {
        p <- spiralize(p, turns = turns, pitch = pitch)
    } else if (crown_layout) {
        p <- crownize(p, crown.ratio = crown.ratio)
    } else if (layout %in% c("daylight", "equal_angle", "ape", "tree_and_leaf")) {
        p <- p + ggplot2::coord_fixed()
        if ("angle" %in% names(p$data)) {
            d <- p$data
            pidx <- seq_len(nrow(d))
            if (".id" %in% names(d)) {
                for (id in unique(d$.id)) {
                    idx <- which(d$.id == id)
                    pidx[idx] <- idx[match(d$parent[idx], d$node[idx])]
                }
            } else {
                pidx <- match(d$parent, d$node)
            }
            dy <- d$y[pidx] - d$y
            dx <- d$x[pidx] - d$x
            angle <- atan2(dy, dx) * 180 / pi + 180
            p$data$angle <- angle
        }
    } else if (yscale == "none") {
        p <- p +
            scale_y_continuous(expand = expansion(0, 0.6))
    }

    ## hclust-like objects are fortified with full height differences, while
    ## phylo/treedata already carry ape-style (half) edge lengths. Record the
    ## convention so as.phylo()/as.hclust() can translate it back correctly.
    ## Written after every p$data replacement (external layout, angle column)
    ## so that the attributes survive.
    hclust_classes <- c("hclust", "dendrogram", "agnes", "diana", "twins",
                        "linkage", "pvclust", "dendro", "hkmeans", "hdbscan",
                        "bclust", "ClusterExperiment", "genoMatriXeR",
                        "multiLocalZScore")
    ## treeio::as.treedata.hclust() keeps the hclust height convention and
    ## records it on the phylo; a treedata converted from an hclust-like
    ## object must honour that record just like the original object.
    tr_bl_scale <- if (is(tr, "treedata")) {
        attr(tr@phylo, "bl_scale")
    } else {
        attr(tr, "bl_scale")
    }
    bl_scale <- if ((inherits(tr, hclust_classes) ||
                     identical(tr_bl_scale, "hclust_height")) &&
                    identical(branch.length, "branch.length")) {
        "hclust_height"
    } else {
        "phylo_edge"
    }
    p@meta <- utils::modifyList(p@meta,
                                list(tree_class = class(tr),
                                     bl_scale = bl_scale))
    tree_data <- p$data
    attr(tree_data, "tree_class") <- class(tr)
    attr(tree_data, "bl_scale") <- bl_scale
    p$data <- tree_data

    class(p) <- c("ggtree", class(p))

    return(p)
}


ggtree_citations <- function() {
    paste0('1. ',
           "Guangchuang Yu. ",
           "Using ggtree to visualize data on tree-like structures. ",
           "Current Protocols in Bioinformatics. 2020, 69:e96. doi:10.1002/cpbi.96\n",
           
           '2. ',
           "Guangchuang Yu, Tommy Tsan-Yuk Lam, Huachen Zhu, Yi Guan. ",
           "Two methods for mapping and visualizing associated data on phylogeny using ggtree. ",
           "Molecular Biology and Evolution. 2018, 35(12):3041-3043. doi:10.1093/molbev/msy194\n",
           
           # '\033[36m', '-', '\033[39m ',
           "3. ",
           "Guangchuang Yu, David Smith, Huachen Zhu, Yi Guan, Tommy Tsan-Yuk Lam. ",
           "ggtree: an R package for visualization and annotation of phylogenetic trees with their covariates and other associated data. ",
           "Methods in Ecology and Evolution. 2017, 8(1):28-36. doi:10.1111/2041-210X.12628\n"
           )
}


ggtree_references <- function() {
    paste0(ggtree_citations(), "\n",
           "For more information, please refer to the online book:",
           "Data Integration, Manipulation and Visualization of Phylogenetic Trees.",
           "<http://yulab-smu.top/treedata-book/>\n"
           )
}

.check.graph.layout <- function(obj, trash, layout, layout.params){
    if (inherits(trash, "try-error")){
        if (!"as.graph" %in% names(layout.params)){
            layout.params$as.graph <- TRUE
        }
        #dd <- ggraph::create_layout(gp, layout = layout)
        if (is.function(layout)){
            if (isTRUE(layout.params$as.graph) && requireNamespace("igraph", quietly = TRUE)) {
                obj <- ape::as.igraph.phylo(as.phylo(obj), use.labels = FALSE)
            }
            layout.params$as.graph <- NULL
            dd <- do.call(layout, c(list(obj), layout.params))
            if (!inherits(dd, "matrix")){
                if ("xy" %in% names(dd)){
                    dd <- dd$xy
                }else if ("layout" %in% names(dd)){
                    dd <- dd$layout
                }else if (inherits(dd, "data.frame") && nrow(dd)>2){
                    dd <- dd[,seq(2)]
                }else{
                    stop(trash, call. = FALSE)
                }
            }
            dd <- data.frame(dd)
            colnames(dd) <- c("x", "y")
            dd$node <- seq_len(nrow(dd))
        }else{
            stop(trash, call. = FALSE)
        }
    }else{
        dd <- NULL
    }
    return(dd)
}
