##' @method groupOTU ggtree
##' @export
##' @importFrom tidytree groupOTU
groupOTU.ggtree <- function(.data, .node, group_name = "group", ...) {
    groups <- if (is.list(.node)) .node else list(.node)
    for (group in groups) {
        if (is.character(group) && !any(!is.na(group) & group %in% .data$data$label)) {
            stop("No labels in a group match the tree labels.", call. = FALSE)
        }
    }
    .data$data <- groupOTU(.data$data, .node, group_name, ...)
    return(.data)
}
