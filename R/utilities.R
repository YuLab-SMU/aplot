



## derive from ggtree::get_taxa_name
get_taxa_order <- function (tree_view) {
    df <- tree_view$data
    if (is.null(df) || !all(c("y", "label", "isTip") %in% names(df))) {
        return(character(0))
    }
    tip_mask <- !is.na(df$isTip) & as.logical(df$isTip) & is.finite(df$y) & !is.na(df$label)
    tip_idx <- which(tip_mask)
    if (length(tip_idx) == 0L) {
        return(character(0))
    }
    ord <- order(df$y[tip_idx], decreasing = TRUE)
    as.character(df$label[tip_idx[ord]])
}


theme_no_margin <- getFromNamespace("theme_no_margin", "ggfun")


.is_ggplot <- function(p) {
    inherits(p, c("gg", "ggplot", "ggplot2::ggplot"))
}

is.coord_flip <- function(p) {
    .is_ggplot(p) && inherits(p$coordinates, "CoordFlip")
}

is.coord_fixed <- function(p){
    .is_ggplot(p) && !is.null(p$coordinates$ratio)
}

.ggtree_taxon_axis <- function(p) {
    if (!ggfun::is.ggtree(p)) {
        return(NULL)
    }
    df <- p$data
    if (is.null(df) || !all(c("y", "label", "isTip") %in% names(df))) {
        return(NULL)
    }
    if (inherits(p$coordinates, c("CoordPolar", "CoordRadial"))) {
        return(NULL)
    }
    if (is.coord_flip(p)) "x" else "y"
}

#' @importFrom ggplot2 coord_fixed
adjust_coord <- function(x, i, ind, type='width', gb = NULL){
    coordfixed <- is.coord_fixed(x[[1]])
    coordfixed2 <- !is.coord_fixed(x[[i]])
    ratio <- 1
    if (coordfixed && coordfixed2){
        ajustcoord <- getOption("ajust_coord", default = TRUE)
        if (ajustcoord) ratio <- .cal_ratio(x[[i]], x[[type]][ind], type, gb = gb)
        x[[i]] <- suppressMessages(x[[i]] + coord_fixed(ratio = ratio))

    }
    return(x)
}

.cal_ratio <- function(x, size, type='width', gb = NULL){
    if (is.null(gb)) {
        gb <- ggplot2::ggplot_build(x)
    }
    pp <- gb$layout$panel_params[[1]]
    x_lim <- if (!is.null(pp$x$limits)) pp$x$limits else pp$x.range
    y_lim <- if (!is.null(pp$y$limits)) pp$y$limits else pp$y.range
    xr <- .cal_limit_range(x_lim)
    yr <- .cal_limit_range(y_lim)
    val <- xr / yr
    if (type == 'width'){
        val <- val / size
    }else{
        val <- val * size
    }
    return(val)
}

.cal_limit_range <- function(x){
    if (is.null(x) || length(x) == 0L) {
        return(1)
    }
    if (is_discrete_limits(x)) {
        return(length(x))
    }
    num <- as.numeric(x)
    num <- num[is.finite(num)]
    if (length(num) < 2L) {
        return(1)
    }
    diff(range(num))
}
