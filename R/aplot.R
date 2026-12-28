
as.aplot <- function(plot) {
    if (inherits(plot, "aplot"))
        return(plot)
    
    if (!inherits(plot, 'gg')) {
        stop("input should be a 'gg' object.")  
    }
    structure(list(plotlist = list(plot),
                   width = 1,
                   height = 1,
                   layout = matrix(1),
                   n = 1,
                   main_col = 1,
                   main_row = 1,
                   spacing = NULL,
                   guide_area = NULL,
                   guide_layout = NULL),
              class = c("aplot", "ggplot"))
    
}

##' @method print aplot
##' @importFrom patchwork plot_layout
##' @importFrom patchwork plot_spacer
##' @importFrom ggplot2 ggplot
##' @importFrom ggplot2 theme_void
##' @export
print.aplot <- function(x, ...) {
    grid.draw(x)
}

##' as.patchwork
##' 
##' @param x object
##' @param align "x","y","xy","none", align the axis of x/y or not.
##' @importFrom patchwork plot_layout
##' @importFrom ggplot2 ggplotGrob
##' @export
as.patchwork <- function(x,
                         align = getOption("aplot_align", default = "xy")
                        ) {
    
    align <- match.arg(align, c("x","y","xy","none"))
    
    if (!inherits(x, 'aplot') && !inherits(x, "gglist")) {
        stop("only aplot or gglist object supported")
    }
    if (inherits(x, "gglist")) {
        y <- c(list(gglist=x), attr(x, 'params'))
        res <- do.call(plot_list2, y)
        return(res)
    }
    
    mp <- x[[1]]
    if ( length(x$plotlist) == 1) {
        return(ggplotGrob(mp))
    }
    width <- x$width
    height <- x$height
    gb_cache <- vector("list", length(x$plotlist))
    get_gb <- function(idx) {
        if (is.null(gb_cache[[idx]])) {
            gb_cache[[idx]] <<- ggplot2::ggplot_build(x[[idx]])
        }
        gb_cache[[idx]]
    }

    if (align == "x" || align == "xy") {
        col_slots <- x$layout[, x$main_col]
        col_valid <- which(!is.na(col_slots))
        ## If any plot in main_col is a ggtree whose taxon axis is 'x' (e.g. flipped/dendrogram),
        ## use it as the canonical x-axis reference so main plot and siblings all align to the full tree.
        x_anchor <- 1L
        for (ind in col_valid) {
            pid <- as.integer(col_slots[ind])
            if (identical(.ggtree_taxon_axis(x[[pid]]), "x")) {
                x_anchor <- pid
                break
            }
        }
        x_spec <- axis_align(gg = x[[x_anchor]], axis = "x", gb = get_gb(x_anchor))
        need_coord_x <- is.coord_fixed(x[[1]]) && isTRUE(getOption("ajust_coord", default = TRUE))

        for (ind in col_valid) {
            i <- as.integer(col_slots[ind])
            if (i == x_anchor) next
            spec_i <- x_spec
            spec_i$target_gb <- get_gb(i)
            x[[i]] <- suppressMessages(x[[i]] + spec_i)
            gb_cache[i] <- list(NULL)
            if (i == 1L) {
                mp <- x[[1L]]
            }
            if (i != 1L) {
                sub_gb <- if (need_coord_x && !is.coord_fixed(x[[i]])) get_gb(i) else NULL
                x <- adjust_coord(x, i, ind, type = "height", gb = sub_gb)
                if (!is.null(sub_gb)) gb_cache[i] <- list(NULL)
            }
        }
    }

    if (align == "y" || align == "xy") {
        row_slots <- x$layout[x$main_row, ]
        row_valid <- which(!is.na(row_slots))
        ## If any plot in main_row is a ggtree whose taxon axis is 'y',
        ## use it as the canonical y-axis reference (fixes both `heatmap %>% insert_left(tree)`
        ## with subset/layer-aes heatmaps and `tree %>% insert_right(heatmap)`).
        y_anchor <- 1L
        for (ind in row_valid) {
            pid <- as.integer(row_slots[ind])
            if (identical(.ggtree_taxon_axis(x[[pid]]), "y")) {
                y_anchor <- pid
                break
            }
        }
        y_spec <- axis_align(gg = x[[y_anchor]], axis = "y", gb = get_gb(y_anchor))
        need_coord_y <- is.coord_fixed(x[[1]]) && isTRUE(getOption("ajust_coord", default = TRUE))

        for (ind in row_valid) {
            i <- as.integer(row_slots[ind])
            if (i == y_anchor) next
            spec_i <- y_spec
            spec_i$target_gb <- get_gb(i)
            x[[i]] <- suppressMessages(x[[i]] + spec_i)
            gb_cache[i] <- list(NULL)
            if (i == 1L) {
                mp <- x[[1L]]
            }
            if (i != 1L) {
                sub_gb <- if (need_coord_y && !is.coord_fixed(x[[i]])) get_gb(i) else NULL
                x <- adjust_coord(x, i, ind, type = "width", gb = sub_gb)
                if (!is.null(sub_gb)) gb_cache[i] <- list(NULL)
            }
        }
    }

    if (is.coord_fixed(mp)){
        width <- height <- NULL
    }

    spacing_spec <- .resolve_panel_spacing(x)
    guide_area_spec <- .resolve_guide_area(x)
    guide_layout_spec <- .resolve_guide_layout(x)
    layout <- x$layout
    if (!is.null(guide_area_spec)) {
        layout <- guide_area_spec$layout
        if (identical(guide_area_spec$mode, "side")) {
            if (identical(guide_area_spec$position, "left")) {
                width <- c(guide_area_spec$width, width)
            }
            if (identical(guide_area_spec$position, "right")) {
                width <- c(width, guide_area_spec$width)
            }
            if (identical(guide_area_spec$position, "bottom")) {
                height <- c(height, guide_area_spec$height)
            }
            if (identical(guide_area_spec$position, "top")) {
                height <- c(guide_area_spec$height, height)
            }
        }
    }
    plotlist <- x$plotlist
    plotlist <- .apply_guide_layout(plotlist, guide_layout_spec, gb_cache = gb_cache)
    guides <- getOption('aplot_guides', default="collect")
    manual_guides <- NULL
    if (identical(guides, "collect") && !is.null(guide_area_spec)) {
        collected_guides <- .collect_plot_guides(plotlist)
        collected_guides <- .collapse_plot_guides(collected_guides)
        if (length(collected_guides) > 0) {
            manual_guides <- .apply_guides_layout(
                collected_guides = collected_guides,
                guides_layout = if (!is.null(guide_layout_spec)) guide_layout_spec$guides else NULL,
                guide_position = .guide_layout_box_position(guide_area_spec),
                theme = ggplot2::theme_get()
            )
            plotlist <- .suppress_plot_guides(plotlist)
            guides <- "keep"
        }
    }


    idx <- as.vector(layout)
    plotlist[[x$n+1]] <- ggplot() + theme_void() # plot_spacer()
    blank_idx <- x$n + 1
    if (spacing_spec$mode == "object") {
        plotlist <- .apply_panel_spacing(
            plotlist = plotlist,
            layout = x$layout,
            spacing = spacing_spec$spacing
        )
    }
    if (!is.null(guide_area_spec)) {
        guide_idx <- x$n + 2
        if (is.null(manual_guides)) {
            plotlist[[guide_idx]] <- patchwork::guide_area()
        } else {
            plotlist[[guide_idx]] <- patchwork::wrap_elements(full = manual_guides)
        }
        if (!is.null(guide_area_spec$region_indices)) {
            idx[guide_area_spec$region_indices] <- blank_idx
        }
        idx[guide_area_spec$guide_indices] <- guide_idx
    }
    idx[is.na(idx)] <- blank_idx
    plotlist <- .process_plotlist(plotlist[idx])

    if (spacing_spec$mode == "legacy") {
        pp <- .compose_plotlist_legacy(plotlist, spacing_spec$spacing)
    } else {
        pp <- .compose_plotlist(plotlist)
    }

    pp + plot_layout(byrow=F,
                     ncol=ncol(layout),
                     widths = width,
                     heights= height,
                     guides = guides)
}


##' @importFrom ggplot2 ggplotGrob
##' @importFrom patchwork patchworkGrob
aplotGrob <- function(x) {
    res <- as.patchwork(x)
    patchworkGrob(res)
}

oncoplotGrob <- function(x) {
    guides <- getOption('aplot_guides', default="collect")
    on.exit(options(aplot_guides = guides))
    options(aplot_guides = "keep")
    aplotGrob(x)
}

##' @importFrom grid grid.draw
##' @method grid.draw aplot
##' @export
grid.draw.aplot <- function(x, recording = TRUE) {
    grid::grid.draw(as.patchwork(x))
}

##' @method grid.draw oncoplot
##' @export
grid.draw.oncoplot <- function(x, recording = TRUE) {
    guides <- getOption('aplot_guides', default="collect")
    on.exit(options(aplot_guides = guides))
    options(aplot_guides = "keep")
    grid.draw.aplot(x)
}
