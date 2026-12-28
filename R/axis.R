##' display x or y axis label as an ordinary text, so that the label will not be aligned with axis label of another plot
##'
##'
##' @rdname aplot_label
##' @param label axis label
##' @param fontsize fontsize of the label
##' @param ... additional parameter passed to `gpar` 
##' @return gg object with new label
##' @export
##' @author Guangchuang Yu
xlab2 <- function(label, fontsize = 11, ...) {
    alab_(label = label, axis = 'x', 
        fontsize = fontsize, ...)
}

##' @rdname aplot_label
##' @export
ylab2 <- function(label, fontsize = 11, ...) {
    alab_(label = label, axis = 'y', 
        fontsize = fontsize, ...)
}

alab_ <- function(label, axis, fontsize=11, ...) {
    structure(
            list(label = label,
                axis = axis,
                fontsize = fontsize,
                ...),
            class = "alab"
    )
}

##' @method ggplot_add alab
##' @importFrom grid textGrob
##' @importFrom ggplot2 annotation_custom
##' @importFrom ggplot2 coord_cartesian
##' @importFrom ggplot2 element_blank
##' @importFrom ggplot2 margin
##' @export
ggplot_add.alab <- function(object, plot, object_name, ...) {
    label <- object$label
    object$label <- NULL
    axis <- object$axis
    object$axis <- NULL
    gp <- do.call(grid::gpar, object)

    if (axis == 'x') {
        grob <- textGrob(label = label, gp = gp, y=-30, default.units = 'pt')
        th <- theme(axis.title.x = element_blank(),
                plot.margin = margin(b=40))
    } else {
        grob <- textGrob(label = label, gp = gp, rot = 90, x=-30, default.units = 'pt')
        th <- theme(axis.title.y = element_blank(),
                plot.margin = margin(l=40))
    }

    layer <- annotation_custom(grob = grob)
    res <- plot + layer + th
    if (!is.null(res$coordinates) && inherits(res$coordinates, "Coord")) {
        old_coord <- res$coordinates
        force(old_coord)
        res$coordinates <- ggplot2::ggproto(NULL, old_coord, clip = "off")
    } else {
        res <- res + coord_cartesian(clip = "off")
    }
    res
}



##' set axis limits (x or y) of a `ggplot` object (left hand side of `+`)
##' based on the x (`xlim2`) or y (`ylim2`) limits of another `ggplot` object (right hand side of `+`).
##' This is useful for using `cowplot` or `patchwork` to align `ggplot` objects.
##'
##'
##' @title xlim2
##' @rdname align_axis
##' @param gg ggplot object
##' @param limits vector of limits. If NULL, determine from `gg`. 
##' @return ggplot2 object with new limits
##' @export
##' @examples 
##' library(ggplot2)
##' library(aplot)
##' p1 <- ggplot(mtcars, aes(cyl)) + geom_bar()
##' p2 <- ggplot(subset(mtcars, cyl != 4), aes(cyl)) + geom_bar()
##' p2 + xlim2(p1)
##' @author Guangchuang Yu
xlim2 <- function(gg, limits = NULL) {
    axis_align(gg = gg, limits = limits, axis = 'x')
}

##' @rdname align_axis
##' @title ylim2
##' @export
ylim2 <- function(gg, limits = NULL) {
    axis_align(gg = gg, limits = limits, axis = 'y')
}

axis_align <- function(gg, limits = NULL, axis, gb = NULL) {
    continuous_limits <- NULL
    discrete_limits <- NULL
    discrete_continuous_limits <- NULL
    panel_specs <- NULL

    if (is.null(limits)) {
        if (is.null(gb)) {
            gb <- ggplot2::ggplot_build(gg)
        }
        pp1 <- gb$layout[["panel_params"]][[1]]
        limits <- pp1[[axis]]$limits
        src_data_axis <- if (is.coord_flip(gg)) {
            if (identical(axis, "x")) "y" else "x"
        } else {
            axis
        }
        continuous_limits <- get_continuous_limits(
            gb,
            axis = axis,
            panel_idx = 1L,
            data_axis = src_data_axis,
            scale_idx = 1L
        )

        ## Multi-panel free-scale facet support along aligned axis (ggplot2 4.x uses `layout`, 3.x uses `panel_layout`)
        sc_list <- gb$layout[[paste0("panel_scales_", src_data_axis)]]
        panel_layout <- gb$layout$layout
        if (is.null(panel_layout)) {
            panel_layout <- gb$layout$panel_layout
        }
        sc_col <- paste0("SCALE_", toupper(src_data_axis))
        if (length(sc_list) > 1L && !is.null(panel_layout) && sc_col %in% names(panel_layout)) {
            panel_specs <- lapply(seq_along(sc_list), function(s) {
                p_idx <- which(panel_layout[[sc_col]] == s)[1L]
                if (is.na(p_idx)) p_idx <- 1L
                list(
                    limits = gb$layout[["panel_params"]][[p_idx]][[axis]]$limits,
                    continuous_limits = get_continuous_limits(
                        gb,
                        axis = axis,
                        panel_idx = p_idx,
                        data_axis = src_data_axis,
                        scale_idx = s
                    )
                )
            })
        }

        ## Symmetric ggtree taxon-axis discrete frame
        taxon_axis <- .ggtree_taxon_axis(gg)
        if (identical(taxon_axis, axis)) {
            tree_frame <- .extract_ggtree_discrete_frame(gg, gb, axis = axis, continuous_limits = continuous_limits)
            if (!is.null(tree_frame)) {
                discrete_limits <- tree_frame$discrete_limits
                discrete_continuous_limits <- tree_frame$discrete_continuous_limits
            }
        }
    }

    structure(list(limits = limits,
                   axis = axis,
                   continuous_limits = continuous_limits,
                   discrete_limits = discrete_limits,
                   discrete_continuous_limits = discrete_continuous_limits,
                   panel_specs = panel_specs,
                   target_gb = NULL),
              class = "axisAlign")
}

.extract_ggtree_discrete_frame <- function(tree_plot, gb, axis, continuous_limits) {
    df <- tree_plot$data
    tip_mask <- !is.na(df$isTip) & as.logical(df$isTip) & is.finite(df$y) & !is.na(df$label)
    tip_idx <- which(tip_mask)
    if (length(tip_idx) == 0L) {
        return(NULL)
    }
    y_raw <- as.numeric(df$y[tip_idx])
    y_sc <- gb$layout$panel_scales_y[[1]]
    y_mapped <- y_raw
    if (!is.null(y_sc)) {
        tr_probe <- transform_continuous_limits(y_sc, c(1, 2))
        if (length(tr_probe) == 2L && all(is.finite(tr_probe)) && !is.null(y_sc$transform)) {
            ## Detect reversed y scale on tree
            trans_obj <- if (is.function(y_sc$get_transformation)) y_sc$get_transformation() else y_sc$trans
            if (!is.null(trans_obj) && is.function(trans_obj$transform)) {
                cand <- suppressWarnings(trans_obj$transform(y_raw))
                if (all(is.finite(cand))) {
                    y_mapped <- cand
                }
            }
        }
    }
    ord <- order(y_mapped, decreasing = FALSE)
    lvs <- as.character(df$label[tip_idx[ord]])
    lvs <- lvs[!duplicated(lvs)]
    n_lvs <- length(lvs)
    if (n_lvs == 0L) {
        return(NULL)
    }

    disc_cont <- continuous_limits
    if (!is.null(continuous_limits) && length(continuous_limits) == 2L && all(is.finite(continuous_limits))) {
        y_min <- min(y_mapped)
        y_max <- max(y_mapped)
        pad_low <- y_min - continuous_limits[1L]
        pad_high <- continuous_limits[2L] - y_max
        span_tree <- y_max - y_min
        s_fac <- if (n_lvs > 1L && span_tree > 0) (n_lvs - 1) / span_tree else 1
        disc_cont <- c(1 - pad_low * s_fac, n_lvs + pad_high * s_fac)
    }

    list(
        discrete_limits = lvs,
        discrete_continuous_limits = disc_cont
    )
}


##' @method ggplot_add axisAlign
##' @importFrom ggplot2 ggplot_add
##' @importFrom ggplot2 scale_x_discrete
##' @importFrom ggplot2 scale_y_discrete
##' @importFrom ggplot2 scale_x_continuous
##' @importFrom ggplot2 scale_y_continuous
##' @importFrom methods is
##' @export
ggplot_add.axisAlign <- function(object, plot, object_name, ...) {
    limits <- object$limits
    continuous_limits <- object$continuous_limits

    gb <- if (!is.null(object$target_gb)) object$target_gb else ggplot2::ggplot_build(plot)

    flipped <- is(plot$coordinates, "CoordFlip")
    if (object$axis == 'x') {
        if (flipped) {
            message("the plot was flipped and the x limits will be applied to y-axis")
            target_data_axis <- "y"
        } else {
            target_data_axis <- "x"
        }
    } else {
        if (flipped) {
            message("the plot was flipped and the y limits will be applied to x-axis")
            target_data_axis <- "x"
        } else {
            target_data_axis <- "y"
        }
    }

    target_scales_list <- gb$layout[[paste0("panel_scales_", target_data_axis)]]

    ## Multi-panel free-scale facet alignment along the shared axis
    if (!is.null(object$panel_specs) &&
        length(object$panel_specs) > 1L &&
        length(target_scales_list) == length(object$panel_specs) &&
        !inherits(plot, "ggtree")) {
        panel_specs <- object$panel_specs
        old_facet <- plot$facet
        plot$facet <- ggplot2::ggproto(
            NULL,
            old_facet,
            train_scales = function(self, x_scales, y_scales, layout, data, params) {
                ggplot2::ggproto_parent(old_facet, self)$train_scales(x_scales, y_scales, layout, data, params)
                sc_vec <- if (identical(target_data_axis, "x")) x_scales else y_scales
                if (!is.null(sc_vec) && length(sc_vec) == length(panel_specs)) {
                    for (s in seq_along(panel_specs)) {
                        sp <- panel_specs[[s]]
                        set_scale_limits(
                            sc_vec[[s]],
                            limits = sp$limits,
                            expand = sc_vec[[s]]$expand,
                            continuous_limits = sp$continuous_limits
                        )
                    }
                }
            }
        )
        return(plot)
    }

    target_scale <- target_scales_list[[1L]]
    if (inherits(plot, 'ggtree')) {
        if (is.numeric(limits)) {
            c_lim <- if (!is.null(continuous_limits)) continuous_limits else limits
            scale_lim <- if (identical(target_data_axis, "x")) {
                scale_x_continuous(limits = c_lim, expand = c(0, 0))
            } else {
                scale_y_continuous(limits = c_lim, expand = c(0, 0))
            }
        } else if (!is.null(continuous_limits) &&
                   identical(.ggtree_taxon_axis(plot), object$axis) &&
                   length(limits) == length(get_taxa_order(plot))) {
            scale_lim <- if (identical(target_data_axis, "x")) {
                scale_x_continuous(limits = continuous_limits, expand = c(0, 0))
            } else {
                scale_y_continuous(limits = continuous_limits, expand = c(0, 0))
            }
        } else {
            scale_lim <- if (identical(target_data_axis, "x")) {
                scale_x_discrete(limits = limits, expand = c(0, 0.6))
            } else {
                scale_y_discrete(limits = limits, expand = c(0, 0.6))
            }
        }
    } else {
        cloned_scale <- if (is.function(target_scale$clone)) target_scale$clone() else target_scale
        use_limits <- limits
        use_cont <- continuous_limits

        ## Symmetric continuous-ggtree -> discrete-subplot alignment
        if (isTRUE(cloned_scale$is_discrete()) && !is_discrete_limits(use_limits)) {
            if (!is.null(object$discrete_limits)) {
                use_limits <- object$discrete_limits
                use_cont <- object$discrete_continuous_limits
            } else if (is.numeric(use_limits)) {
                existing_lvs <- cloned_scale$get_limits()
                if (length(existing_lvs) > 0L) {
                    use_limits <- existing_lvs
                    use_cont <- if (!is.null(continuous_limits)) continuous_limits else limits
                }
            }
        }

        scale_lim <- set_scale_limits(
            cloned_scale,
            limits = use_limits,
            expand = cloned_scale$expand,
            continuous_limits = use_cont
        )
        if (flipped) {
            scale_lim <- switch_position(scale_lim)
        }
    }

    ggplot_add(scale_lim, plot, object_name, ...)
}

is_discrete_limits <- function(limits) {
    is.character(limits) || is.factor(limits) || is.logical(limits)
}

set_scale_limits <- function(scales, limits, expand, continuous_limits = NULL){
    if (is_discrete_limits(limits) && !isTRUE(scales$is_discrete())) {
        if (!is.null(continuous_limits)) {
            limits <- transform_continuous_limits(scales, continuous_limits)
            expand <- c(0, 0)
        } else if (length(limits) > 0) {
            limits <- transform_continuous_limits(scales, c(1, length(limits)))
            expand <- c(0, 0.6)
        } else {
            limits <- NULL
        }
    }
    if (isTRUE(scales$is_discrete()) && is.factor(limits)) {
        limits <- as.character(limits)
    }
    scales$limits <- limits
    if (isTRUE(scales$is_discrete()) && is_discrete_limits(limits)) {
        scales$drop <- FALSE
    }
    if (!is.null(continuous_limits) && is_discrete_limits(limits) && isTRUE(scales$is_discrete())) {
        n_lim <- length(limits)
        if (n_lim > 0L && length(continuous_limits) == 2L && all(is.finite(continuous_limits))) {
            if (continuous_limits[1L] <= 1 && continuous_limits[2L] >= n_lim) {
                scales$continuous_limits <- continuous_limits
                expand <- c(0, 0)
            } else {
                expand <- c(0, 1 - continuous_limits[1L], 0, continuous_limits[2L] - n_lim)
            }
        }
    }
    scales$expand <- expand
    return(scales)
}

transform_continuous_limits <- function(scales, limits) {
    trans <- if (is.function(scales$get_transformation)) {
        scales$get_transformation()
    } else {
        scales$trans
    }
    if (!is.null(trans) && !identical(trans$name, "identity") && is.function(trans$transform)) {
        transformed <- suppressWarnings(trans$transform(limits))
        if (any(!is.finite(transformed))) {
            transformed[!is.finite(transformed)] <- NA_real_
        }
        if (length(transformed) == 2 && !anyNA(transformed) && transformed[1] > transformed[2]) {
            transformed <- rev(transformed)
        } else if (length(transformed) == 2 && anyNA(transformed)) {
            probe <- suppressWarnings(trans$transform(c(1, 2)))
            if (length(probe) == 2 && all(is.finite(probe)) && probe[1] > probe[2]) {
                transformed <- rev(transformed)
            }
        }
        return(transformed)
    }
    limits
}

get_continuous_limits <- function(gb, axis, panel_idx = 1L, data_axis = axis, scale_idx = 1L) {
    axis_params <- gb$layout$panel_params[[panel_idx]][[axis]]
    if (!is.null(axis_params$continuous_range)) {
        return(axis_params$continuous_range)
    }

    scales_list <- gb$layout[[paste0("panel_scales_", data_axis)]]
    if (length(scales_list) >= scale_idx) {
        scales <- scales_list[[scale_idx]]
        if (!is.null(scales$continuous_limits)) {
            return(scales$continuous_limits)
        }
        if (!is.null(scales$range_c$range)) {
            return(scales$range_c$range)
        }
    }
    NULL
}

switch_position <- function(scales){
    if (!is.null(scales$position)) {
        switched <- switch(scales$position,
                           bottom = 'left',
                           top = 'right',
                           left = 'bottom',
                           right = 'top',
                           scales$position)
        scales$position <- switched
    }
    return(scales)
}
