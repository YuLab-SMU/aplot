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

.get_panel_layout <- function(gb) {
    pl <- gb$layout$layout
    if (is.null(pl)) {
        pl <- gb$layout$panel_layout
    }
    pl
}

.facet_var_cols <- function(panel_layout, gb = NULL) {
    if (is.null(panel_layout) || !is.data.frame(panel_layout)) {
        return(character(0))
    }
    if (!is.null(gb) && !is.null(gb$plot$facet) && is.function(gb$plot$facet$vars)) {
        fvars <- tryCatch(gb$plot$facet$vars(), error = function(e) character(0))
        if (length(fvars) > 0L) {
            hit <- intersect(fvars, names(panel_layout))
            if (length(hit) > 0L) {
                return(hit)
            }
        }
    }
    setdiff(names(panel_layout), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))
}

.scale_defining_facet_cols <- function(panel_layout, sc_col, gb = NULL, candidate_cols = .facet_var_cols(panel_layout, gb = gb)) {
    if (length(candidate_cols) == 0L || !sc_col %in% names(panel_layout)) {
        return(character(0))
    }
    sc_ids <- unique(panel_layout[[sc_col]])
    keep <- vapply(candidate_cols, function(col) {
        vals <- as.character(panel_layout[[col]])
        vals[is.na(vals)] <- "\x01<NA>"
        all(vapply(sc_ids, function(s) {
            length(unique(vals[panel_layout[[sc_col]] == s])) <= 1L
        }, logical(1)))
    }, logical(1))
    candidate_cols[keep]
}

.format_facet_keys <- function(df, key_cols, sep = "\x02", human = FALSE) {
    if (length(key_cols) == 0L || nrow(df) == 0L) {
        return(character(nrow(df)))
    }
    parts <- lapply(key_cols, function(col) {
        v <- as.character(df[[col]])
        if (human) {
            v[is.na(v)] <- "NA"
            paste0(col, "=", v)
        } else {
            v[is.na(v)] <- "\x01<NA>"
            v
        }
    })
    if (length(parts) == 1L) {
        return(parts[[1L]])
    }
    do.call(paste, c(parts, list(sep = if (human) ", " else sep)))
}

axis_align <- function(gg, limits = NULL, axis, gb = NULL) {
    continuous_limits <- NULL
    discrete_limits <- NULL
    discrete_continuous_limits <- NULL
    tree_frame <- NULL
    facet_spec <- NULL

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

        ## Multi-panel free-scale facet support keyed by facet variable values (ggplot2 4.x `layout` / 3.x `panel_layout`)
        sc_list <- gb$layout[[paste0("panel_scales_", src_data_axis)]]
        panel_layout <- .get_panel_layout(gb)
        sc_col <- paste0("SCALE_", toupper(src_data_axis))
        if (length(sc_list) > 1L && !is.null(panel_layout) && sc_col %in% names(panel_layout)) {
            key_cols <- .scale_defining_facet_cols(panel_layout, sc_col, gb = gb)
            if (length(key_cols) > 0L) {
                scale_entries <- lapply(seq_along(sc_list), function(s) {
                    p_idx <- which(panel_layout[[sc_col]] == s)[1L]
                    if (is.na(p_idx)) p_idx <- 1L
                    list(
                        key_row = panel_layout[p_idx, key_cols, drop = FALSE],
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
                key_rows <- do.call(rbind, lapply(scale_entries, `[[`, "key_row"))
                keys <- .format_facet_keys(key_rows, key_cols)
                spec_map <- stats::setNames(
                    lapply(scale_entries, function(e) list(limits = e$limits, continuous_limits = e$continuous_limits)),
                    keys
                )
                facet_spec <- list(
                    key_cols = key_cols,
                    key_rows = key_rows,
                    entries = scale_entries,
                    map = spec_map
                )
            }
        }

        ## Symmetric ggtree taxon-axis discrete frame
        taxon_axis <- .ggtree_taxon_axis(gg)
        if (identical(taxon_axis, axis)) {
            tree_frame <- .extract_ggtree_discrete_frame(gg, gb, continuous_limits = continuous_limits)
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
                   tree_frame = tree_frame,
                   facet_spec = facet_spec,
                   target_gb = NULL),
              class = "axisAlign")
}

.extract_ggtree_discrete_frame <- function(tree_plot, gb, continuous_limits) {
    df <- tree_plot$data
    tip_mask <- !is.na(df$isTip) & as.logical(df$isTip) & is.finite(df$y) & !is.na(df$label)
    tip_idx <- which(tip_mask)
    if (length(tip_idx) == 0L) {
        return(NULL)
    }
    y_raw <- as.numeric(df$y[tip_idx])
    y_sc <- gb$layout$panel_scales_y[[1]]
    y_mapped <- y_raw
    trans_obj <- NULL
    if (!is.null(y_sc)) {
        trans_obj <- if (is.function(y_sc$get_transformation)) y_sc$get_transformation() else y_sc$trans
        if (!is.null(trans_obj) && !identical(trans_obj$name, "identity") && is.function(trans_obj$transform)) {
            cand <- suppressWarnings(trans_obj$transform(y_raw))
            if (length(cand) == length(y_raw) && all(is.finite(cand))) {
                y_mapped <- cand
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

    y_min <- min(y_mapped)
    y_max <- max(y_mapped)
    span_tree <- y_max - y_min
    s_fac <- if (n_lvs > 1L && span_tree > 0) (n_lvs - 1) / span_tree else 1

    disc_cont <- continuous_limits
    if (!is.null(continuous_limits) && length(continuous_limits) == 2L && all(is.finite(continuous_limits))) {
        pad_low <- y_min - continuous_limits[1L]
        pad_high <- continuous_limits[2L] - y_max
        disc_cont <- c(1 - pad_low * s_fac, n_lvs + pad_high * s_fac)
    }

    list(
        discrete_limits = lvs,
        discrete_continuous_limits = disc_cont,
        y_min = y_min,
        y_max = y_max,
        s_fac = s_fac,
        trans = trans_obj
    )
}

## Returns limits in the tree taxon scale's transformed space (which is what
## ggplot2 ScaleContinuous$limits stores directly on a cloned continuous scale,
## e.g. c(-6.45, -0.55) under scale_y_reverse() or log10-space bounds under scale_y_log10()).
.discrete_cr_to_tree_limits <- function(tree_frame, env_disc_cr) {
    n_lvs <- length(tree_frame$discrete_limits)
    s_fac <- tree_frame$s_fac
    mapped_low <- tree_frame$y_min - (1 - env_disc_cr[1L]) / s_fac
    mapped_high <- tree_frame$y_max + (env_disc_cr[2L] - n_lvs) / s_fac
    c(mapped_low, mapped_high)
}

.clone_continuous_scale_with_limits <- function(target_scale, limits, data_axis, flipped = FALSE) {
    if (!is.null(target_scale) && !isTRUE(target_scale$is_discrete())) {
        cloned <- if (is.function(target_scale$clone)) target_scale$clone() else target_scale
        cloned$limits <- limits
        cloned$expand <- c(0, 0)
        if (flipped) {
            cloned <- switch_position(cloned)
        }
        return(cloned)
    }
    if (identical(data_axis, "x")) {
        scale_x_continuous(limits = limits, expand = c(0, 0))
    } else {
        scale_y_continuous(limits = limits, expand = c(0, 0))
    }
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

    ## Multi-panel free-scale facet alignment matched by facet variable values (never by raw index)
    if (!is.null(object$facet_spec) && !inherits(plot, "ggtree")) {
        fspec <- object$facet_spec
        target_layout <- .get_panel_layout(gb)
        target_sc_col <- paste0("SCALE_", toupper(target_data_axis))
        target_def_cols <- .scale_defining_facet_cols(target_layout, target_sc_col, gb = gb)
        shared_cols <- intersect(fspec$key_cols, target_def_cols)
        if (length(shared_cols) == 0L) {
            warning(
                "Cannot align free-scale facets along ", object$axis,
                "-axis: target plot does not share facet variable(s) ",
                paste(fspec$key_cols, collapse = ", "),
                "; skipping axis alignment.",
                call. = FALSE
            )
            return(plot)
        }
        anchor_keys <- .format_facet_keys(fspec$key_rows, shared_cols)
        if (anyDuplicated(anchor_keys)) {
            warning(
                "Reference plot free-scale facets are not uniquely identified by shared facet variable(s) ",
                paste(shared_cols, collapse = ", "),
                "; skipping axis alignment.",
                call. = FALSE
            )
            return(plot)
        }
        anchor_map <- stats::setNames(
            lapply(fspec$entries, function(e) list(limits = e$limits, continuous_limits = e$continuous_limits)),
            anchor_keys
        )
        warn_state <- new.env(parent = emptyenv())
        warn_state$pass <- 0L
        old_facet <- plot$facet
        plot$facet <- ggplot2::ggproto(
            NULL,
            old_facet,
            train_scales = function(self, x_scales, y_scales, layout, data, params) {
                ggplot2::ggproto_parent(old_facet, self)$train_scales(x_scales, y_scales, layout, data, params)
                sc_vec <- if (identical(target_data_axis, "x")) x_scales else y_scales
                if (is.null(sc_vec) || !target_sc_col %in% names(layout) || !all(shared_cols %in% names(layout))) {
                    return(invisible(NULL))
                }
                warn_state$pass <- warn_state$pass + 1L
                unmatched_labels <- character(0)
                for (s in seq_along(sc_vec)) {
                    p_idx <- which(layout[[target_sc_col]] == s)[1L]
                    if (is.na(p_idx)) next
                    row_df <- layout[p_idx, shared_cols, drop = FALSE]
                    k <- .format_facet_keys(row_df, shared_cols)
                    sp <- anchor_map[[k]]
                    if (is.null(sp)) {
                        unmatched_labels <- c(unmatched_labels, .format_facet_keys(row_df, shared_cols, human = TRUE))
                        next
                    }
                    set_scale_limits(
                        sc_vec[[s]],
                        limits = sp$limits,
                        expand = sc_vec[[s]]$expand,
                        continuous_limits = sp$continuous_limits
                    )
                }
                if (length(unmatched_labels) > 0L && (warn_state$pass %% 2L == 1L)) {
                    warning(
                        "Facet panel(s) not present in reference plot (",
                        paste(unique(unmatched_labels), collapse = "; "),
                        "); skipping ", object$axis, "-axis alignment for unmatched panel(s).",
                        call. = FALSE
                    )
                }
            }
        )
        return(plot)
    }

    target_scale <- target_scales_list[[1L]]
    if (inherits(plot, 'ggtree')) {
        if (is.numeric(limits)) {
            c_lim <- if (!is.null(continuous_limits)) continuous_limits else limits
            if (!is.null(target_scale) && !isTRUE(target_scale$is_discrete())) {
                c_lim <- transform_continuous_limits(target_scale, c_lim)
            }
            scale_lim <- .clone_continuous_scale_with_limits(
                target_scale,
                limits = c_lim,
                data_axis = target_data_axis,
                flipped = flipped
            )
        } else if (!is.null(continuous_limits) &&
                   identical(.ggtree_taxon_axis(plot), object$axis) &&
                   length(limits) == length(get_taxa_order(plot))) {
            c_lim <- continuous_limits
            tree_fr <- .extract_ggtree_discrete_frame(plot, gb, continuous_limits = NULL)
            if (!is.null(tree_fr)) {
                c_lim <- .discrete_cr_to_tree_limits(tree_fr, continuous_limits)
            }
            scale_lim <- .clone_continuous_scale_with_limits(
                target_scale,
                limits = c_lim,
                data_axis = target_data_axis,
                flipped = flipped
            )
        } else {
            scale_lim <- if (identical(target_data_axis, "x")) {
                scale_x_discrete(limits = limits, expand = c(0, 0.6))
            } else {
                scale_y_discrete(limits = limits, expand = c(0, 0.6))
            }
        }
    } else {
        existing_lvs <- if (isTRUE(target_scale$is_discrete())) target_scale$get_limits() else NULL
        cloned_scale <- if (is.function(target_scale$clone)) target_scale$clone() else target_scale
        use_limits <- limits
        use_cont <- continuous_limits

        ## Symmetric continuous-ggtree / continuous-anchor -> discrete-subplot alignment
        if (isTRUE(cloned_scale$is_discrete()) && !is_discrete_limits(use_limits)) {
            if (!is.null(object$discrete_limits)) {
                use_limits <- object$discrete_limits
                use_cont <- object$discrete_continuous_limits
            } else if (is.numeric(use_limits) && length(existing_lvs) > 0L) {
                use_limits <- existing_lvs
                use_cont <- if (!is.null(continuous_limits)) continuous_limits else limits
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
        if (length(limits) > 0L && length(continuous_limits) == 2L && all(is.finite(continuous_limits))) {
            scales$continuous_limits <- continuous_limits
            expand <- c(0, 0)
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
