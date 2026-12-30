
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

    ## Predict post-alignment continuous overhang (range_c) of a discrete sibling
    ## directly from its already-cached pre-alignment ggplot_build (`old_gb`) when
    ## mathematically invariant, avoiding a post-alignment rebuild. Falls back to
    ## `exact = FALSE` whenever subset spacing (`resolution()`), variable widths,
    ## dodging, or multi-panel facets could change `range_c` after level remapping.
    .predict_aligned_discrete_rc <- function(old_gb, axis_nm, data_axis, tree_lvs, need_coord) {
        if (need_coord || length(old_gb$layout$panel_params) != 1L) {
            return(list(exact = FALSE))
        }
        sc_list <- old_gb$layout[[paste0("panel_scales_", data_axis)]]
        if (length(sc_list) != 1L) {
            return(list(exact = FALSE))
        }
        old_sc <- sc_list[[1L]]
        if (!isTRUE(old_sc$is_discrete())) {
            return(list(exact = TRUE, is_discrete = FALSE, range_c = NULL))
        }
        coord_lims <- old_gb$plot$coordinates$limits
        if (!is.null(coord_lims[[data_axis]]) || !is.null(coord_lims[[axis_nm]])) {
            return(list(exact = FALSE))
        }
        old_rc <- old_sc$range_c$range
        if (is.null(old_rc) || length(old_rc) == 0L) {
            return(list(exact = TRUE, is_discrete = TRUE, range_c = NULL))
        }
        if (length(old_rc) != 2L || !all(is.finite(old_rc))) {
            return(list(exact = FALSE))
        }
        old_lvs <- as.character(old_sc$get_limits())
        tree_lvs_chr <- as.character(tree_lvs)
        if (identical(old_lvs, tree_lvs_chr)) {
            return(list(exact = TRUE, is_discrete = TRUE, range_c = old_rc))
        }
        n_lvs <- length(tree_lvs_chr)
        if (length(old_lvs) != n_lvs || !setequal(old_lvs, tree_lvs_chr)) {
            return(list(exact = FALSE))
        }
        allowed_cols <- c(data_axis, paste0(data_axis, c("min", "max", "end")))
        extra_ax_cols <- paste0(data_axis, c("intercept", "min_final", "max_final", "lower", "middle", "upper"))
        int_grid <- seq_len(n_lvs)
        for (ld in old_gb$data) {
            if (!is.data.frame(ld) || nrow(ld) == 0L) next
            nms <- names(ld)
            if (any(extra_ax_cols %in% nms)) {
                return(list(exact = FALSE))
            }
            present_cols <- intersect(allowed_cols, nms)
            if (length(present_cols) == 0L) next
            cont_cols <- present_cols[!vapply(present_cols, function(cn) inherits(ld[[cn]], "mapped_discrete"), logical(1))]
            if (length(cont_cols) == 0L) next
            if (!data_axis %in% nms) {
                return(list(exact = FALSE))
            }
            pos <- as.numeric(ld[[data_axis]])
            if (!all(is.finite(pos)) || !all(pos %in% int_grid) || !all(int_grid %in% pos)) {
                return(list(exact = FALSE))
            }
            for (cn in setdiff(cont_cols, data_axis)) {
                off <- as.numeric(ld[[cn]]) - pos
                if (!all(is.finite(off)) || (max(off) - min(off)) > 1e-12) {
                    return(list(exact = FALSE))
                }
            }
        }
        list(exact = TRUE, is_discrete = TRUE, range_c = old_rc)
    }

    align_axis_slots <- function(slot_vec, axis_nm, coord_type) {
        valid_ind <- which(!is.na(slot_vec))
        if (length(valid_ind) <= 1L) {
            return(invisible(NULL))
        }
        anchor_id <- 1L
        for (ind in valid_ind) {
            pid <- as.integer(slot_vec[ind])
            if (identical(.ggtree_taxon_axis(x[[pid]]), axis_nm)) {
                anchor_id <- pid
                break
            }
        }
        anchor_gb <- get_gb(anchor_id)
        spec <- axis_align(gg = x[[anchor_id]], axis = axis_nm, gb = anchor_gb)
        need_coord <- is.coord_fixed(x[[1L]]) && isTRUE(getOption("ajust_coord", default = TRUE))

        has_tree_env <- !is.null(spec$tree_frame) &&
            length(spec$discrete_continuous_limits) == 2L &&
            all(is.finite(spec$discrete_continuous_limits))
        orig_base_cr <- spec$discrete_continuous_limits
        cur_env_cr <- orig_base_cr
        preds <- vector("list", length(valid_ind))
        any_non_exact <- FALSE

        ## Stage 1: inspect already-cached pre-alignment sibling builds to upgrade
        ## `cur_env_cr` before aligning siblings (0 extra ggplot_build() calls).
        if (has_tree_env) {
            for (k in seq_along(valid_ind)) {
                pid <- as.integer(slot_vec[valid_ind[k]])
                if (pid == anchor_id) next
                gb_p <- get_gb(pid)
                p_data_axis <- if (is.coord_flip(x[[pid]])) {
                    if (identical(axis_nm, "x")) "y" else "x"
                } else {
                    axis_nm
                }
                need_c_p <- (pid != 1L) && need_coord && !is.coord_fixed(x[[pid]])
                pr <- .predict_aligned_discrete_rc(
                    gb_p,
                    axis_nm = axis_nm,
                    data_axis = p_data_axis,
                    tree_lvs = spec$tree_frame$discrete_limits,
                    need_coord = need_c_p
                )
                preds[[k]] <- pr
                if (!isTRUE(pr$exact)) {
                    any_non_exact <- TRUE
                } else if (isTRUE(pr$is_discrete) && !is.null(pr$range_c)) {
                    cur_env_cr <- c(min(cur_env_cr[1L], pr$range_c[1L]), max(cur_env_cr[2L], pr$range_c[2L]))
                }
            }
            spec$discrete_continuous_limits <- cur_env_cr
        }

        ## Main pass: align all non-anchor siblings along `axis_nm`
        for (ind in valid_ind) {
            i <- as.integer(slot_vec[ind])
            if (i == anchor_id) next
            spec_i <- spec
            spec_i$target_gb <- get_gb(i)
            x[[i]] <<- suppressMessages(x[[i]] + spec_i)
            gb_cache[i] <<- list(NULL)
            if (i != 1L) {
                sub_gb <- if (need_coord && !is.coord_fixed(x[[i]])) get_gb(i) else NULL
                x <<- adjust_coord(x, i, ind, type = coord_type, gb = sub_gb)
                if (!is.null(sub_gb)) gb_cache[i] <<- list(NULL)
            }
        }

        ## Stage 2: only if a sibling had `exact == FALSE` (e.g. subset bars whose
        ## `resolution()` widens half-width after mapping onto tree levels), inspect
        ## that sibling's post-alignment range and propagate any further widening to
        ## narrower discrete siblings (e.g. a `geom_point` panel alongside a subset `geom_col` panel).
        if (has_tree_env) {
            final_env_cr <- cur_env_cr
            if (any_non_exact) {
                sib_crs <- vector("list", length(valid_ind))
                for (k in seq_along(valid_ind)) {
                    pid <- as.integer(slot_vec[valid_ind[k]])
                    if (pid == anchor_id) next
                    pr <- preds[[k]]
                    if (isTRUE(pr$exact)) {
                        if (isTRUE(pr$is_discrete)) {
                            sib_crs[[k]] <- if (is.null(pr$range_c)) {
                                cur_env_cr
                            } else {
                                c(min(cur_env_cr[1L], pr$range_c[1L]), max(cur_env_cr[2L], pr$range_c[2L]))
                            }
                        }
                    } else {
                        gb_p <- get_gb(pid)
                        p_data_axis <- if (is.coord_flip(x[[pid]])) {
                            if (identical(axis_nm, "x")) "y" else "x"
                        } else {
                            axis_nm
                        }
                        p_sc <- gb_p$layout[[paste0("panel_scales_", p_data_axis)]][[1L]]
                        cr_p <- get_continuous_limits(gb_p, axis = axis_nm, panel_idx = 1L, data_axis = p_data_axis, scale_idx = 1L)
                        if (isTRUE(p_sc$is_discrete()) && length(cr_p) == 2L && all(is.finite(cr_p))) {
                            sib_crs[[k]] <- cr_p
                            final_env_cr <- c(min(final_env_cr[1L], cr_p[1L]), max(final_env_cr[2L], cr_p[2L]))
                        }
                    }
                }
                if (final_env_cr[1L] < cur_env_cr[1L] - 1e-12 || final_env_cr[2L] > cur_env_cr[2L] + 1e-12) {
                    spec_env <- spec
                    spec_env$discrete_continuous_limits <- final_env_cr
                    ## Propagate widened union envelope to any sibling whose post-pass-1
                    ## range (`cr_k`) remained strictly narrower inside `final_env_cr`.
                    for (k in seq_along(valid_ind)) {
                        ind <- valid_ind[k]
                        pid <- as.integer(slot_vec[ind])
                        if (pid == anchor_id) next
                        cr_k <- sib_crs[[k]]
                        if (!is.null(cr_k) && (cr_k[1L] > final_env_cr[1L] + 1e-12 || cr_k[2L] < final_env_cr[2L] - 1e-12)) {
                            sp_k <- spec_env
                            sp_k$target_gb <- get_gb(pid)
                            x[[pid]] <<- suppressMessages(x[[pid]] + sp_k)
                            gb_cache[pid] <<- list(NULL)
                            if (pid != 1L && need_coord && !is.coord_fixed(x[[pid]])) {
                                sub_gb <- get_gb(pid)
                                x <<- adjust_coord(x, pid, ind, type = coord_type, gb = sub_gb)
                                gb_cache[pid] <<- list(NULL)
                            }
                        }
                    }
                }
            }

            if (final_env_cr[1L] < orig_base_cr[1L] - 1e-12 || final_env_cr[2L] > orig_base_cr[2L] + 1e-12) {
                tree_lims <- .discrete_cr_to_tree_limits(spec$tree_frame, final_env_cr)
                anc_flipped <- is.coord_flip(x[[anchor_id]])
                anc_data_axis <- if (anc_flipped) {
                    if (identical(axis_nm, "x")) "y" else "x"
                } else {
                    axis_nm
                }
                anc_sc <- anchor_gb$layout[[paste0("panel_scales_", anc_data_axis)]][[1L]]
                anc_cloned <- .clone_continuous_scale_with_limits(
                    anc_sc,
                    limits = tree_lims,
                    data_axis = anc_data_axis,
                    flipped = anc_flipped
                )
                x[[anchor_id]] <<- suppressMessages(x[[anchor_id]] + anc_cloned)
                gb_cache[anchor_id] <<- list(NULL)
            }
        }
        invisible(NULL)
    }

    if (align == "x" || align == "xy") {
        align_axis_slots(x$layout[, x$main_col], axis_nm = "x", coord_type = "height")
        mp <- x[[1L]]
    }

    if (align == "y" || align == "xy") {
        align_axis_slots(x$layout[x$main_row, ], axis_nm = "y", coord_type = "width")
        mp <- x[[1L]]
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
