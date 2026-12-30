test_that("integer and 2D accessors do not corrupt aplot internal slots (#21)", {
    p1 <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, disp)) + ggplot2::geom_point()
    p2 <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg)) + ggplot2::geom_density()
    p3 <- ggplot2::ggplot(mtcars, ggplot2::aes(x = 1, y = disp)) + ggplot2::geom_boxplot()

    ap <- p1 |>
        insert_top(p2, height = 0.3) |>
        insert_right(p3, width = 0.2)

    expect_true(aplot:::.is_ggplot(ap[[1L]]))
    expect_true(aplot:::.is_ggplot(ap[[2L]]))
    expect_true(aplot:::.is_ggplot(ap[[3L]]))
    expect_null(ap[1L, 2L])
    expect_true(aplot:::.is_ggplot(ap[2L, 1L]))
    expect_true(aplot:::.is_ggplot(ap[2L, 2L]))

    orig_width <- ap$width
    ap[[2L]] <- ap[[2L]] + ggplot2::theme_minimal()
    expect_identical(ap$width, orig_width)
    expect_true(aplot:::.is_ggplot(ap[[2L]]))

    ap[2L, 2L] <- ap[2L, 2L] + ggplot2::theme_void()
    expect_identical(ap$width, orig_width)
    expect_error(ap[1L, 2L] <- p2, "is NULL, it can not be replaced")
    expect_error(ap[[2L]] <- "not_a_plot", "The value should be a ggplot object")
})

test_that("xlab2 and ylab2 preserve CoordFlip and CoordFixed", {
    p_flip <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) +
        ggplot2::geom_boxplot() +
        ggplot2::coord_flip() +
        xlab2("MPG Label")
    expect_s3_class(p_flip$coordinates, "CoordFlip")
    expect_identical(p_flip$coordinates$clip, "off")

    p_fixed <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
        ggplot2::geom_point() +
        ggplot2::coord_fixed(ratio = 2) +
        ylab2("Weight")
    expect_true(aplot:::is.coord_fixed(p_fixed))
    expect_equal(p_fixed$coordinates$ratio, 2)
    expect_identical(p_fixed$coordinates$clip, "off")
})

test_that("insert_left and insert_right align ggtree symmetrically with layer-aes, ggnewscale, and subset heatmaps (#11, #40)", {
    skip_if_not_installed("ggtree")
    skip_if_not_installed("ape")

    set.seed(42)
    tr <- ape::rtree(10)
    p_tree <- ggtree::ggtree(tr, branch.length = "none")
    taxa_top_down <- aplot:::get_taxa_order(p_tree)
    taxa_bottom_up <- rev(taxa_top_down)

    ## Issue #40: layer-level aes() on geom_tile (empty top-level ggplot()$mapping) + ordered factor + ggnewscale
    hm_df <- data.frame(
        gene_name = factor(taxa_top_down, levels = taxa_bottom_up, ordered = TRUE),
        Env = "Env",
        V1 = rep(c("A", "B"), 5),
        OGT = "OGT",
        V2 = seq(10, 100, length.out = 10),
        stringsAsFactors = FALSE
    )
    p_hm40 <- ggplot2::ggplot(data = hm_df) +
        ggplot2::geom_tile(ggplot2::aes(x = Env, y = gene_name, fill = V1))
    if (requireNamespace("ggnewscale", quietly = TRUE)) {
        p_hm40 <- p_hm40 +
            ggnewscale::new_scale_fill() +
            ggplot2::geom_tile(ggplot2::aes(x = OGT, y = gene_name, fill = V2))
    }
    ap40 <- insert_left(p_hm40, p_tree, width = 0.8)
    pw40 <- as.patchwork(ap40)
    expect_s3_class(pw40, "patchwork")
    expect_s3_class(patchwork::patchworkGrob(pw40), "gtable")

    ## Issue #11: subset of genomes in faceted heatmap aligned in BOTH directions
    sub_taxa <- taxa_top_down[c(2, 4, 5, 8, 10)]
    sub_df <- expand.grid(
        genome = sub_taxa,
        pathway = c("P1", "P2", "P3"),
        stringsAsFactors = FALSE
    )
    sub_df$cat <- ifelse(sub_df$pathway == "P3", "CatB", "CatA")
    sub_df$completeness <- seq_len(nrow(sub_df)) / nrow(sub_df)

    p_sub <- ggplot2::ggplot(sub_df) +
        ggplot2::geom_tile(ggplot2::aes(x = pathway, y = genome, fill = completeness)) +
        ggplot2::facet_grid(. ~ cat, scales = "free_x", space = "free_x")

    ap_left <- insert_left(p_sub, p_tree, width = 0.4)
    ap_right <- insert_right(p_tree, p_sub, width = 2.0)

    pw_left <- as.patchwork(ap_left)
    pw_right <- as.patchwork(ap_right)
    expect_s3_class(patchwork::patchworkGrob(pw_left), "gtable")
    expect_s3_class(patchwork::patchworkGrob(pw_right), "gtable")

    ## Exact coordinate invariant: discrete limits equal full tree bottom-up order & continuous ranges match
    gb_tree <- ggplot2::ggplot_build(p_tree)
    tree_yr <- gb_tree$layout$panel_params[[1]]$y$continuous_range

    gb_sub_from_tree <- ggplot2::ggplot_build(suppressMessages(p_sub + ylim2(p_tree)))
    expect_identical(gb_sub_from_tree$layout$panel_params[[1]]$y$limits, taxa_bottom_up)
    expect_equal(unname(gb_sub_from_tree$layout$panel_params[[1]]$y$continuous_range),
                 unname(tree_yr), tolerance = 1e-10)

    ## Top/bottom alignment with dendrogram across n = 4, 6, 8, 10, 12 (asserting exact continuous_range equality!)
    for (n_tip in c(4L, 6L, 8L, 10L, 12L)) {
        tr_n <- ape::rtree(n_tip)
        p_dendro <- ggtree::ggtree(tr_n, layout = "dendrogram")
        d_order <- rev(aplot:::get_taxa_order(p_dendro))
        keep_n <- d_order[seq(1L, n_tip, by = 2L)]
        sub_x_df <- data.frame(genome = keep_n, score = seq_along(keep_n), stringsAsFactors = FALSE)
        p_bar_x <- ggplot2::ggplot(sub_x_df) +
            ggplot2::geom_col(ggplot2::aes(x = genome, y = score))

        pw_top <- as.patchwork(insert_top(p_bar_x, p_dendro, height = 0.4))
        pw_bot <- as.patchwork(insert_bottom(p_dendro, p_bar_x, height = 2.0))
        expect_s3_class(patchwork::patchworkGrob(pw_top), "gtable")
        expect_s3_class(patchwork::patchworkGrob(pw_bot), "gtable")

        ## Extract aligned subplots inside patchwork and verify exact x continuous_range match
        gb_top_dendro <- ggplot2::ggplot_build(pw_top$patches$plots[[1L]])
        gb_top_bar <- ggplot2::ggplot_build(pw_top)
        expect_identical(gb_top_bar$layout$panel_params[[1L]]$x$limits, d_order)
        expect_equal(
            unname(gb_top_bar$layout$panel_params[[1L]]$x$continuous_range),
            unname(gb_top_dendro$layout$panel_params[[1L]]$x$continuous_range),
            tolerance = 1e-8
        )

        gb_bot_dendro <- ggplot2::ggplot_build(pw_bot$patches$plots[[1L]])
        gb_bot_bar <- ggplot2::ggplot_build(pw_bot)
        expect_identical(gb_bot_bar$layout$panel_params[[1L]]$x$limits, d_order)
        expect_equal(
            unname(gb_bot_bar$layout$panel_params[[1L]]$x$continuous_range),
            unname(gb_bot_dendro$layout$panel_params[[1L]]$x$continuous_range),
            tolerance = 1e-8
        )
    }
})

test_that("multi-panel free-scale facets match by facet values across reordered levels and unequal panel counts", {
    df_tile <- rbind(
        expand.grid(Sample = c("S1", "S2", "S3"), OTU = c("O1", "O2"), time = "Early", stringsAsFactors = FALSE),
        expand.grid(Sample = c("S4", "S5", "S6", "S7"), OTU = c("O1", "O2"), time = "Mid", stringsAsFactors = FALSE),
        expand.grid(Sample = c("S8", "S9"), OTU = c("O1", "O2"), time = "Late", stringsAsFactors = FALSE)
    )
    df_tile$Abundance <- seq_len(nrow(df_tile))

    df_bar <- data.frame(
        Sample = c("S1", "S2", "S3", "S4", "S6", "S7", "S9", "S8"),
        time = c("Early", "Early", "Early", "Mid", "Mid", "Mid", "Late", "Late"),
        Observe = c(10, 20, 15, 30, 25, 40, 18, 22),
        stringsAsFactors = FALSE
    )

    p1 <- ggplot2::ggplot(df_tile, ggplot2::aes(x = Sample, y = OTU, fill = Abundance)) +
        ggplot2::geom_tile() +
        ggplot2::facet_wrap(~time, scales = "free_x")
    p2 <- ggplot2::ggplot(df_bar, ggplot2::aes(x = Sample, y = Observe, fill = time)) +
        ggplot2::geom_col() +
        ggplot2::facet_wrap(~time, scales = "free_x")

    p2_aligned <- suppressMessages(p2 + xlim2(p1))
    gb1 <- ggplot2::ggplot_build(p1)
    gb2 <- ggplot2::ggplot_build(p2_aligned)

    expect_equal(length(gb2$layout$panel_params), 3L)
    for (k in 1:3) {
        expect_identical(gb2$layout$panel_params[[k]]$x$limits,
                         gb1$layout$panel_params[[k]]$x$limits)
        expect_equal(unname(gb2$layout$panel_params[[k]]$x$continuous_range),
                     unname(gb1$layout$panel_params[[k]]$x$continuous_range),
                     tolerance = 1e-10)
    }

    ap <- insert_top(p1, p2, height = 0.35)
    expect_s3_class(patchwork::patchworkGrob(as.patchwork(ap)), "gtable")

    ## Reordered factor levels on target (Mid, Early) vs character on anchor (Early, Mid)
    df_anchor_2 <- rbind(
        expand.grid(Sample = c("S1", "S2"), OTU = c("O1", "O2"), time = "Early", stringsAsFactors = FALSE),
        expand.grid(Sample = c("S3", "S4", "S5"), OTU = c("O1", "O2"), time = "Mid", stringsAsFactors = FALSE)
    )
    df_anchor_2$v <- seq_len(nrow(df_anchor_2))
    p_anc <- ggplot2::ggplot(df_anchor_2, ggplot2::aes(Sample, OTU, fill = v)) +
        ggplot2::geom_tile() +
        ggplot2::facet_wrap(~time, scales = "free_x")

    df_tgt_reord <- data.frame(
        Sample = c("S1", "S2", "S3", "S4", "S5"),
        y = 1:5,
        time = factor(c("Early", "Early", "Mid", "Mid", "Mid"), levels = c("Mid", "Early"))
    )
    p_tgt <- ggplot2::ggplot(df_tgt_reord, ggplot2::aes(Sample, y)) +
        ggplot2::geom_col() +
        ggplot2::facet_wrap(~time, scales = "free_x")

    gb_reord <- ggplot2::ggplot_build(p_tgt + xlim2(p_anc))
    ## Panel 1 is Mid -> S3, S4, S5; Panel 2 is Early -> S1, S2
    expect_identical(gb_reord$layout$panel_params[[1L]]$x$limits, c("S3", "S4", "S5"))
    expect_identical(gb_reord$layout$panel_params[[2L]]$x$limits, c("S1", "S2"))

    ## Subset of panels on target (target only has Mid, missing Early -> aligns Mid instead of falling back to Early!)
    p_tgt_sub <- ggplot2::ggplot(df_tgt_reord[df_tgt_reord$time == "Mid", ], ggplot2::aes(Sample, y)) +
        ggplot2::geom_col() +
        ggplot2::facet_wrap(~time, scales = "free_x", drop = TRUE)
    gb_sub <- ggplot2::ggplot_build(p_tgt_sub + xlim2(p_anc))
    expect_identical(gb_sub$layout$panel_params[[1L]]$x$limits, c("S3", "S4", "S5"))

    ## Unmatched extra panel on target warns and keeps its own limits instead of falling back to panel 1
    df_tgt_extra <- rbind(
        df_tgt_reord,
        data.frame(Sample = c("S8", "S9"), y = 6:7, time = factor("FollowUp", levels = c("Mid", "Early", "FollowUp")))
    )
    p_tgt_extra <- ggplot2::ggplot(df_tgt_extra, ggplot2::aes(Sample, y)) +
        ggplot2::geom_col() +
        ggplot2::facet_wrap(~time, scales = "free_x")
    expect_warning(
        gb_extra <- ggplot2::ggplot_build(p_tgt_extra + xlim2(p_anc)),
        "not present in reference plot"
    )
    expect_identical(gb_extra$layout$panel_params[[1L]]$x$limits, c("S3", "S4", "S5"))
    expect_identical(gb_extra$layout$panel_params[[2L]]$x$limits, c("S1", "S2"))
    expect_identical(gb_extra$layout$panel_params[[3L]]$x$limits, c("S8", "S9"))
})

test_that("continuous anchor aligns onto discrete target subplot without losing trained levels", {
    pd <- ggplot2::ggplot(data.frame(g = factor(c("a", "b", "c", "d")), y = 1:4), ggplot2::aes(g, y)) +
        ggplot2::geom_col()
    pc_inner <- ggplot2::ggplot(data.frame(x = c(1.5, 3.5), y = c(1, 2)), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    gb_inner <- ggplot2::ggplot_build(pd + xlim2(pc_inner))
    expect_identical(gb_inner$layout$panel_params[[1L]]$x$limits, c("a", "b", "c", "d"))
    expect_true(all(is.finite(gb_inner$layout$panel_params[[1L]]$x$continuous_range)))

    pc_wide <- ggplot2::ggplot(data.frame(x = c(0, 5), y = c(1, 2)), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    gb_pc_wide <- ggplot2::ggplot_build(pc_wide)
    gb_wide <- ggplot2::ggplot_build(pd + xlim2(pc_wide))
    expect_identical(gb_wide$layout$panel_params[[1L]]$x$limits, c("a", "b", "c", "d"))
    expect_equal(
        unname(gb_wide$layout$panel_params[[1L]]$x$continuous_range),
        unname(gb_pc_wide$layout$panel_params[[1L]]$x$continuous_range),
        tolerance = 1e-10
    )
})

test_that("transformed ggtree taxon axes (scale_y_reverse, scale_y_log10, scale_y_sqrt, flipped) retain all branches and align NPC coordinates", {
    skip_if_not_installed("ggtree")
    skip_if_not_installed("ape")

    set.seed(7)
    tr <- ape::rtree(6)

    ## 1. Exact reproduction of scale_y_reverse() on rectangular ggtree (both insert_left and insert_right)
    p_tree_rev <- suppressMessages(ggtree::ggtree(tr, branch.length = "none") + ggplot2::scale_y_reverse())
    taxa <- ggtree::get_taxa_name(p_tree_rev)
    p_bar <- ggplot2::ggplot(
        data.frame(genome = factor(taxa, levels = taxa), score = 1:6),
        ggplot2::aes(score, genome)
    ) + ggplot2::geom_col()

    pw_rev <- as.patchwork(insert_left(p_bar, p_tree_rev, width = 0.3))
    expect_s3_class(patchwork::patchworkGrob(pw_rev), "gtable")
    gb_tree_rev <- ggplot2::ggplot_build(pw_rev$patches$plots[[1L]])
    gb_bar_rev <- ggplot2::ggplot_build(pw_rev)

    expect_equal(nrow(gb_tree_rev$data[[1L]]), 11L)
    expect_equal(unname(gb_tree_rev$layout$panel_params[[1L]]$y$continuous_range), c(-6.45, -0.55), tolerance = 1e-8)
    expect_equal(unname(gb_bar_rev$layout$panel_params[[1L]]$y$continuous_range), c(0.55, 6.45), tolerance = 1e-8)

    ## Verify exact 1-for-1 NPC y-coordinate parity between reversed tree tips and bar centers
    tip_df <- p_tree_rev$data[p_tree_rev$data$isTip, c("label", "y")]
    cr_tr <- gb_tree_rev$layout$panel_params[[1L]]$y$continuous_range
    cr_br <- gb_bar_rev$layout$panel_params[[1L]]$y$continuous_range
    bar_lvs <- gb_bar_rev$layout$panel_params[[1L]]$y$limits
    npc_tree <- (-tip_df$y - cr_tr[1L]) / diff(cr_tr)
    npc_bar <- (match(tip_df$label, bar_lvs) - cr_br[1L]) / diff(cr_br)
    expect_equal(npc_tree, npc_bar, tolerance = 1e-10)

    ## Direct ylim2() with transformed ggtree as target preserves scale_y_reverse() and matches unaligned p_bar range [0.40, 6.60] -> [-6.60, -0.40]
    cr_bar_orig <- ggplot2::ggplot_build(p_bar)$layout$panel_params[[1L]]$y$continuous_range
    gb_direct_rev <- ggplot2::ggplot_build(suppressMessages(p_tree_rev + ylim2(p_bar)))
    expect_equal(nrow(gb_direct_rev$data[[1L]]), 11L)
    expect_equal(
        unname(gb_direct_rev$layout$panel_params[[1L]]$y$continuous_range),
        unname(cr_bar_orig - (length(taxa) + 1)),
        tolerance = 1e-8
    )

    ## 2. Nonlinear transforms: scale_y_log10() and scale_y_sqrt() never drop tree segments
    for (tr_fn in list(ggplot2::scale_y_log10, ggplot2::scale_y_sqrt)) {
        p_tr_nl <- suppressMessages(ggtree::ggtree(tr, branch.length = "none") + tr_fn())
        pw_nl <- as.patchwork(insert_left(p_bar, p_tr_nl, width = 0.3))
        expect_s3_class(patchwork::patchworkGrob(pw_nl), "gtable")
        gb_nl <- ggplot2::ggplot_build(pw_nl$patches$plots[[1L]])
        expect_equal(nrow(gb_nl$data[[1L]]), 11L)
        cr_nl <- gb_nl$layout$panel_params[[1L]]$y$continuous_range
        expect_true(all(is.finite(cr_nl)) && cr_nl[2L] > cr_nl[1L])
    }

    ## 3. Flipped dendrogram + scale_y_reverse() on taxon axis
    p_dendro_rev <- suppressMessages(ggtree::ggtree(tr, layout = "dendrogram") + ggplot2::scale_y_reverse())
    p_bar_x <- ggplot2::ggplot(
        data.frame(genome = taxa, score = 1:6, stringsAsFactors = FALSE),
        ggplot2::aes(genome, score)
    ) + ggplot2::geom_col()
    pw_drev <- as.patchwork(insert_top(p_bar_x, p_dendro_rev, height = 0.4))
    expect_s3_class(patchwork::patchworkGrob(pw_drev), "gtable")
    gb_drev_tree <- ggplot2::ggplot_build(pw_drev$patches$plots[[1L]])
    gb_drev_bar <- ggplot2::ggplot_build(pw_drev)
    expect_equal(nrow(gb_drev_tree$data[[1L]]), 11L)
    expect_equal(unname(gb_drev_tree$layout$panel_params[[1L]]$x$continuous_range), c(-6.45, -0.55), tolerance = 1e-8)
    expect_equal(unname(gb_drev_bar$layout$panel_params[[1L]]$x$continuous_range), c(0.55, 6.45), tolerance = 1e-8)

    ## 4. 3-panel subset bar (resolution = 2 -> asymmetric cr [0.10, 6.25]) + reversed tree + geom_point:
    ##    verifies Stage-2 propagation updates narrower geom_point sibling and reversed tree (`y_mapped + 7 == y_disc`)
    odd_taxa <- gb_bar_rev$layout$panel_params[[1L]]$y$limits[c(1L, 3L, 5L)]
    p_sub_odd <- ggplot2::ggplot(
        data.frame(genome = odd_taxa, score = c(2, 4, 6), stringsAsFactors = FALSE),
        ggplot2::aes(score, genome)
    ) + ggplot2::geom_col()
    p_pt_all <- ggplot2::ggplot(
        data.frame(genome = taxa, val = 1:6, stringsAsFactors = FALSE),
        ggplot2::aes(val, genome)
    ) + ggplot2::geom_point()
    pw_3 <- as.patchwork(p_sub_odd |> insert_left(p_tree_rev, width = 0.3) |> insert_right(p_pt_all, width = 0.3))
    gb_3_tree <- ggplot2::ggplot_build(pw_3$patches$plots[[1L]])
    gb_3_pt <- ggplot2::ggplot_build(pw_3$patches$plots[[2L]])
    gb_3_sub <- ggplot2::ggplot_build(pw_3)
    expect_equal(nrow(gb_3_tree$data[[1L]]), 11L)
    expect_equal(
        unname(gb_3_pt$layout$panel_params[[1L]]$y$continuous_range),
        unname(gb_3_sub$layout$panel_params[[1L]]$y$continuous_range),
        tolerance = 1e-8
    )
    expect_equal(
        unname(gb_3_tree$layout$panel_params[[1L]]$y$continuous_range + (length(taxa) + 1)),
        unname(gb_3_sub$layout$panel_params[[1L]]$y$continuous_range),
        tolerance = 1e-8
    )
})

test_that("as.patchwork caches ggplot_build calls across multi-track and tree-anchor compositions", {
    p_main <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, disp)) + ggplot2::geom_point()
    p_top <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg)) + ggplot2::geom_histogram(bins = 10)
    p_bot <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) + ggplot2::geom_line()
    p_left <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), disp)) + ggplot2::geom_boxplot()
    p_right <- ggplot2::ggplot(mtcars, ggplot2::aes(hp, disp)) + ggplot2::geom_point()

    ap <- p_main |>
        insert_top(p_top, height = 0.2) |>
        insert_bottom(p_bot, height = 0.2) |>
        insert_left(p_left, width = 0.2) |>
        insert_right(p_right, width = 0.2)

    cnt <- new.env(parent = emptyenv())
    cnt$n <- 0L
    trace(ggplot2::ggplot_build, tracer = function() { cnt$n <- cnt$n + 1L }, print = FALSE)
    on.exit(suppressMessages(untrace(ggplot2::ggplot_build)), add = TRUE)

    pw <- as.patchwork(ap)
    expect_s3_class(pw, "patchwork")
    ## 5 subplots -> each built exactly once during alignment (5 builds total, down from 13+ previously)
    expect_equal(cnt$n, 5L)

    if (requireNamespace("ggtree", quietly = TRUE) && requireNamespace("ape", quietly = TRUE)) {
        suppressMessages(untrace(ggplot2::ggplot_build))
        set.seed(11)
        tr6 <- ape::rtree(6)
        p_tr6 <- ggtree::ggtree(tr6, layout = "dendrogram")
        p_b6 <- ggplot2::ggplot(
            data.frame(g = tr6$tip.label, v = 1:6, stringsAsFactors = FALSE),
            ggplot2::aes(g, v)
        ) + ggplot2::geom_col()
        ap_tr <- insert_top(p_b6, p_tr6, height = 0.4)

        trace(ggplot2::ggplot_build, tracer = function() { cnt$n <- cnt$n + 1L }, print = FALSE)
        cnt$n <- 0L
        invisible(ggplot2::ggplot_build(p_tr6))
        invisible(ggplot2::ggplot_build(p_b6))
        cost_one_each <- cnt$n

        cnt$n <- 0L
        pw_tr <- as.patchwork(ap_tr)
        expect_s3_class(pw_tr, "patchwork")
        ## 2 subplots (small-N dendrogram + full discrete bar) -> each built once (0 extra rebuilds!)
        expect_equal(cnt$n, cost_one_each)
    }
})
