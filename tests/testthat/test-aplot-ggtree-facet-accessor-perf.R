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

test_that("as.patchwork caches ggplot_build calls across multi-track compositions", {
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

    build_calls <- 0L
    orig_build <- ggplot2::ggplot_build
    trace(ggplot2::ggplot_build, tracer = function() { build_calls <<- build_calls + 1L }, print = FALSE)
    on.exit(suppressMessages(untrace(ggplot2::ggplot_build)), add = TRUE)

    pw <- as.patchwork(ap)
    expect_s3_class(pw, "patchwork")
    ## 5 subplots -> each built once during alignment (5 builds total, down from 13+ previously)
    expect_lte(build_calls, 6L)
})
