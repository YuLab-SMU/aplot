test_that("xlim2 preserves discrete panel range with nudged geoms", {
    skip_if_not_installed("ggplot2")

    expr <- c(
        0.10, 0.20, 0.30, 0.40, 0.50,
        0.15, 0.25, 0.35, 0.45, 0.55,
        0.12, 0.22, 0.32, 0.42, 0.52,
        0.18, 0.28, 0.38, 0.48, 0.58,
        0.14, 0.24, 0.34, 0.44, 0.54
    )
    heat_data <- expand.grid(
        condition = paste0("t", 1:5),
        gene = paste0("g", 1:5)
    )
    heat_data$expr <- expr

    fig_heat <- ggplot2::ggplot() +
        ggplot2::geom_tile(
            data = heat_data,
            ggplot2::aes(condition, gene, fill = expr),
            position = ggplot2::position_nudge(x = -1)
        ) +
        ggplot2::scale_y_discrete(position = "right") +
        ggplot2::theme_minimal() +
        ggplot2::xlab(NULL) +
        ggplot2::ylab(NULL)

    point_data <- data.frame(
        condition = paste0("t", 1:5),
        value = 2:6
    )
    fig_point <- ggplot2::ggplot() +
        ggplot2::geom_point(
            data = point_data,
            ggplot2::aes(condition, value, size = value, color = condition),
            position = ggplot2::position_nudge(x = -1)
        ) +
        ggplot2::theme_minimal() +
        ggplot2::xlab(NULL) +
        ggplot2::ylab(NULL)

    heat_range <- ggplot2::ggplot_build(fig_heat)$layout$panel_params[[1]]$x$continuous_range
    aligned_range <- ggplot2::ggplot_build(fig_point + xlim2(fig_heat))$layout$panel_params[[1]]$x$continuous_range

    expect_identical(unname(aligned_range), unname(heat_range))
})

test_that("insert_left and ylim2 align continuous flipped plots to discrete axes", {
    skip_if_not_installed("ggplot2")

    heat_data <- expand.grid(
        condition = paste0("c", 1:4),
        celltype = paste0("cell", 1:5)
    )
    heat_data$value <- seq_len(nrow(heat_data))

    pb <- ggplot2::ggplot(heat_data, ggplot2::aes(x = condition, y = celltype)) +
        ggplot2::geom_tile(ggplot2::aes(fill = value)) +
        ggplot2::scale_y_discrete(expand = c(0, 0), position = "right") +
        ggplot2::scale_x_discrete(expand = c(0, 0))

    seg_data <- data.frame(
        x = c(1, 2, 3, 4, 5),
        y = c(0, 0, 0, 0, 0),
        xend = c(1, 2, 3, 4, 5),
        yend = c(1, 2, 1.5, 3, 2.5)
    )
    pa <- ggplot2::ggplot(seg_data) +
        ggplot2::geom_segment(ggplot2::aes(x = x, y = y, xend = xend, yend = yend)) +
        ggplot2::scale_x_continuous(breaks = 1:5, labels = paste0("cell", 1:5)) +
        ggplot2::coord_flip() +
        ggplot2::scale_y_reverse() +
        ggplot2::theme_void()

    ap <- insert_left(pb, pa, width = 0.3)
    pw <- as.patchwork(ap)
    expect_s3_class(pw, "patchwork")
    expect_s3_class(patchwork::patchworkGrob(pw), "gtable")

    pb_y_range <- ggplot2::ggplot_build(pb)$layout$panel_params[[1]]$y$continuous_range
    pa_y_range <- ggplot2::ggplot_build(suppressMessages(pa + ylim2(pb)))$layout$panel_params[[1]]$y$continuous_range
    expect_identical(unname(pa_y_range), unname(pb_y_range))

    pa_rev <- ggplot2::ggplot(seg_data) +
        ggplot2::geom_segment(ggplot2::aes(x = x, y = y, xend = xend, yend = yend)) +
        ggplot2::scale_x_reverse() +
        ggplot2::coord_flip()
    gb_rev <- ggplot2::ggplot_build(suppressMessages(pa_rev + ylim2(pb)))
    expect_false(anyNA(gb_rev$data[[1]]$x))
    expect_identical(unname(gb_rev$layout$panel_params[[1]]$y$continuous_range), c(-5.5, -0.5))
})

test_that("xlim2 handles explicit discrete limits on continuous scales", {
    skip_if_not_installed("ggplot2")

    p_cont <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    p_ref <- ggplot2::ggplot(data.frame(x = c("a", "b", "c"), y = 1:3), ggplot2::aes(x, y)) +
        ggplot2::geom_point()

    gb <- ggplot2::ggplot_build(suppressMessages(p_cont + xlim2(p_ref, limits = c("a", "b", "c"))))
    expect_identical(unname(gb$layout$panel_params[[1]]$x$continuous_range), c(0.4, 3.6))

    gb_ord <- ggplot2::ggplot_build(suppressMessages(p_cont + xlim2(p_ref, limits = ordered(c("a", "b", "c")))))
    expect_identical(unname(gb_ord$layout$panel_params[[1]]$x$continuous_range), c(0.4, 3.6))

    gb_empty <- ggplot2::ggplot_build(suppressMessages(p_cont + xlim2(p_ref, limits = character(0))))
    expect_length(gb_empty$layout$panel_params[[1]]$x$continuous_range, 2L)
})

test_that("xlim2 preserves explicit Date, POSIXct, and difftime limits", {
    skip_if_not_installed("ggplot2")

    d1 <- as.Date("2020-01-01") + 0:9
    p_date1 <- ggplot2::ggplot(data.frame(x = d1, y = 1:10), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    p_date2 <- ggplot2::ggplot(data.frame(x = d1[3:7], y = 3:7), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    gb_date <- ggplot2::ggplot_build(
        suppressMessages(p_date2 + xlim2(p_date1, limits = as.Date(c("2020-01-01", "2020-01-10"))))
    )
    expect_equal(unname(gb_date$layout$panel_params[[1]]$x$continuous_range), c(18261.55, 18271.45), tolerance = 1e-6)

    t0 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")
    p_posix1 <- ggplot2::ggplot(data.frame(x = t0 + (0:9) * 3600, y = 1:10), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    p_posix2 <- ggplot2::ggplot(data.frame(x = t0 + (2:6) * 3600, y = 3:7), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    gb_posix <- ggplot2::ggplot_build(
        suppressMessages(p_posix2 + xlim2(p_posix1, limits = c(t0, t0 + 10 * 3600)))
    )
    expect_equal(
        unname(gb_posix$layout$panel_params[[1]]$x$continuous_range),
        as.numeric(c(t0 - 1800, t0 + 10.5 * 3600)),
        tolerance = 1e-3
    )

    p_hms1 <- ggplot2::ggplot(data.frame(x = as.difftime(0:10, units = "hours"), y = 1:11), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    p_hms2 <- ggplot2::ggplot(data.frame(x = as.difftime(2:6, units = "hours"), y = 3:7), ggplot2::aes(x, y)) +
        ggplot2::geom_point()
    gb_hms <- ggplot2::ggplot_build(
        suppressMessages(p_hms2 + xlim2(p_hms1, limits = as.difftime(c(0, 10), units = "hours")))
    )
    expect_equal(unname(gb_hms$layout$panel_params[[1]]$x$continuous_range), c(-0.5, 10.5), tolerance = 1e-6)
})

test_that("xlim2 does not drop endpoints when scale transformation yields NaN", {
    skip_if_not_installed("ggplot2")

    heat_data <- expand.grid(
        condition = paste0("t", 1:5),
        gene = paste0("g", 1:5)
    )
    heat_data$expr <- seq_len(nrow(heat_data))
    pb_nudge <- ggplot2::ggplot(heat_data, ggplot2::aes(condition, gene, fill = expr)) +
        ggplot2::geom_tile(position = ggplot2::position_nudge(x = -1))

    p_log <- ggplot2::ggplot(data.frame(x = 1:4, y = 1:4), ggplot2::aes(x, y)) +
        ggplot2::geom_point() +
        ggplot2::scale_x_log10()

    gb_log <- ggplot2::ggplot_build(suppressMessages(p_log + xlim2(pb_nudge)))
    xr <- unname(gb_log$layout$panel_params[[1]]$x$continuous_range)
    expect_length(xr, 2L)
    expect_true(xr[2] > xr[1])
    expect_false(anyNA(gb_log$data[[1]]$x))
})
