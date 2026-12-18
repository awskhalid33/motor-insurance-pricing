# Use the same colours across the training figures.
m1_draw_diagnostic <- function(path, draw) {
    grDevices::png(path, width = 2400, height = 1280, res = 200, bg = "white")
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device), add = TRUE)
    graphics::par(mfrow = c(1, 2), oma = c(3.2, 0.5, 4, 0.7),
                  family = "sans", col.axis = "#364D61", col.lab = "#253B4C",
                  col.main = "#17334A", fg = "#536777", cex.axis = 0.84,
                  cex.lab = 0.9, mgp = c(2.3, 0.65, 0), tcl = -0.25, las = 1)
    draw()
    invisible(path)
}

m1_plot_exposure <- function(cv) {
    a <- cv$exposure_cv
    detail <- cv$exposure_cv_folds
    blue <- "#315C79"
    gold <- "#B67721"
    y <- rev(seq_len(nrow(a)))
    axes <- function(xmax, title, label) {
        par(mar = c(4.5, 7.5, 2.8, 1))
        plot(NA, xlim = c(0, xmax), ylim = c(0.4, max(y) + 0.7), axes = FALSE,
             xaxs = "i", xlab = label, ylab = "", main = title, cex.main = 1.02)
        ticks <- pretty(c(0, xmax), 5)
        ticks <- ticks[ticks >= 0 & ticks <= xmax]
        abline(v = ticks, col = "#E2E8EB")
        axis(1, at = ticks, col = NA, col.axis = "#364D61")
        axis(2, at = y, labels = a$Period, tick = FALSE, line = -0.3, cex.axis = 0.79)
    }
    axes(max(1.2, detail$AE, a$AE) * 1.13, "Claim count calibration", "Observed / expected")
    abline(v = 1, lty = 2, col = "#707F8D", lwd = 1.5)
    for (j in seq_along(y)) {
        values <- detail$AE[detail$Period == a$Period[j]]
        points(values, y[j] + seq(-0.18, 0.18, length.out = length(values)),
               pch = 21, bg = "#CAD5DE", col = "#8297A7", cex = 0.84)
    }
    points(a$AE, y, pch = 23, bg = blue, col = "white", cex = 1.65)
    legend("top", inset = c(0, -0.075), xpd = NA, legend = c("Pooled", "Individual folds"),
           pch = c(23, 21), pt.bg = c(blue, "#CAD5DE"), col = c(blue, "#8297A7"),
           horiz = TRUE, bty = "n", cex = 0.77)
    axes(max(a$PolicyPct, a$PearsonPct, na.rm = TRUE) * 1.13,
         "Contribution to the Pearson statistic", "Share of total (%)")
    rect(0, y + 0.025, a$PolicyPct, y + 0.24, col = blue, border = NA)
    rect(0, y - 0.24, a$PearsonPct, y - 0.025, col = gold, border = NA)
    legend("top", inset = c(0, -0.075), xpd = NA, legend = c("Policies", "Pearson statistic"),
           fill = c(blue, gold), border = NA, horiz = TRUE, bty = "n", cex = 0.77)
    mtext("M1 claim frequency by exposure period", outer = TRUE, side = 3,
          line = 1.2, font = 2, cex = 1.25, col = "#17334A")
    mtext("Out-of-fold training predictions. Exposure periods are fractions of a policy-year.",
          outer = TRUE, side = 1, line = 0.6, cex = 0.84, col = "#455E71")
}

m1_plot_fitted <- function(d) {
    panel <- function(tab, scale, title, label) {
        par(mar = c(4.2, 5.4, 3, 1.5))
        x <- tab$Band
        obs <- tab$ObservedRate * scale
        fit <- tab$FittedRate * scale
        ymax <- max(obs, fit) * 1.22
        plot(x, obs, type = "n", ylim = c(0, ymax), yaxs = "i", axes = FALSE,
             main = title, xlab = "Fitted risk band", ylab = label, cex.main = 1.05)
        abline(h = pretty(c(0, ymax), 5), col = "#E2E8EB")
        axis(1, at = x, col = "#B8C6CF")
        axis(2, col = NA, col.axis = "#364D61")
        lines(x, fit, col = "#315C79", lwd = 2.4)
        points(x, obs, pch = 21, col = "white", bg = "#B67721", cex = 1.4)
        legend("topleft", legend = c("Observed", "Fitted"), col = c("#B67721", "#315C79"),
               pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 2.4), bty = "n", cex = 0.84)
    }
    panel(d$frequency_bands, 100, "Annual claim frequency", "Claims per 100 policy-years")
    panel(d$severity_bands, 1, "Capped claim severity", "Mean claim amount (EUR)")
    mtext("M1 observed and fitted experience", outer = TRUE, side = 3,
          line = 1.2, font = 2, cex = 1.25, col = "#17334A")
    mtext("In-sample training results. Policies and claims are grouped separately in increasing order of fitted risk.",
          outer = TRUE, side = 1, line = 0.6, cex = 0.82, col = "#455E71")
}

export_m1_diagnostic_figures <- function(diagnostics, cv, directory) {
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE)
    paths <- file.path(directory, c("m1_exposure_cv.png", "m1_fitted_experience.png"))
    m1_draw_diagnostic(paths[1], function() m1_plot_exposure(cv))
    m1_draw_diagnostic(paths[2], function() m1_plot_fitted(diagnostics))
    stopifnot(all(file.exists(paths)), all(file.info(paths)$size > 0))
    paths
}
