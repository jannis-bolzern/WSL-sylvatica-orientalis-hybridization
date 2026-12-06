#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 13_figure5_pareto_split.R
#
# Purpose:
#   Figure 5 for the revision. Panel A as in 11_make_plots.R; panel B split
#   into one panel per introduction intensity (Reviewer 1, comment 2).
#   Self-contained: rebuilds the effort table (script 08) and the Pareto front
#   (script 10), so the only input is the replicate-level dataset.
#
# Inputs:
#   <res_path>/Final_dataset_replicate_level.RDS   (from script 09)
#
# Outputs:
#   <fig_path>/Figure5.png, <fig_path>/Figure5.pdf
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(grid)
  library(data.table)
  library(ggplot2)
  library(ggh4x)
  library(patchwork)
  library(scales)
})

# relative to the project root (repo or Dropbox project folder)
res_path <- "output/analysis/revision"                            # Final_dataset_replicate_level.RDS
fig_path <- "manuscript/Revision_EvoA/Figures_manuscript_revision"
dir.create(fig_path, recursive = TRUE, showWarnings = FALSE)

SEL <- "Wint > Wf1 > Wres"         # selection scenario shown in the main figure

config_palette <- c("Dispersed" = "#d7191c", "Multiple clusters" = "#E69F00",
                    "Transects" = "#abd9e9", "Single cluster" = "#2c7bb6")
strength_labs  <- c(low = "Low\nselection", mid = "Intermediate\nselection",
                    high = "High\nselection")

theme_fig <- theme_bw(base_size = 10) +
  theme(axis.title = element_text(size = 11), axis.text = element_text(size = 8),
        axis.ticks.length = unit(1.5, "mm"), strip.background = element_blank(),
        strip.text = element_text(size = 11), legend.title = element_text(size = 9),
        legend.text = element_text(size = 8), legend.key = element_blank(),
        panel.grid = element_blank(), plot.tag = element_text(size = 14, face = "bold"))

# ---- data, effort, Pareto front ---------------------------------------------
dt <- as.data.table(readRDS(file.path(res_path, "Final_dataset_replicate_level.RDS")))
stopifnot(SEL %in% dt$selection_type)
dt[, `:=`(configuration = as.character(configuration),
          proportion_orientalis = as.character(proportion_orientalis))]

# relative implementation effort: planted saplings x configuration multiplier
# (former "estimated cost", script 08), scaled so the cheapest strategy = 1
effort <- CJ(proportion_orientalis = c("0.1", "0.25", "0.4"),
             configuration = names(config_palette))
effort[, effort := c("0.1" = 1240, "0.25" = 3120, "0.4" = 5000)[proportion_orientalis] *
         c("Single cluster" = 1, "Transects" = 1.1, "Multiple clusters" = 1.25,
           "Dispersed" = 1.5)[configuration]]
effort[, effort := effort / min(effort)]
dt <- merge(dt, effort, by = c("configuration", "proportion_orientalis"), all.x = TRUE)

smry <- dt[, .(med_NW = median(NW, na.rm = TRUE),
               med_hyb_prop = median(Hyb_proportion, na.rm = TRUE),
               effort = effort[1]),
           by = .(selection_type, selection_strength, configuration,
                  proportion_orientalis, year)]
smry[configuration == "No introduction" & is.na(med_NW), med_NW := 0]
smry[, selection_strength := factor(as.character(selection_strength), names(strength_labs))]

# dominated = another strategy is at least as good on RSP, hybrid proportion and
# effort, and strictly better on one (same rule as script 10). "No introduction"
# has no effort and is left out: in script 10 its NA cost silently dropped
# strategies with 0 hybrids (only years < 75 are affected).
strat <- smry[configuration != "No introduction"]
strat[, dominated := sapply(seq_len(.N), function(i) any(
  med_NW >= med_NW[i] & med_hyb_prop >= med_hyb_prop[i] & effort <= effort[i] &
    (med_NW > med_NW[i] | med_hyb_prop > med_hyb_prop[i] | effort < effort[i]))),
  by = .(selection_type, selection_strength, year)]

best <- strat[dominated == FALSE]
best[, strategy_id := paste(configuration, proportion_orientalis, sep = "_")]
setorder(best, selection_type, selection_strength, strategy_id, year)
best[, segment_id := cumsum(c(TRUE, diff(year) > 20)),
     by = .(selection_type, selection_strength, strategy_id)]

# ---- panel A: RSP over time of Pareto-optimal strategies (as in script 11) ---
neutral_area <- best[selection_type == "Neutral" & year < 700,
                     .(ymin = quantile(med_NW, 0.1, na.rm = TRUE),
                       ymax = quantile(med_NW, 0.9, na.rm = TRUE)), by = year]
neutral_area <- neutral_area[, .(selection_type = SEL,
                                 selection_strength = factor(names(strength_labs), names(strength_labs))),
                             by = names(neutral_area)]

ZOOM_YEARS <- c(100, 500)          # years shown in panel B
zoom_gp    <- list(linetype = "dashed", colour = "grey30", linewidth = 0.4)

pA <- ggplot() +
  geom_ribbon(data = neutral_area, aes(year, ymin = ymin, ymax = ymax),
              fill = "grey70", alpha = 0.5) +
  geom_vline(xintercept = ZOOM_YEARS, linetype = zoom_gp$linetype,
             colour = zoom_gp$colour, linewidth = zoom_gp$linewidth) +
  geom_line(data = smry[configuration == "No introduction" & selection_type == SEL & year < 600],
            aes(year, med_NW), colour = "black", linewidth = 1.3) +
  # from year 40: before that no introduced tree is adult (zero hybrids in every
  # strategy), and the submitted figure also starts there
  geom_line(data = best[selection_type == SEL & year >= 40 & year < 700],
            aes(year, med_NW, colour = configuration, linewidth = proportion_orientalis,
                group = interaction(strategy_id, segment_id))) +
  geom_point(data = best[selection_type == SEL & year >= 40 & year < 700],
             aes(year, med_NW, colour = configuration), size = 0.7) +
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_linewidth_manual(values = c("0.1" = 0.4, "0.25" = 0.8, "0.4" = 1.2),
                         labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),
                         name = "Introduction intensity") +
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  facet_nested(~ selection_type + selection_strength,
               labeller = labeller(
                 selection_type = as_labeller(c("Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]"),
                                              label_parsed),
                 selection_strength = strength_labs)) +
  labs(x = "Year", y = "RSP") +
  theme_fig + theme(panel.spacing.x = unit(4, "pt"))

# ---- panel B: one column per intensity, t = 100 and t = 500 ------------------
b_dat <- strat[selection_type == SEL & year %in% c(100, 500)]
b_dat[, `:=`(
  intensity = factor(paste0(as.numeric(proportion_orientalis) * 100, "%"),
                     levels = c("10%", "25%", "40%")),
  status    = factor(ifelse(dominated, "Dominated", "Pareto-optimal"),
                     levels = c("Pareto-optimal", "Dominated")))]

# one facet column per selection strength x intensity, labelled by intensity
# only: selection strength is shown by panel A right above (zoom lines)
col_levels <- paste(rep(names(strength_labs), each = 3), levels(b_dat$intensity))
col_labs   <- setNames(rep(levels(b_dat$intensity), 3), col_levels)
b_dat[, col := factor(paste(selection_strength, intensity), col_levels)]

# no-introduction RSP at t = 100, repeated in every intensity column
no_intro <- smry[configuration == "No introduction" & selection_type == SEL & year == 100,
                 .(intensity = levels(b_dat$intensity)),
                 by = .(selection_strength, year, med_NW)]
no_intro[, col := factor(paste(selection_strength, intensity), col_levels)]

pB <- ggplot(b_dat, aes(effort, med_NW)) +
  geom_hline(data = no_intro, aes(yintercept = med_NW, linetype = "No introduction"),
             linewidth = 0.4) +
  geom_point(aes(colour = configuration, size = med_hyb_prop, shape = status),
             stroke = 0.7) +
  scale_colour_manual(values = config_palette, guide = "none") +
  scale_shape_manual(values = c("Pareto-optimal" = 16, "Dominated" = 1), name = NULL) +
  scale_size_area(max_size = 6, limits = c(0, 1), breaks = c(0.1, 0.5, 1),
                  labels = percent, name = "Hybrid\nproportion") +
  scale_linetype_manual(values = "dashed", name = NULL) +
  # effort is a theoretical index: no ticks, an arrow per selection strength
  # is drawn under the panels instead (see draw_fig5)
  scale_x_continuous(breaks = NULL, expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.12)) +
  facet_nested(year ~ col, scales = "free",
               labeller = labeller(col = col_labs,
                                   year = c("100" = "t = 100", "500" = "t = 500"))) +
  labs(x = NULL, y = "RSP") +
  guides(shape = guide_legend(order = 1, override.aes = list(size = 3)),
         size = guide_legend(order = 2), linetype = guide_legend(order = 3)) +
  theme_fig +
  theme(panel.spacing.x = unit(rep(c(2, 2, 10), length.out = 8), "pt"),
        panel.spacing.y = unit(24, "pt"), strip.text.x = element_text(size = 9),
        plot.margin = margin(t = 18, r = 5.5, b = 36, l = 5.5))   # room for the arrows

# ---- combine ---------------------------------------------------------------
fig5 <- (pA / pB) + plot_layout(heights = c(0.8, 1.2)) +
  plot_annotation(tag_levels = "A")

# ---- zoom lines from panel A to panel B ---------------------------------------
# Drawn on the finished layout from the real panel positions, so they follow
# any change in size or spacing. t = 100 fans out to the top row of B,
# t = 500 to the bottom row (from the gap between the rows).
vp_boxes <- function(pattern) {
  v <- grid.ls(grobs = FALSE, viewports = TRUE, print = FALSE)
  k <- v$type == "vpListing" & grepl(pattern, v$name)
  paths <- sub("^ROOT::", "", paste(v$vpPath[k], v$name[k], sep = "::"))
  b <- t(vapply(paths, function(p) {
    downViewport(do.call(vpPath, as.list(strsplit(p, "::")[[1]])))
    l <- deviceLoc(unit(0:1, "npc"), unit(0:1, "npc"))
    upViewport(0)
    as.numeric(c(l$x, l$y))
  }, numeric(4)))
  unique(setNames(as.data.table(round(b, 4)), c("x0", "x1", "y0", "y1")))
}

draw_fig5 <- function() {
  grid.newpage()
  grid.draw(patchworkGrob(fig5))
  grid.force()
  pan <- vp_boxes("^panel-\\d+-\\d+\\.")
  a   <- pan[y0 == max(y0)][order(x0)]                       # panel A (3 panels)
  b   <- pan[y1 < min(a$y0)]                                  # panel B (2 x 9)
  b[, row := frank(-y1, ties.method = "dense")]
  setorder(b, row, x0)
  b[, grp := rep(1:3, each = 3), by = row]
  strip_top <- max(vp_boxes("^strip-t-\\d+\\.")[y1 < min(a$y0), y1])
  xlab_a    <- vp_boxes("^xlab-b\\.")[y0 == max(y0)]          # "Year" in panel A
  fan1      <- xlab_a$y0 - 0.04
  xr        <- ggplot_build(pA)$layout$panel_params[[1]]$x.range
  gp        <- gpar(lty = zoom_gp$linetype, col = zoom_gp$colour,
                    lwd = zoom_gp$linewidth * .pt)
  seg <- function(x0, y0, x1, y1) grid.segments(x0, y0, x1, y1, default.units = "in", gp = gp)
  for (s in 1:3) {
    xt <- a$x0[s] + (ZOOM_YEARS - xr[1]) / diff(xr) * (a$x1[s] - a$x0[s])
    r1 <- b[row == 1 & grp == s]
    r2 <- b[row == 2 & grp == s]
    # both lines continue below panel A
    seg(xt, min(a$y0), xt, fan1)
    # t = 100 -> top row of B (top of the intensity labels)
    seg(xt[1], fan1, min(r1$x0), strip_top)
    seg(xt[1], fan1, max(r1$x1), strip_top)
    # t = 500 -> bottom row of B, from the gap between the rows
    fan2 <- min(r1$y0) - 0.45 * (min(r1$y0) - max(r2$y1))
    seg(xt[2], min(r1$y0), xt[2], fan2)
    seg(xt[2], fan2, min(r2$x0), max(r2$y1))
    seg(xt[2], fan2, max(r2$x1), max(r2$y1))
    # effort arrow under each selection strength: effort increases across the
    # three intensity panels, then starts again in the next group
    w <- max(r2$x1) - min(r2$x0)
    grid.segments(min(r2$x0) + 0.04 * w, min(r2$y0) - 0.12,
                  max(r2$x1) - 0.04 * w, min(r2$y0) - 0.12, default.units = "in",
                  arrow = arrow(length = unit(2.5, "mm"), type = "closed"),
                  gp = gpar(col = "black", fill = "black", lwd = 1.5))
  }
  grid.text("Increasing implementation effort",
            x = unit(mean(range(b$x0, b$x1)), "in"), y = unit(min(b$y0) - 0.33, "in"),
            gp = gpar(fontsize = 11, fontface = "bold.italic"))
}

# ---- save -------------------------------------------------------------------
W <- 10; H <- 8.5
png(file.path(fig_path, "Figure5.png"), width = W, height = H, units = "in", res = 600)
draw_fig5(); invisible(dev.off())
cairo_pdf(file.path(fig_path, "Figure5.pdf"), width = W, height = H)
draw_fig5(); invisible(dev.off())
