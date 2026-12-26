font_family <- "sans"    # Arial on Windows

# Spokes for temperature-function types are shown only if at least one model
# has been classified in model_functions.csv (otherwise they are always 0 %).
show_all_spokes <- TRUE
keep_src <- src_names
if (!show_all_spokes && all(comp2$T_phenology == "Not classified")) {
  keep_src <- setdiff(keep_src, "Phenology T function type")
  message("T_phenology not filled in model_functions.csv: spoke omitted.")
}
if (!show_all_spokes && all(comp2$T_growth == "Not classified")) {
  keep_src <- setdiff(keep_src, "Growth T function type")
  message("T_growth not filled in model_functions.csv: spoke omitted.")
}

spoke_text <- c("CO₂ function type"                 = "CO₂ function\ntype",
                "CO₂ parameters"                    = "Within-type\nCO₂ response",
                "Phenology T function type"             = "Phenology\nT-function type",
                "Growth T function type"                = "Growth\nT-function type",
                "Temperature parameters"                = "Within-type\ntemperature response",
                "CO₂ × temperature interaction" = "CO₂ × temperature\ninteraction")

# Radial scale: -25 % at the centre to the largest share (>= 75 %), rings every 25 %
r_min <- min(-0.25, floor(min(res5$est) * 4) / 4)
r_max <- max(0.75, ceiling(max(res5$est, na.rm = TRUE) * 4) / 4)
n_sp  <- length(keep_src)
ang   <- 2 * pi * (seq_len(n_sp) - 1) / n_sp            # clockwise from the top
to_r  <- function(v) (pmax(pmin(v, r_max), r_min) - r_min) / (r_max - r_min)

rd <- res5 %>%
  filter(Source %in% keep_src) %>%
  mutate(i = match(as.character(Source), keep_src), r = to_r(est),
         x = r * sin(ang[i]), y = r * cos(ang[i])) %>%
  arrange(Site, Scenario, i)

# Grid: rings (closed hexagons), spokes, ring labels and spoke labels
ring_lv <- seq(0, r_max, by = 0.25)
rings <- expand.grid(i = c(seq_len(n_sp), 1), lv = ring_lv)
rings$step <- rep(seq_len(n_sp + 1), times = length(ring_lv))
rings <- transform(rings, x = to_r(lv) * sin(ang[i]), y = to_r(lv) * cos(ang[i]))
rings <- rings[order(rings$lv, rings$step), ]

spokes <- data.frame(x = 0, y = 0, xend = to_r(r_max) * sin(ang), yend = to_r(r_max) * cos(ang))

a_lab    <- pi / n_sp                                    # between the first two spokes
ring_lab <- data.frame(x = to_r(ring_lv) * sin(a_lab), y = to_r(ring_lv) * cos(a_lab),
                       lab = paste0(round(ring_lv * 100), "%"),
                       col = ifelse(ring_lv == 0, "grey30", "grey48"))

spoke_lab <- data.frame(x = 1.09 * sin(ang), y = 1.09 * cos(ang),
                        lab = spoke_text[keep_src],
                        hj  = ifelse(abs(sin(ang)) < 0.1, 0.5, ifelse(sin(ang) > 0, 0, 1)),
                        vj  = ifelse(cos(ang) > 0.9, 0, ifelse(cos(ang) < -0.9, 1, 0.5)))

scen_lv   <- levels(res5$Scenario)   # "+3 °C, 630 ppm", "+3 °C, 990 ppm", "+6 °C, 630 ppm", "+6 °C, 990 ppm"
scen_cols <- setNames(c("#E69F00", "#E69F00", "#A50F15", "#A50F15"), scen_lv)
scen_lty  <- setNames(c("42", "solid", "42", "solid"), scen_lv)

spider_panel <- function(site) {
  d <- filter(rd, Site == site)
  ggplot() +
    geom_path(data = subset(rings, lv != 0), aes(x, y, group = lv),
              colour = "grey86", linewidth = 0.25) +
    geom_path(data = subset(rings, lv == 0), aes(x, y, group = lv),
              colour = "grey50", linewidth = 0.35) +
    geom_segment(data = spokes, aes(x, y, xend = xend, yend = yend),
                 colour = "grey86", linewidth = 0.25) +
    geom_polygon(data = d, aes(x, y, group = Scenario, colour = Scenario, linetype = Scenario),
                 fill = NA, key_glyph = "path", linewidth = 0.65, linejoin = "round") +
    geom_point(data = d, aes(x, y, colour = Scenario), size = 1.1, stroke = 0) +
    geom_label(data = ring_lab, aes(x, y, label = lab), colour = ring_lab$col,
               size = 8 / .pt, family = font_family, fill = alpha("white", 0.85),
               label.size = 0, label.padding = unit(0.3, "mm")) +
    geom_text(data = spoke_lab, aes(x, y, label = lab, hjust = hj, vjust = vj),
              size = 9 / .pt, family = font_family, lineheight = 0.9, colour = "grey10") +
    scale_colour_manual(values = scen_cols, breaks = scen_lv, name = NULL) +
    scale_linetype_manual(values = scen_lty, breaks = scen_lv, name = NULL) +
    coord_equal(xlim = c(-2.1, 2.1), ylim = c(-1.32, 1.32), clip = "off", expand = FALSE) +
    labs(title = site) +
    theme_void(base_size = 10, base_family = font_family) +
    theme(plot.title = element_text(size = 12, face = "bold", hjust = 0, margin = margin(l = 14, b = 0)),
          legend.position = "none",
          plot.margin = margin(2, 2, 2, 2))
}

panels <- lapply(levels(res5$Site), spider_panel)

# Shared legend: one row under the four panels
leg_plot <- spider_panel(levels(res5$Site)[1]) +
  guides(colour   = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(size = 0.9)),
         linetype = guide_legend(nrow = 2, byrow = TRUE)) +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 10, margin = margin(r = 10)),
        legend.key.width = unit(7, "mm"), legend.key.height = unit(3, "mm"))
extract_legend <- function(p) {          # works with ggplot2 < 3.5 and >= 3.5
  g   <- ggplotGrob(p)
  idx <- grep("^guide-box", g$layout$name)
  idx <- idx[!vapply(g$grobs[idx], inherits, logical(1), "zeroGrob")]
  g$grobs[[idx[1]]]
}

grid4 <- plot_grid(plotlist = panels, ncol = 2,
                   labels = c("a", "b", "c", "d"), label_size = 12, label_fontface = "bold",
                   label_fontfamily = font_family, label_x = 0, label_y = 1,
                   hjust = -0.3, vjust = 1.25)
fig_spider <- plot_grid(grid4, extract_legend(leg_plot), ncol = 1, rel_heights = c(1, 0.12))

ggsave(paste0(out_dir, "Fig5_uncertainty_spider_updated.pdf"), fig_spider,
       width = 230, height = 210, units = "mm", device = cairo_pdf, bg = "white")
ggsave(paste0(out_dir, "Fig5_uncertainty_spider_updated.tiff"), fig_spider,
       width = 230, height = 210, units = "mm", dpi = 600, device = "tiff",
       compression = "lzw", type = "cairo", bg = "white")

