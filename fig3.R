# Modelled CO2 response (ensemble mean ± s.d.) vs observations
# Nature style: 183 mm wide, sans-serif 6–7 pt, thin lines, colour-blind-safe
# Needs: ggplot2 (>= 3.4), cowplot, readxl, dplyr
# =============================================================================
library(ggplot2)
library(cowplot)
library(readxl)
library(dplyr)
library(ggnewscale)

# ---- Paths ------------------------------------------------------------------
base     <- "C:/Users/au702133/OneDrive - Aarhus Universitet/Desktop/AgMIP/"
mod_file <- file.path(Sys.getenv("TEMP"), "agmip_model_input.xlsx")
obs_file <- file.path(Sys.getenv("TEMP"), "agmip_bio_input.xlsx")
out_stub <- file.path("outputs", "PAR_CO2_response", "Fig2_carbon_gain_water_use_refreshed")

# Observation sheets, grouping column, and the observed variables to keep.
obs_sheet_a <- "compare face mean"; obs_keep_a <- c("A", "biomass")
obs_sheet_b <- "gs comp";           obs_keep_b <- c("ET", "gs", "Tr")
obs_col     <- "Variable2"

font_family <- "sans"   # Arial on Windows

# ---- Model ensemble: mean ± s.d. across models at each CO2 -------------------
df <- read_excel(mod_file, sheet = "Sheet1") %>%
  mutate(fCO2 = fCO2 * 100,
         Variable = ifelse(Variable == "Radiation-use efficiency", "RUE", Variable)) %>%
  filter(is.finite(CO2), is.finite(fCO2), !is.na(Model)) %>%
  distinct(Model, Variable, CO2, fCO2)

summarise_models <- function(d) {
  d %>% group_by(CO2, Variable) %>%
    summarise(Mean = mean(fCO2, na.rm = TRUE), SD = sd(fCO2, na.rm = TRUE),
              n_mod = n_distinct(Model), .groups = "drop")
}
mod_a <- summarise_models(filter(df, Variable %in% c("Assimilation", "RUE")))
mod_b <- summarise_models(filter(df, Variable %in% c("Stomatal conductance", "Transpiration")))

# ---- Observations: mean ± s.d. across studies at each CO2 --------------------
summarise_obs <- function(sheet, keep) {
  read_excel(obs_file, sheet = sheet) %>%
    mutate(ratio = ratio * 100) %>%
    group_by(CO2, Obs = .data[[obs_col]]) %>%
    summarise(m = mean(ratio, na.rm = TRUE), sd = sd(ratio, na.rm = TRUE),
              .groups = "drop") %>%
    filter(!is.na(m), Obs %in% keep) %>%
    mutate(Obs = factor(Obs, levels = keep))
}
obs_a <- summarise_obs(obs_sheet_a, obs_keep_a)
obs_b <- summarise_obs(obs_sheet_b, obs_keep_b)

# Sales et al. (2022), Fig. 2a and 2b. Inputs use the chamber reference
# setpoints, with each leaf normalized to its own 350 ppm measurement.
read_sales <- function(file, response) {
  read.csv(file.path(dirname(out_stub), file)) %>%
    filter(Reference_ppm >= 350) %>%
    transmute(CO2 = Reference_ppm, line = factor(Line),
              mean = 100 * .data[[response]], sd = 100 * Relative_SE * sqrt(n))
}
sales_a <- read_sales("Sales_Fig2_reference_CO2_summary.csv", "Relative_A")
sales_b <- read_sales("Sales_Fig2B_gs_reference_CO2_summary.csv", "Relative_gs")

# ---- Colours (Okabe–Ito), shapes, labels -------------------------------------
mod_cols <- c("Assimilation"         = "#0072B2",
              "RUE"                  = "#E69F00",
              "Stomatal conductance" = "#CC79A7",
              "Transpiration"        = "#009E73")

# Observation colours: kept distinct from the four model colours above.
# Each point is filled with its colour and outlined in black.
obs_fill  <- c(A = "#D55E00", biomass = "grey55",           # panel a
               ET = "#D55E00", gs = "#56B4E9", Tr = "grey55") # panel b
obs_shape <- c(A = 24, biomass = 21, ET = 24, gs = 22, Tr = 21) # fillable shapes

# Observation legend labels (plotmath, for italic symbols with subscripts).
obs_lab <- c(A = "italic(A)[n]", biomass = '"Biomass"',
             ET = '"ET"', gs = "italic(g)[s]", Tr = '"Tr"')
obs_labeller <- function(x) parse(text = obs_lab[x])

# Model legend labels as plain text with the number of models.
model_labels <- function(mod_sum) {
  n_by <- mod_sum %>% group_by(Variable) %>% summarise(n = max(n_mod), .groups = "drop")
  setNames(sprintf("%s (n = %d)", n_by$Variable, n_by$n), n_by$Variable)
}

# ---- Theme ------------------------------------------------------------------
theme_nature <- function() {
  theme_classic(base_size = 7, base_family = font_family) +
    theme(axis.line          = element_line(linewidth = 0.3, colour = "black"),
          axis.ticks         = element_line(linewidth = 0.3, colour = "black"),
          axis.ticks.length  = unit(1.2, "mm"),
          axis.text          = element_text(size = 6, colour = "black"),
          axis.title         = element_text(size = 7, colour = "black"),
          plot.title         = element_text(size = 7, hjust = 0, margin = margin(b = 3)),
          legend.position    = "bottom",
          legend.box         = "vertical",
          legend.box.just    = "left",
          legend.justification = "left",
          legend.title       = element_text(size = 6),
          legend.text        = element_text(size = 6, margin = margin(l = 1, r = 5)),
          legend.key.width   = unit(5, "mm"),
          legend.key.height  = unit(3, "mm"),
          legend.spacing.y   = unit(0.5, "mm"),
          legend.margin      = margin(0, 0, 0, 0),
          legend.box.margin  = margin(t = -2),
          plot.margin        = margin(t = 6, r = 8, b = 2, l = 4))
}

# ---- Panel builder ----------------------------------------------------------
pd <- position_dodge(width = 14)   # spread observations sharing a CO2 level (ppm)

make_panel <- function(mod, obs, sales, sales_variable, title, y_lim, y_breaks) {
  lv       <- levels(obs$Obs)
  mod_lab  <- model_labels(mod)
  mod_name <- "Models (mean \u00B1 s.d.)"
  obs_name <- "Observations (mean \u00B1 s.d.)"
  
  ggplot() +
    geom_hline(yintercept = 100, colour = "grey65", linewidth = 0.25, linetype = "22") +
    # Models: colour + fill
    geom_ribbon(data = mod, aes(CO2, ymin = Mean - SD, ymax = Mean + SD, fill = Variable),
                alpha = 0.25, colour = NA) +
    geom_line(data = mod, aes(CO2, Mean, colour = Variable), linewidth = 0.6) +
    scale_colour_manual(mod_name, values = mod_cols, labels = mod_lab,
                        guide = guide_legend(order = 1, title.position = "top")) +
    scale_fill_manual(mod_name, values = mod_cols, labels = mod_lab,
                      guide = guide_legend(order = 1, title.position = "top")) +
    # Observations: their own colour and fill scales
    ggnewscale::new_scale_colour() +
    ggnewscale::new_scale_fill() +
    geom_linerange(data = obs, aes(CO2, ymin = m - sd, ymax = m + sd, colour = Obs, group = Obs),
                   linewidth = 0.35, position = pd, na.rm = TRUE, show.legend = FALSE) +
    geom_point(data = obs, aes(CO2, m, shape = Obs, fill = Obs, group = Obs),
               colour = "black", size = 1.8, stroke = 0.3, position = pd) +
    scale_colour_manual(values = obs_fill[lv], guide = "none") +
    scale_fill_manual(obs_name, values = obs_fill[lv], labels = obs_labeller,
                      guide = guide_legend(order = 2, title.position = "top")) +
    scale_shape_manual(obs_name, values = obs_shape[lv], labels = obs_labeller,
                       guide = guide_legend(order = 2, title.position = "top")) +
    ggnewscale::new_scale("shape") +
    geom_linerange(data = sales, aes(CO2, ymin = mean - sd, ymax = mean + sd),
                   colour = "#693873", linewidth = 0.38, na.rm = TRUE) +
    geom_point(data = sales, aes(CO2, mean, shape = line),
               colour = "#693873", fill = "#F2E6F5", size = 1.9, stroke = 0.45) +
    scale_shape_manual(bquote("Sales et al. (2022) chamber observations, " * .(sales_variable) * " (mean" %+-% "s.d.)"),
                       values = c("51" = 23, "64" = 25),
                       labels = function(x) paste("Genotype line", x),
                       guide = guide_legend(order = 3, title.position = "top")) +
    scale_x_continuous(breaks = seq(400, 1000, 200), expand = c(0, 0)) +
    scale_y_continuous(breaks = y_breaks, expand = c(0, 0)) +
    coord_cartesian(xlim = c(340, 1010), ylim = y_lim, clip = "off") +
    labs(title = title,
         x = expression(Atmospheric~CO[2]~concentration~(ppm)),
         y = "Relative response (%)") +
    theme_nature()
}

pa <- make_panel(mod_a, obs_a, sales_a, quote(italic(A)[n]), "Carbon gain",
                 y_lim = c(80, 240), y_breaks = seq(80, 240, 40))
pb <- make_panel(mod_b, obs_b, sales_b, quote(italic(g)[s]), "Water use",
                 y_lim = c(30, 160), y_breaks = seq(40, 160, 40))

fig <- plot_grid(pa, pb, nrow = 1, align = "h", axis = "tb",
                 labels = c("a", "b"), label_size = 8, label_fontface = "bold",
                 label_fontfamily = font_family, hjust = -0.2, vjust = 1.1)

# ---- Export (183 mm = Nature double column) ---------------------------------
ggsave(paste0(out_stub, ".pdf"),  fig, width = 183, height = 116, units = "mm",
       device = cairo_pdf, bg = "white")
ggsave(paste0(out_stub, ".tiff"), fig, width = 183, height = 116, units = "mm",
       dpi = 600, device = "tiff", compression = "lzw", type = "cairo", bg = "white")


ggsave(paste0(out_stub, ".png"), fig, width = 183, height = 116, units = "mm",
       dpi = 240, bg = "white")













