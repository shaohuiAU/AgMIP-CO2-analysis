# Load required libraries
library(ggplot2)
library(cowplot)
library(readxl)
library(dplyr)
# Read and prepare data
df_biomass <- read_excel("C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop\\AgMIP/Data.results/Subroutine.xlsx", 
                         col_names = TRUE, sheet = "Sheet1")
df_biomass$fCO2<-df_biomass$fCO2*100

df_biomass <- subset(df_biomass, df_biomass$Variable == "Radiation-use efficiency" | 
                       df_biomass$Variable == "Assimilation")

# Define ALL models in your dataset
all_models <- unique(df_biomass$Model)  # Get all unique model names

# Create consistent color palette for all models
model_colors <- c(
  # Assimilation models (7 models) - warm colors
  "#1262b3", "#0f993d", "#cc1489", "#D46C4E", "#e8c559", 'grey', "#FF69B4",# Models 1-5
  "#205072", "#4DAF4A","#E41A1C",'black',# Model6,7,8
  "#AABDFF","#4DA6FF",  # Model9,10
  "#8B4513", "#984EA3", # Model11,12,13
  "#FF69B4",  "#1262b3", "#0f993d", "#cc1489", "#D46C4E",   
  "#e8c559",  "#205072", "#AABDFF", "#8B4513"
)

# Create linetypes (repeat pattern for all models)
model_linetypes <- rep(c("solid", "dashed", "dotted", "dotdash", "twodash"), 
                       length.out = length(all_models))

# Name them with model names
names(model_colors) <- all_models
names(model_linetypes) <- all_models

# Add Group information to df_biomass
df_biomass <- df_biomass %>%
  mutate(Group = case_when(
    # Model %in% c('SIMPLACE-LINTUL 5', 'SIMPLACE-LINTUL 2', 'Sirius 2018',
    #              'CROPSYST V3', 'AquaCrop') ~ "RUE",
    Model %in% c('LANDSCAPE-DNDC', 'WOFOST DSV1', 'WOFOST DSV2', 'MCWLA',
                 'M&M-CO2CROP', 'WheatGrow', 'ARMOSA') ~ "Assimilation",
    TRUE ~ "RUE"
  ))

# Function to create consistent legends
create_plot <- function(data, title_text, y_label, y_limits, y_breaks, 
                        x_label = "CO2 (ppm)", show_y_title = TRUE) {
  
  p <- ggplot(data = data, aes(x = CO2, y = fCO2, colour = Model, linetype = Model)) +
    geom_line(size = 1.2) +
    ggtitle(title_text) +
    xlab(x_label) +
    scale_color_manual(values = model_colors,drop = FALSE) +
    scale_linetype_manual(values = model_linetypes,drop = FALSE) +
    scale_y_continuous(limits = y_limits, breaks = y_breaks) +
    theme(axis.text.x = element_text(colour = "black", size = 12, face = "bold"),
          axis.text.y = element_text(colour = "black", size = 12, face = "bold"),
          axis.title.x = element_text(colour = "black", size = 15, face = "bold"),
          plot.background = element_blank(),
          panel.background = element_rect(fill = "transparent", colour = NA),
          panel.border = element_rect(color = "black", fill = NA, size = 1),
          plot.title = element_text(hjust = 0.5, size = 18, face = "bold"))
  
  if (!show_y_title) {
    p <- p + theme(axis.title.y = element_blank())
  } else {
    p <- p + ylab(y_label)  # Set custom y-axis label
    p <- p + theme(axis.title.y = element_text(colour = "black", size = 15, face = "bold"))
  }
  
  # Hide legend in individual plots
  p <- p + theme(legend.position = "none")
  
  return(p)
}

# Plot 1: Assimilation (7 models) - Biomass y-axis
df_assimilation <- subset(df_biomass, df_biomass$Group == "Assimilation")
p1 <- create_plot(df_assimilation, "(a) Assimilation", 
                  "Biomass fCO2 (%)",  # Changed y-axis label for biomass
                  c(100, 250), c(100, 150, 200, 250),
                  show_y_title = TRUE)

# Plot 2: RUE (16 models) - Biomass y-axis but no title on this one
df_rue <- subset(df_biomass, df_biomass$Group == "RUE")
p2 <- create_plot(df_rue, "(b) RUE", 
                  "Biomass fCO2 (%)",  # This won't show because show_y_title = FALSE
                  c(100, 250), c(100, 150, 200, 250),
                  show_y_title = FALSE)

# Water consumption plots
df_water <- read_excel("C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop\\AgMIP/Data.results/Subroutine.xlsx", 
                       col_names = TRUE, sheet = "Sheet1")
df_water$fCO2<-df_water$fCO2*100

df_water <- subset(df_water, df_water$Variable == "Stomatal conductance" | 
                     df_water$Variable == "Transpiration")

# Plot 4: Stomatal conductance (4 models) - Water y-axis
df_stomatal <- subset(df_water, df_water$Variable == "Stomatal conductance")
p4 <- create_plot(df_stomatal, "(c) Stomatal conductance", 
                  "Water consumption fCO2 (%)",  # Changed y-axis label for water
                  c(30, 100), c(0, 50, 75, 100),
                  show_y_title = TRUE)

# Plot 5: Transpiration (13 models) - Water y-axis but no title on this one
df_transpiration <- subset(df_water, df_water$Variable == "Transpiration")
p5 <- create_plot(df_transpiration, "(d) Transpiration", 
                  "Water consumption fCO2",  # This won't show because show_y_title = FALSE
                  c(30, 100), c(0, 50, 75, 100),
                  show_y_title = FALSE)

# CREATE MASTER LEGEND USING ALL MODELS FROM BOTH DATASETS
all_models_combined <- unique(c(df_biomass$Model, df_water$Model))

# Update color and linetype mappings to include all models
if(length(all_models_combined) > length(model_colors)) {
  # Add more colors if needed
  additional_colors <- scales::hue_pal()(length(all_models_combined) - length(model_colors))
  model_colors <- c(model_colors, additional_colors)
  names(model_colors) <- all_models_combined
  
  # Add more linetypes if needed
  additional_linetypes <- rep(c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"), 
                              length.out = length(all_models_combined))
  model_linetypes <- additional_linetypes
  names(model_linetypes) <- all_models_combined
}

# Create the master legend plot
legend_data <- data.frame(
  Model = factor(all_models_combined, levels = all_models_combined),
  x = seq_along(all_models_combined),
  y = seq_along(all_models_combined)
)

master_legend_plot <- ggplot(legend_data, 
                             aes(x = x, y = y, colour = Model, linetype = Model)) +
  geom_line(size = 1.2) +
  scale_color_manual(values = model_colors[all_models_combined], name = "Models") +
  scale_linetype_manual(values = model_linetypes[all_models_combined], name = "Models") +
  theme(legend.position = "right",
        legend.direction = "vertical",
        legend.key.size = unit(1, 'cm'),
        legend.key.width = unit(1.5, 'cm'),
        legend.text = element_text(colour = "black", size = 9, face = "bold"),
        legend.title = element_text(colour = "black", size = 11, face = "bold")) +
  guides(color = guide_legend(ncol = 2, byrow = TRUE))

# Extract the legend
shared_legend <- get_legend(master_legend_plot)

# Create the main grid of plots (without legend)
main_plots <- plot_grid(p1, p2, p4, p5, 
                        rel_widths = c(1.05, 1), 
                        rel_heights = c(1, 1), 
                        scale = 1, 
                        nrow = 2,
                        align = 'hv')

# Combine main plots with shared legend on the right
combined_plot <- plot_grid(main_plots, shared_legend, 
                           ncol = 2, 
                           rel_widths = c(0.8, 0.2))

# Save the combined plot
tiff(file = "C:\\Users\\au702133\\OneDrive - Aarhus Universitet\\Desktop\\AgMIP/Figure/new/Subrout new2.tiff", 
     res = 500, width = 8000, height = 4500, compression = "lzw")
print(combined_plot)
dev.off()

# Display the plot
combined_plot

# =============================================================================
# CO2 response subroutines in wheat models — Nature-style figure
# Output: 183 mm (double column) wide vector PDF + 600 dpi TIFF
# Needs: ggplot2 (>= 3.4), cowplot, readxl, dplyr
# =============================================================================
library(ggplot2)
library(cowplot)
library(readxl)
library(dplyr)

# ---- Paths ------------------------------------------------------------------
in_file  <- "C:/Users/au702133/OneDrive - Aarhus Universitet/Desktop/AgMIP/Data.results/Subroutine.xlsx"
out_stub <- "C:/Users/au702133/OneDrive - Aarhus Universitet/Desktop/AgMIP/Figure/new/Fig_CO2_subroutines"

# ---- Style settings (Nature: sans-serif, 5–7 pt text, thin lines) -----------
font_family <- "sans"   # maps to Arial on Windows; or set "Arial" if registered
lw_model    <- 0.40     # model lines (mm)

# ---- Data -------------------------------------------------------------------
df_all <- read_excel(in_file, sheet = "Sheet1")
df_all$fCO2 <- df_all$fCO2 * 100

assim_models <- c("LANDSCAPE-DNDC", "WOFOST DSV1", "WOFOST DSV2", "MCWLA",
                  "M&M-CO2Wheat", "WheatGrow", "ARMOSA")

df_biomass <- df_all %>%
  filter(Variable %in% c("Radiation-use efficiency", "Assimilation")) %>%
  mutate(Group = ifelse(Model %in% assim_models, "Assimilation", "RUE"))

df_water <- df_all %>%
  filter(Variable %in% c("Stomatal conductance", "Transpiration"))

# ---- One fixed colour + linetype per model, used in every panel -------------
# 9 colour-blind-safe colours (Okabe–Ito + Tol, plus black) x 3 linetypes
# = 27 unique styles, enough for every model.
all_models <- sort(unique(c(df_biomass$Model, df_water$Model)))
n_mod      <- length(all_models)

pal <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "#0072B2",
         "#D55E00", "#CC79A7", "#882255", "#44AA99")
lts <- c("solid", "42", "1343")           # solid, dashed, dot-dash

model_colors    <- setNames(pal[(seq_len(n_mod) - 1) %% length(pal) + 1], all_models)
model_linetypes <- setNames(lts[(seq_len(n_mod) - 1) %/% length(pal) + 1], all_models)

# ---- Theme ------------------------------------------------------------------
theme_nature <- function() {
  theme_classic(base_size = 7, base_family = font_family) +
    theme(axis.line         = element_line(linewidth = 0.3, colour = "black"),
          axis.ticks        = element_line(linewidth = 0.3, colour = "black"),
          axis.ticks.length = unit(1.2, "mm"),
          axis.text         = element_text(size = 6, colour = "black"),
          axis.title        = element_text(size = 7, colour = "black"),
          plot.title        = element_text(size = 7, hjust = 0, margin = margin(b = 3)),
          legend.position   = "none",
          plot.margin       = margin(t = 6, r = 8, b = 2, l = 4))
}

x_lab <- expression(Atmospheric~CO[2]~concentration~(ppm))

# ---- Panel builder ----------------------------------------------------------
make_panel <- function(d, title, y_lab, y_lim, y_breaks) {
  d <- d %>% select(Model, CO2, fCO2) %>% arrange(Model, CO2)
  n <- n_distinct(d$Model)
  
  ggplot(d, aes(CO2, fCO2, colour = Model, linetype = Model, group = Model)) +
    geom_hline(yintercept = 100, colour = "grey65", linewidth = 0.25, linetype = "22") +
    geom_line(linewidth = lw_model, lineend = "round") +
    scale_colour_manual(values = model_colors) +
    scale_linetype_manual(values = model_linetypes) +
    scale_x_continuous(breaks = seq(400, 1000, 200), expand = expansion(mult = 0.02)) +
    scale_y_continuous(breaks = y_breaks, expand = c(0, 0)) +
    coord_cartesian(xlim = c(350, 1000), ylim = y_lim, clip = "off") +
    labs(title = sprintf("%s (n = %d)", title, n), x = x_lab, y = y_lab) +
    theme_nature()
}

# Shared y-ranges per row so panels are directly comparable.
# Check these cover your data (top row max ~215 %, bottom row min ~42 %).
ylim_bio <- c(90, 225);  ybrk_bio <- seq(100, 200, 50)
ylim_wat <- c(35, 105);  ybrk_wat <- seq(40, 100, 20)

pa <- make_panel(filter(df_biomass, Group == "Assimilation"),
                 "Leaf-assimilation approach", "Relative biomass (%)", ylim_bio, ybrk_bio)
pb <- make_panel(filter(df_biomass, Group == "RUE"),
                 "Radiation-use-efficiency approach", NULL, ylim_bio, ybrk_bio)
pc <- make_panel(filter(df_water, Variable == "Stomatal conductance"),
                 "Stomatal-conductance approach", "Relative water flux (%)", ylim_wat, ybrk_wat)
pd <- make_panel(filter(df_water, Variable == "Transpiration"),
                 "Transpiration-scaling approach", NULL, ylim_wat, ybrk_wat)

# ---- Shared legend (all models), placed below the panels --------------------
leg_df <- data.frame(Model = factor(rep(all_models, each = 2), levels = all_models),
                     CO2 = rep(c(0, 1), times = n_mod), fCO2 = 0)

leg_plot <- ggplot(leg_df, aes(CO2, fCO2, colour = Model, linetype = Model, group = Model)) +
  geom_line(linewidth = lw_model) +
  scale_colour_manual(values = model_colors, name = NULL) +
  scale_linetype_manual(values = model_linetypes, name = NULL) +
  guides(colour   = guide_legend(ncol = 5, byrow = TRUE),
         linetype = guide_legend(ncol = 5, byrow = TRUE)) +
  theme_nature() +
  theme(legend.position   = "bottom",
        legend.text       = element_text(size = 6, margin = margin(l = 1.5, r = 4)),
        legend.key.width  = unit(7, "mm"),
        legend.key.height = unit(3, "mm"),
        legend.spacing.y  = unit(0, "mm"))

extract_legend <- function(p) {          # works with ggplot2 < 3.5 and >= 3.5
  g   <- ggplotGrob(p)
  idx <- grep("^guide-box", g$layout$name)
  idx <- idx[!vapply(g$grobs[idx], inherits, logical(1), "zeroGrob")]
  g$grobs[[idx[1]]]
}
legend_grob <- extract_legend(leg_plot)

# ---- Assemble ---------------------------------------------------------------
panels <- plot_grid(pa, pb, pc, pd, nrow = 2, align = "hv", axis = "tblr",
                    labels = c("a", "b", "c", "d"), label_size = 8,
                    label_fontface = "bold", label_fontfamily = font_family,
                    label_x = 0, label_y = 1, hjust = -0.2, vjust = 1.1)

fig <- plot_grid(panels, legend_grob, ncol = 1, rel_heights = c(1, 0.24))

# ---- Export (183 mm = Nature double column; max height 247 mm) --------------
ggsave(paste0(out_stub, ".pdf"),  fig, width = 183, height = 165, units = "mm",
       device = cairo_pdf, bg = "white")
ggsave(paste0(out_stub, ".tiff"), fig, width = 183, height = 165, units = "mm",
       dpi = 600, device = "tiff", compression = "lzw", type = "cairo", bg = "white")