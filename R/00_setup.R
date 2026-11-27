# Setup: packages, paths, plotting theme
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(tidyr); library(scales); library(lmtest)})
dir.create("figures", FALSE); dir.create("tables", FALSE); dir.create("output", FALSE)
theme_paper <- theme_minimal(base_size = 12, base_family = "serif") +
  theme(plot.title = element_text(face = "bold", size = 11.5), plot.title.position = "plot", legend.key.width = unit(1.2, "cm"), panel.grid.minor = element_blank(),
        legend.position = "bottom")
col_gh <- "#1F4E79"; col_bf <- "#C55A11"; col_grey <- "#7F7F7F"
fao <- read.csv("data/faostat_tomato_ghana_burkina.csv", stringsAsFactors = FALSE)
fao$area_ha <- fao$production_t / fao$yield_t_ha      # area harvested = production / yield
save_fig <- function(p, name, w = 7, h = 4.5) ggsave(file.path("figures", name), p, width = w, height = h, dpi = 300, bg = "white")
