## This file contains, unchanged, the original plotting code of R/Fig_4MAP.R;
## only the DATA objects are replaced (via 08_prelude.R) and saving is switched on. Deviations: see the "DEVIATION" comments.
.a <- commandArgs(FALSE); .sd <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd)==0||.sd=="") .sd <- "."
source(file.path(.sd, "08_prelude.R"))
.save <- function(p, name, w, h, dpi = 600){ ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".png")), p, width = w, height = h, units = "in", dpi = dpi, bg = "white")
  ggplot2::ggsave(file.path(OUTDIR, paste0(name, ".pdf")), p, width = w, height = h, units = "in", device = grDevices::cairo_pdf, bg = "white"); invisible(NULL) }
# 1. clean up
while (!is.null(dev.list())) dev.off()

# 2. load libraries
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(dplyr)
library(patchwork)
library(scales)

# 3. load data
df <- segmented_results_all_countries_log_income_gdppc_ppp   # reanalysis data

# 4. prepare data
df <- df %>%
  mutate(
    iso3 = toupper(trimws(as.character(iso3))),
    EKC_Status = ifelse(EKC_support == 1, "Supported", "Not Supported"),
    bp_income_ekc = ifelse(
      EKC_support == 1 & is.finite(bp_income) & bp_income > 0,
      bp_income,
      NA_real_
    )
  )

world <- ne_countries(scale = "medium", returnclass = "sf")

# IMPORTANT: use adm0_a3 so countries like France join correctly
merged_map <- world %>%
  mutate(adm0_a3 = toupper(trimws(as.character(adm0_a3)))) %>%
  left_join(df, by = c("adm0_a3" = "iso3"))

# 5. crop extent to avoid huge empty white areas
# remove Antarctica / extra vertical white space
xlim_map <- c(-180, 180)
ylim_map <- c(-60, 85)

# common theme
theme_map_clean <- theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "plain", size = 12, margin = margin(b = 4)),
    plot.tag = element_text(face = "plain", size = 12),
    plot.tag.position = "topleft",
    plot.margin = margin(2, 2, 2, 2),
    legend.box.margin = margin(0, 0, 0, 0),
    legend.margin = margin(0, 0, 0, 0),
    legend.key.height = unit(0.35, "cm"),
    legend.key.width  = unit(0.9, "cm"),
    legend.title = element_text(face = "plain", size = 10),
    legend.text  = element_text(face = "plain", size = 9)
  )

# 6. map 1: global ekc support
p1 <- ggplot(data = merged_map) +
  geom_sf(aes(fill = EKC_Status), color = "white", size = 0.1) +
  coord_sf(
    xlim = xlim_map,
    ylim = ylim_map,
    expand = FALSE
  ) +
  scale_fill_manual(
    values = c("Supported" = "#2C7BB6", "Not Supported" = "#D7191C"),
    na.value = "#E0E0E0",
    name = "EKC status"
  ) +
  labs(title = "", tag = "(a)") +
  theme_map_clean +
  theme(
    legend.position = "top",
    legend.direction = "horizontal"
  )

# 7. map 2: breakpoint income for EKC countries only
p2 <- ggplot(data = merged_map) +
  geom_sf(aes(fill = bp_income_ekc), color = "white", size = 0.1) +
  coord_sf(
    xlim = xlim_map,
    ylim = ylim_map,
    expand = FALSE
  ) +
  scale_fill_viridis_c(
    trans = "log10",
    na.value = "#E0E0E0",
    name = "EKC breakpoint income (USD)",
    labels = label_comma(),
    guide = guide_colorbar(
      title.position = "top",
      barwidth = unit(9, "cm"),
      barheight = unit(0.35, "cm")
    )
  ) +
  labs(title = "", tag = "(b)") +
  theme_map_clean +
  theme(
    legend.position = "bottom"
  )

# 8. display
final_map <- p1 / p2 + plot_layout(heights = c(1, 1))
print(final_map)

# 9. export
ggsave(
  filename = file.path(OUTDIR, "Fig_4.pdf"),
  plot = final_map,
  device = cairo_pdf,
  width = 8,
  height = 8.5,
  units = "in",
  bg = "white"
)
ggsave(filename = file.path(OUTDIR, "Fig_4.png"), plot = final_map, width = 8, height = 8.5, units = "in", dpi = 600, bg = "white")
