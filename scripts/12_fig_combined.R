## 12_fig_combined.R: manuscript figures in the 6 figure layout (recommendation of E. Rezende),
## built from the OBJECTS of the original figures (08_fig_original_*.R), without changing their design:
##   Fig_2 = former Fig. 3 (the former Fig. 2 is dropped)
##   Fig_3 = former Fig. 4 (maps, left) + former Fig. 5 (bars and violins, right), panels (a)-(f)
##   Fig_4 = former Fig. 6;  Fig_5 = former Fig. 7;  Fig_6 = observed standardized trajectories (22_fig6_standardized_trajectories.R)
## Usage: SRC=FAOmar|SAU|SAUeez Rscript 12_fig_combined.R
.a <- commandArgs(FALSE); .sd0 <- dirname(sub("--file=","",.a[grep("--file=",.a)])); if(length(.sd0)==0||.sd0=="") .sd0 <- "."
SRC <- Sys.getenv("SRC", "FAOmar")
suppressPackageStartupMessages({library(ggplot2); library(patchwork)})
run_script <- function(f, subs = NULL){
  tx <- readLines(file.path(.sd0, f), warn = FALSE)
  tx <- sub('^\\.a <- commandArgs\\(FALSE\\).*$', paste0('.sd <- "', .sd0, '"'), tx)
  if(!is.null(subs)) for(k in names(subs)) tx <- sub(k, subs[[k]], tx, fixed = TRUE)
  eval(parse(text = tx), envir = globalenv()) }
grDevices::pdf(NULL)
## Text sizes for print: the combined figure is 16.9 in wide and is printed at ~6.5-6.7 in (factor ~0.39), so
## the sizes of the original scripts (9-13 pt) came out at ~4-5 pt in print. Here ONLY texts, legends and
## panel letters are enlarged (target ~8 pt in print); colors, geometry, data and layout do not change. Long labels are
## split over two lines so that they fit at the larger size.
TXT <- 18; TIT <- 18; LET <- 21
## maps (former Fig. 4): objects p1 (a) and p2 (b)
run_script("08_fig_original_4.R", subs = c('barwidth = unit(9, "cm")' = 'barwidth = unit(17, "cm")', 'barheight = unit(0.35, "cm")' = 'barheight = unit(0.75, "cm")'))
th_map <- theme(plot.tag = element_text(face = "plain", size = LET), legend.title = element_text(face = "plain", size = TIT), legend.text = element_text(face = "plain", size = TXT - 1),
                legend.key.height = unit(0.75, "cm"), legend.key.width = unit(1.8, "cm"), legend.key.spacing.x = unit(0.5, "cm"))
map_a <- p1 + th_map; map_b <- p2 + th_map
## bars and violins (former Fig. 5), with letters (c)-(f) instead of (a)-(d)
run_script("08_fig_original_5.R", subs = c('add_panel_letter(p1, "(a)")' = 'add_panel_letter(p1, "(c)", size = LET/ggplot2::.pt)', 'add_panel_letter(p2, "(b)")' = 'add_panel_letter(p2, "(d)", size = LET/ggplot2::.pt)',
                                             'add_panel_letter(p3, "(c)")' = 'add_panel_letter(p3, "(e)", size = LET/ggplot2::.pt)', 'add_panel_letter(p4, "(d)")' = 'add_panel_letter(p4, "(f)", size = LET/ggplot2::.pt)',
                                             'vjust = -0.5, size = 4)' = 'vjust = -0.5, size = TXT/ggplot2::.pt)',
                                             ".save(final_plot, 'Fig_5', 8.9, 8.9, 600)" = "invisible(NULL)  # do not overwrite the original Fig_5"))
lab2 <- function(x) sub(" ", "\n", x)                       # "Global North" -> two lines
p1 <- p1 + scale_x_discrete(labels = lab2) + coord_cartesian(clip = "off")   # clip off: the label of the tallest bar is not cut off
p2 <- p2 + scale_x_discrete(labels = lab2) + labs(y = "Breakpoint\ntime-location (Pi)")
p3 <- p3 + scale_x_discrete(labels = lab2) + labs(y = "Breakpoint income\n(log10 GDP pc PPP)")
p4 <- p4 + scale_x_discrete(labels = lab2)
right <- ((p1 | p2) / (p3 | p4)) & theme(plot.margin = margin(10, 10, 10, 10), axis.text = element_text(size = TXT, color = "black"), axis.text.x = element_text(lineheight = 0.9),
                                         axis.title.y = element_text(size = TIT, lineheight = 0.9, margin = margin(r = 10)))
left  <- map_a / map_b + plot_layout(heights = c(1, 1))
fus <- wrap_elements(full = left) | wrap_elements(full = right)
fus <- fus + plot_layout(widths = c(1, 1.05))
OUT6 <- file.path(DIR_FIG, paste0("manuscript_6fig_", ifelse(SRC == "FAOmar", "FAO", SRC))); dir.create(OUT6, FALSE, TRUE)
ggsave(file.path(OUT6, "Fig_3.png"), fus, width = 16.9, height = 8.9, units = "in", dpi = 600, bg = "white")
ggsave(file.path(OUT6, "Fig_3.pdf"), fus, width = 16.9, height = 8.9, units = "in", device = grDevices::cairo_pdf, bg = "white")
## the rest is copied unchanged from the folder of originals (same file, new numbering)
cp <- c(Fig_3 = "Fig_2", Fig_6 = "Fig_4", Fig_7 = "Fig_5")   # Fig_6 of the manuscript: 22_fig6_standardized_trajectories.R
for(o in names(cp)) for(e in c(".png", ".pdf")) file.copy(file.path(OUTDIR, paste0(o, e)), file.path(OUT6, paste0(cp[[o]], e)), overwrite = TRUE)
cat("6-fig figures in", OUT6, "\n")
