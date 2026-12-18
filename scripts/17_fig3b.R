## 17_fig3b.R: Figure 3b = design of figures/_discarded_redesign/Fig_3_maps_and_comparisons.png (05_figures_fig3.R),
## with texts, axes, panel letters and map legends enlarged for print, and PNG at 600 dpi.
## The canvas is 15 in wide and is printed at ~6.5-6.7 in (factor ~0.44): the sizes below give ~8 pt in print.
## Panel style same as that of the original Figure 3: letters "(a)"..."(f)" not bold, inside the panel at the top
## left in (c)-(f), and open panels (axes only, no box).
## Differences from 05_figures_fig3.R, besides the sizes:
##   - The violins (d)-(f) and their tests use the same set as Table 1 of the manuscript: countries with EKC, without the
##     extreme values of |Delta post| (original rule of Fig_5.R: Q3 + 3 x IQR among those that decline). OUTL = "all"
##     reproduces the set of the previous figure (the 47 countries with EKC).
##   - "fishing pressure" becomes "fishing intensity", the term of the manuscript.
##   - Long labels on two lines, so that they fit with the larger size.
## Usage: Rscript 17_fig3b.R [FAOmar|SAU|SAUeez] [table1|all]
args <- commandArgs(FALSE); sd1 <- dirname(sub("--file=","",args[grep("--file=",args)])); if(length(sd1)==0||sd1=="") sd1<-"."
source(file.path(sd1,"05_common.R")); suppressMessages({library(sf);library(rnaturalearth)})
ta <- commandArgs(TRUE); SRC <- ifelse(length(ta) >= 1, ta[1], "FAOmar"); OUTL <- ifelse(length(ta) >= 2, ta[2], "table1")
AX <- 16; TIT <- 17; SUB <- 15; TAG <- 20; LEG <- 15
r <- load_src(SRC) %>% filter(status == "OK", !is.na(group))
fr <- read.csv(file.path(DIR_RES, SRC, "EKC_frequency_fisher.csv")) %>% filter(group == "UNCTAD", definition == "EKC_ci")
pf <- function(p) ifelse(p < 0.001, "p < 0.001", paste0("p = ", formatC(p, format = "f", digits = 3)))
## set of the violins
ekc <- r %>% filter(EKC_ci == 1)
if(OUTL == "table1"){ a <- abs(ekc$delta_post_per_2x[!is.na(ekc$delta_post_per_2x) & ekc$delta_post_per_2x < 0]); q <- quantile(a, c(.25, .75), names = FALSE); fence <- q[2] + 3 * (q[2] - q[1])
  out <- ekc$iso3[!is.na(ekc$delta_post_per_2x) & ekc$delta_post_per_2x < 0 & abs(ekc$delta_post_per_2x) > fence]; cat("Excluded (3 x IQR):", paste(out, collapse = ", "), "\n"); ekc <- ekc %>% filter(!(iso3 %in% out)) }
wt <- function(v, decl = FALSE){ d <- ekc[!is.na(ekc[[v]]), ]; if(decl) d <- d[d[[v]] < 0, ]; w <- wilcox.test(d[[v]] ~ d$group, exact = FALSE)
  list(p = w$p.value, n = c(sum(d$group == "Global North"), sum(d$group == "Global South")), d = d) }
th <- theme_ms(AX) + theme(panel.border = element_blank(), axis.line = element_line(colour = "black", linewidth = .5), axis.ticks = element_line(colour = "black", linewidth = .5), panel.background = element_blank(), axis.text = element_text(size = AX, colour = "black"), axis.text.x = element_text(lineheight = .9), axis.title = element_text(size = TIT, lineheight = .9),
                           plot.subtitle = element_text(size = SUB, lineheight = .9))
lab2 <- function(x) sub(" ", "\n", x)
## maps
world <- ne_countries(scale = "medium", returnclass = "sf") %>% mutate(iso3 = toupper(adm0_a3)); world <- world[world$iso3 != "ATA", ]
mp <- world %>% left_join(r %>% mutate(cls = factor(ifelse(EKC_ci == 1, "EKC supported", "Not supported"), c("EKC supported", "Not supported"))) %>% select(iso3, cls, EKC_ci, bp_income, group), by = "iso3")
thm <- theme_void(base_size = LEG) + theme(legend.position = "bottom", legend.text = element_text(size = LEG), legend.title = element_text(size = LEG + 1, lineheight = .9), plot.subtitle = element_text(size = LEG))
pa <- ggplot(mp) + geom_sf(data = world, fill = "grey88", colour = "white", linewidth = .1) + geom_sf(aes(fill = cls), colour = "white", linewidth = .1) + scale_fill_manual(values = c("EKC supported" = "#08306b", "Not supported" = "#9ecae1"), na.value = "grey88", name = NULL, na.translate = FALSE) +
  coord_sf(xlim = c(-180, 180), ylim = c(-58, 85), expand = FALSE) + thm + theme(legend.key.size = unit(.7, "cm"), legend.key.spacing.x = unit(.4, "cm")) + labs(subtitle = "Gray: not analyzed (no model / no data)")
mp$bp <- ifelse(mp$EKC_ci %in% 1, mp$bp_income, NA)
pb <- ggplot(mp) + geom_sf(aes(fill = bp), colour = "white", linewidth = .1) + scale_fill_viridis_c(option = "plasma", trans = "log10", breaks = c(1e3, 3e3, 1e4, 3e4), labels = label_comma(), na.value = "grey88", name = "Income at breakpoint\n(USD, log10)", direction = -1) +
  coord_sf(xlim = c(-180, 180), ylim = c(-58, 85), expand = FALSE) + thm + theme(legend.key.width = unit(2.2, "cm"), legend.key.height = unit(.6, "cm"))
## bars
bars <- data.frame(group = c("Global North","Global South"), pct = c(fr$pct_GN, fr$pct_GS), lab = c(paste0(fr$GN_EKC, "/", fr$GN_n), paste0(fr$GS_EKC, "/", fr$GS_n)))
pc <- ggplot(bars, aes(group, pct, fill = group)) + geom_col(width = .6) + geom_text(aes(label = lab), vjust = -.4, size = AX/.pt) + scale_fill_manual(values = COL, guide = "none") + scale_x_discrete(labels = lab2) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, .02))) + labs(x = NULL, y = "Countries with EKC\nsupport (%)", subtitle = paste0("Fisher exact ", pf(fr$fisher_p), "\nn = ", fr$GN_n, "/", fr$GS_n)) + th
## violins
vio <- function(v, ylab, scl = NULL, hline = NULL, decl = FALSE){ w <- wt(v, decl)
  p <- ggplot(w$d, aes(group, .data[[v]], fill = group, colour = group)) + geom_violin(alpha = .25, colour = NA, scale = "width", trim = TRUE) + geom_jitter(width = .12, size = 1.3, alpha = .75) +
    stat_summary(fun = median, geom = "crossbar", width = .5, linewidth = .4, colour = "black", fatten = 1) + scale_fill_manual(values = COL, guide = "none") + scale_colour_manual(values = COL, guide = "none") + scale_x_discrete(labels = lab2) +
    labs(x = NULL, y = ylab, subtitle = paste0("Wilcoxon ", pf(w$p), "\nn = ", w$n[1], "/", w$n[2])) + th
  cat(sprintf("%-18s n = %d/%d  p = %.4f  medians %.4g / %.4g\n", v, w$n[1], w$n[2], w$p, median(w$d[[v]][w$d$group == "Global North"]), median(w$d[[v]][w$d$group == "Global South"])))
  if(!is.null(scl)) p <- p + scl; if(!is.null(hline)) p <- p + geom_hline(yintercept = hline, linetype = 3); p }
set.seed(1)
pd  <- vio("P_time", expression(atop("Breakpoint timing", "("*P[time]*", 0 to 1)")), scale_y_continuous(limits = c(0, 1)))
pe  <- vio("bp_income", "Income at breakpoint\n(USD, log10 scale)", scale_y_log10(breaks = c(1e3, 3e3, 1e4, 3e4, 1e5), labels = label_comma(), guide = guide_axis(minor.ticks = TRUE)))
pf2 <- vio("delta_post_per_2x", expression(atop(Delta[post]~"(log10 fishing intensity", "per doubling of GDPpc)")), scale_y_continuous(expand = expansion(mult = c(.05, .26))), 0, decl = (OUTL == "table1"))
tg  <- function(p, l) p + labs(tag = l) + theme(plot.tag = element_text(face = "plain", size = TAG), plot.tag.position = "topleft")          # maps
tgi <- function(p, l) p + annotate("text", x = -Inf, y = Inf, label = l, hjust = -0.15, vjust = 1.15, size = TAG/.pt, fontface = "plain", colour = "black")  # panels
left <- (tg(pa, "(a)") / tg(pb, "(b)")); right <- (tgi(pc, "(c)") | tgi(pd, "(d)")) / (tgi(pe, "(e)") | tgi(pf2, "(f)"))
fig <- wrap_plots(left, right, widths = c(1.1, 1))
OUT6 <- file.path(DIR_FIG, paste0("manuscript_6fig_", ifelse(SRC == "FAOmar", "FAO", SRC))); dir.create(OUT6, FALSE, TRUE)
nmf <- ifelse(OUTL == "table1", "Fig_3b", "Fig_3b_all47")
ggsave(file.path(OUT6, paste0(nmf, ".png")), fig, width = 15, height = 8.2, dpi = 600, device = ragg::agg_png, bg = "white")
ggsave(file.path(OUT6, paste0(nmf, ".pdf")), fig, width = 15, height = 8.2, device = cairo_pdf, bg = "white")
cat("Saved", file.path(OUT6, paste0(nmf, ".png")), "\n")
