# Figures 1-4 and S1-S5.
source("R/00_setup.R")
suppressMessages({ library(ggplot2); library(patchwork) })
dir.create(out("figures"), showWarnings = FALSE)

tab <- function(n) fread(out("tables", paste0(n, ".csv")))
idx <- fread(out("index_panel.csv"), colClasses = list(character = "geoid"))
k5  <- fread(out("class_assignments.csv"), colClasses = list(character = "geoid"))
num <- fread(out("numbers.csv"))
pal5 <- c("Stable adequate" = "#2166AC", "Steady decline" = "#67A9CF", "Collapse" = "#B2182B",
          "Persistently constrained" = "#9970AB", "Chronically low" = "#542788")
pal6 <- c(pal5[c(1, 2)], "Early collapse" = "#B2182B", "Late collapse" = "#EF8A62", pal5[c(4, 5)])
th <- theme_bw(base_size = 8) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"),
                                      plot.title = element_text(size = 8, face = "bold"))
save_fig <- function(p, name, h) ggsave(out("figures", paste0(name, ".png")), p, width = 190, height = h, units = "mm", dpi = 600)
tr <- tracts(5070)

## Figure 1: statewide counts and the two indices
s4 <- tab("S4_statewide_counts")[!grepl("[a-z]", data_year)][, data_year := as.integer(data_year)]
s6 <- tab("S6_index_comparison")
a  <- melt(s4[, .(data_year, `Grocery stores` = grocery, `Dollar stores` = dollar)], id.vars = "data_year")
p1a <- ggplot(a, aes(data_year, value, colour = variable)) +
  annotate("rect", xmin = 2011.5, xmax = 2013.5, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_vline(xintercept = 2018, linetype = 2, linewidth = 0.3) + geom_line() + geom_point(size = 0.6) +
  scale_colour_manual(values = c("#1B7837", "#B2182B"), name = NULL) + labs(x = NULL, y = "Establishments", title = "(a) Grocery and dollar stores") + th + theme(legend.position = "bottom")
b <- melt(idx[denom_std > 0, .(Standard = mean(index_std), `Dollar-aware` = mean(index_da)), by = data_year], id.vars = "data_year")
p1b <- ggplot(b, aes(data_year, value, colour = variable)) + geom_line() + geom_point(size = 0.6) +
  scale_colour_manual(values = c("grey40", "#2166AC"), name = NULL) + labs(x = NULL, y = "Mean mRFEI", title = "(b) Mean tract index") + th + theme(legend.position = "bottom")
p1c <- ggplot(s6, aes(data_year, mean_gap_possible)) + geom_line(colour = "#2166AC") + geom_point(size = 0.6, colour = "#2166AC") +
  labs(x = NULL, y = "Index points", title = "(c) Difference where both are present") + th
p1d <- ggplot(s6, aes(data_year, dollar_only)) + geom_col(fill = "#B2182B") +
  labs(x = NULL, y = "Tracts", title = "(d) Dollar-store-only tracts") + th
save_fig((p1a | p1b) / (p1c | p1d), "Fig1_food_retail_and_index", 120)

## trajectory figures (Figure 2, S3, S5)
traj_fig <- function(fit, labels, levs, pal) {
  pl <- merge(idx[!is.na(index_da), .(geoid, data_year, index_da)], labels, by = "geoid")
  pq <- pl[, .(p10 = quantile(index_da, .1), p25 = quantile(index_da, .25), p75 = quantile(index_da, .75), p90 = quantile(index_da, .9)),
           by = .(label, data_year)]
  n  <- labels[, .N, by = label][, txt := sprintf("%s (n = %d, %.1f%%)", label, N, 100 * N / sum(N))]
  fl <- function(d) d[, facet := factor(n$txt[match(label, n$label)], levels = n$txt[match(levs, n$label)])]
  fl(pq); fit <- fl(copy(fit))
  ggplot() +
    geom_ribbon(data = pq, aes(data_year, ymin = p10, ymax = p90), fill = "grey93") +
    geom_ribbon(data = pq, aes(data_year, ymin = p25, ymax = p75), fill = "grey84") +
    geom_ribbon(data = fit, aes(data_year, ymin = pred_lo, ymax = pred_hi, fill = label), alpha = 0.4) +
    geom_line(data = fit, aes(data_year, pred, colour = label), linewidth = 0.6) +
    geom_point(data = fit, aes(data_year, obs, colour = label), size = 0.7) +
    facet_wrap(~ facet, ncol = 3) + coord_cartesian(ylim = c(0, 100)) +
    scale_colour_manual(values = pal, guide = "none") + scale_fill_manual(values = pal, guide = "none") +
    scale_x_continuous(breaks = c(1997, 2005, 2015, 2024)) + labs(x = NULL, y = "Dollar-aware mRFEI") + th
}
op <- fread(out("observed_vs_predicted.csv"))
save_fig(traj_fig(op[model == "spline"], k5[, .(geoid, label = spline5)], lev5, pal5), "Fig2_trajectories_spline", 115)
save_fig(traj_fig(op[model == "linear"], k5[, .(geoid, label = linear5)], lev5, pal5), "FigS3_trajectories_linear", 115)
m6 <- readRDS(out("models", "spline_k1to8.rds"))[["6"]]
p6 <- merge(pred_traj(m6), unique(k5[, .(cl = spline6_class, label = spline6)]), by = "cl")
o6 <- merge(idx[!is.na(index_da), .(geoid, data_year, index_da)], k5[, .(geoid, label = spline6)], by = "geoid")[, .(obs = mean(index_da)), by = .(label, data_year)]
save_fig(traj_fig(merge(o6, p6, by = c("label", "data_year")), k5[, .(geoid, label = spline6)], lev6, pal6), "FigS5_trajectories_six_class", 115)

## geography and correlates (Figure 3, S4)
geo_fig <- function(lab) {
  m <- merge(tr[, "geoid"], k5[, .(geoid, cls = get(lab))], by = "geoid", all.x = TRUE)
  m$cls <- factor(ifelse(is.na(m$cls), "Unclassified", m$cls), levels = c(lev5, "Unclassified"))
  pa <- ggplot(m) + geom_sf(aes(fill = cls), colour = NA) + scale_fill_manual(values = c(pal5, Unclassified = "grey85"), name = NULL, guide = guide_legend(ncol = 2)) +
    labs(title = "(a) Trajectory class by tract") + theme_void(base_size = 8) + theme(plot.title = element_text(size = 8, face = "bold"))
  r <- tab("S10_multinomial")[model == lab & spec %in% c("A", "C") & term %in% c("svi10", "svi2010_10", "urban")]
  r[, svi := factor(ifelse(spec == "A", "SVI 2022", "SVI 2010"), levels = c("SVI 2022", "SVI 2010"))]
  r[, class := factor(class, levels = rev(lev5[-1]))]
  fp <- function(d, title, labels = TRUE) {
    p <- ggplot(d, aes(class, RRR, colour = svi)) + geom_hline(yintercept = 1, linetype = 2, linewidth = 0.3) +
      geom_errorbar(aes(ymin = boot_lo, ymax = boot_hi), width = 0, position = position_dodge(0.5)) +
      geom_point(position = position_dodge(0.5)) + scale_y_log10() + coord_flip() +
      scale_colour_manual(values = c("SVI 2022" = "#2166AC", "SVI 2010" = "grey55"), name = NULL) +
      labs(x = NULL, y = "Relative risk ratio (log scale)", title = title) + th
    if (labels) p else p + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  }
  pa + fp(r[term != "urban"], "(b) Social vulnerability, per 0.1") + fp(r[term == "urban"], "(c) Urban vs rural", FALSE) +
    plot_layout(widths = c(1.1, 1, 0.8), guides = "collect") & theme(legend.position = "bottom")
}
save_fig(geo_fig("spline5"), "Fig3_geography_and_correlates_spline", 85)
save_fig(geo_fig("linear5"), "FigS4_geography_and_correlates_linear", 85)

## Figure 4: maps
w <- dcast(idx[data_year %in% c(1997, 2024)], geoid ~ data_year, value.var = c("index_da", "dollar", "grocery"))
w[, change := index_da_2024 - index_da_1997]
sv <- unique(idx[!is.na(rpl_themes), .(geoid, rpl_themes)])
sv[, svi_q := cut(rpl_themes, quantile(rpl_themes, 0:4 / 4), include.lowest = TRUE, labels = paste0("Q", 1:4))]
mx <- merge(merge(tr[, "geoid"], w, by = "geoid", all.x = TRUE), sv[, .(geoid, svi_q)], by = "geoid", all.x = TRUE)
ua <- st_make_valid(st_transform(st_read(pub("tl_2022_us_uac20", "tl_2022_us_uac20.shp"), quiet = TRUE), 5070))[st_make_valid(tr), ]
bb <- st_bbox(tr)
mp <- function(v, title, sc, outline = FALSE) {
  p <- ggplot(mx) + geom_sf(aes(fill = .data[[v]]), colour = NA) + sc
  if (outline) p <- p + geom_sf(data = ua, fill = NA, colour = "black", linewidth = 0.15)
  p + coord_sf(xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], expand = FALSE) + labs(title = title, fill = NULL) + theme_void(base_size = 7) + theme(plot.title = element_text(size = 7, face = "bold"))
}
idx_sc <- scale_fill_distiller(palette = "YlGnBu", direction = 1, limits = c(0, 100), na.value = "grey80")
f4 <- (mp("index_da_1997", "(a) Dollar-aware mRFEI, 1997", idx_sc) | mp("index_da_2024", "(b) 2024", idx_sc, TRUE) |
       mp("change", "(c) Change, 1997-2024", scale_fill_gradient2(low = "#B2182B", high = "#2166AC", na.value = "grey80"))) /
      (mp("dollar_2024", "(d) Dollar stores, 2024", scale_fill_distiller(palette = "Reds", direction = 1)) |
       mp("grocery_2024", "(e) Grocery stores, 2024", scale_fill_distiller(palette = "Greens", direction = 1)) |
       mp("svi_q", "(f) Social Vulnerability Index 2022", scale_fill_brewer(palette = "Purples", na.value = "grey80", labels = function(x) ifelse(is.na(x), "No data", x))))
save_fig(f4, "Fig4_index_maps", 160)

## Figure S1: coverage and the index difference by tract group
s5 <- tab("S5_database_coverage")
gq <- tab("gap_by_svi_quartile")[!is.na(svi_q) & svi_q != "" & !is.na(gap)]
gd <- tab("gap_by_dollar_count")[!is.na(dollar_bin) & dollar_bin != "" & !is.na(gap)][, dollar_bin := as.character(dollar_bin)]
bar <- function(d, x, title, xl) ggplot(d, aes(.data[[x]], gap, fill = period)) + geom_col(position = "dodge") +
  scale_fill_manual(values = c("grey75", "#2166AC"), name = NULL) + labs(x = xl, y = "Index gap (points)", title = title) + th + theme(legend.position = "bottom")
s1a <- ggplot(s5, aes(data_year, all_records / 1000)) + annotate("rect", xmin = 2000.5, xmax = 2001.5, ymin = -Inf, ymax = Inf, fill = "grey90") +
  annotate("rect", xmin = 2011.5, xmax = 2013.5, ymin = -Inf, ymax = Inf, fill = "grey90") + geom_line() + geom_point(size = 0.6) +
  labs(x = NULL, y = "Records (thousands)", title = "(a) All records") + th
save_fig(s1a | bar(gq, "svi_q", "(b) Index gap by social vulnerability", "SVI quartile (Q4 most vulnerable)") |
         bar(gd, "dollar_bin", "(c) Index gap by dollar stores in tract", "Dollar stores in tract"), "FigS1_coverage_and_gap", 70)

## Figure S2: model selection and stability
s7 <- tab("S7_model_selection")
t2 <- tab("T2_stability")[!grepl("six-class", check)]
t2 <- rbind(t2[, .(check, model, ARI)], data.table(check = "agreement between the two models", model = c("spline", "linear"),
                                                   ARI = num[name == "ari_linear_vs_spline", last(value)]))
t2[, check := factor(check, levels = rev(unique(check)))]
s2a <- ggplot(s7, aes(K, BIC / 1000, colour = model)) + geom_vline(xintercept = 5, linetype = 2, linewidth = 0.3) + geom_line() + geom_point() +
  scale_colour_manual(values = c(linear = "grey40", spline = "#2166AC"), name = NULL) + scale_x_continuous(breaks = 1:8) +
  labs(x = "Number of classes", y = "BIC (thousands)", title = "(a) Model fit by number of classes") + th
s2b <- ggplot(t2, aes(ARI, check, colour = model, shape = model)) + geom_point(size = 1.8) + xlim(0, 1) +
  scale_colour_manual(values = c(linear = "grey40", spline = "#2166AC"), name = NULL) + scale_shape_manual(values = c(16, 17), name = NULL) +
  labs(x = "Adjusted Rand index", y = NULL, title = "(b) Agreement with the five-class solution") + th
save_fig((s2a | s2b) & theme(legend.position = "bottom"), "FigS2_model_selection_and_stability", 75)
