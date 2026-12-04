# Trajectory classes: labels, adequacy, fit, retail base, tract characteristics, multinomial models and spatial statistics.
source("R/00_setup.R")

idx  <- fread(out("index_panel.csv"), colClasses = list(character = "geoid"))
full <- readRDS(out("models", "model_data.rds")); keep <- full$gid$geoid
sel_s <- readRDS(out("models", "spline_k1to8.rds")); sel_l <- readRDS(out("models", "linear_k1to8.rds"))
mS5 <- sel_s[["5"]]; mL5 <- sel_l[["5"]]; mS6 <- sel_s[["6"]]

cs <- classes(mS5, full$gid, lev5); cl_ <- classes(mL5, full$gid, lev5); c6 <- classes(mS6, full$gid, lev6)
k5 <- Reduce(function(a, b) merge(a, b, by = "geoid"),
             list(cs[, .(geoid, spline5_class = cl, spline5 = label)], cl_[, .(geoid, linear5_class = cl, linear5 = label)],
                  c6[, .(geoid, spline6_class = cl, spline6 = label)]))
fwrite(k5, out("class_assignments.csv"))

## adequacy by class (Tables S8a and S12)
adequacy <- function(m, lab) {
  pp <- as.data.table(m$pprob); P <- as.matrix(pp[, paste0("prob", 1:m$ng), with = FALSE])
  ent <- 1 - sum(-P * log(pmax(P, 1e-300))) / (nrow(P) * log(m$ng))
  a <- rbindlist(lapply(1:m$ng, function(k) {
    prop <- mean(pp$class == k); appa <- mean(P[pp$class == k, k])
    data.table(cl = k, n = sum(pp$class == k), pct = r1(100 * prop), APPA = r3(appa), OCC = r1((appa / (1 - appa)) / (prop / (1 - prop))))
  }))
  merge(a, unique(lab[, .(cl, label)]), by = "cl")[, entropy := r3(ent)][order(label)]
}
ad_s <- adequacy(mS5, cs); ad_l <- adequacy(mL5, cl_); ad_6 <- adequacy(mS6, c6)
report("entropy_spline5", ad_s$entropy[1]); report("entropy_linear5", ad_l$entropy[1]); report("entropy_spline6", ad_6$entropy[1])

## observed class means against predicted trajectories
set.seed(20261203)
obs_pred <- function(m, lab) {
  p  <- merge(pred_traj(m), unique(lab[, .(cl, label)]), by = "cl")
  ob <- merge(idx[geoid %in% keep & !is.na(index_da), .(geoid, data_year, index_da)], lab[, .(geoid, label)], by = "geoid")
  ob <- ob[, .(obs = mean(index_da)), by = .(label, data_year)]
  merge(ob, p, by = c("label", "data_year"))
}
fit_s <- obs_pred(mS5, cs); fit_l <- obs_pred(mL5, cl_)
fwrite(rbind(fit_s[, model := "spline"], fit_l[, model := "linear"]), out("observed_vs_predicted.csv"))
fit_sum <- function(f) f[, .(MAE = r2(mean(abs(obs - pred))), max_dev = r2(max(abs(obs - pred))), year_max_dev = data_year[which.max(abs(obs - pred))],
                             obs97 = r1(obs[data_year == 1997]), pred97 = r1(pred[data_year == 1997]),
                             obs24 = r1(obs[data_year == 2024]), pred24 = r1(pred[data_year == 2024]),
                             below20 = suppressWarnings(as.numeric(min(data_year[pred < 20])))), by = label][order(label)]
fs <- fit_sum(fit_s); fl <- fit_sum(fit_l); say("classes labelled, fit summarised")
report("spline_collapse_max_dev", fs[label == "Collapse", max_dev]); report("spline_collapse_year_max_dev", fs[label == "Collapse", year_max_dev])
s8a <- rbind(cbind(model = "spline", merge(ad_s, fs, by = "label")), cbind(model = "linear", merge(ad_l, fl, by = "label")))
save_table(s8a[, .(model, label, n, pct, APPA, OCC, MAE, obs97, pred97, obs24, pred24, below20)], "S8a_adequacy_fit")

## timing of collapse within the five-class collapse class, by six-class label
col <- merge(idx[geoid %in% k5[spline5 == "Collapse", geoid] & !is.na(index_da), .(geoid, data_year, index_da)], k5[, .(geoid, spline6)], by = "geoid")
ft  <- col[, .(first = { s <- frollmean(index_da, 3, align = "left"); y <- data_year[which(s < 20)[1]]; if (length(y)) y else NA_integer_ }),
           by = .(geoid, spline6)]
timing <- ft[, .(tracts = .N, median = as.numeric(median(first, na.rm = TRUE)), q25 = as.numeric(quantile(first, .25, na.rm = TRUE)),
                 q75 = as.numeric(quantile(first, .75, na.rm = TRUE))), by = spline6]
save_table(timing, "collapse_timing")

## Table S12: six-class solution and its composition by five-class label
s12 <- merge(ad_6, merge(idx[geoid %in% keep & data_year %in% c(1997, 2024) & !is.na(index_da), .(geoid, data_year, index_da)],
                         c6[, .(geoid, label)], by = "geoid")[, .(obs97 = r1(mean(index_da[data_year == 1997])),
                                                                     obs24 = r1(mean(index_da[data_year == 2024]))), by = label], by = "label")
save_table(s12[order(label), .(label, n, pct, APPA, OCC, obs97, obs24)], "S12_six_class")
save_table(as.data.table(table(six = k5$spline6, five = k5$spline5))[N > 0], "S12_composition")
save_table(as.data.table(table(four = merge(full$gid, as.data.table(sel_s[["4"]]$pprob)[, .(id, cl = class)], by = "id")[order(geoid), cl],
                               five = k5[order(geoid), spline5]))[N > 0], "k4_vs_k5")

## agreement between the two specifications
report("ari_linear_vs_spline", r2(ari(k5$linear5, k5$spline5)))
report("same_label_linear_vs_spline", r1(100 * mean(as.character(k5$linear5) == as.character(k5$spline5))))
dis <- k5[as.character(linear5) != as.character(spline5)]
report("disagreements", nrow(dis))
report("disagreements_linear_low_constrained_decline", dis[linear5 %in% c("Chronically low", "Persistently constrained", "Steady decline"), .N])

## food retailers by class (Table 1 and Table S8b)
retail <- function(lab) {
  x  <- merge(idx[geoid %in% keep, .(geoid, data_year, denom_da, healthy)], lab[, .(geoid, label)], by = "geoid")
  ty <- x[denom_da > 0]; av <- x[, .(avg = mean(denom_da)), by = .(geoid, label)]
  merge(ty[, .(med = as.numeric(median(denom_da)), q25 = as.numeric(quantile(denom_da, .25)), q75 = as.numeric(quantile(denom_da, .75)),
               pct_one_healthy = r1(100 * mean(healthy == 1))), by = label],
        av[, .(pct_avg_lt3 = r1(100 * mean(avg < 3))), by = label], by = "label")
}
rt_s <- retail(cs); rt_l <- retail(cl_)

## tract characteristics: urban location, distance to grocery stores, SVI 2010
tr5070 <- st_make_valid(tracts(5070))
ua <- st_make_valid(st_transform(st_read(pub("tl_2022_us_uac20", "tl_2022_us_uac20.shp"), quiet = TRUE), 5070)); ua <- ua[tr5070, ]
cp <- fread(pub("CenPop2020_Mean_TR28.txt"), colClasses = list(character = c("STATEFP", "COUNTYFP", "TRACTCE")))
cp[, geoid := paste0(STATEFP, COUNTYFP, TRACTCE)]
cpt <- st_transform(st_as_sf(cp, coords = c("LONGITUDE", "LATITUDE"), crs = 4269), 5070)
urb <- data.table(geoid = cp$geoid, urban = as.integer(lengths(st_within(cpt, ua)) > 0))
p24 <- as.data.table(read_parquet(out("establishments.parquet"), col_select = c("data_year", "is_grocery", "is_supercenter", "Latitude", "Longitude")))
p24 <- p24[data_year == 2024 & (is_grocery | is_supercenter) & !is.na(Latitude) & !is.na(Longitude)]
sp  <- st_transform(st_as_sf(p24, coords = c("Longitude", "Latitude"), crs = 4269), 5070)
dmin <- function(a, b) apply(matrix(as.numeric(st_distance(a, b)), nrow = nrow(a)), 1, min) / 1000
acc <- data.table(geoid = cp$geoid, km_grocery = dmin(cpt, sp[sp$is_grocery, ]), km_grocery_super = dmin(cpt, sp))

s10 <- fread(pub("svi_2010_tract.csv"), colClasses = "character")
s10 <- s10[, .(g10 = gsub(" ", "0", sprintf("%011s", FIPS)), svi = suppressWarnings(as.numeric(R_PL_THEMES)))][svi < 0, svi := NA]
rel <- fread(pub("tab20_tract20_tract10_st28.txt"), sep = "|", colClasses = "character")
rel <- rel[, .(geoid = GEOID_TRACT_20, g10 = GEOID_TRACT_10, w = as.numeric(AREALAND_PART))]
s20 <- merge(rel, s10, by = "g10")[!is.na(svi) & w > 0][, .(svi2010 = sum(w * svi) / sum(w), parts = .N, share = max(w) / sum(w)), by = geoid]
report("svi2010_tracts_mapped", nrow(s20)); report("svi2010_median_dominant_share", r2(median(s20$share)))
report("svi2010_tracts_multiple_parts", s20[parts > 1, .N])

td <- unique(idx[data_year == 2022, .(geoid, rpl_themes, pct_black, pct_poverty, median_income, population, n_child)])
td <- Reduce(function(a, b) merge(a, b, by = "geoid", all.x = TRUE), list(td, urb, acc, s20[, .(geoid, svi2010)],
                                                                         k5[, .(geoid, spline5, linear5)]))
td[, `:=`(county = substr(geoid, 1, 5), svi10 = rpl_themes * 10, black10 = pct_black / 10, pov10 = pct_poverty / 10,
          inc10 = median_income / 10000, svi2010_10 = svi2010 * 10)]
report("svi2010_svi2022_pearson", r2(cor(td$svi2010, td$rpl_themes, use = "complete.obs")))
report("svi2010_svi2022_spearman", r2(cor(td$svi2010, td$rpl_themes, use = "complete.obs", method = "spearman")))

## Table 1 and Table S8b
describe <- function(lab, rt) {
  x <- td[!is.na(get(lab)), .(tracts = .N, children = round(sum(n_child, na.rm = TRUE)), svi = r2(mean(rpl_themes, na.rm = TRUE)),
                              black = r1(mean(pct_black, na.rm = TRUE)), poverty = r1(mean(pct_poverty, na.rm = TRUE)),
                              income = round(mean(median_income, na.rm = TRUE)), urban = r1(100 * mean(urban, na.rm = TRUE)),
                              km_grocery = r1(mean(km_grocery, na.rm = TRUE)), km_grocery_super = r1(mean(km_grocery_super, na.rm = TRUE))),
          by = .(label = get(lab))]
  x[, `:=`(pct_tracts = r1(100 * tracts / sum(tracts)), pct_children = r1(100 * children / sum(children)))]
  merge(x, rt, by = "label")[order(label)]
}
t1s <- merge(describe("spline5", rt_s), fs[, .(label, obs97, obs24)], by = "label")[order(label)]
save_table(t1s[, .(label, tracts, pct_tracts, children, pct_children, med, q25, q75, pct_avg_lt3, svi, urban, obs97, obs24)], "T1_class_characteristics")
s8b <- rbind(cbind(model = "spline", describe("spline5", rt_s)), cbind(model = "linear", describe("linear5", rt_l)))
save_table(s8b[, .(model, label, children, pct_children, med, q25, q75, pct_avg_lt3, pct_one_healthy, svi, black, poverty, income,
                   urban, km_grocery, km_grocery_super)], "S8b_class_characteristics")
report("children_classified", round(sum(td[!is.na(spline5), n_child], na.rm = TRUE)))
report("children_unclassified", round(sum(td[is.na(spline5), n_child], na.rm = TRUE)))
report("pct_children_stable_adequate_all_tracts",
       r1(100 * sum(td[spline5 == "Stable adequate", n_child], na.rm = TRUE) / sum(td$n_child, na.rm = TRUE)))

## multinomial models, stable adequate as reference; county cluster bootstrap (1,000 resamples)
mn <- function(dd, f, B = 1000) {
  dd <- copy(dd); dd[, cls := relevel(droplevels(cls), ref = "Stable adequate")]
  m0 <- eval(bquote(multinom(.(f), data = dd, trace = FALSE, maxit = 1000, Hess = TRUE)))
  co <- summary(m0)$coefficients; se <- summary(m0)$standard.errors
  est <- rbindlist(lapply(rownames(co), function(r) data.table(class = r, term = colnames(co), b = co[r, ], se = se[r, ])))
  cl <- unique(dd$county); bs <- vector("list", B)
  for (i in seq_len(B)) {
    bd <- rbindlist(lapply(sample(cl, length(cl), replace = TRUE), function(cc) dd[county == cc]))
    if (uniqueN(bd$cls) < nlevels(dd$cls)) next
    fit <- tryCatch(eval(bquote(multinom(.(f), data = bd, trace = FALSE, maxit = 1000))), error = function(e) NULL)
    if (!is.null(fit)) bs[[i]] <- as.data.table(as.table(coef(fit)))[, rep := i]
  }
  bs <- rbindlist(bs); setnames(bs, c("class", "term", "b", "rep"))
  ci <- bs[, .(boot_lo = exp(quantile(b, .025, na.rm = TRUE)), boot_hi = exp(quantile(b, .975, na.rm = TRUE))), by = .(class, term)]
  res <- merge(est, ci, by = c("class", "term"))
  res[term != "(Intercept)", .(class, term, n = nrow(dd), RRR = r2(exp(b)), lo = r2(exp(b - 1.96 * se)), hi = r2(exp(b + 1.96 * se)),
                               boot_lo = r2(boot_lo), boot_hi = r2(boot_hi))]
}
mods <- list()
for (lab in c("spline5", "linear5")) {
  bd <- td[!is.na(get(lab))][, cls := get(lab)]
  mods[[paste(lab, "A")]] <- cbind(model = lab, spec = "A", mn(bd[!is.na(rpl_themes) & !is.na(urban)], cls ~ svi10 + urban))
  mods[[paste(lab, "B")]] <- cbind(model = lab, spec = "B", mn(bd[!is.na(black10) & !is.na(pov10) & !is.na(inc10) & !is.na(urban)],
                                                                  cls ~ black10 + pov10 + inc10 + urban))
  mods[[paste(lab, "C")]] <- cbind(model = lab, spec = "C", mn(bd[!is.na(svi2010) & !is.na(urban)], cls ~ svi2010_10 + urban))
}
save_table(rbindlist(mods), "S10_multinomial")
say("multinomial models done")

## Table S11: join counts by class; Getis-Ord Gi* on the 2024 index
nb <- poly2nb(tr5070, queen = TRUE); lw <- nb2listw(nb, style = "B", zero.policy = TRUE)
jc <- rbindlist(lapply(c("spline5", "linear5"), function(lab) {
  v <- as.character(k5[[lab]])[match(tr5070$geoid, k5$geoid)]
  rbindlist(lapply(lev5, function(k) {
    ind <- as.integer(v == k); ind[is.na(ind)] <- 0L
    jt <- joincount.test(factor(ind, levels = c(0, 1)), lw, zero.policy = TRUE)
    data.table(model = lab, class = k, z = r2(as.numeric(jt[[2]]$statistic)), p = as.numeric(jt[[2]]$p.value))
  }))
}))
save_table(jc, "S11_join_counts")

g24 <- merge(tracts(5070)[, "geoid"], idx[data_year == 2024, .(geoid, index_da)], by = "geoid", all.x = TRUE)
g24 <- g24[!is.na(g24$index_da), ]
gz  <- as.numeric(localG(g24$index_da, nb2listw(include.self(poly2nb(g24, queen = TRUE)), style = "B", zero.policy = TRUE), zero.policy = TRUE))
report("gi_high_95", sum(gz >= 1.96 & gz < 2.576)); report("gi_high_99", sum(gz >= 2.576))
report("gi_low", sum(gz <= -1.96)); report("gi_not_significant", sum(abs(gz) < 1.96))
