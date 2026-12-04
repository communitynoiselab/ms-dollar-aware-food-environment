# Statewide counts, data checks, classification review and the comparison of the two indices.
source("R/00_setup.R")

m    <- as.data.table(read_parquet(out("establishments.parquet")))
cats <- fread(out("categories.csv"), colClasses = list(character = "ABI"))
idx  <- fread(out("index_panel.csv"), colClasses = list(character = "geoid"))

## Table S4: statewide establishments by category
s4 <- dcast(cats[, .N, by = .(data_year, cat)], data_year ~ cat, value.var = "N", fill = 0)
setcolorder(s4, c("data_year", "grocery", "super", "conv", "dollar", "fast_food"))
s4[, total := grocery + super + conv + dollar + fast_food]
s4[, `:=`(pct_grocery = r1(100 * grocery / total), pct_dollar = r1(100 * dollar / total), dollar_to_grocery = r2(dollar / grocery))]
catv <- c("grocery", "super", "conv", "dollar", "fast_food", "total")
chg  <- s4[, lapply(.SD, function(x) r1(100 * (x[data_year == 2024] - x[data_year == 1997]) / x[data_year == 1997])), .SDcols = catv]
grow <- as.data.table(lapply(setNames(catv, catv), function(v) r2(100 * (exp(coef(lm(log(s4[[v]]) ~ s4$data_year))[2]) - 1))))
save_table(rbind(copy(s4)[, data_year := as.character(data_year)], cbind(data_year = c("Change 1997-2024, %", "Annual growth, %"), rbind(chg, grow)), fill = TRUE),
           "S4_statewide_counts")
report("crossover_year", s4[dollar > grocery, min(data_year)])

## Table S5: database coverage
tot <- m[, .(all_records = .N), by = data_year][order(data_year)]
tot <- merge(tot, s4[, .(data_year, grocery, conv, dollar, fast_food)], by = "data_year")
for (v in c("all_records", "grocery", "conv", "dollar", "fast_food")) tot[, paste0("chg_", v) := r1(100 * (get(v) / shift(get(v)) - 1))]
allabi <- unique(m[, .(ABI, data_year)])
gro    <- unique(cats[cat == "grocery", .(ABI, data_year)])
newg   <- rbindlist(lapply(1998:2024, function(y) {
  cur <- gro[data_year == y, ABI]
  data.table(data_year = y, pct_grocery_new = r1(100 * mean(!cur %in% allabi[data_year == y - 1, ABI])))
}))
tot <- merge(tot, newg, by = "data_year", all.x = TRUE)
tot[, grocery_per_10k := r1(1e4 * grocery / all_records)]
save_table(tot[, .(data_year, all_records, chg_all_records, chg_grocery, chg_conv, chg_dollar, chg_fast_food, pct_grocery_new, grocery_per_10k)],
           "S5_database_coverage")
report("grocery_rises_outside_2012", tot[data_year != 2012 & chg_grocery > 0, .N])
report("grocery_max_rise_outside_2012", tot[data_year != 2012, max(chg_grocery, na.rm = TRUE)])
report("grocery_new_median_other_years", median(newg[data_year != 2012, pct_grocery_new]))
report("grocery_new_min_other_years", min(newg[data_year != 2012, pct_grocery_new]))
report("grocery_new_max_other_years", max(newg[data_year != 2012, pct_grocery_new]))
new12 <- setdiff(gro[data_year == 2012, ABI], allabi[data_year == 2011, ABI])
report("grocery_new_2012_n", length(new12))
for (y in 2013:2016) report(paste0("grocery_new_2012_still_", y), r1(100 * mean(new12 %in% gro[data_year == y, ABI])))

## grocery records with three or fewer employees, by year
g <- m[is_grocery == TRUE][, emp := suppressWarnings(as.integer(trimws(Employee_Size_Location)))]
for (y in 2012:2016) report(paste0("pct_small_grocery_", y), r1(100 * mean(g[data_year == y & !is.na(emp), emp] <= 3)))

## Table S1: how dollar stores were identified
d <- m[is_dollar_chain == TRUE]
s1 <- data.table(signal = c("name and parent", "name only", "parent only", "all", "NAICS confirms"),
                 records = c(d[sig_name & sig_parent, .N], d[sig_name & !sig_parent, .N], d[!sig_name & sig_parent, .N],
                             nrow(d), d[sig_naics == TRUE, .N]))
s1[, pct := r1(100 * records / nrow(d))]
save_table(s1, "S1_dollar_signals")
report("naics_alone_additional_records", m[sig_naics & !is_dollar_chain & !is_dirt_cheap, .N])
report("multi_chain_records", d[n_chains > 1, .N])
report("multi_chain_pct", r1(100 * d[n_chains > 1, .N] / nrow(d)))
miss <- d[, .(pct = r1(100 * mean(!Primary_NAICS_Code %in% c("45521903", "45299013")))), by = data_year][order(data_year)]
save_table(miss, "naics_only_missed_by_year")
report("big_lots_ollies_pct", r1(100 - 100 * d[!grepl("BIG LOTS", toupper(Company)) & !grepl("OLLIE", toupper(Company)), .N] / nrow(d)))

## Table S2: Dollar General counts against Form 10-K store totals for Mississippi
## (Item 2, Properties, fiscal years 2017-2024; counts as of early March of the following year)
tenk <- data.table(data_year = 2017:2024, company = c(483, 512, 538, 563, 587, 621, 657, 668))
s2 <- merge(d[dollar_store_chain == "Dollar General", .(study = .N), by = data_year], tenk, by = "data_year")
s2[, `:=`(difference = study - company, difference_pct = r1(100 * (study - company) / company))]
save_table(s2, "S2_dollar_general_10k")
report("dg_mean_abs_diff_pct", r1(mean(abs(100 * (s2$study - s2$company) / s2$company))))

## supercentre records before and after removing department listings; category overlaps
report("supercentre_records_before", m[super_before_dedup == TRUE, .N])
report("supercentre_records_after", m[is_supercenter == TRUE, .N])
mc <- cats[, .N, by = .(ABI, data_year)]
report("index_category_establishment_years", nrow(mc))
report("establishment_years_in_two_categories", mc[N > 1, .N])

say("Tables S1, S2, S4, S5 done")
## Table S3: systematic misclassification, and the corrected index
m[, `:=`(naics = trimws(as.character(Primary_NAICS_Code)), sic = trimws(as.character(Primary_SIC_Code)),
         co = toupper(trimws(Company)), desc = toupper(paste(SIC6_Descriptions, NAICS8_Descriptions)))]
m[, conv_cat := (is_convenience == TRUE | grepl("^447", naics) | grepl("^4571", naics)) & !is_grocery & !is_supercenter & !is_dollar_chain]
m[, ev := conv_cat & (grepl("CHARGING", desc) | naics == "45712008" | sic == "554112")]
m[, nbhd := is_supercenter == TRUE & grepl("NEIGHBORHOOD MARKET", co)]
conv_pat <- "CONVENIENCE|JR FOOD MART|KEITH'?S SUPER ?STORE|QUI(C)?K STOP|QUICK SHOP|ONE STOP|1 STOP|MINI[- ]?MART|FOOD MART|PAK[- ]A|SERVICE STATION|SVC STATION|TRUCK STOP|EXXON|CHEVRON|SHELL|TEXACO|CITGO|CIRCLE K|DOUBLE QUICK|KANGAROO|MAPCO|MURPHY USA"
sub_pat  <- "CAFE|PHARMACY|OPTICAL|VISION|AUTO|TIRE|BAKERY|DELI\\b|PICK ?UP|DELIVERY|PHOTO|FUEL|GAS STATION|MONEY CENTER"
m[, conv_in_grocery := is_grocery == TRUE & grepl(conv_pat, co, perl = TRUE)]
m[, super_sub := is_supercenter == TRUE & grepl(sub_pat, co, perl = TRUE)]
s3 <- m[, .(conv = sum(conv_cat), ev = sum(ev), grocery = sum(is_grocery), conv_format = sum(conv_in_grocery),
            super = sum(is_supercenter), neighborhood = sum(nbhd), cafe = sum(super_sub)), by = data_year][order(data_year)]
s3[, data_year := as.character(data_year)]
s3 <- rbind(s3, s3[, lapply(.SD, sum), .SDcols = -"data_year"][, data_year := "Total"])
save_table(s3, "S3_misclassification")
tt <- s3[data_year == "Total"]
report("ev_pct_of_convenience", r1(100 * tt$ev / tt$conv))
report("conv_format_pct_of_grocery", r1(100 * tt$conv_format / tt$grocery))

fixes <- m[(ev | conv_in_grocery | super_sub) & !is.na(Latitude) & !is.na(Longitude),
           .(ABI, data_year, Latitude, Longitude, ev, conv_in_grocery, super_sub)]
fixes <- unique(fixes, by = c("ABI", "data_year"))
corrected <- function(tr) {
  f <- copy(fixes)[, geoid := in_tract(Longitude, Latitude, tr)]
  a <- f[!is.na(geoid), .(ev = sum(ev), conv_g = sum(conv_in_grocery), sub_s = sum(super_sub)), by = .(geoid, data_year)]
  ix <- merge(idx, a, by = c("geoid", "data_year"), all.x = TRUE)
  for (v in c("ev", "conv_g", "sub_s")) ix[is.na(get(v)), (v) := 0L]
  ix[, healthy_c := pmax(healthy - conv_g - sub_s, 0)]
  ix[, denom_c := pmax(denom_da - ev - sub_s, 0)]
  ix[, index_da_c := fifelse(denom_c > 0, 100 * healthy_c / denom_c, NA_real_)]
  ix
}
ix <- corrected(tracts())
b  <- ix[!is.na(index_da) & !is.na(index_da_c)]
report("corrected_pct_values_changed", round(100 * mean(abs(b$index_da_c - b$index_da) > 1e-9), 2))
report("corrected_mean_change", round(mean(b$index_da_c - b$index_da), 3))
report("corrected_spearman", round(cor(b$index_da, b$index_da_c, method = "spearman"), 4))
# panel for the stability analysis (tract boundaries projected to EPSG:5070 and back)
tr2 <- st_transform(st_make_valid(st_transform(tracts(), 5070)), 4269)
fwrite(corrected(tr2)[, .(geoid, data_year, index_da_c)], out("panel_corrected.csv"))

say("Table S3 and corrected index done")
## small grocery stores (three or fewer employees) counted as less healthy
sg <- unique(g[!is.na(emp) & emp <= 3 & !is.na(Latitude) & !is.na(Longitude), .(ABI, data_year, Latitude, Longitude)])
sg[, geoid := in_tract(Longitude, Latitude, tracts())]
sgc <- sg[!is.na(geoid), .(small = .N), by = .(geoid, data_year)]
ixs <- merge(idx, sgc, by = c("geoid", "data_year"), all.x = TRUE)
ixs[is.na(small), small := 0L]
ixs[small > grocery, small := grocery]
ixs[, index_da_sg := fifelse(denom_da > 0, 100 * (healthy - small) / denom_da, NA_real_)]
report("small_grocery_mean_drop", r2(mean(ixs$index_da - ixs$index_da_sg, na.rm = TRUE)))
fwrite(ixs[, .(geoid, data_year, index_da_sg)], out("panel_small_grocery.csv"))

## Table S6 and Section 3.2: standard versus dollar-aware index
idx[, status := fcase(denom_std > 0, "both", denom_std == 0 & dollar > 0, "dollar_only", default = "none")]
bs <- idx[status == "both"][, possible := dollar > 0 & healthy > 0]
s6 <- bs[, {
  ps <- frank(index_std, ties.method = "average") / .N; pd <- frank(index_da, ties.method = "average") / .N
  .(scored = .N, pct_with_dollar = r1(100 * mean(dollar > 0)), mean_gap = r2(mean(gap)), n_possible = sum(possible),
    mean_gap_possible = r2(mean(gap[possible])), median_gap_possible = r2(median(gap[possible])),
    pct_dollar_no_healthy = r1(100 * mean(healthy[dollar > 0] == 0)),
    spearman = r3(cor(index_std, index_da, method = "spearman")), pct_moved_10 = r1(100 * mean(abs(ps - pd) > 0.10)))
}, by = data_year][order(data_year)]
s6 <- merge(s6, idx[status == "dollar_only", .(dollar_only = .N), by = data_year], by = "data_year", all.x = TRUE)
s6[is.na(dollar_only), dollar_only := 0L]
setcolorder(s6, c("data_year", "scored", "pct_with_dollar", "mean_gap", "n_possible", "mean_gap_possible",
                  "median_gap_possible", "pct_dollar_no_healthy", "dollar_only", "spearman", "pct_moved_10"))
save_table(s6, "S6_index_comparison")
report("dollar_only_tract_years", idx[status == "dollar_only", .N])
report("dollar_only_tracts", uniqueN(idx[status == "dollar_only", geoid]))

q <- unique(idx[!is.na(rpl_themes), .(geoid, rpl_themes)])
q[, svi_q := cut(rpl_themes, quantile(rpl_themes, 0:4 / 4), include.lowest = TRUE, labels = paste0("Q", 1:4))]
bs <- merge(bs, q[, .(geoid, svi_q)], by = "geoid", all.x = TRUE)
bs[, dollar_bin := cut(dollar, c(-1, 0, 1, 2, Inf), labels = c("0", "1", "2", "3+"))]
gq <- rbind(bs[, .(period = "1997-2024", gap = r2(mean(gap[possible]))), by = svi_q],
            bs[data_year == 2024, .(period = "2024", gap = r2(mean(gap[possible]))), by = svi_q])
gd <- rbind(bs[, .(period = "1997-2024", gap = r2(mean(gap[possible]))), by = dollar_bin],
            bs[data_year == 2024, .(period = "2024", gap = r2(mean(gap[possible]))), by = dollar_bin])
save_table(gq, "gap_by_svi_quartile"); save_table(gd, "gap_by_dollar_count")
report("gap_possible_2024_Q1", r1(gq[period == "2024" & svi_q == "Q1", gap]))
report("gap_possible_2024_Q4", r1(gq[period == "2024" & svi_q == "Q4", gap]))
do <- merge(idx[status == "dollar_only"], q[, .(geoid, svi_q)], by = "geoid", all.x = TRUE)
report("dollar_only_tracts_Q1", uniqueN(do[svi_q == "Q1", geoid]))
report("dollar_only_tracts_Q4", uniqueN(do[svi_q == "Q4", geoid]))

## tracts and tract-years in the trajectory models (Sections 2.5 and 3.3)
cov  <- idx[, .(yrs = sum(denom_da > 0), max_out = max(denom_da)), by = geoid]
keep <- cov[yrs >= 15, geoid]
fwrite(data.table(geoid = sort(keep)), out("modelled_tracts.csv"))
report("tracts_modelled", length(keep))
report("tracts_not_modelled", nrow(cov) - length(keep))
report("not_modelled_never_retailer", cov[!geoid %in% keep & yrs == 0, .N])
report("not_modelled_median_years", median(cov[!geoid %in% keep, yrs]))
report("not_modelled_max_retailers", max(cov[!geoid %in% keep, max_out]))
report("modelled_all_28_years", cov[geoid %in% keep & yrs == 28, .N])
k  <- idx[geoid %in% keep]; pos <- k[denom_da > 0, denom_da]
report("retailers_median", median(pos)); report("retailers_q1", quantile(pos, .25, names = FALSE)); report("retailers_q3", quantile(pos, .75, names = FALSE))
report("pct_tract_years_1_or_2", r1(100 * mean(pos <= 2)))
report("pct_tract_years_none", r1(100 * mean(k$denom_da == 0)))
report("pct_modelled_tract_years_zero", r1(100 * mean(k[denom_da > 0, index_da] == 0)))

v <- k[, .(geoid, data_year, index_da, denom_da)]; setorder(v, geoid, data_year)
v[, `:=`(prev = shift(index_da), prev_year = shift(data_year), prev_n = shift(denom_da)), by = geoid]
v <- v[!is.na(index_da) & !is.na(prev) & data_year - prev_year == 1]
v[, bin := cut(prev_n, c(0, 1, 2, 3, 5, 10, Inf), labels = c("1", "2", "3", "4-5", "6-10", ">10"))]
vol <- v[, .(pct_change_50 = r1(100 * mean(abs(index_da - prev) >= 50))), by = bin][order(bin)]
save_table(vol, "volatility_by_retailers")
say("Table S6 and sample description done")
