# Stability of the five-class solution (Table 2, Table S9) and of the exploratory six-class solution.
source("R/00_setup.R")

idx  <- fread(out("index_panel.csv"), colClasses = list(character = "geoid"))
full <- readRDS(out("models", "model_data.rds")); keep <- full$gid$geoid
k5   <- fread(out("class_assignments.csv"), colClasses = list(character = "geoid"))
M5   <- list(spline = readRDS(out("models", "spline_k1to8.rds"))[["5"]], linear = readRDS(out("models", "linear_k1to8.rds"))[["5"]])
LK   <- list(spline = LINK, linear = NULL)
REF  <- list(spline = k5[, .(geoid, ref = factor(spline5, levels = lev5))], linear = k5[, .(geoid, ref = factor(linear5, levels = lev5))])

refit_from <- function(dd, m5, link) {
  m <- NULL
  invisible(capture.output(m <- tryCatch(
    if (is.null(link)) eval(bquote(hlme(.(fx), mixture = .(mx), subject = "id", ng = 5, data = dd, B = .(m5$best), maxiter = 500)))
    else eval(bquote(lcmm(.(fx), mixture = .(mx), subject = "id", ng = 5, data = dd, link = .(link), B = .(m5$best), maxiter = 300))),
    error = function(e) NULL)))
  m
}
res <- list(); kept <- list()
record <- function(check, model, m, gid, ref) {
  cmp <- compare(m, gid, ref)
  res[[paste(check, model)]] <<- data.table(check, model, tracts = nrow(gid), converged = m$conv,
                                           ARI = round(cmp$ARI, 4), pct_same = r1(cmp$pct_same))
  kept[[paste(check, model)]] <<- cmp$kept[, `:=`(check = check, model = model, pct = r1(100 * kept / n))]
  say(check, model)
}

cl <- start_cluster()
for (nm in names(M5)) {
  m1 <- fit1(full$dat, LK[[nm]])
  record("independent refit", nm, fit_random(cl, full$dat, m1, 5, LK[[nm]], seeds = (if (nm == "spline") 17100 else 17200) + 1:12),
         full$gid, REF[[nm]])
}
for (nm in names(M5)) {
  record("excluding 2020-2021", nm, refit_from(mk_panel(idx[!data_year %in% c(2020, 2021)], "index_da", full$gid), M5[[nm]], LK[[nm]]),
         full$gid, REF[[nm]])
}
tm   <- idx[geoid %in% keep, .(avg = mean(denom_da), yrs3 = sum(denom_da >= 3)), by = geoid]
low1 <- mk_dat(idx, tm[avg >= 3, geoid])
low2 <- mk_dat(idx, tm[yrs3 >= 15, geoid], min_out = 3)
for (sc in list(list(name = "tracts averaging < 3 excluded", d = low1, seed = 17300),
                list(name = "tract-years with < 3 missing", d = low2, seed = 17500))) {
  for (nm in names(M5)) {
    m1 <- fit1(sc$d$dat, LK[[nm]])
    record(sc$name, nm, fit_random(cl, sc$d$dat, m1, 5, LK[[nm]], seeds = sc$seed + (if (nm == "linear") 100 else 0) + 1:12),
           sc$d$gid, REF[[nm]])
  }
}
sgp <- fread(out("panel_small_grocery.csv"), colClasses = list(character = "geoid"))
cor_p <- fread(out("panel_corrected.csv"), colClasses = list(character = "geoid"))
for (nm in names(M5)) record("small groceries as less healthy", nm, refit_from(mk_panel(sgp, "index_da_sg", full$gid), M5[[nm]], LK[[nm]]),
                             full$gid, REF[[nm]])
for (nm in names(M5)) record("misclassifications corrected", nm, refit_from(mk_panel(cor_p, "index_da_c", full$gid), M5[[nm]], LK[[nm]]),
                             full$gid, REF[[nm]])

## six-class solution, low-count samples
ref6 <- k5[, .(geoid, ref = factor(spline6, levels = lev6))]
for (sc in list(list(name = "six-class, tracts averaging < 3 excluded", d = low1, seed = 9100),
                list(name = "six-class, tract-years with < 3 missing", d = low2, seed = 9200))) {
  m1 <- fit1(sc$d$dat, LINK, retry = TRUE)
  record(sc$name, "spline", fit_random(cl, sc$d$dat, m1, 6, LINK, seeds = sc$seed + 1:12), sc$d$gid, ref6)
}
stopCluster(cl)

save_table(rbindlist(res), "T2_stability")
save_table(rbindlist(kept), "S9_retention_by_class")
