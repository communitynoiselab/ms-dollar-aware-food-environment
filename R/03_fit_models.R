# Latent class mixed models of the dollar-aware index, one to eight classes, spline-link and linear specifications.
# Random starts of 30 iterations (spline link: 12 seeds x 2; linear: 15 seeds x 2), best start iterated to convergence. Several hours.
source("R/00_setup.R")

idx  <- fread(out("index_panel.csv"), colClasses = list(character = "geoid"))
keep <- fread(out("modelled_tracts.csv"), colClasses = "character")$geoid
full <- mk_dat(idx, keep)
saveRDS(full, out("models", "model_data.rds"))
cl <- start_cluster()

## spline link (models already saved are kept, so an interrupted run resumes)
dd <- full$dat
f_s <- out("models", "spline_k1to8.rds")
sel_s <- if (file.exists(f_s)) readRDS(f_s) else list(`1` = fit1(dd, LINK, retry = TRUE))
for (K in 2:8) {
  if (!is.null(sel_s[[as.character(K)]])) next
  sel_s[[as.character(K)]] <- fit_random(cl, dd, sel_s[["1"]], K, link = LINK, seeds = 8000 + 100 * K + 1:12, polish = 300)
  saveRDS(sel_s, f_s); say("spline,", K, "classes")
}

## linear (Gaussian)
f_l <- out("models", "linear_k1to8.rds")
if (file.exists(f_l)) sel_l <- readRDS(f_l) else {
  m1 <- NULL
  invisible(capture.output(m1 <- hlme(fx, subject = "id", ng = 1, data = dd)))
  sel_l <- list(`1` = m1)
}
for (K in 2:8) {
  if (!is.null(sel_l[[as.character(K)]])) next
  sel_l[[as.character(K)]] <- fit_random(cl, dd, sel_l[["1"]], K, link = NULL, seeds = 1000 * K + 1:15, polish = 500)
  saveRDS(sel_l, f_l); say("linear,", K, "classes")
}
stopCluster(cl)

## Table S7
s7 <- rbind(cbind(model = "spline", rbindlist(lapply(sel_s, model_fit))), cbind(model = "linear", rbindlist(lapply(sel_l, model_fit))))
s7[, bic_change_pct := round(100 * (BIC - shift(BIC)) / abs(shift(BIC)), 3), by = model]
save_table(s7[, .(model, K, npar, loglik, BIC, SABIC, bic_change_pct, entropy, min_APPA, min_OCC, smallest_n, smallest_pct)], "S7_model_selection")
