# Packages, paths and helpers shared by all scripts. Run from the repository root.

suppressMessages({
  library(data.table); library(arrow); library(sf); library(lcmm)
  library(nnet); library(spdep); library(parallel)
})
sf_use_s2(FALSE)
options(scipen = 6)

raw_dir <- "data/raw"       # Data Axle annual files (one CSV per year, year in the file name)
pub_dir <- "data/public"    # public inputs, see README
out_dir <- "output"
for (d in file.path(out_dir, c("tables", "models"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)

pub <- function(...) file.path(pub_dir, ...)
out <- function(...) file.path(out_dir, ...)

# every number reported in the text is written to output/numbers.csv
report <- function(name, value) {
  f <- out("numbers.csv")
  fwrite(data.table(name = name, value = value), f, append = file.exists(f))
}
save_table <- function(x, name) fwrite(x, out("tables", paste0(name, ".csv")))
say <- function(...) cat(format(Sys.time(), "  %H:%M:%S"), ..., "\n")

r1 <- function(x) round(x, 1); r2 <- function(x) round(x, 2); r3 <- function(x) round(x, 3)

tracts <- function(crs = 4269) {
  tr <- st_read(pub("tl_2022_28_tract", "tl_2022_28_tract.shp"), quiet = TRUE)
  tr$geoid <- as.character(tr$GEOID)
  st_transform(tr, crs)
}
# first tract containing each point (NA if none)
in_tract <- function(lon, lat, tr) {
  w <- st_within(st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4269), tr)
  tr$geoid[vapply(w, function(z) if (length(z)) z[1] else NA_integer_, integer(1))]
}

ari <- function(a, b) {
  tab <- table(a, b); n <- sum(tab); sc <- function(x) sum(choose(x, 2))
  i <- sum(choose(tab, 2)); e <- sc(rowSums(tab)) * sc(colSums(tab)) / choose(n, 2)
  m <- 0.5 * (sc(rowSums(tab)) + sc(colSums(tab))); (i - e) / (m - e)
}

# latent class models
fx   <- y ~ t + I(t^2) + I(t^3)
mx   <- ~ t + I(t^2) + I(t^3)
LINK <- "5-equi-splines"
yrs  <- 1997:2024
nd   <- data.frame(t = (yrs - 1997) / 10)

lev5 <- c("Stable adequate", "Steady decline", "Collapse", "Persistently constrained", "Chronically low")
lev6 <- c("Stable adequate", "Steady decline", "Early collapse", "Late collapse", "Persistently constrained", "Chronically low")

# modelling data: tract-years with at least min_out food retailers
mk_dat <- function(panel, geoids, min_out = 1, var = "index_da") {
  d <- panel[geoid %in% geoids & denom_da >= min_out & !is.na(get(var)), .(geoid, data_year, y = get(var))]
  d[, t := (data_year - 1997) / 10]
  g <- data.table(geoid = sort(unique(d$geoid)))[, id := .I]
  d <- merge(d, g, by = "geoid"); setorder(d, id, t)
  list(dat = as.data.frame(d), gid = g)
}
# the same tracts and ids, with another version of the index
mk_panel <- function(panel, var, gid) {
  d <- panel[geoid %in% gid$geoid & !is.na(get(var)), .(geoid, data_year, y = get(var))]
  d[, t := (data_year - 1997) / 10]
  d <- merge(d, gid, by = "geoid"); setorder(d, id, t); as.data.frame(d)
}

fit1 <- function(dd, link = NULL, retry = FALSE) {
  m <- NULL
  invisible(capture.output(m <- tryCatch(
    if (is.null(link)) eval(bquote(hlme(.(fx), subject = "id", ng = 1, data = dd, maxiter = 500)))
    else eval(bquote(lcmm(.(fx), subject = "id", ng = 1, data = dd, link = .(link), maxiter = 500))),
    error = function(e) NULL)))
  tries <- 0
  while (retry && !is.null(m) && m$conv != 1 && tries < 3) {
    tries <- tries + 1; m2 <- NULL
    invisible(capture.output(m2 <- tryCatch(eval(bquote(lcmm(.(fx), subject = "id", ng = 1, data = dd, link = .(link),
                                                             B = .(m$best), maxiter = 1000))), error = function(e) NULL)))
    if (is.null(m2)) break
    m <- m2
  }
  m
}

# K classes from njobs x rep random starts (one seed per job), best start iterated to convergence
start_cluster <- function() {
  nw <- max(1L, min(12L, detectCores() - 2L))
  cl <- makeCluster(nw)
  clusterEvalQ(cl, suppressMessages(library(lcmm)))
  clusterExport(cl, c("fx", "mx"))
  cl
}
job <- function(seed, K, link, rep, maxiter) {
  set.seed(seed); g <- NULL
  invisible(utils::capture.output(g <- if (is.null(link))
    eval(bquote(gridsearch(hlme(.(fx), mixture = .(mx), subject = "id", ng = .(K), data = dd),
                           rep = .(rep), maxiter = .(maxiter), minit = mini)))
  else
    eval(bquote(gridsearch(lcmm(.(fx), mixture = .(mx), subject = "id", ng = .(K), data = dd, link = .(link)),
                           rep = .(rep), maxiter = .(maxiter), minit = mini)))))
  g
}
fit_random <- function(cl, dd, mini, K, link = NULL, seeds, rep = 2, maxiter = 30, polish = 300) {
  clusterExport(cl, c("dd", "mini"), envir = environment())
  jobs <- parLapply(cl, seeds, job, K = K, link = link, rep = rep, maxiter = maxiter)
  jobs <- Filter(function(z) inherits(z, c("hlme", "lcmm")) && !is.na(z$loglik), jobs)
  best <- jobs[[which.max(sapply(jobs, function(z) z$loglik))]]
  pol <- NULL
  invisible(capture.output(pol <- tryCatch(
    if (is.null(link)) eval(bquote(hlme(.(fx), mixture = .(mx), subject = "id", ng = .(K), data = dd, B = .(best$best), maxiter = .(polish))))
    else eval(bquote(lcmm(.(fx), mixture = .(mx), subject = "id", ng = .(K), data = dd, link = .(link), B = .(best$best), maxiter = .(polish)))),
    error = function(e) best)))
  if (is.null(pol$loglik) || is.na(pol$loglik) || pol$loglik < best$loglik) best else pol
}

# fit statistics of one model (Table S7)
model_fit <- function(m) {
  K <- m$ng; n <- m$ns; p <- length(m$best)
  pp <- as.data.table(m$pprob); nk <- as.numeric(table(factor(pp$class, levels = 1:K))); prop <- nk / n
  if (K == 1) { appa <- 1; occ <- NA_real_; ent <- NA_real_ } else {
    P <- as.matrix(pp[, paste0("prob", 1:K), with = FALSE])
    appa <- sapply(1:K, function(k) if (any(pp$class == k)) mean(P[pp$class == k, k]) else NA_real_)
    occ  <- (appa / (1 - appa)) / (prop / (1 - prop))
    ent  <- 1 - sum(-P * log(pmax(P, 1e-300))) / (n * log(K))
  }
  data.table(K = K, npar = p, loglik = m$loglik, BIC = m$BIC, SABIC = -2 * m$loglik + p * log((n + 2) / 24),
             entropy = ent, min_APPA = min(appa, na.rm = TRUE), min_OCC = suppressWarnings(min(occ, na.rm = TRUE)),
             smallest_n = min(nk), smallest_pct = 100 * min(prop))
}

# predicted class trajectories (with 95% intervals when available)
pred_traj <- function(m) {
  pr <- tryCatch(predictY(m, newdata = nd, var.time = "t", draws = TRUE), error = function(e) NULL)
  if (is.null(pr)) pr <- predictY(m, newdata = nd, var.time = "t")
  P <- as.data.table(pr$pred); cn <- names(P)
  rbindlist(lapply(1:m$ng, function(k) {
    mid <- grep(sprintf("^Ypred(_50)?_class%d$", k), cn, value = TRUE)[1]
    lo  <- grep(sprintf("^Ypred_2\\.5_class%d$", k), cn, value = TRUE)[1]
    hi  <- grep(sprintf("^Ypred_97\\.5_class%d$", k), cn, value = TRUE)[1]
    data.table(cl = k, data_year = yrs, pred = P[[mid]],
               pred_lo = if (!is.na(lo)) P[[lo]] else NA_real_, pred_hi = if (!is.na(hi)) P[[hi]] else NA_real_)
  }))
}

# name classes by the shape of their predicted trajectories
name_classes <- function(m) {
  pt <- pred_traj_nodraw(m)
  s <- pt[, .(p97 = pred[data_year == 1997], p24 = pred[data_year == 2024],
              below20 = suppressWarnings(as.numeric(min(data_year[pred < 20])))), by = cl]
  setorder(s, p97)
  lab <- character(nrow(s))
  lab[1] <- "Chronically low"; lab[2] <- "Persistently constrained"
  hi <- s[3:nrow(s)][order(p24)]
  if (nrow(hi) == 3) {
    hl <- c("Collapse", "Steady decline", "Stable adequate")
  } else {
    hl <- c(if (hi$below20[1] < hi$below20[2]) c("Early collapse", "Late collapse") else c("Late collapse", "Early collapse"),
            "Steady decline", "Stable adequate")
  }
  lab[3:nrow(s)] <- hl[match(s$cl[3:nrow(s)], hi$cl)]
  data.table(cl = s$cl, label = lab)
}
pred_traj_nodraw <- function(m) {
  P <- as.data.table(predictY(m, newdata = nd, var.time = "t")$pred)
  rbindlist(lapply(1:m$ng, function(k) data.table(cl = k, data_year = yrs, pred = P[[grep(sprintf("^Ypred(_50)?_class%d$", k), names(P))[1]]])))
}
classes <- function(m, gid, levs) {
  a <- merge(gid, as.data.table(m$pprob)[, .(id, cl = class)], by = "id")
  a <- merge(a, name_classes(m), by = "cl")
  a[, label := factor(label, levels = levs)]
  a[order(geoid), .(geoid, cl, label)]
}

# agreement of a refitted solution with a reference labelling (classes matched by majority overlap)
compare <- function(m, gid, ref) {
  a <- merge(merge(gid, as.data.table(m$pprob)[, .(id, cl = class)], by = "id"), ref, by = "geoid")
  xw <- a[, .N, by = .(cl, ref)][order(cl, -N)][, .SD[1], by = cl]
  a <- merge(a, xw[, .(cl, mapped = ref)], by = "cl")
  kept <- a[, .(kept = sum(as.character(mapped) == as.character(ref)), n = .N), by = ref][order(ref)]
  list(ARI = ari(a$cl, a$ref), pct_same = 100 * mean(as.character(a$mapped) == as.character(a$ref)),
       one_to_one = !anyDuplicated(xw$ref), kept = kept)
}
