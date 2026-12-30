source("R/00_setup.R"); source("R/bounds_functions.R")
r <- readRDS(p_("data/processed/replication.rds")); x <- readRDS(p_("data/processed/exposure.rds")); ps <- readRDS(p_("data/processed/psi.rds")); D <- x$D
f <- r$fits$adj_mad23; Y <- f$Y[, as.character(D$id)]; w <- D$w_gdp; yrs <- 1959:1989; Y57 <- Y["1957", ]; Y35 <- Y["1935", ]
own <- (Y57 / Y35)^(1/22) - 1
# Capacity d_jt = Y_jt - floor_jt: how low could a donor's unexposed GDP per capita have been?
floors <- list(
  "A. GDP cannot be negative" = function(t) rep(0, length(w)),
  "B. No growth after 1957" = function(t) Y57,
  "C. At least 1% annual growth" = function(t) Y57 * 1.01^(t - 1957),
  "D. Own 1935-57 growth rate" = function(t) Y57 * (1 + own)^(t - 1957))
cap <- function(fl, t) pmax(Y[as.character(t), ] - floors[[fl]](t), 0)
P <- f$path; sy <- setNames(P$synth, P$year); cu <- setNames(P$y, P$year)
adj <- function(C, t) 100 * (cu[[as.character(t)]] / (sy[[as.character(t)]] - C) - 1)
L1 <- bind_rows(lapply(names(floors), function(fl) bind_rows(lapply(c("E1","E4","E5","E5h","E6","E7"), function(k) bind_rows(lapply(yrs, function(t) {
  e <- D[[k]] == 1; C <- bounds_L1(w[e], cap(fl, t)[e])[["upper"]]; G <- sy[[as.character(t)]] - cu[[as.character(t)]]
  tibble(floor = fl, mapping = k, year = t, C_max = C, gap = G, share_explained_max = C / G, naive_pct = adj(0, t), adjusted_pct_at_max = if (C < sy[[as.character(t)]]) adj(C, t) else NA) }))))))
save_tab(L1, "T11_L1_bounds"); print(as.data.frame(filter(L1, year %in% c(1972, 1989), mapping %in% c("E1","E5","E6"))), digits = 3)
# L2: bounds over a grid of the average spillover psi (as % of exposed donors' mean GDP pc)
L2 <- bind_rows(lapply(names(floors)[2:4], function(fl) bind_rows(lapply(c("E4","E5","E5h","E7"), function(k) bind_rows(lapply(c(1972, 1989), function(t) {
  e <- D[[k]] == 1; d <- cap(fl, t)[e]; mY <- mean(Y[as.character(t), ][e]); G <- sy[[as.character(t)]] - cu[[as.character(t)]]
  bind_rows(lapply(seq(0, .5, .01), function(s) { b <- bounds_L2(w[e], d, s * mY); lp <- if (b$feasible) bounds_LP(w[e], d, s * mY) else list(lower = NA, upper = NA)
    tibble(floor = fl, mapping = k, year = t, psi_share = s, psi = s * mY, feasible = b$feasible, lower = b$lower, upper = b$upper, lp_lower = lp$lower, lp_upper = lp$upper, share_lo = lower / G, share_hi = upper / G) })) }))))))
stopifnot(max(abs(L2$lower - L2$lp_lower), abs(L2$upper - L2$lp_upper), na.rm = TRUE) < 1e-4)
save_tab(L2, "T12_L2_bounds_grid"); cat("LP check on", sum(L2$feasible), "feasible programs: max abs diff", max(abs(L2$upper - L2$lp_upper), na.rm = TRUE), "\n")
print(as.data.frame(filter(L2, mapping == "E5", psi_share %in% c(.05, .1, .2, .3)) |> select(floor, year, psi_share, feasible, lower, upper, share_lo, share_hi)), digits = 3)
# DR estimates plugged in, conditional on the auxiliary-pool assumptions
dr <- bind_rows(lapply(seq_len(nrow(ps$aux)), function(i) { a <- ps$aux[i, ]; t <- a$year; G <- sy[[as.character(t)]] - cu[[as.character(t)]]
  d <- Y[as.character(t), ]; b <- bounds_L2(w, unname(d), a$psi_usd); s <- bounds_L2_signed(w, rep(max(d), 15), unname(d), a$psi_usd)
  tibble(covariates = a$covariates, pool = a$unexposed_pool, year = t, psi = a$psi_usd, se = a$se_usd, A6_feasible = b$feasible, lower = b$lower, upper = b$upper) }))
save_tab(dr, "T13_bounds_at_DR_psi"); print(as.data.frame(dr), digits = 3)
saveRDS(list(floors = names(floors), L1 = L1, L2 = L2, Y = Y, w = w, sy = sy, cu = cu, own = own), p_("data/processed/bounds.rds"))
# Full pipeline (DR psi -> sharp L2 set -> Imbens-Manski) inside the original pool. ILLUSTRATIVE:
# 15 donors, one treated unit; the influence-function SE has no reliable small-sample justification here.
slope <- function(w, d, psi, side) { o <- if (side == "U") order(-w) else order(w); k <- which(cumsum(d[o]) >= length(w) * psi - 1e-9)[1]; length(w) * w[o][k] }
full <- bind_rows(lapply(which(ps$orig$n0 >= 5), function(i) { a <- ps$orig[i, ]; t <- as.character(a$year); e <- D[[a$mapping]] == 1
  bind_rows(lapply(names(floors)[1:3], function(fl) { d <- cap(fl, a$year)[e]; we <- w[e]; b <- bounds_L2(we, d, a$psi_dr); G <- sy[[t]] - cu[[t]]
    if (!b$feasible) return(tibble(mapping = a$mapping, year = a$year, floor = fl, psi = a$psi_dr, se = a$se_if, perm_p = a$perm_p, A6_feasible = FALSE))
    sl <- slope(we, d, a$psi_dr, "L") * a$se_if; su <- slope(we, d, a$psi_dr, "U") * a$se_if; ci <- pmin(pmax(im_ci(b$lower, b$upper, sl, su), 0), bounds_L1(we, d)[["upper"]])  # clipped to the L1 set
    tibble(mapping = a$mapping, year = a$year, floor = fl, psi = a$psi_dr, se = a$se_if, perm_p = a$perm_p, A6_feasible = TRUE, C_lower = b$lower, C_upper = b$upper, im_lo = ci[1], im_hi = ci[2],
      adj_pct_lower = adj(b$lower, a$year), adj_pct_upper = adj(b$upper, a$year), share_lo = b$lower / G, share_hi = b$upper / G) })) }))
save_tab(full, "T14_full_method_original_pool"); print(as.data.frame(full), digits = 3)
# Period averages: average capacities and average gap over the window
pa <- bind_rows(lapply(names(floors), function(fl) bind_rows(lapply(list(1959:1972, 1959:1989, 1973:1989), function(v) { C <- sapply(v, function(t) sum(w * cap(fl, t))); G <- sy[as.character(v)] - cu[as.character(v)]
  tibble(floor = fl, window = paste(range(v), collapse = "-"), mean_C_max = mean(C), mean_gap = mean(G), share_max = mean(C) / mean(G)) }))))
save_tab(pa, "T15_period_average_L1"); print(as.data.frame(pa), digits = 3)
# Sensitivity to the exposure radius (Section 5 of the paper), with distance to Havana as the metric
rad <- bind_rows(lapply(sort(D$dist_havana_km), function(rr) bind_rows(lapply(c(1972, 1989), function(t) { e <- D$dist_havana_km <= rr; E <- as.integer(e); y <- Y[as.character(t), ] - Y57; G <- sy[[as.character(t)]] - cu[[as.character(t)]]
  psi <- if (sum(e) >= 2 && sum(!e) >= 4) psi_dr(unname(y), E, cbind(log(Y57)))$psi else NA; d <- cap(names(floors)[2], t)[e]
  L <- if (!is.na(psi)) bounds_L2(w[e], d, psi) else list(feasible = NA, lower = NA, upper = NA)
  tibble(radius_km = round(rr), farthest_included = D$country[D$dist_havana_km == rr], year = t, n_exposed = sum(e), exposed_weight = sum(w[e]), L1_max_share = sum(w[e] * d) / G, psi_dr = psi, A6_feasible = L$feasible, L2_lo_share = L$lower / G, L2_hi_share = L$upper / G) }))))
save_tab(rad, "T32_exposure_radius"); print(as.data.frame(filter(rad, year == 1972)), digits = 3)
