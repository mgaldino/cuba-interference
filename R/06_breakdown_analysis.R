source("R/00_setup.R"); source("R/bounds_functions.R")
r <- readRDS(p_("data/processed/replication.rds")); b <- readRDS(p_("data/processed/bounds.rds")); D <- readRDS(p_("data/processed/exposure.rds"))$D
Y <- b$Y; w <- b$w; nm <- D$country; Y57 <- Y["1957", ]
sets <- list("Brazil" = nm == "Brazil", "Bolivia" = nm == "Bolivia", "Brazil and Bolivia" = nm %in% c("Brazil","Bolivia"),
  "Sugar exporters (any 1961-63 exports)" = D$sugar_exp_1961_63_musd > 0.5 & !is.na(D$sugar_exp_1961_63_musd), "Plausibly exposed (E7)" = D$E7 == 1, "All positive-weight donors" = w > 0)
out <- bind_rows(lapply(names(sets), function(S) { e <- sets[[S]] & w > 0; bind_rows(lapply(c(1972, 1989), function(t) { y <- Y[as.character(t), ]; G <- b$sy[[as.character(t)]] - b$cu[[as.character(t)]]; M <- sum(w[e] * y[e])
  bind_rows(lapply(c(.1, .25, .5, .75, 1), function(ph) { C <- ph * G; q <- C / M; feas <- q < 1; s <- if (feas) q / (1 - q) else NA
    n <- t - 1959; ex <- y[e] * q; umin <- C / sum(w[e])                    # equal-dollar spillover = minimum maximum individual delta
    g_obs <- (sum(w[e] * y[e]) / sum(w[e] * Y57[e]))^(1 / (t - 1957)) - 1; g_cf <- if (feas) (sum(w[e] * y[e]) * (1 - q) / sum(w[e] * Y57[e]))^(1 / (t - 1957)) - 1 else NA
    tibble(set = S, year = t, share_explained = ph, contamination = C, feasible = feas, exposed_weight = sum(w[e]),
      s_pct_of_unexposed = 100 * s, pct_of_observed = 100 * q, delta_weighted_mean = if (feas) sum(w[e] * ex) / sum(w[e]) else NA, min_max_delta_usd = if (all(umin <= y[e])) umin else NA,
      min_mean_delta_usd = min_psi_for(w[e], y[e], C), extra_annual_growth_pp = if (feas) 100 * ((1 + s)^(1 / n) - 1) else NA, growth_observed_57_t = 100 * g_obs, growth_unexposed_57_t = 100 * g_cf,
      adjusted_shortfall_pct = 100 * (b$cu[[as.character(t)]] / (b$sy[[as.character(t)]] - C) - 1)) })) })) }))
save_tab(out, "T16_breakdown"); print(as.data.frame(out |> select(set, year, share_explained, feasible, s_pct_of_unexposed, pct_of_observed, min_max_delta_usd, extra_annual_growth_pp, growth_observed_57_t, growth_unexposed_57_t, adjusted_shortfall_pct)), digits = 3)
# identity check: observed = unexposed + delta
chk <- out |> filter(feasible); stopifnot(max(abs((chk$s_pct_of_unexposed/100)/(1+chk$s_pct_of_unexposed/100) - chk$pct_of_observed/100)) < 1e-10)
fr <- bind_rows(lapply(c(1972, 1989), function(t) tidyr::crossing(year = t, s_brazil = seq(-.3, 1.5, .02), s_other = seq(-.3, 1.5, .02)) |> rowwise() |> mutate(C = { y <- Y[as.character(year), ]; i <- nm == "Brazil"; sum((w * y)[i]) * s_brazil / (1 + s_brazil) + sum((w * y)[!i]) * s_other / (1 + s_other) }, share = C / (b$sy[[as.character(year)]] - b$cu[[as.character(year)]])) |> ungroup()))
save_tab(fr, "T17_frontier_grid"); curve <- bind_rows(lapply(names(sets), function(S) bind_rows(lapply(c(1972, 1989), function(t) { e <- sets[[S]]; y <- Y[as.character(t), ]; G <- b$sy[[as.character(t)]] - b$cu[[as.character(t)]]; s <- seq(0, 1.5, .01); C <- sum((w * y)[e]) * s / (1 + s); tibble(set = S, year = t, s = s, share = C / G, adj = 100 * (b$cu[[as.character(t)]] / (b$sy[[as.character(t)]] - C) - 1)) }))))
save_tab(curve, "T18_frontier_curves")
