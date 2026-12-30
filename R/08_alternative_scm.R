source("R/00_setup.R"); library(readxl); library(parallel)
r <- readRDS(p_("data/processed/replication.rds")); D <- readRDS(p_("data/processed/exposure.rds"))$D; A <- readRDS(p_("data/processed/psi.rds"))$A
g <- r$g; dn <- r$donors; id <- function(x) D$id[D$country %in% x]; pos <- D$id[D$w_gdp > 0]
drops <- list("Original pool" = c(), "Drop Brazil" = id("Brazil"), "Drop Bolivia" = id("Bolivia"), "Drop Brazil, Bolivia" = id(c("Brazil","Bolivia")), "Drop principal sugar exporters (E1)" = D$id[D$E1 == 1],
  "Drop US quota holders (E3)" = D$id[D$E3 == 1], "Drop E1 and E3" = D$id[D$E1 == 1 | D$E3 == 1], "Drop similar exporters (E4)" = D$id[D$E4 == 1], "Drop high aid increment (E5h)" = D$id[D$E5h == 1], "Drop Caribbean basin (E6)" = D$id[D$E6 == 1], "Drop all positive-weight donors" = pos)
fin <- function(f, pl, label, scale, nd) { P <- f$path; pre <- P$year < 1959; v <- function(t) 100 * (P$y[P$year == t] / P$synth[P$year == t] - 1); wt <- f$w[f$w > 0]
  tibble(pool = label, scale = scale, n_donors = nd, rmspe = f$rmspe, rmspe_pct_of_pre_mean = 100 * f$rmspe / mean(P$y[pre]), max_weight = max(f$w), eff_donors = 1 / hhi(f$w), pct_1972 = v(1972), pct_1989 = v(1989), gap_1972 = P$gap[P$year == 1972], gap_1989 = P$gap[P$year == 1989], p_1972 = placebo_p(pl, f$treated, 1972), p_1989 = placebo_p(pl, f$treated, 1989), min_attainable_p = 1 / nd) }
one <- function(k) { ds <- setdiff(dn, drops[[k]]); s <- filter(g, id %in% c(8, ds)); f <- scm(s, "adj_mad23", r$gdp_preds("adj_mad23"), 8, ds); pl <- scm_placebo(s, "adj_mad23", r$gdp_preds("adj_mad23"), 8, ds)
  list(sum = fin(f, pl, k, "level", length(ds)), w = tibble(pool = k, unit = r$names_id[as.character(ds)], w = unname(f$w)) |> filter(w > 0), path = mutate(f$path, pool = k, scale = "level"),
    bal = tibble(pool = k, predictor = rownames(f$X), cuba = f$X[, 1], synthetic = as.vector(f$X[, -1, drop = FALSE] %*% f$w), scaled_diff = (cuba - synthetic) / apply(f$X, 1, sd))) }
# Pools outside Latin America: outcome lags only, in levels and indexed to 1958 = 100
lagp <- lapply(c(1957,1956,1953,1950,1947,1940,1935), function(y) list(var = "y", years = y))
west <- read_dta(p_(ORIG_rel(), "data/western_dp.dta")) |> zap_labels() |> filter(year >= 1928, year <= 1989) |> transmute(unit = as.character(country), year, y = adj_mad23, region = "West")
la <- g |> transmute(unit = r$names_id[as.character(id)], year, y = adj_mad23, region = "Latin America")
mpd <- read_excel(p_("data/external/mpd2023.xlsx"), sheet = "Full data") |> mutate(y = as.numeric(gdppc), year = as.integer(year)) |> filter(year >= 1928, year <= 1989)
need <- c(1935, 1940, 1947, 1950:1989); aux <- mpd |> filter(countrycode %in% A$countrycode[A$E == 0], !is.na(y)) |> group_by(countrycode) |> filter(all(need %in% year)) |> ungroup() |> transmute(unit = country, year, y, region = "Middle-income")
cat("Middle-income auxiliary donors:", paste(unique(aux$unit), collapse = ", "), "\n")
wx <- filter(west, unit != "Cuba"); cu <- filter(la, unit == "Cuba"); lx <- filter(la, unit != "Cuba")
ap <- list("Western (16)" = wx, "Middle-income non-Latin American" = aux, "Western and middle-income" = bind_rows(wx, filter(aux, !unit %in% wx$unit)), "Latin America, Western, middle-income" = bind_rows(lx, wx, filter(aux, !unit %in% wx$unit)), "Latin America without Brazil, Western, middle-income" = bind_rows(filter(lx, unit != "Brazil"), wx, filter(aux, !unit %in% wx$unit)))
jobs <- expand.grid(k = names(ap), sc = c("level","index 1958=100"), stringsAsFactors = FALSE)
two <- function(j) { k <- jobs$k[j]; sc <- jobs$sc[j]; s <- bind_rows(cu, ap[[k]]) |> select(-region); u <- unique(s$unit); s$id <- match(s$unit, u); s <- tidyr::complete(s, id, year = 1928:1989)
  if (sc != "level") s <- s |> group_by(id) |> mutate(y = 100 * y / y[year == 1958]) |> ungroup()
  ds <- 2:length(u); f <- scm(s, "y", lagp, 1, ds); pl <- scm_placebo(s, "y", lagp, 1, ds) |> filter(is.finite(ratio))
  list(sum = fin(f, pl, k, sc, length(ds)), w = tibble(pool = paste(k, sc, sep = " | "), unit = u[ds], w = unname(f$w)) |> filter(w > 0), path = mutate(f$path, pool = k, scale = sc)) }
R1 <- mclapply(names(drops), one, mc.cores = 4); R2 <- mclapply(seq_len(nrow(jobs)), two, mc.cores = 4)
S <- bind_rows(lapply(c(R1, R2), `[[`, "sum")); S <- mutate(S, rmspe_ratio = rmspe_pct_of_pre_mean / rmspe_pct_of_pre_mean[1], fit = case_when(rmspe_ratio <= 1.5 ~ "comparable", rmspe_ratio <= 2.5 ~ "worse", TRUE ~ "poor"))
save_tab(S, "T23_alternative_scm"); save_tab(bind_rows(lapply(c(R1, R2), `[[`, "w")), "T24_alternative_weights"); save_tab(bind_rows(lapply(c(R1, R2), `[[`, "path")), "T25_alternative_paths"); save_tab(bind_rows(lapply(R1, `[[`, "bal")), "T26_balance")
print(as.data.frame(select(S, pool, scale, n_donors, rmspe_pct_of_pre_mean, max_weight, eff_donors, pct_1972, pct_1989, p_1972, p_1989, fit)), digits = 3)
print(as.data.frame(bind_rows(lapply(c(R1, R2), `[[`, "w")) |> group_by(pool) |> summarise(w = paste(sprintf("%s %.2f", unit, w), collapse = "; "))), right = FALSE)
# Inclusive SCM (Di Stefano and Mellace): solve jointly for Cuba and the affected donors.
# gap_i = tau_i - sum_{j in S, j != i} w_ij tau_j. Requires that donors outside S are unexposed AND that each
# affected donor's whole post-1959 deviation from its own synthetic control is caused by the Cuban Revolution.
inc <- bind_rows(lapply(list(c("Brazil"), c("Brazil","Bolivia"), c("Brazil","Bolivia","Honduras")), function(S) { u <- c(8, id(S)); F <- lapply(u, function(k) scm(g, "adj_mad23", r$gdp_preds("adj_mad23"), k, setdiff(c(8, dn), k)))
  M <- diag(length(u)); for (i in seq_along(u)) for (j in seq_along(u)) if (i != j) M[i, j] <- -F[[i]]$w[as.character(u[j])]
  gaps <- sapply(F, function(f) f$path$gap); tau <- t(solve(M, t(gaps))); yr <- F[[1]]$path$year
  bind_rows(lapply(c(1972, 1989), function(t) { i <- yr == t; y <- F[[1]]$path$y[i]; tibble(affected = paste(S, collapse = ", "), year = t, tau_cuba = tau[i, 1], pct_cuba = 100 * tau[i, 1] / (y - tau[i, 1]), donor = unname(r$names_id[as.character(u[-1])]), delta = tau[i, -1], donor_rmspe = sapply(F[-1], `[[`, "rmspe"), det = det(M)) })) }))
save_tab(inc, "T31_inclusive_scm"); print(as.data.frame(inc), digits = 3)
