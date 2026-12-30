source("R/00_setup.R")
r <- readRDS(p_("data/processed/replication.rds")); x <- readRDS(p_("data/processed/exposure.rds")); f <- r$fits; key <- r$names_id
el <- .018; nyr <- 12; at <- function(fit, t, v = "y") fit$path[[v]][fit$path$year == t]
y0 <- at(f$adj_transf23, 1972); ysyn <- at(f$adj_transf23, 1972, "synth"); A <- ysyn - y0
emb <- function(dl, e = el) y0 * ((1 + e * dl)^nyr - 1)           # dl = trade/GDP change as a fraction of GDP
gdp58 <- 3105 # million 1957 USD, denominator reported by Rodriguez (2026)
gapT <- at(f$trade, 1972, "synth") - at(f$trade, 1972)
inv <- function(C) ((C / y0 + 1)^(1 / nyr) - 1) / el
pub <- tribble(~scenario, ~published_loss, "C1 world trade", 80.42, "C2 1957 US trade", 169.77, "C3 C2 plus synthetic US exports", 207.62) |> mutate(implied_dl = inv(published_loss), implied_musd = implied_dl * gdp58, share_pct = 100 * published_loss / 2603.67)
rec <- tibble(quantity = c("Cuban GDPpc 1972 net of aid", "Total effect A (package)", "World-trade gap 1972 (package), million 1957 USD", "World-trade gap implied by published C1", "C1 recomputed from the package gap"), value = c(y0, A, gapT, pub$implied_musd[1], emb(gapT / gdp58)))
save_tab(pub, "T27_embargo_published"); save_tab(rec, "T27b_embargo_recomputed"); print(as.data.frame(pub), digits = 5); print(as.data.frame(rec), digits = 6)
# Donor contamination of trade counterfactuals: exposed donors' trade is (1+sT) times its unexposed level
wT <- f$trade$w; TT <- f$trade$Y["1972", -1]; wU <- f$us_trade$w; TU <- f$us_trade$Y["1972", -1]; wY <- f$adj_transf23$w; YY <- f$adj_transf23$Y["1972", -1]
cont <- function(w, y, s) sum(w * y * s / (1 + s), na.rm = TRUE)
grid <- tidyr::crossing(s_trade = seq(0, 1, .05), s_gdp = seq(0, 1, .05)) |> rowwise() |> mutate(gapT_adj = gapT - cont(wT, TT, s_trade), ustrade_synth_adj = sum(wU * TU) - cont(wU, TU, s_trade), C1 = emb(max(gapT_adj, 0) / gdp58), C2 = emb(pub$implied_dl[2]),
  A_adj = A - cont(wY, YY, s_gdp), share_C1 = 100 * C1 / A_adj, share_C2 = 100 * C2 / A_adj, s_gdp_implied_by_trade = NA_real_) |> ungroup() |> mutate(share_C1 = ifelse(A_adj > 0, share_C1, NA), share_C2 = ifelse(A_adj > 0, share_C2, NA))
# Coherence: the authors' own elasticity maps a donor trade gain into a donor GDP gain
wdi60 <- x$wdi |> filter(year == 1960); lam <- sapply(names(TT), function(i) { g <- wdi60$gdp_musd[wdi60$iso == x$iso[[key[[i]]]]]; if (length(g)) TT[[i]] / g else NA })
sg <- function(s) (1 + el * lam * s / (1 + s))^nyr - 1; coh <- bind_rows(lapply(c(.1, .25, .5, 1), function(s) tibble(s_trade = s, country = key[names(TT)], implied_s_gdp_pct = 100 * sg(s))))
save_tab(coh, "T28_trade_gdp_coherence"); print(as.data.frame(filter(coh, country %in% c("Brazil","Argentina","Honduras","Chile")) |> pivot_wider(names_from = s_trade, values_from = implied_s_gdp_pct)), digits = 3)
save_tab(select(grid, -s_gdp_implied_by_trade), "T29_embargo_joint_grid")
pt <- grid |> filter(round(s_trade, 2) %in% c(0, .25, .5), round(s_gdp, 2) %in% c(0, .1, .25, .5)) |> select(s_trade, s_gdp, gapT_adj, C1, A_adj, share_C1, share_C2); print(as.data.frame(pt), digits = 3); save_tab(pt, "T30_embargo_selected")
cat("Trade spillover that eliminates the world-trade gap:", round(uniroot(function(s) gapT - cont(wT, TT, s), c(0, 5))$root, 3), "\n US-trade synthetic 1972:", sum(wU * TU), "\n")
