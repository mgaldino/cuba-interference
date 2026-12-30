# Average spillover psi: doubly robust estimates, overlap, and why they are (not) credible
source("R/00_setup.R"); source("R/bounds_functions.R"); library(readxl)
r <- readRDS(p_("data/processed/replication.rds")); x <- readRDS(p_("data/processed/exposure.rds")); D <- x$D
g <- r$g |> select(id, year, y = adj_mad23)
dY <- function(t, b = 1957) { a <- pivot_wider(g |> filter(year %in% c(b, t)), names_from = year, values_from = y); setNames(a[[as.character(t)]] - a[[as.character(b)]], a$id)[as.character(D$id)] }
## (a) within the original 15 donors --------------------------------------------
res <- bind_rows(lapply(setdiff(x$Es, "E5"), function(k) bind_rows(lapply(c(1972, 1989), function(t) {
  E <- D[[k]]; if (sum(E) < 2 || sum(1 - E) < 3) return(NULL)
  y <- unname(dY(t)); f <- psi_dr(y, E, cbind(log(D$gdppc57)))
  loo <- sapply(seq_along(y), function(i) tryCatch(psi_dr(y[-i], E[-i], cbind(log(D$gdppc57[-i])))$psi, error = function(e) NA))
  set.seed(1); perm <- replicate(1999, psi_dr(y, sample(E), cbind(log(D$gdppc57)))$psi)
  tibble(mapping = k, year = t, n1 = sum(E), n0 = sum(1 - E), psi_dr = f$psi, se_if = f$se, perm_p = mean(c(TRUE, abs(perm) >= abs(f$psi))), loo_min = min(loo, na.rm = TRUE), loo_max = max(loo, na.rm = TRUE), ess0 = f$ess0, min_ps_exposed = min(f$ps[E==1]), max_ps_unexposed = max(f$ps[E==0]))
}))))
save_tab(res, "T08_psi_original_pool"); print(as.data.frame(res), digits = 3)
## (b) auxiliary pool: non-Latin American, never communist, no US sugar replacement quota in 1960-62 --------
mpd <- read_excel(p_("data/external/mpd2023.xlsx"), sheet = "Full data") |> mutate(gdppc = as.numeric(gdppc), year = as.integer(year))
latam_iso <- unname(x$iso[x$iso != "CUB"])
communist <- c("CUB","CHN","PRK","VNM","LAO","KHM","MNG","SUN","RUS","POL","HUN","ROU","BGR","CSK","CZE","SVK","YUG","ALB","AFG","ETH","AGO","MOZ","BEN","COG","YEM","DDR","SVN","HRV","SRB","MKD","BIH","MNE","ARM","AZE","BLR","EST","GEO","KAZ","KGZ","LVA","LTU","MDA","TJK","TKM","UKR","UZB")
excl <- c("USA","PHL","TWN","IND","AUS","DOM","HTI","JAM","TTO","PRI","BRB","PAN","PRY")  # US; sugar reallocation recipients in USDA ERS-74; other Caribbean/Latin America
oil <- c("KWT","QAT","ARE","SAU","OMN","BHR","LBY","IRQ","IRN","GAB","GNQ","DZA","NGA")
W <- mpd |> filter(year %in% c(1950, 1957, 1972, 1989), !is.na(gdppc)) |> select(countrycode, country, region, year, gdppc) |> pivot_wider(names_from = year, values_from = gdppc, names_prefix = "y") |>
  filter(!is.na(y1950), !is.na(y1957), !is.na(y1972), !is.na(y1989), !countrycode %in% c(communist, excl, oil)) |> mutate(E = as.integer(countrycode %in% latam_iso), lg = log(y1957), g5057 = log(y1957/y1950)/7)
rng <- range(W$y1957[W$E == 1]); A <- W |> filter(E == 1 | (y1957 >= rng[1] & y1957 <= rng[2]))
cat("Auxiliary pool: exposed", sum(A$E), "unexposed", sum(1 - A$E), "\n")
w <- setNames(D$w_gdp, x$iso[D$country])
aux <- bind_rows(lapply(list(c("lg"), c("lg","g5057")), function(cv) bind_rows(lapply(c(1972, 1989), function(t) bind_rows(lapply(c("all","excl. East Asia and Southern Europe"), function(sub) {
  B <- if (sub == "all") A else filter(A, E == 1 | !countrycode %in% c("JPN","KOR","HKG","SGP","MYS","THA","GRC","PRT","ESP","ITA","CYP","MLT"))
  y <- B[[paste0("y", t)]] - B$y1957; f <- psi_dr(y, B$E, as.matrix(B[, cv])); ly <- log(B[[paste0("y", t)]] / B$y1957); fl <- psi_dr(ly, B$E, as.matrix(B[, cv]))
  tibble(covariates = paste(cv, collapse = "+"), unexposed_pool = sub, year = t, n1 = sum(B$E), n0 = sum(1 - B$E), psi_usd = f$psi, se_usd = f$se, psi_log = fl$psi, se_log = fl$se, ess0 = f$ess0) }))))))
save_tab(aux, "T09_psi_auxiliary_pool"); print(as.data.frame(aux), digits = 3)
## placebo: 'effect' of being Latin American on 1950-57 growth (exposure had not happened) -----
pb <- psi_dr(log(A$y1957/A$y1950), A$E, cbind(log(A$y1950))); cat(sprintf("Pre-period placebo (log growth 1950-57): %.3f (se %.3f)\n", pb$psi, pb$se))
floor_g <- tibble(year = c(1972, 1989), min_unexposed_growth = c(min((A$y1972/A$y1957)[A$E == 0])^(1/15) - 1, min((A$y1989/A$y1957)[A$E == 0])^(1/32) - 1),
  p10_unexposed_growth = c(quantile((A$y1972/A$y1957)[A$E == 0], .1)^(1/15) - 1, quantile((A$y1989/A$y1957)[A$E == 0], .1)^(1/32) - 1)); print(floor_g)
save_tab(floor_g, "T10_support_floor"); save_tab(select(A, countrycode, country, E, y1950, y1957, y1972, y1989), "aux_pool_members")
saveRDS(list(A = A, aux = aux, orig = res, floor = floor_g, placebo = pb[c("psi","se")]), p_("data/processed/psi.rds"))
