# Calibration (not estimation) of donor gains from sugar and US aid, with explicit accumulation.
source("R/00_setup.R"); library(readxl)
x <- readRDS(p_("data/processed/exposure.rds")); b <- readRDS(p_("data/processed/bounds.rds")); D <- x$D; Y <- b$Y; w <- b$w; nm <- D$country; yrs <- 1961:1989
pk <- suppressMessages(read_excel(p_("data/external/wb_pinksheet_annual.xlsx"), sheet = "Annual Prices (Nominal)", col_names = FALSE)); h <- which(apply(pk, 1, function(z) any(grepl("Sugar, world", z))))[1]
cn <- as.character(unlist(pk[h, ])); pr <- tibble(year = suppressWarnings(as.integer(pk[[1]])), us = suppressWarnings(as.numeric(pk[[grep("Sugar, US", cn)]])), world = suppressWarnings(as.numeric(pk[[grep("Sugar, world", cn)]]))) |> filter(!is.na(year))
prem <- pr |> mutate(prem = pmax(us - world, 0)) # USD per kg = million USD per 1000 t
cat("NY-world premium 1967, USD/t:", 1000 * prem$prem[prem$year == 1967], " USDA: ", 4.33 / 100 * 2204.6, "\n")
main <- c("Brazil","Bolivia","Honduras","Argentina","Chile"); pre <- c(Brazil = 495 * .9072)      # 1955-58 average, 1000 t
US1967 <- 651 * .9072                                                                         # Brazil -> US 1967, 1000 t (USDA T34)
sc <- tribble(~scenario, ~attrib, ~invest, ~mpk, ~mult,
  "Conservative", .25, .25, .10, 0, "Central", .50, .50, .15, .5, "Generous", 1, 1, .30, 1.5)
dep <- .06; flows <- list()
for (k in main) { gdp <- x$wdi |> filter(iso == x$iso[[k]]) |> (\(d) setNames(d$gdp_musd, d$year))(); a <- x$aid |> filter(country == k)
  ec <- sapply(yrs, function(t) sum(a$cur[a$cat == "Economic" & a$fy == t])); mi <- sapply(yrs, function(t) sum(a$cur[a$cat == "Military" & a$fy == t])); ba <- sum(a$cur[a$cat == "Economic" & a$fy %in% 1953:1960]) / 8
  s <- x$sug |> filter(country == k); q <- setNames(s$sugar_t / 1e3, s$year)[as.character(yrs)]; v <- setNames(s$sugar_kusd / 1e3, s$year)[as.character(yrs)]; q[is.na(q)] <- 0; v[is.na(v)] <- 0; p0 <- if (k %in% names(pre)) pre[[k]] else 0
  extra <- v * pmax(q - p0, 0) / pmax(q, 1e-9); usq <- pmin(q, if (k == "Brazil") US1967 else 75) * (yrs <= 1974)  # Sugar Act expired end-1974; 75 kt cap for minor suppliers is an assumption
  rent <- usq * prem$prem[match(yrs, prem$year)]; Gd <- gdp[as.character(yrs)]
  flows[[k]] <- bind_rows(tibble(country = k, year = yrs, scenario = "Conservative", channel = c("sugar"), flow = rent / Gd), tibble(country = k, year = yrs, scenario = "Central", channel = "sugar", flow = (rent + .25 * extra) / Gd), tibble(country = k, year = yrs, scenario = "Generous", channel = "sugar", flow = extra / Gd),
    tibble(country = k, year = yrs, scenario = "Conservative", channel = "aid", flow = pmax(ec - ba, 0) / Gd), tibble(country = k, year = yrs, scenario = "Central", channel = "aid", flow = pmax(ec - ba, 0) / Gd), tibble(country = k, year = yrs, scenario = "Generous", channel = "aid", flow = (ec + mi) / Gd)) }
flows <- bind_rows(flows) |> left_join(sc, by = "scenario"); save_tab(flows, "T19_calibration_flows")
# Private investment. Rule fixed before computing: additions to the US direct investment position after 1958, revalued by the US GDP deflator, times the share attributed.
# 1966 rebenchmark: that year's change is replaced by the mean of the 1965 and 1967 changes. Bolivia and Honduras have no series before 1966: their 1958 position is backcast
# with their BEA group (Conservative, Central) or set to zero (Generous). Bolivia after 1981: last value carried forward.
fd <- read_csv(p_("data/raw/bea_usdia_position.csv"), show_col_types = FALSE); fy <- 1958:1989; gp <- function(a, y) fd$position_musd[match(paste(a, y), paste(fd$area, fd$year))]
defl <- read_csv(p_("data/raw/us_gdp_deflator.csv"), show_col_types = FALSE); df <- setNames(defl$deflator, defl$year); df <- c(setNames(rep(df[["1960"]], 2), 1958:1959), df)[as.character(fy)]
fdi <- bind_rows(lapply(main, function(k) bind_rows(lapply(sc$scenario, function(z) { P <- gp(k, fy)
  if (k %in% c("Bolivia","Honduras")) { r <- if (z == "Generous") 0 else if (k == "Honduras") gp("Other Central America", 1958) / gp("Other Central America", 1966) else gp("Other", 1960) / gp("Other", 1966); P[fy <= 1966] <- approx(c(1958, 1966), gp(k, 1966) * c(min(r, 1), 1), 1958:1966)$y }
  P <- approx(fy[!is.na(P)], P[!is.na(P)], fy, rule = 2)$y; dP <- c(0, diff(P)); if (!k %in% c("Bolivia","Honduras")) dP[fy == 1966] <- mean(dP[fy %in% c(1965, 1967)])
  E <- pmax(cumsum(dP / df) * df, 0); gdp <- x$wdi |> filter(iso == x$iso[[k]]) |> (\(d) setNames(d$gdp_musd, d$year))(); i <- match(yrs, fy); G <- gdp[as.character(yrs)]
  tibble(country = k, year = yrs, scenario = z, channel = "investment", position = P[i], stock = E[i] / G, inflow = pmax(dP[i], 0) / G) })))) |> left_join(sc, by = "scenario") |> mutate(s = attrib * (mult * inflow + mpk * stock))
save_tab(fdi, "T33_direct_investment")
# s_t = mult*x_t + mpk * K_t, K_t = K_{t-1}(1-dep)/(1+g) + invest*x_t, x_t = attrib*flow (all relative to GDP); g = 5% real growth (assumption)
g <- .05; lev <- flows |> arrange(country, scenario, channel, year) |> group_by(country, scenario, channel) |> mutate(x = attrib * flow, K = Reduce(function(k, z) k * (1 - dep) / (1 + g) + z, invest * x, accumulate = TRUE), s = mult * x + mpk * K) |> ungroup() |> bind_rows(fdi |> select(country, year, scenario, channel, s))
tot <- lev |> group_by(country, scenario, year) |> summarise(s = sum(s), .groups = "drop")
con <- tot |> mutate(w = w[match(country, nm)], y = mapply(function(k, t) Y[as.character(t), nm == k], country, year), delta = y * s / (1 + s), C = w * delta)
agg <- con |> group_by(scenario, year) |> summarise(C = sum(C), .groups = "drop") |> mutate(gap = b$sy[as.character(year)] - b$cu[as.character(year)], share = C / gap, adjusted_pct = 100 * (b$cu[as.character(year)] / (b$sy[as.character(year)] - C) - 1))
bych <- lev |> mutate(w = w[match(country, nm)], y = mapply(function(k, t) Y[as.character(t), nm == k], country, year)) |> group_by(scenario, channel, year) |> summarise(C = sum(w * y * s / (1 + s)), .groups = "drop") |> mutate(share = C / (b$sy[as.character(year)] - b$cu[as.character(year)]))
save_tab(bych, "T34_calibration_by_channel") # channels one at a time; the joint total is slightly smaller because delta is concave in s
# Scale check: Cuba's 1960 position had it grown at the regional rate, split across the region in proportion to 1960 positions
cu60 <- gp("Cuba", 1960); lar <- gp("Latin American Republics", c(1960, 1972)); cf72 <- cu60 * lar[2] / lar[1]; br72 <- x$wdi$gdp_musd[x$wdi$iso == x$iso[["Brazil"]] & x$wdi$year == 1972]
save_tab(tibble(item = c("Cuban position 1960","Counterfactual Cuban position 1972","Brazil share of regional position 1960","Pro rata amount to Brazil","As % of Brazilian GDP 1972","Whole amount as % of Brazilian GDP 1972","Gain if whole amount went to Brazil, 30% return (%)"), value = c(cu60, cf72, gp("Brazil", 1960) / lar[1], cf72 * gp("Brazil", 1960) / lar[1], 100 * cf72 * gp("Brazil", 1960) / lar[1] / br72, 100 * cf72 / br72, 30 * cf72 / br72)), "T35_investment_scale_check")
save_tab(con, "T20_calibration_country"); save_tab(agg, "T21_calibration_aggregate")
print(as.data.frame(lev |> filter(year %in% c(1972, 1989), country %in% c("Brazil","Bolivia","Honduras")) |> select(country, scenario, channel, year, s) |> pivot_wider(names_from = channel, values_from = s) |> mutate(across(c(aid, sugar, investment), ~ 100 * .x))), digits = 3)
print(as.data.frame(agg |> filter(year %in% c(1972, 1989))), digits = 3)
print(as.data.frame(flows |> filter(year %in% 1961:1972, country %in% c("Brazil","Bolivia")) |> group_by(country, scenario, channel) |> summarise(mean_flow_pct = 100 * mean(flow), .groups = "drop")), digits = 3)
# Negative channel: illustrative, a 10% income loss in the donors with coups in 1964 (Absher, Grier & Grier 2023), fully attributed to the Revolution
neg <- bind_rows(lapply(c(1972, 1989), function(t) { e <- nm %in% c("Brazil","Bolivia"); y <- Y[as.character(t), ]; C <- sum((w * y)[e]) * -.1 / .9; tibble(year = t, C = C, share = C / (b$sy[[as.character(t)]] - b$cu[[as.character(t)]]), adjusted_pct = 100 * (b$cu[[as.character(t)]] / (b$sy[[as.character(t)]] - C) - 1)) }))
save_tab(neg, "T22_negative_channel"); print(as.data.frame(neg), digits = 3)
saveRDS(list(con = con, agg = agg, sc = sc), p_("data/processed/calibration.rds"))
