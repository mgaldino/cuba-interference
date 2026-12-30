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
# s_t = mult*x_t + mpk * K_t, K_t = K_{t-1}(1-dep)/(1+g) + invest*x_t, x_t = attrib*flow (all relative to GDP); g = 5% real growth (assumption)
g <- .05; lev <- flows |> arrange(country, scenario, channel, year) |> group_by(country, scenario, channel) |> mutate(x = attrib * flow, K = Reduce(function(k, z) k * (1 - dep) / (1 + g) + z, invest * x, accumulate = TRUE), s = mult * x + mpk * K) |> ungroup()
tot <- lev |> group_by(country, scenario, year) |> summarise(s = sum(s), .groups = "drop")
con <- tot |> mutate(w = w[match(country, nm)], y = mapply(function(k, t) Y[as.character(t), nm == k], country, year), delta = y * s / (1 + s), C = w * delta)
agg <- con |> group_by(scenario, year) |> summarise(C = sum(C), .groups = "drop") |> mutate(gap = b$sy[as.character(year)] - b$cu[as.character(year)], share = C / gap, adjusted_pct = 100 * (b$cu[as.character(year)] / (b$sy[as.character(year)] - C) - 1))
save_tab(con, "T20_calibration_country"); save_tab(agg, "T21_calibration_aggregate")
print(as.data.frame(lev |> filter(year %in% c(1972, 1989), country %in% c("Brazil","Bolivia","Honduras")) |> select(country, scenario, channel, year, s) |> pivot_wider(names_from = channel, values_from = s) |> mutate(across(c(aid, sugar), ~ 100 * .x))), digits = 3)
print(as.data.frame(agg |> filter(year %in% c(1972, 1989))), digits = 3)
print(as.data.frame(flows |> filter(year %in% 1961:1972, country %in% c("Brazil","Bolivia")) |> group_by(country, scenario, channel) |> summarise(mean_flow_pct = 100 * mean(flow), .groups = "drop")), digits = 3)
# Negative channel: illustrative, a 10% income loss in donors with 1964 regime changes (Absher, Grier & Grier 2023), fully attributed to the Revolution
neg <- bind_rows(lapply(c(1972, 1989), function(t) { e <- nm %in% c("Brazil","Bolivia","Chile"); y <- Y[as.character(t), ]; C <- sum((w * y)[e]) * -.1 / .9; tibble(year = t, C = C, share = C / (b$sy[[as.character(t)]] - b$cu[[as.character(t)]]), adjusted_pct = 100 * (b$cu[[as.character(t)]] / (b$sy[[as.character(t)]] - C) - 1)) }))
save_tab(neg, "T22_negative_channel"); print(as.data.frame(neg), digits = 3)
saveRDS(list(con = con, agg = agg, sc = sc), p_("data/processed/calibration.rds"))
