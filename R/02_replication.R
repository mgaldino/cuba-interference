source("R/00_setup.R")
m <- load_master()
m$country <- fix_name(m$country)
base <- m |> filter(latam == 1, country_moxlad != "")
nm <- base |> distinct(id, country) |> arrange(id); names_id <- setNames(nm$country, nm$id)

gdp_preds <- function(v) c(lapply(c(1957,1956,1953,1950,1947,1940,1935), function(y) list(var=v, years=y)),
                           list(list(var="urban", years=NULL), list(var="schooling", years=NULL)))
g <- base |> filter(year >= 1928, year <= 1989)
donors <- setdiff(nm$id, 8)
stored <- read_dta(p_(ORIG_rel(), "results/gdp-results.dta")) |> zap_labels()

fits <- list(); cmp <- list(); wt <- list(); pls <- list()
for (v in c("gdppc23", "adj_mad23", "adj_transf23")) {
  f <- scm(g, v, gdp_preds(v), 8, donors); fits[[v]] <- f
  pl <- scm_placebo(g, v, gdp_preds(v), 8, donors); pls[[v]] <- pl
  s <- stored |> filter(id == 8)
  for (y in c(1972, 1989)) {
    r <- f$path[f$path$year == y, ]; q <- s[s$year == y, ]
    cmp[[length(cmp)+1]] <- tibble(series = v, year = y, actual = r$y,
      synth_authors_file = q[[paste0(v,"_synth")]], synth_R = r$synth,
      gap_authors_file = q[[paste0(v,"_gap")]], gap_R = r$gap,
      pct_authors_file = 100*q[[paste0(v,"_gap")]]/q[[paste0(v,"_synth")]], pct_R = 100*r$gap/r$synth,
      p_authors_file = q[[paste0(v,"_pval")]], p_R = placebo_p(pl, 8, y), p_R_pointwise = placebo_p(pl, 8, y, "pointwise"))
  }
  sw <- s |> filter(!is.na(.data[[paste0(v,"_Weight")]]))
  wt[[v]] <- tibble(series = v, id = donors, country = names_id[as.character(donors)],
     w_R = unname(f$w), w_authors_file = sw[[paste0(v,"_Weight")]][match(donors, sw[[paste0(v,"_donor_lab")]])], rmspe_R = f$rmspe)
}
published <- tribble(~series, ~year, ~pct_published,
  "gdppc23",1972,-30.6, "gdppc23",1989,-19.4, "adj_mad23",1972,-48.3, "adj_mad23",1989,-44.3, "adj_transf23",1972,-55.5, "adj_transf23",1989,-55.5)
cmp <- bind_rows(cmp) |> left_join(published, by = c("series","year")) |>
  mutate(abs_disc_pp = pct_R - pct_published, rel_disc_pct = 100*abs_disc_pp/abs(pct_published))
save_tab(cmp, "T01_replication_gdp"); save_tab(bind_rows(wt), "T02_weights_gdp")
print(as.data.frame(cmp), digits = 4); print(as.data.frame(filter(bind_rows(wt), w_R > 0 | w_authors_file > 0)), digits = 4)

# Leave-one-out ---------------------------------------------------------------
jk <- read_dta(p_(ORIG_rel(), "results/jackknife-gdp/adj_mad23-jackknife-results.dta")) |> zap_labels()
loo <- bind_rows(lapply(donors, function(o) {
  f <- scm(g |> filter(id != o), "adj_mad23", gdp_preds("adj_mad23"), 8, setdiff(donors, o))
  p <- f$path; a <- jk
  bind_rows(lapply(c(1972,1989), function(y) tibble(dropped = names_id[as.character(o)], year = y, rmspe_R = f$rmspe,
    synth_R = p$synth[p$year==y], pct_R = 100*p$gap[p$year==y]/p$synth[p$year==y],
    synth_authors_file = a[[paste0("adj_mad23_synth_out",o)]][a$year==y],
    pct_authors_file = 100*(a$adj_mad23[a$year==y]/a[[paste0("adj_mad23_synth_out",o)]][a$year==y]-1))))
}))
save_tab(loo, "T03_leave_one_out"); print(as.data.frame(loo), digits = 4)

# Trade synthetic controls -----------------------------------------------------
tr <- base |> filter(year >= 1938, year <= 1972)
usp <- function(v) c(lapply(c(1958,1957,1956,1953,1950,1947,1944,1941,1938), function(y) list(var=v, years=y)),
  list(list(var="gdppc23",years=NULL), list(var="schooling",years=NULL), list(var="urban",years=NULL)))
wd <- m |> filter(country_moxlad != "", !country %in% c("Bolivia","Ecuador"), year >= 1920, year <= 1979)
wdp <- c(lapply(c(1958,1957,1956,1953,1950,1947,1944,1941,1938,1935,1932,1929), function(y) list(var="trade", years=y)),
  list(list(var="gdppc23",years=NULL), list(var="schooling",years=1950), list(var="schooling",years=1940), list(var="urban",years=1955), list(var="urban",years=1950)))
fits$us_trade <- scm(tr, "us_trade", usp("us_trade"), 8, donors)
fits$us_imports <- scm(tr, "us_imports", usp("us_imports"), 8, donors)
dw <- setdiff(sort(unique(wd$id)), 8)
# 17 predictors, 14 units: the regression-based V is not unique. Stata's generalized inverse
# drops collinear columns; we use the V matrix the authors stored, and keep our own pinv V as a check.
V_trade <- c(.1959658,0,.2264657,.1494397,.0782352,0,0,.0243527,.0762502,.0384698,0,.1094152,.0002186,.0438154,.0443629,.0071625,.0058465)
fits$trade_pinvV <- scm(wd, "trade", wdp, 8, dw)
fits$trade <- scm(wd, "trade", wdp, 8, dw, V = V_trade / sum(V_trade))
es <- read_dta(p_(ORIG_rel(), "results/embargo-results.dta")) |> zap_labels() |> filter(id == 8)
tc <- bind_rows(lapply(c("us_trade","us_imports","trade"), function(v) { p <- fits[[v]]$path
  bind_rows(lapply(c(1962,1972), function(y) tibble(outcome=v, year=y, actual=p$y[p$year==y], synth_R=p$synth[p$year==y],
     synth_authors_file=es[[paste0(v,"_synth")]][es$year==y], rmspe_R=fits[[v]]$rmspe))) }))
tw <- bind_rows(lapply(c("us_trade","us_imports","trade"), function(v) { f <- fits[[v]]
  a <- es[!is.na(es[[paste0(v,"_Weight")]]),]
  tibble(outcome=v, id=f$donors, country=names_id[as.character(f$donors)], w_R=unname(f$w), w_authors_file=a[[paste0(v,"_Weight")]][match(f$donors,a[[paste0(v,"_donor_lab")]])]) }))
wp_t4 <- tribble(~outcome,~country,~w_published, "us_trade","Argentina",.169,"us_trade","Brazil",.566,"us_trade","Mexico",.265,
  "trade","Argentina",.282,"trade","Brazil",.374,"trade","Colombia",.052,"trade","Nicaragua",.060,"trade","Uruguay",.232)
tw <- left_join(tw, wp_t4, by=c("outcome","country")) |> mutate(w_published = ifelse(is.na(w_published) & outcome!="us_imports", 0, w_published))
p_all <- bind_rows(lapply(names(pls), function(v) tibble(series=v, year=1959:1989) |> rowwise() |>
  mutate(p_cumulative_R = placebo_p(pls[[v]], 8, year), p_pointwise_R = placebo_p(pls[[v]], 8, year, "pointwise"),
         p_authors_file = stored[[paste0(v,"_pval")]][stored$id==8 & stored$year==year]) |> ungroup()))
save_tab(p_all, "T01b_pvalues"); cat("max |p_cum - p_authors|:", max(abs(p_all$p_cumulative_R-p_all$p_authors_file)), " years pointwise differs:", sum(abs(p_all$p_pointwise_R-p_all$p_authors_file)>1e-6), "of", nrow(p_all), "\n")
print(as.data.frame(filter(p_all, year %in% c(1972,1980,1989))), digits=3)
save_tab(tc, "T04_replication_trade"); save_tab(tw, "T05_weights_trade")
print(as.data.frame(tc), digits=5); print(as.data.frame(filter(tw, w_R>0|w_authors_file>0|w_published>0)), digits=3)
saveRDS(list(fits=fits, names_id=names_id, donors=donors, g=g, tr=tr, wd=wd, stored=stored, placebos=pls, gdp_preds=gdp_preds, es=es), p_("data/processed/replication.rds"))
