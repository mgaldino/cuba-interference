source("R/00_setup.R"); library(readxl); library(jsonlite)
r <- readRDS(p_("data/processed/replication.rds")); nid <- r$names_id; dn <- r$donors
tmp <- file.path(tempdir(), "cuba"); dir.create(tmp, showWarnings = FALSE)
unzip(p_("data/external/faostat_trade_americas.zip"), "Trade_CropsLivestock_E_Americas_NOFLAG.csv", exdir = tmp)
unzip(p_("data/external/faostat_production_americas.zip"), "Production_Crops_Livestock_E_Americas_NOFLAG.csv", exdir = tmp)
unzip(p_("data/external/cow_trade4.zip"), "COW_Trade_4.0/Dyadic_COW_4.0.csv", exdir = tmp); unzip(p_("data/external/ucdp_acd.zip"), exdir = tmp)
cname <- c("Bolivia (Plurinational State of)"="Bolivia","Venezuela (Bolivarian Republic of)"="Venezuela")
fix <- function(x) ifelse(x %in% names(cname), cname[x], x)
key <- tibble(id = as.integer(names(nid)), country = unname(nid))
iso <- c(Argentina="ARG",Bolivia="BOL",Brazil="BRA",Chile="CHL",Colombia="COL","Costa Rica"="CRI",Cuba="CUB",Ecuador="ECU","El Salvador"="SLV",Guatemala="GTM",Honduras="HND",Mexico="MEX",Nicaragua="NIC",Peru="PER",Uruguay="URY",Venezuela="VEN")
# --- USDA Table 29 (AER 197, p. 87): sugar exports, 1,000 short tons raw value ---
usda <- read_csv(p_("data/raw/usda_aer197_table29.csv"), show_col_types = FALSE)
pre_sug <- usda |> filter(year %in% 1955:1958) |> summarise(across(c(Cuba,Mexico,Brazil,Peru), mean)) |> pivot_longer(everything(), names_to="country", values_to="sugar_exp_1955_58_kst")
# --- FAOSTAT ---
trd <- read_csv(file.path(tmp,"Trade_CropsLivestock_E_Americas_NOFLAG.csv"), show_col_types=FALSE, locale=locale(encoding="latin1")) |> mutate(country=fix(Area))
prd <- read_csv(file.path(tmp,"Production_Crops_Livestock_E_Americas_NOFLAG.csv"), show_col_types=FALSE, locale=locale(encoding="latin1")) |> mutate(country=fix(Area))
long <- function(d) d |> pivot_longer(matches("^Y[0-9]{4}$"), names_to="year", values_to="v") |> mutate(year=as.integer(sub("Y","",year)))
sug <- trd |> filter(Item %in% c("Raw cane or beet sugar (centrifugal only)","Refined sugar"), Element %in% c("Export quantity","Export value"), country %in% key$country) |> long() |>
  group_by(country,year,Element) |> summarise(v=sum(v,na.rm=TRUE),.groups="drop") |> pivot_wider(names_from=Element,values_from=v) |> rename(sugar_t=`Export quantity`, sugar_kusd=`Export value`)
cane <- prd |> filter(Item=="Sugar cane", Element=="Production", country %in% key$country) |> long() |> filter(year %in% 1961:1963) |> group_by(country) |> summarise(cane_t_1961_63=mean(v,na.rm=TRUE))
# Export similarity (Finger-Kreinin) with Cuba over primary agricultural items, 1961-63 (earliest FAOSTAT years: post-1959)
items <- trd |> filter(Element=="Export value", country %in% key$country, `Item Code` > 10, `Item Code` < 1300) |> long() |> filter(year %in% 1961:1963) |>
  group_by(country,`Item Code`) |> summarise(v=sum(v,na.rm=TRUE),.groups="drop") |> group_by(country) |> mutate(s=v/sum(v)) |> ungroup()
cu <- items |> filter(country=="Cuba") |> select(`Item Code`, sc=s)
fk <- items |> filter(country!="Cuba") |> full_join(tidyr::crossing(country=setdiff(key$country,"Cuba"), cu), by=c("country","Item Code")) |> mutate(s=coalesce(s,0), sc=coalesce(sc,0)) |> group_by(country) |> summarise(export_similarity_agri=sum(pmin(s,sc)))
# --- WDI nominal GDP ---
wj <- fromJSON(p_("data/external/wdi_gdp_cur.json"))[[2]]; wdi <- tibble(iso=wj$countryiso3code, year=as.integer(wj$date), gdp_musd=wj$value/1e6)
kj <- fromJSON(p_("data/external/wdi_gdp_kd.json"))[[2]]; wdk <- tibble(iso=kj$countryiso3code, year=as.integer(kj$date), gdp_kd=kj$value/1e6)
key$iso <- iso[key$country]
# --- COW: share of exports going to the US 1955-58 ---
cow <- read_csv(file.path(tmp,"COW_Trade_4.0/Dyadic_COW_4.0.csv"), show_col_types=FALSE) |> filter(year %in% 1955:1958)
cc <- c(Mexico=70,Guatemala=90,Honduras=91,"El Salvador"=92,Nicaragua=93,"Costa Rica"=94,Cuba=40,Colombia=100,Venezuela=101,Ecuador=130,Peru=135,Brazil=140,Bolivia=145,Chile=155,Argentina=160,Uruguay=165)
na9 <- function(x) ifelse(x==-9,NA,x)
usx <- bind_rows(lapply(names(cc), function(k){ c1<-cc[[k]]
  # flow2 = imports of country 2 from country 1 -> exports of country 1; flow1 = imports of country 1 from country 2
  a <- cow |> filter(ccode1==c1) |> transmute(p=ccode2, x=na9(flow2)); b <- cow |> filter(ccode2==c1) |> transmute(p=ccode1, x=na9(flow1))
  z <- bind_rows(a,b); tibble(country=k, us_share_exports_1955_58=sum(z$x[z$p==2],na.rm=TRUE)/sum(z$x,na.rm=TRUE)) }))
# --- Greenbook ---
gb <- read_excel(p_("data/external/us_foreignaid_greenbook.xlsx"), skip=6); names(gb) <- c("fy","region","country","cat","pubrow","agency","account","cur","con")
gb <- gb |> mutate(fy=as.integer(substr(fy,1,4)), country=trimws(country)) |> filter(country %in% key$country, fy<=1989)
aid <- gb |> group_by(country,cat,fy) |> summarise(cur=sum(cur)/1e6, con=sum(con)/1e6,.groups="drop")
aid_s <- aid |> group_by(country) |> summarise(econ_aid_1953_60_musd_yr=sum(cur[cat=="Economic"&fy%in%1953:1960])/8, econ_aid_1961_69_musd_yr=sum(cur[cat=="Economic"&fy%in%1961:1969])/9, mil_aid_1961_69_musd_yr=sum(cur[cat=="Military"&fy%in%1961:1969])/9)
# --- UCDP ---
uc <- read.csv(file.path(tmp,"UcdpPrioConflict_v24_1.csv")) |> filter(incompatibility %in% 2:3, year<=1989)
ins <- bind_rows(lapply(key$country, function(k) tibble(country=k, conflict_years_pre=n_distinct(uc$year[uc$location==k&uc$year<1959]), conflict_years_1959_72=n_distinct(uc$year[uc$location==k&uc$year%in%1959:1972]), conflict_years_1973_89=n_distinct(uc$year[uc$location==k&uc$year%in%1973:1989]))))
# --- distance Havana-capital (great circle, capital coordinates) ---
cap <- tribble(~country,~lat,~lon,"Argentina",-34.6,-58.4,"Bolivia",-16.5,-68.15,"Brazil",-22.9,-43.2,"Chile",-33.45,-70.67,"Colombia",4.7,-74.07,"Costa Rica",9.93,-84.08,"Ecuador",-0.18,-78.47,"El Salvador",13.69,-89.2,"Guatemala",14.63,-90.5,"Honduras",14.07,-87.19,"Mexico",19.43,-99.13,"Nicaragua",12.11,-86.24,"Peru",-12.05,-77.04,"Uruguay",-34.9,-56.16,"Venezuela",10.48,-66.9)
hv <- function(la,lo){ r<-pi/180; 6371*2*asin(sqrt(sin((la-23.13)*r/2)^2+cos(la*r)*cos(23.13*r)*sin((lo+82.36)*r/2)^2)) }
cap$dist_havana_km <- hv(cap$lat,cap$lon)
# --- assemble ---
w <- tibble(id=dn, w_gdp=unname(r$fits$adj_mad23$w))
g57 <- r$g |> filter(year==1957) |> select(id, gdppc57=adj_mad23, pop57=pop23)
D <- key |> filter(country!="Cuba") |> left_join(w,by="id") |> left_join(g57,by="id") |> left_join(pre_sug,by="country") |>
  left_join(sug |> filter(year %in% 1961:1963) |> group_by(country) |> summarise(sugar_exp_1961_63_kt=mean(sugar_t)/1e3, sugar_exp_1961_63_musd=mean(sugar_kusd)/1e3),by="country") |>
  left_join(cane,by="country") |> left_join(wdi |> filter(!is.na(gdp_musd), year<=1965) |> group_by(iso) |> summarise(gdp1960_musd=gdp_musd[which.min(year)], gdp_base_year=min(year)),by="iso") |> left_join(fk,by="country") |> left_join(usx,by="country") |> left_join(aid_s,by="country") |> left_join(ins,by="country") |> left_join(select(cap,country,dist_havana_km),by="country") |>
  mutate(sugar_share_gdp_1961_63_pct=100*sugar_exp_1961_63_musd/gdp1960_musd,
         # pre-1959: USDA tonnage (short tons) x 1955-58 average world price (4.78 c/lb = 95.6 USD/short ton)
         sugar_1955_58_share_gdp1960_pct=100*sugar_exp_1955_58_kst*1e3*mean(c(4.19,4.47,6.10,4.36))/100*2000/1e6/gdp1960_musd,
         aid_1961_69_share_gdp_pct=100*econ_aid_1961_69_musd_yr/gdp1960_musd, aid_increment_share_gdp_pct=100*(econ_aid_1961_69_musd_yr-econ_aid_1953_60_musd_yr)/gdp1960_musd)
# --- Exposure mappings (thresholds fixed before any contamination is computed; see docs/exposure_protocol.md) ---
# Donors holding a US sugar quota before July 1960 (FRUS 1958-60, vol. IV, doc. 308): Mexico, Peru, Nicaragua, Costa Rica. Brazil held none.
D <- D |> mutate(
  E1 = as.integer(country %in% c("Brazil","Mexico","Peru")),                       # listed as principal exporter by USDA with 1955-58 exports > 0
  E2 = as.integer(coalesce(sugar_1955_58_share_gdp1960_pct,0) >= 0.25),
  E3 = as.integer(country %in% c("Mexico","Peru","Nicaragua","Costa Rica")),       # statutory US suppliers before July 1960
  E4 = as.integer(export_similarity_agri >= median(export_similarity_agri)),
  E5 = 1L,                                                                          # all are OAS members eligible for the Alliance for Progress
  E5h = as.integer(aid_increment_share_gdp_pct >= median(aid_increment_share_gdp_pct)),  # post-treatment intensity (descriptive)
  E6 = as.integer(dist_havana_km <= 2500),
  E7 = as.integer(E1==1|E3==1|E6==1|E5h==1))
save_tab(D,"T06_exposure_measures"); print(as.data.frame(D |> select(country,w_gdp,sugar_exp_1955_58_kst,sugar_exp_1961_63_musd,sugar_1955_58_share_gdp1960_pct,sugar_share_gdp_1961_63_pct,export_similarity_agri,us_share_exports_1955_58)),digits=3)
print(as.data.frame(D |> select(country,econ_aid_1953_60_musd_yr,econ_aid_1961_69_musd_yr,aid_1961_69_share_gdp_pct,aid_increment_share_gdp_pct,conflict_years_pre,conflict_years_1959_72,dist_havana_km,E1:E7)),digits=3)
Es <- c("E1","E2","E3","E4","E5","E5h","E6","E7")
gx <- r$g |> filter(year %in% c(1935,1957)) |> select(id,year,adj_mad23) |> pivot_wider(names_from=year,values_from=adj_mad23,names_prefix="y") |> mutate(gr=100*((y1957/y1935)^(1/22)-1))
DD <- left_join(D,select(gx,id,gr),by="id")
smd <- function(x,e) if(length(unique(e))<2) NA else (mean(x[e==1])-mean(x[e==0]))/sqrt((var(x[e==1])+var(x[e==0]))/2)
diag <- bind_rows(lapply(Es,function(k){e<-DD[[k]];wt<-DD$w_gdp; tibble(mapping=k,n_exposed=sum(e),n_unexposed=sum(1-e),exposed_weight=sum(wt[e==1]),n_unexposed_posweight=sum(e==0&wt>0),max_weight=max(wt),hhi=hhi(wt),eff_donors=1/hhi(wt),eff_exposed_donors=if(sum(wt[e==1])>0)1/hhi(wt[e==1]) else NA,smd_lgdp57=smd(log(DD$gdppc57),e),smd_growth35_57=smd(DD$gr,e),exposed=paste(DD$country[e==1],collapse="; "))}))
save_tab(diag,"T07_exposure_mappings"); print(as.data.frame(diag |> select(-exposed)),digits=3)
saveRDS(list(D=DD,Es=Es,sug=sug,usda=usda,aid=aid,wdi=wdi,wdk=wdk,iso=iso), p_("data/processed/exposure.rds"))
write_csv(sug,p_("data/processed/faostat_sugar.csv")); write_csv(aid,p_("data/processed/greenbook_latam.csv"))
