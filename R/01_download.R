# Downloads external sources (skips files already present). Provenance: data/external/PROVENANCE.md
source("R/00_setup.R")
src <- tribble(~file, ~url,
 "wb_pinksheet_annual.xlsx","https://thedocs.worldbank.org/en/doc/5d903e848db1d1b83e0ec8f744e55570-0350012021/related/CMO-Historical-Data-Annual.xlsx",
 "mpd2023.xlsx","https://dataverse.nl/api/access/datafile/421302",
 "cow_trade4.zip","https://correlatesofwar.org/wp-content/uploads/COW_Trade_4.0.zip",
 "ucdp_acd.zip","https://ucdp.uu.se/downloads/ucdpprio/ucdp-prio-acd-241-csv.zip",
 "aer197.pdf","https://ageconsearch.umn.edu/record/307418/files/aer197.pdf",
 "ers74.pdf","https://ageconsearch.umn.edu/record/320000/files/ERS-74.pdf",
 "us_foreignaid_greenbook.xlsx","https://foreignassistance.andrewheiss.com/data/us_foreignaid_greenbook.xlsx",
 "faostat_trade_americas.zip","https://bulks-faostat.fao.org/production/Trade_CropsLivestock_E_Americas.zip",
 "faostat_production_americas.zip","https://bulks-faostat.fao.org/production/Production_Crops_Livestock_E_Americas.zip")
iso <- "ARG;BOL;BRA;CHL;COL;CRI;CUB;ECU;SLV;GTM;HND;MEX;NIC;PER;URY;VEN;DOM;USA"
src <- bind_rows(src, tibble(file=c("wdi_gdp_cur.json","wdi_gdp_kd.json"),
  url=sprintf("https://api.worldbank.org/v2/country/%s/indicator/%s?format=json&date=1960:1989&per_page=2000", iso, c("NY.GDP.MKTP.CD","NY.GDP.MKTP.KD"))))
options(timeout = 600)
# Authors' replication package, pinned to a commit of their public repository
if (!dir.exists(ORIG)) { sha <- "685776523ca980e6fe2e2ed81b4a2313c5c99945"; z <- tempfile(fileext = ".zip"); u <- tempfile()
  download.file(paste0("https://github.com/jpmvbastos/cuba-forsaken-road/archive/", sha, ".zip"), z, mode = "wb", quiet = TRUE)
  unzip(z, exdir = u); dir.create(dirname(ORIG), showWarnings = FALSE); file.copy(list.files(u, full.names = TRUE)[1], dirname(ORIG), recursive = TRUE)
  file.rename(p_("original_replication", paste0("cuba-forsaken-road-", sha)), ORIG) }
dir.create(p_("data/external"), recursive = TRUE, showWarnings = FALSE)
for (i in seq_len(nrow(src))) { f <- p_("data/external", src$file[i])
  if (!file.exists(f)) try(download.file(src$url[i], f, mode="wb", quiet=TRUE)) }
src$md5 <- unname(tools::md5sum(p_("data/external", src$file))); src$bytes <- file.size(p_("data/external", src$file))
write_csv(src, p_("data/external/manifest.csv")); print(as.data.frame(src[,c("file","bytes","md5")]))
