# Provenance of external data (all downloaded 30 December 2026)

URLs, sizes and MD5 checksums: `manifest.csv`. Files are unmodified.

| File | Definition | Coverage used | Limitations |
|---|---|---|---|
| mpd2023.xlsx | Maddison Project 2023, GDP per capita, 2011 int. $ | 1928-1989 | few poor countries before 1950 |
| cow_trade4.zip | COW dyadic trade 4.0 | 1955-58, share of exports to the US | reporting gaps |
| ucdp_acd.zip | UCDP/PRIO Armed Conflict v24.1 | internal conflicts to 1989 | 25-death threshold |
| us_foreignaid_greenbook.xlsx | USAID Greenbook, obligations | FY1946-1989 | mirror copy (andrewheiss.com); obligations, not disbursements |
| wdi_gdp_cur.json, wdi_gdp_kd.json | World Bank GDP, current and constant USD | 1960-1989 | El Salvador from 1965 |
| wb_pinksheet_annual.xlsx | World Bank commodity prices | sugar US and world, 1960-1989 | annual averages |
| aer197.pdf | USDA AER 197, Ballinger, A History of Sugar Marketing | Tables 29, 34, 35, 42 | Table 29 transcribed by hand to `data/raw/usda_aer197_table29.csv`; 1948 row does not add to its printed total in our transcription (difference 24) |
| ers74.pdf | USDA ERS-74, Recent Developments in the U.S. Sugar Industry | replacement shares, mid-1960 to mid-1962 | article reprint |
| faostat_*.zip | FAOSTAT trade and production, Americas | 1961-1989 | begins after treatment |

| `data/raw/bea_usdia_position.csv` | US direct investment position by country, historical cost, year-end | 1957-1989 | 1957-65 transcribed from page images of BEA, *Selected Data on U.S. Direct Investment Abroad, 1950-76*, Table 1 (rows add to the printed total within 2); 1966-81 from archived BEA tables; 1982-89 from BEA's spreadsheet; breaks at benchmark surveys (1966, 1977, 1982, 1989); Cuba 1960 from the Statistical Abstract 1964, Table 1207 |
| `data/raw/us_gdp_deflator.csv` | World Bank NY.GDP.DEFL.ZS, United States | 1960-1989 | |

**Inaccessible to automated access and not used:** Senate Finance Committee sugar reports (403), Polity V (406), ScienceDirect page of the published article (403), Cato brief on Absher, Grier and Grier (403).
**Searched without result:** sugar imports by country in the 1960 Statistical Abstract; an official JDE replication archive.
