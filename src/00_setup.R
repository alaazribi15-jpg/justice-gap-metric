# ==============================================================================
# ---- SECTION 0: SETUP (run once) ----
# 01_read_crs.R — OECD CRS... → (RUN ONCE, already done)
# Justice Gap dissertation | R 4.5.1 | renv-pinned
# All setup lines are commented out: they were run once during project creation
# (2026-07-15/16) and must NOT be re-run. renv::init() in particular triggers
# menu prompts that can consume queued commands.
# ==============================================================================

# ---- One-time project setup (DO NOT RE-RUN) ----
# dirs <- c("logs", "data/raw/crs", "data/raw/ndgain", "data/raw/wgi",
#          "data/raw/worldbank", "data/raw/unfccc_cat",
#          "data/interim", "data/clean", "src", "notebooks",
#          "outputs/tables", "outputs/figures")
# sapply(dirs, dir.create, recursive = TRUE)
# renv::init()
# install.packages(c("tidyverse", "data.table", "WDI", "readxl", "janitor"))
# renv::snapshot()
# ---- Packages (safe to re-run; run this after any RStudio restart) ----
library(tidyverse)
library(data.table)
library(WDI)
library(readxl)
library(janitor)
library(fixest)
library(plm)
library(ranger)
library(xgboost)

# ---- Setup sanity checks (safe to re-run) ----
list.dirs("data")
list.files("logs")

# ==============================================================================
# ---- SECTION 1: OECD CRS ----: read & Stage-1 verification
# Vintage: OECD release tag v20260710 | downloaded 2026-07-21
# 14 yearly files 2010-2023, plain .txt
# Deflator: Deflators-base-2024.xlsx (OECD DAC), base year 2024
# => all three DVs are in CONSTANT 2024 USD, not the constant 2021 USD
#    stated in methodology §3.3 (text fix outstanding, see decisions log D3)
# Rio Markers ClimateMitigation / ClimateAdaptation are the backbone of the
# three DVs (adaptation-, mitigation-, total climate-marked commitments).
# ==============================================================================

library(data.table)

# ---- Peek: confirm layout + Rio Marker columns present ----
peek <- fread("data/raw/crs/CRS 2023 data.txt", nrows = 5)
grep("Climate", names(peek), value = TRUE)          # ClimateMitigation, ClimateAdaptation
grep("Purpose|Sector", names(peek), value = TRUE)   # PurposeCode/Name, SectorCode/Name

# ---- Stage-1 closing check: all 14 files, 3 cols each ----
# Confirms each file = its own year, sane row counts, Rio values in {0,1,2}.
files <- list.files("data/raw/crs", pattern = "^CRS \\d{4} data\\.txt$",
                    full.names = TRUE)
for (f in files) {
  d <- fread(f, select = c("Year", "ClimateMitigation", "ClimateAdaptation"))
  cat(basename(f),
      "| rows:", nrow(d),
      "| year:", paste(unique(d$Year), collapse = ","),
      "| mitig:", paste(sort(unique(d$ClimateMitigation)), collapse = ","),
      "| adapt:", paste(sort(unique(d$ClimateAdaptation)), collapse = ","),
      "\n")
}
# ==============================================================================
# ---- SECTION 2: ND-GAIN ---- : read vulnerability & readiness + verification
# Source: gain-new.crc.nd.edu/about/download | extracted at data/raw/ndgain/
# CRITICAL: header = TRUE (default fread misreads header row as data → V1,V2,...)
# ==============================================================================

library(data.table)

vuln <- fread("data/raw/ndgain/resources/vulnerability/vulnerability.csv",
              header = TRUE)
readi <- fread("data/raw/ndgain/resources/readiness/readiness.csv",
               header = TRUE)

# ---- Checks ----
dim(vuln)          # 192 x 32
dim(readi)         # 192 x 32
names(vuln)[1:8]   # ISO3, Name, year columns
yrs <- as.numeric(names(vuln)[grepl("^\\d{4}$", names(vuln))])
range(yrs)         # 1995 2024
all(2010:2023 %in% yrs)   # TRUE
head(vuln[, 1:6], 3)

# readiness verification (2026-07-26)
all(as.character(2010:2023) %in% names(readi))      # TRUE
range(as.matrix(readi[, -(1:2)]), na.rm = TRUE)     # ~0.115–0.805 (0–1 scale)
readi[ISO3 %in% c("AFG", "NOR"), .(ISO3, `2015`)]   # NOR 0.797 >> AFG 0.239

# ==============================================================================
#  ---- SECTION 3: WGI ---- World Bank WGI: read & inspect
# File: wgidataset_with_sourcedata-2025.xlsx | 6 sheets = 6 indicators
# (va, pv, ge, rq, rl, cc) | LONG format | composite = mean of six (D5, pending)
# ==============================================================================

library(readxl)

excel_sheets("data/raw/wgi/wgidataset_with_sourcedata-2025.xlsx")

wgi_va <- read_excel("data/raw/wgi/wgidataset_with_sourcedata-2025.xlsx",
                     sheet = "va")

# ---- Checks ----
dim(wgi_va)        # ~5444 x 51
names(wgi_va)[1:9]

# ==============================================================================
# ---- SECTION 4: WORLD BANK ---- World Bank via WDI (DOWNLOAD ALREADY DONE 2026-07-16)
# Output on disk: data/raw/worldbank/wb_gdppc_pop_20260716.csv
# WDI() + write.csv() are COMMENTED OUT: re-running would overwrite the verified
# raw file with whatever WDI serves today. Uncomment only for a deliberate,
# dated re-download. options(timeout = 300) is the fallback for the 60s timeout.
# ==============================================================================

library(WDI)

# ---- One-time download (DO NOT RE-RUN — overwrites verified raw file) ----
# wb <- WDI(
#   indicator = c(gdp_pc_const2015usd = "NY.GDP.PCAP.KD",
#                 population           = "SP.POP.TOTL"),
#   start = 2010, end = 2023, extra = TRUE
# )
# write.csv(wb, "data/raw/worldbank/wb_gdppc_pop_20260716.csv", row.names = FALSE)

# ---- Read the saved raw file instead ----
wb <- fread("data/raw/worldbank/wb_gdppc_pop_20260716.csv")

# ---- Checks ----
nrow(wb)                          # 3710
length(unique(wb$iso3c))          # 261 (incl. WDI aggregates — filter at cleaning)
range(wb$year)                    # 2010 2023
colSums(is.na(wb[, c("gdp_pc_const2015usd", "population")]))  # gdp 129, pop 14


# ---- SECTION 5: CRS filtering decisions (D1/D2) ----
# Load only the columns needed to explore D1/D2, from 2023
crs23 <- fread("data/raw/crs/CRS 2023 data.txt",
               select = c("Year", "Bi_Multi", "Category",
                          "FlowName", "ClimateMitigation", "ClimateAdaptation",
                          "USD_Commitment_Defl"))
# D1/D2 stability check across all 14 years
files <- list.files("data/raw/crs", pattern = "^CRS \\d{4} data\\.txt$",
                    full.names = TRUE)

for (f in files) {
  d <- fread(f, select = c("Year", "Bi_Multi", "Category",
                           "ClimateMitigation", "ClimateAdaptation",
                           "USD_Commitment_Defl"))
  d[, cm := (ClimateMitigation %in% c(1, 2)) | (ClimateAdaptation %in% c(1, 2))]
  total   <- d[cm == TRUE, sum(USD_Commitment_Defl, na.rm = TRUE)]
  bil_oda <- d[cm == TRUE & Bi_Multi == 1 & Category == 10,
               sum(USD_Commitment_Defl, na.rm = TRUE)]
  cat(unique(d$Year),
      "| climate $bn:", round(total / 1000, 1),
      "| bil+ODA $bn:", round(bil_oda / 1000, 1),
      "| share:", round(100 * bil_oda / total, 1), "%\n")
}
# What values exist, and how common is each?
crs23[, .N, by = Bi_Multi][order(Bi_Multi)]
crs23[, .N, by = Category][order(Category)]
# Flag climate-marked rows: either marker is 1 (significant) or 2 (principal)
crs23[, climate_marked := (ClimateMitigation %in% c(1, 2)) |
        (ClimateAdaptation %in% c(1, 2))]

# Simple bilateral (1) vs multilateral (4) label; everything else "other"
crs23[, bi_group := fifelse(Bi_Multi == 1, "bilateral",
                            fifelse(Bi_Multi == 4, "multilateral", "other"))]

# ODA (10) vs non-ODA label
crs23[, oda_group := fifelse(Category == 10, "ODA", "non-ODA")]

# Among climate-marked rows only: count + total $ (deflated) by bucket
crs23[climate_marked == TRUE,
      .(rows = .N,
        usd_bn = round(sum(USD_Commitment_Defl, na.rm = TRUE) / 1000, 2)),
      by = .(bi_group, oda_group)][order(-usd_bn)]

# ---- Build DVs: prototype on 2023 first ----

# 1. Load only the columns we need
crs23 <- fread("data/raw/crs/CRS 2023 data.txt",
               select = c("Year", "RecipientCode", "RecipientName",
                          "Bi_Multi", "Category",
                          "ClimateMitigation", "ClimateAdaptation",
                          "USD_Commitment_Defl"))

# 2. Apply the decided filter: bilateral (1) + ODA (10)
crs23_f <- crs23[Bi_Multi == 1 & Category == 10]

# 3. Check what we kept
nrow(crs23)                                   # all rows
nrow(crs23_f)                                 # after filter
crs23_f[, round(sum(USD_Commitment_Defl, na.rm = TRUE) / 1000, 1)]  # $bn, all flows (not just climate)

# 4. Build the three principal-coded DV flags on the filtered data
crs23_f[, adapt_principal := ClimateAdaptation == 2]
crs23_f[, mitig_principal := ClimateMitigation == 2]
crs23_f[, total_climate_principal := (ClimateAdaptation == 2) | (ClimateMitigation == 2)]

# 5. Total $bn under each DV definition (principal coding), 2023
crs23_f[, .(
  adaptation_bn = round(sum(USD_Commitment_Defl[adapt_principal], na.rm = TRUE) / 1000, 1),
  mitigation_bn = round(sum(USD_Commitment_Defl[mitig_principal], na.rm = TRUE) / 1000, 1),
  total_bn      = round(sum(USD_Commitment_Defl[total_climate_principal], na.rm = TRUE) / 1000, 1)
)]
# 6. Aggregate to recipient country-year: the actual DV table
dv23 <- crs23_f[, .(
  adaptation = sum(USD_Commitment_Defl[adapt_principal], na.rm = TRUE),
  mitigation = sum(USD_Commitment_Defl[mitig_principal], na.rm = TRUE),
  total_climate = sum(USD_Commitment_Defl[total_climate_principal], na.rm = TRUE)
), by = .(RecipientCode, RecipientName, Year)]

# How many recipient countries, and the top 10 by total climate finance
nrow(dv23)
dv23[order(-total_climate)][1:10]

# How much 2023 climate finance is non-country-allocable? (D7 sizing)
# OECD recipient codes >= 9998 and regional aggregates have no ISO country.
# Quick flag: recipient names containing "regional", "unspecified", or "Bilateral"
dv23[, non_country := grepl("regional|unspecified|Bilateral", RecipientName,
                            ignore.case = TRUE)]

dv23[, .(
  n_entities = .N,
  total_climate_bn = round(sum(total_climate, na.rm = TRUE) / 1000, 2)
), by = non_country]
excel_sheets("data/raw/crs/DAC-CRS-CODES.xlsx")
recip_codes <- read_excel("data/raw/crs/DAC-CRS-CODES.xlsx", sheet = "Recipient")
dim(recip_codes)
names(recip_codes)
head(recip_codes, 20)
sum(is.na(recip_codes$ISOcode))
sum(!is.na(recip_codes$ISOcode))
recip_codes[, 11:13]
crosswalk <- recip_codes[, c("Recipient code", "Recipient name (EN)", "ISOcode")]
anyDuplicated(crosswalk$`Recipient code`)
crs23_iso <- merge(crs23_f, crosswalk, by.x = "RecipientCode", by.y = "Recipient code", all.x = TRUE)
nrow(crs23_f)
nrow(crs23_iso)
sum(is.na(crs23_iso$ISOcode))
unique(crs23_iso[is.na(crs23_iso$ISOcode), c("RecipientCode", "RecipientName", "Recipient name (EN)")])
recip_codes[recip_codes$`Recipient code` == 9998, ]
sum(crs23_f$RecipientCode == 9998)
sum(crs23_f$USD_Commitment_Defl[crs23_f$RecipientCode == 9998], na.rm = TRUE)
sum(!is.na(crs23_f$USD_Commitment_Defl[crs23_f$RecipientCode == 9998]))
recip_codes[grepl("Bilateral", recip_codes$`Recipient name (EN)`, ignore.case = TRUE), ]
summary(crs23_f$USD_Commitment_Defl[crs23_f$RecipientCode == 9998])
class(crs23_f$USD_Commitment_Defl)
dv23[RecipientCode == 9998, ]
crosswalk <- rbind(crosswalk, data.frame(`Recipient code` = 9998, `Recipient name (EN)` = "Bilateral, unspecified", ISOcode = NA, check.names = FALSE))
anyDuplicated(crosswalk$`Recipient code`)
crs23_iso <- merge(crs23_f, crosswalk, by.x = "RecipientCode", by.y = "Recipient code", all.x = TRUE)
nrow(crs23_iso) == nrow(crs23_f)
sum(is.na(crs23_iso$`Recipient name (EN)`))
length(unique(crs23_iso$RecipientCode[is.na(crs23_iso$ISOcode)]))
known_noncountry_codes <- crosswalk$`Recipient code`[is.na(crosswalk$ISOcode)]
length(known_noncountry_codes)
known_noncountry_codes
recip_codes[recip_codes$`Recipient code` == 998, ]

process_crs_year <- function(filepath) {
  
  d <- fread(filepath, select = c("Year", "RecipientCode", "RecipientName",
                                  "Bi_Multi", "Category",
                                  "ClimateMitigation", "ClimateAdaptation",
                                  "USD_Commitment_Defl"))
  
  d_f <- d[Bi_Multi == 1 & Category == 10]
  
  return(d_f)
}
test23 <- process_crs_year("data/raw/crs/CRS 2023 data.txt")
nrow(test23)

process_crs_year <- function(filepath) {
  
  d <- fread(filepath, select = c("Year", "RecipientCode", "RecipientName",
                                  "Bi_Multi", "Category",
                                  "ClimateMitigation", "ClimateAdaptation",
                                  "USD_Commitment_Defl"))
  
  d_f <- d[Bi_Multi == 1 & Category == 10]
  
  d_f[, adapt_principal := ClimateAdaptation == 2]
  d_f[, mitig_principal := ClimateMitigation == 2]
  d_f[, total_climate_principal := (ClimateAdaptation == 2) | (ClimateMitigation == 2)]
  
  return(d_f)
}
test23 <- process_crs_year("data/raw/crs/CRS 2023 data.txt")
identical(test23$adapt_principal, crs23_f$adapt_principal)
identical(test23$total_climate_principal, crs23_f$total_climate_principal)

process_crs_year <- function(filepath) {
  
  d <- fread(filepath, select = c("Year", "RecipientCode", "RecipientName",
                                  "Bi_Multi", "Category",
                                  "ClimateMitigation", "ClimateAdaptation",
                                  "USD_Commitment_Defl"))
  
  d_f <- d[Bi_Multi == 1 & Category == 10]
  
  d_f[, adapt_principal := ClimateAdaptation == 2]
  d_f[, mitig_principal := ClimateMitigation == 2]
  d_f[, total_climate_principal := (ClimateAdaptation == 2) | (ClimateMitigation == 2)]
  
  dv <- d_f[, .(
    adaptation = sum(USD_Commitment_Defl[adapt_principal], na.rm = TRUE),
    mitigation = sum(USD_Commitment_Defl[mitig_principal], na.rm = TRUE),
    total_climate = sum(USD_Commitment_Defl[total_climate_principal], na.rm = TRUE)
  ), by = .(RecipientCode, RecipientName, Year)]
  
  dv_iso <- merge(dv, crosswalk, by.x = "RecipientCode", by.y = "Recipient code", all.x = TRUE)
  
  unmatched  <- dv_iso$RecipientCode[is.na(dv_iso$ISOcode)]
  unexpected <- setdiff(unmatched, known_noncountry_codes)
  
  if (length(unexpected) > 0) {
    stop("Unexpected unmatched RecipientCode(s) in ", basename(filepath), ": ",
         paste(unexpected, collapse = ", "))
  }
  
  country  <- dv_iso[!is.na(ISOcode)]
  excluded <- dv_iso[is.na(ISOcode), .(RecipientCode, RecipientName, Year,
                                       adaptation, mitigation, total_climate)]
  
  return(list(country = country, excluded = excluded))
}
test23 <- process_crs_year("data/raw/crs/CRS 2023 data.txt")
nrow(test23$country)
nrow(test23$excluded)
round(sum(test23$excluded$total_climate) / 1000, 2)

crs_files <- list.files("data/raw/crs", pattern = "^CRS \\d{4} data\\.txt$", full.names = TRUE)
crs_files

d2010 <- fread("data/raw/crs/CRS 2010 data.txt", select = c("RecipientCode", "RecipientName"))
unique(d2010[RecipientCode %in% c(62, 258, 270, 329, 375, 376, 377, 382, 434, 460, 558, 831)])

mismatch_report <- list()

for (f in crs_files) {
  d <- fread(f, select = c("Year", "RecipientCode", "RecipientName"))
  codes_here <- unique(d$RecipientCode)
  unexpected <- setdiff(codes_here, crosswalk$`Recipient code`)
  unexpected <- setdiff(unexpected, known_noncountry_codes)
  if (length(unexpected) > 0) {
    yr <- unique(d$Year)
    names_here <- unique(d[RecipientCode %in% unexpected, .(RecipientCode, RecipientName)])
    mismatch_report[[as.character(yr)]] <- names_here
  }
}

mismatch_report
graduated_countries <- data.frame(
  `Recipient code` = c(62, 258, 270, 329, 375, 376, 377, 382, 434, 460, 558, 831),
  `Recipient name (EN)` = c("Croatia", "Mayotte", "Seychelles", "Barbados",
                            "Trinidad and Tobago", "Anguilla", "Antigua and Barbuda",
                            "Saint Kitts and Nevis", "Chile", "Uruguay", "Oman",
                            "Cook Islands"),
  ISOcode = c("HRV", "MYT", "SYC", "BRB", "TTO", "AIA", "ATG", "KNA", "CHL", "URY", "OMN", "COK"),
  check.names = FALSE
)

crosswalk <- recip_codes[, c("Recipient code", "Recipient name (EN)", "ISOcode")]

crosswalk <- rbind(
  crosswalk,
  data.frame(`Recipient code` = 9998, `Recipient name (EN)` = "Bilateral, unspecified",
             ISOcode = NA, check.names = FALSE),
  graduated_countries
)

nrow(crosswalk)
anyDuplicated(crosswalk$`Recipient code`)
length(mismatch_report)

all_years <- list()

for (f in crs_files) {
  
  result <- process_crs_year(f)
  yr <- unique(result$country$Year)
  
  all_years[[as.character(yr)]] <- result
  
  total_bn    <- sum(result$country$total_climate, result$excluded$total_climate) / 1000
  excluded_bn <- sum(result$excluded$total_climate) / 1000
  
  cat(yr,
      "| countries:", nrow(result$country),
      "| excluded entities:", nrow(result$excluded),
      "| excluded $bn:", round(excluded_bn, 2),
      "| excluded %:", round(100 * excluded_bn / total_bn, 1), "\n")
}

excluded_summary <- rbindlist(lapply(names(all_years), function(yr) {
  result <- all_years[[yr]]
  data.table(
    year = as.integer(yr),
    countries = nrow(result$country),
    excluded_entities = nrow(result$excluded),
    total_bn = round(sum(result$country$total_climate, result$excluded$total_climate) / 1000, 2),
    excluded_bn = round(sum(result$excluded$total_climate) / 1000, 2),
    excluded_pct = round(100 * sum(result$excluded$total_climate) /
                           sum(result$country$total_climate, result$excluded$total_climate), 1)
  )
}))

excluded_summary[order(year)]
dv_panel <- rbindlist(lapply(all_years, function(x) x$country))

nrow(dv_panel)
range(dv_panel$Year)
length(unique(dv_panel$ISOcode))
anyDuplicated(dv_panel[, .(ISOcode, Year)])
fwrite(dv_panel, "data/interim/crs_dv_panel_2010_2023.csv")

excluded_detail <- rbindlist(lapply(all_years, function(x) x$excluded))
fwrite(excluded_detail, "data/interim/crs_excluded_2010_2023.csv")
list.files("data/interim")
nrow(fread("data/interim/crs_dv_panel_2010_2023.csv"))
nrow(fread("data/interim/crs_excluded_2010_2023.csv"))
names(dv_panel)
names(vuln)[1:5]
names(wgi_va)
names(wb)
wgi_va %>%
  filter(Year >= 2010, Year <= 2023) %>%
  group_by(`Economy (code)`) %>%
  summarise(n_income_values = n_distinct(`Income classification`)) %>%
  count(n_income_values)
library(tidyverse)
library(data.table)
library(readxl)
library(janitor)
wgi_va %>%
  filter(`Economy (code)` == "IDN", Year >= 2010, Year <= 2023) %>%
  select(Year, `Income classification`)
dv_panel %>%
  filter(ISOcode %in% c("HRV","MYT","OMN","TTO","BRB","SYC","AIA","KNA",
                        "CHL","URY","COK","ATG")) %>%
  count(ISOcode, name = "n_years") %>%
  arrange(desc(n_years))

wb %>%
  filter(year >= 2010, year <= 2023) %>%
  group_by(iso3c) %>%
  summarise(n_income = n_distinct(income)) %>%
  count(n_income)
list.files("data/raw/wgi")
wgi_path <- "data/raw/wgi/wgidataset_with_sourcedata-2025.xlsx"
wgi_sheets <- c("va", "pv", "ge", "rq", "rl", "cc")

wgi_all <- map(wgi_sheets, function(sh) {
  read_excel(wgi_path, sheet = sh) %>%
    select(`Economy (code)`, `Economy (name)`, Year,
           `Governance dimension`,
           estimate = `Governance estimate (approx. -2.5 to +2.5)`)
}) %>%
  bind_rows()
nrow(wgi_all)
count(wgi_all, `Governance dimension`)
n_distinct(wgi_all$`Economy (code)`)
range(wgi_all$estimate, na.rm = TRUE)
wgi_wide <- wgi_all %>%
  select(-`Economy (name)`) %>%
  pivot_wider(names_from = `Governance dimension`,
              values_from = estimate)
nrow(wgi_wide)
sum(duplicated(wgi_wide[, c("Economy (code)", "Year")]))

wgi_panel <- filter(wgi_wide, Year >= 2010, Year <= 2023)
nrow(wgi_panel)
colSums(is.na(wgi_panel))
sum(complete.cases(wgi_panel[, c("va","pv","ge","rq","rl","cc")]))

panel_iso <- unique(dv_panel$ISOcode)

wgi_panel_sample <- filter(wgi_panel, `Economy (code)` %in% panel_iso)

nrow(wgi_panel_sample)
colSums(is.na(wgi_panel_sample))
sum(complete.cases(wgi_panel_sample[, c("va","pv","ge","rq","rl","cc")]))
wgi_panel_sample %>%
  filter(if_any(c(va, pv, ge, rq, rl, cc), is.na)) %>%
  count(`Economy (code)`, sort = TRUE)
setdiff(panel_iso, unique(wgi_panel$`Economy (code)`))

wgi_cor <- cor(wgi_panel_sample[, c("va","pv","ge","rq","rl","cc")],
               use = "pairwise.complete.obs")
round(wgi_cor, 2)
write.csv(round(wgi_cor, 2), "outputs/tables/wgi_correlation_matrix.csv")
wgi_composite <- wgi_wide %>%
  mutate(governance = rowMeans(cbind(va, pv, ge, rq, rl, cc)))
nrow(wgi_composite)
sum(is.na(wgi_composite$governance))
range(wgi_composite$governance, na.rm = TRUE)
wgi_composite %>%
  filter(`Economy (code)` == "IND", Year == 2015) %>%
  select(va, pv, ge, rq, rl, cc, governance)

wgi_composite %>%
  filter(`Economy (code)` == "AIA") %>%
  select(Year, va, pv, ge, rq, rl, cc, governance)
wgi_composite %>%
  filter(`Economy (code)` == "IND", Year == 2015) %>%
  pull(governance)
wgi_composite %>%
  filter(`Economy (code)` == "AIA", Year >= 2010, Year <= 2023) %>%
  mutate(n_missing = rowSums(is.na(cbind(va, pv, ge, rq, rl, cc)))) %>%
  select(Year, n_missing, governance) %>%
  print(n = 14)
dv_panel %>%
  as_tibble() %>%
  left_join(
    wgi_composite %>% select(ISOcode = `Economy (code)`, Year, governance),
    by = c("ISOcode", "Year")
  ) %>%
  summarise(n_rows = n(),
            n_gov_na = sum(is.na(governance)),
            pct_na = round(100 * mean(is.na(governance)), 1))
dv_panel %>%
  as_tibble() %>%
  left_join(
    wgi_composite %>% select(ISOcode = `Economy (code)`, Year, governance),
    by = c("ISOcode", "Year")
  ) %>%
  filter(is.na(governance)) %>%
  count(ISOcode, sort = TRUE)

vuln_long <- vuln %>%
  select(-Name) %>%
  pivot_longer(cols = -ISO3,
               names_to = "Year",
               values_to = "vulnerability") %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year >= 2010, Year <= 2023)
readi_long <- readi %>%
  select(-Name) %>%
  pivot_longer(cols = -ISO3,
               names_to = "Year",
               values_to = "readiness") %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year >= 2010, Year <= 2023)
nrow(vuln_long)
nrow(readi_long)
sum(duplicated(vuln_long[, c("ISO3", "Year")]))
sum(is.na(vuln_long$vulnerability))
sum(is.na(readi_long$readiness))
range(vuln_long$vulnerability, na.rm = TRUE)
range(readi_long$readiness, na.rm = TRUE)
setdiff(panel_iso, unique(vuln_long$ISO3))

vuln_long %>%
  filter(is.na(vulnerability)) %>%
  count(ISO3, name = "n_missing_years")
dv_panel %>%
  as_tibble() %>%
  left_join(vuln_long %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  left_join(readi_long %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  summarise(n_rows = n(),
            n_vuln_na = sum(is.na(vulnerability)),
            n_readi_na = sum(is.na(readiness)),
            pct_vuln_na = round(100 * mean(is.na(vulnerability)), 1))
dv_panel %>%
  as_tibble() %>%
  left_join(vuln_long %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  filter(is.na(vulnerability)) %>%
  count(ISOcode, sort = TRUE)

drop11 <- c("MSR","NIU","PSE","SHN","TKL","WLF","XKX","SSD","COK","AIA","MYT")

dv_panel %>%
  as_tibble() %>%
  mutate(dropped = ISOcode %in% drop11) %>%
  group_by(dropped) %>%
  summarise(n_rows = n(), total_bn = round(sum(total_climate) / 1000, 2)) %>%
  mutate(pct = round(100 * total_bn / sum(total_bn), 1))
dv_panel %>%
  as_tibble() %>%
  filter(ISOcode %in% drop11) %>%
  group_by(ISOcode) %>%
  summarise(years = n(), total_bn = round(sum(total_climate) / 1000, 2)) %>%
  arrange(desc(total_bn))
dv_panel %>%
  as_tibble() %>%
  summarise(n = n(),
            zero_total = sum(total_climate == 0),
            zero_adapt = sum(adaptation == 0),
            zero_mitig = sum(mitigation == 0))
wb_clean <- wb %>%
  select(ISOcode = iso3c, Year = year,
         gdp_pc = gdp_pc_const2015usd, population) %>%
  filter(ISOcode != "")

nrow(wb_clean)
n_distinct(wb_clean$ISOcode)
sum(duplicated(wb_clean[, c("ISOcode", "Year")]))

dv_panel %>%
  as_tibble() %>%
  left_join(wb_clean, by = c("ISOcode", "Year")) %>%
  summarise(n_rows = n(),
            gdp_na_all = sum(is.na(gdp_pc)),
            pop_na_all = sum(is.na(population)),
            gdp_na_kept = sum(is.na(gdp_pc) & !ISOcode %in% drop11),
            pop_na_kept = sum(is.na(population) & !ISOcode %in% drop11))

mrg_tmp <- dv_panel %>%
  as_tibble() %>%
  left_join(wb_clean, by = c("ISOcode", "Year")) %>%
  filter(!ISOcode %in% drop11)

nrow(mrg_tmp)
sum(is.na(mrg_tmp$gdp_pc))
sum(is.na(mrg_tmp$population))

mrg_tmp %>%
  filter(is.na(gdp_pc)) %>%
  count(ISOcode, name = "n_gdp_missing") %>%
  arrange(desc(n_gdp_missing)) %>%
  print(n = 30)
mrg_tmp %>%
  filter(ISOcode %in% c("PRK","ERI","YEM","DJI","SYR")) %>%
  mutate(gdp = ifelse(is.na(gdp_pc), "-", "y")) %>%
  select(ISOcode, Year, gdp) %>%
  pivot_wider(names_from = Year, values_from = gdp) %>%
  print(width = Inf)
# ---- SUPERSEDED 2026-07-31 — DO NOT RUN ----
# Pre-OGHIST merge (12 cols, no income_group). Replaced by the build below
# that joins oghist_ig. Retained as audit trail only.
# panel_merged <- dv_panel %>%
#   as_tibble() %>%
#   select(ISOcode, RecipientCode, RecipientName, Year,
#          adaptation, mitigation, total_climate) %>%
#   left_join(vuln_long  %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
#   left_join(readi_long %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
#   left_join(wgi_composite %>% select(ISOcode = `Economy (code)`, Year, governance),
#             by = c("ISOcode", "Year")) %>%
#   left_join(wb_clean, by = c("ISOcode", "Year"))
# nrow(panel_merged)
# ncol(panel_merged)
# names(panel_merged)
# sum(duplicated(panel_merged[, c("ISOcode", "Year")]))
# colSums(is.na(panel_merged))
# sum(complete.cases(panel_merged[, c("vulnerability","readiness","governance",
#                                     "gdp_pc","population")]))
# ---- One-time install (DO NOT RE-RUN) —  run late July 2026, exact date not recorded.----
# install.packages(c("fixest", "plm", "xgboost", "ranger", "shapviz",
#                    "rsample", "cluster", "factoextra", "shiny", "plotly"))
# renv::snapshot()

library(readxl)

# 1. What sheets does the file contain?
excel_sheets("data/raw/worldbank/OGHIST_2026_07_15.xlsx")
# 2. Read the first 15 rows RAW — no header, nothing skipped — to see the layout
read_excel("data/raw/worldbank/OGHIST_2026_07_15.xlsx",
           sheet     = "Country Analytical History",   # paste the exact name from step 1
           col_names = FALSE,
           n_max     = 15)
read_excel("data/raw/worldbank/OGHIST_2026_07_15.xlsx",
           sheet     = "Country Analytical History",
           col_names = FALSE,
           n_max     = 6) |>
  print(width = Inf)

path  <- "data/raw/worldbank/OGHIST_2026_07_15.xlsx"
sheet <- "Country Analytical History"

oghist_raw <- read_excel(path, sheet = sheet, skip = 4)
oghist_raw <- oghist_raw[-1, ]          # drop the "Data for calendar year:" row

names(oghist_raw)[1] <- "ISOcode"
names(oghist_raw)[2] <- "country"
dim(oghist_raw)
head(oghist_raw[, 1:2], 5)
tail(oghist_raw[, 1:2], 12)
sum(!is.na(oghist_raw$ISOcode))

dim(oghist_raw)
head(oghist_raw[, 1:2], 5)
tail(oghist_raw[, 1:2], 12)
sum(!is.na(oghist_raw$ISOcode))

oghist_clean <- oghist_raw %>%
  filter(!is.na(ISOcode))

nrow(oghist_clean)
sum(duplicated(oghist_clean$ISOcode))
oghist_clean$ISOcode[duplicated(oghist_clean$ISOcode)]

oghist_clean %>%
  select(FY10:FY23) %>%
  unlist() %>%
  unique() %>%
  sort()

sum(is.na(oghist_clean %>% select(FY10:FY23)))

oghist_na <- oghist_clean %>%
  select(ISOcode, FY10:FY23) %>%
  pivot_longer(cols = -ISOcode,
               names_to  = "fy",
               values_to = "ig") %>%
  filter(is.na(ig)) %>%
  count(ISOcode, name = "n_na_years")

oghist_na %>% print(n = 30)
sum(oghist_na$n_na_years)
intersect(oghist_na$ISOcode, panel_iso)

oghist_long <- oghist_clean %>%
  select(ISOcode, FY10:FY23) %>%
  pivot_longer(cols = -ISOcode,
               names_to  = "fy",
               values_to = "ig_raw") %>%
  mutate(Year = as.integer(sub("FY", "", fy)) + 2000)

nrow(oghist_long)

oghist_long %>%
  filter(ISOcode == "VEN") %>%
  select(Year, ig_raw) %>%
  print(n = 14)

oghist_long %>%
  filter(ISOcode %in% panel_iso, ig_raw == "..") %>%
  count(ISOcode, name = "n_unclassified") %>%
  arrange(desc(n_unclassified)) %>%
  print(n = 40)
nrow(oghist_long)
setdiff(panel_iso, oghist_clean$ISOcode)

oghist_ig <- oghist_long %>%
  mutate(income_group = case_when(
    ig_raw == "L"  ~ "Low",
    ig_raw == "LM" ~ "Lower middle",
    ig_raw == "UM" ~ "Upper middle",
    ig_raw == "H"  ~ "High",
    TRUE           ~ NA_character_
  )) %>%
  select(ISOcode, Year, income_group)

nrow(oghist_ig)
count(oghist_ig, income_group)
sum(duplicated(oghist_ig[, c("ISOcode", "Year")]))

panel_merged %>%
  left_join(oghist_ig, by = c("ISOcode", "Year")) %>%
  summarise(n_rows  = n(),
            n_ig_na = sum(is.na(income_group)))

panel_ig <- panel_merged %>%
  left_join(oghist_ig, by = c("ISOcode", "Year"))

panel_ig %>%
  filter(is.na(income_group)) %>%
  mutate(in_drop11 = ISOcode %in% drop11) %>%
  count(ISOcode, in_drop11, name = "n_ig_na") %>%
  arrange(desc(in_drop11), desc(n_ig_na)) %>%
  print(n = 20)

panel_ig %>%
  filter(ISOcode %in% c("VEN", "NRU", "TUV")) %>%
  group_by(ISOcode) %>%
  summarise(panel_years = n(),
            ig_missing  = sum(is.na(income_group)))

panel_merged <- dv_panel %>%
  as_tibble() %>%
  select(ISOcode, RecipientCode, RecipientName, Year,
         adaptation, mitigation, total_climate) %>%
  left_join(vuln_long  %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  left_join(readi_long %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  left_join(wgi_composite %>% select(ISOcode = `Economy (code)`, Year, governance),
            by = c("ISOcode", "Year")) %>%
  left_join(wb_clean, by = c("ISOcode", "Year")) %>%
  left_join(oghist_ig, by = c("ISOcode", "Year"))

nrow(panel_merged)
ncol(panel_merged)
sum(duplicated(panel_merged[, c("ISOcode", "Year")]))
colSums(is.na(panel_merged))
sum(complete.cases(panel_merged[, c("vulnerability","readiness","governance",
                                    "gdp_pc","population","income_group")]))
fwrite(panel_merged, "data/interim/panel_merged_2010_2023.csv")

chk <- fread("data/interim/panel_merged_2010_2023.csv")
dim(chk)

model_vars <- c("vulnerability", "readiness", "governance",
                "gdp_pc", "population", "income_group")

country_coverage <- panel_merged %>%
  mutate(complete_row = complete.cases(select(., all_of(model_vars)))) %>%
  group_by(ISOcode) %>%
  summarise(panel_years    = n(),
            complete_years = sum(complete_row),
            .groups = "drop") %>%
  arrange(complete_years)

nrow(country_coverage)
sum(country_coverage$complete_years)
sum(country_coverage$complete_years < 5)

drop_step6 <- country_coverage %>%
  filter(complete_years < 5) %>%
  pull(ISOcode)

country_coverage %>%
  filter(complete_years < 5) %>%
  mutate(in_drop11 = ISOcode %in% drop11) %>%
  arrange(desc(in_drop11), complete_years, ISOcode) %>%
  print(n = 20)

panel_merged %>%
  summarise(rows_dropped = sum(ISOcode %in% drop_step6))

country_coverage %>%
  filter(complete_years < 5) %>%
  summarise(complete_rows_lost = sum(complete_years))

panel_merged %>%
  filter(ISOcode %in% c("BRB", "HRV", "OMN", "TTO", "KNA")) %>%
  count(ISOcode, Year) %>%
  arrange(ISOcode, Year) %>%
  print(n = 20)

panel_analysis <- panel_merged %>%
  filter(!(ISOcode %in% drop_step6))

nrow(panel_analysis)
n_distinct(panel_analysis$ISOcode)
sum(complete.cases(panel_analysis[, model_vars]))
range(panel_analysis$Year)
sum(duplicated(panel_analysis[, c("ISOcode", "Year")]))
fwrite(panel_analysis, "data/interim/panel_analysis_2010_2023.csv")

chk2 <- fread("data/interim/panel_analysis_2010_2023.csv")
dim(chk2)

grep("USD", readLines("src/00_setup.R"), value = TRUE)
crs23_both <- fread("data/raw/crs/CRS 2023 data.txt",     # adjust to your actual filename
                    select = c("Year", "DonorName",
                               "USD_Commitment", "USD_Commitment_Defl"))

nrow(crs23_both)
crs23_both[, .(n = .N,
               identical_rows = sum(USD_Commitment == USD_Commitment_Defl, na.rm = TRUE),
               ratio_mean = mean(USD_Commitment_Defl / USD_Commitment, na.rm = TRUE))]
exists("crs23_both")   # should be TRUE
crs23_both[USD_Commitment > 0,
           .(n_nonzero      = .N,
             identical_rows = sum(USD_Commitment == USD_Commitment_Defl),
             sum_current    = sum(USD_Commitment, na.rm = TRUE),
             sum_defl       = sum(USD_Commitment_Defl, na.rm = TRUE),
             ratio          = sum(USD_Commitment_Defl, na.rm = TRUE) /
               sum(USD_Commitment, na.rm = TRUE))]
crs23_both[USD_Commitment > 0,
           .(n_rows           = .N,
             implied_deflator = sum(USD_Commitment,      na.rm = TRUE) /
               sum(USD_Commitment_Defl, na.rm = TRUE)),
           by = DonorName][order(-n_rows)][1:15]
file.info(list.files("data/raw/crs", full.names = TRUE))[, "mtime", drop = FALSE]
grep("WDI|indicator|NY.GDP", readLines("src/00_setup.R"), value = TRUE)

n_interior_na <- function(x) {
  if (all(is.na(x))) return(0L)
  first_obs <- min(which(!is.na(x)))
  last_obs  <- max(which(!is.na(x)))
  sum(is.na(x[first_obs:last_obs]))
}

interp_check <- panel_analysis %>%
  arrange(ISOcode, Year) %>%
  group_by(ISOcode) %>%
  summarise(
    vuln_na       = sum(is.na(vulnerability)),
    vuln_interior = n_interior_na(vulnerability),
    read_na       = sum(is.na(readiness)),
    read_interior = n_interior_na(readiness),
    gov_na        = sum(is.na(governance)),
    gov_interior  = n_interior_na(governance),
    .groups = "drop"
  )

colSums(interp_check[, -1])

str(panel_analysis)
panel_analysis %>%
  summarise(
    total_2010    = sum(total_climate[Year == 2010]),
    adapt_zeros   = sum(adaptation    == 0),
    mitig_zeros   = sum(mitigation    == 0),
    total_zeros   = sum(total_climate == 0),
    adapt_min_pos = min(adaptation[adaptation > 0]),
    total_min_pos = min(total_climate[total_climate > 0]),
    total_max     = max(total_climate)
  ) %>%
  glimpse()
# ---- SUPERSEDED 2026-07-31 — DO NOT RUN ----
# IHS + logs only. Superseded twice: by the income_group factor build, then
# by the centred build. Retained as audit trail only.
# panel_model <- panel_analysis %>%
#   mutate(
#     adaptation_usd    = adaptation    * 1e6,
#     mitigation_usd    = mitigation    * 1e6,
#     total_climate_usd = total_climate * 1e6,
#     
#     ihs_adaptation    = asinh(adaptation_usd),
#     ihs_mitigation    = asinh(mitigation_usd),
#     ihs_total         = asinh(total_climate_usd),
#     
#     ln_gdp_pc         = log(gdp_pc),
#     ln_pop            = log(as.numeric(population))
#   )
list(
  dims        = dim(panel_model),
  ihs_zeros   = c(adapt = sum(panel_model$ihs_adaptation == 0),
                  mitig = sum(panel_model$ihs_mitigation == 0),
                  total = sum(panel_model$ihs_total      == 0)),
  non_finite  = c(adapt = sum(!is.finite(panel_model$ihs_adaptation)),
                  mitig = sum(!is.finite(panel_model$ihs_mitigation)),
                  total = sum(!is.finite(panel_model$ihs_total))),
  nas         = c(ln_gdp_pc = sum(is.na(panel_model$ln_gdp_pc)),
                  ln_pop    = sum(is.na(panel_model$ln_pop))),
  turkey_2010 = round(unlist(panel_model[1, c("ihs_adaptation", "ihs_mitigation",
                                              "ihs_total", "ln_gdp_pc", "ln_pop")]), 4),
  ihs_range   = round(c(min_pos_adapt = min(panel_model$ihs_adaptation[panel_model$ihs_adaptation > 0]),
                        min_pos_total = min(panel_model$ihs_total[panel_model$ihs_total > 0]),
                        max_total     = max(panel_model$ihs_total)), 4)
)
# install.packages("fixest")   # run 2026-07-31


table(panel_model$income_group, useNA = "ifany")
# ---- SUPERSEDED 2026-07-31 — DO NOT RUN ----
# Adds income_group factor but not centring. Superseded by the centred build
# below. Retained as audit trail only.
# panel_model <- panel_analysis %>%
#   mutate(
#     adaptation_usd    = adaptation    * 1e6,
#     mitigation_usd    = mitigation    * 1e6,
#     total_climate_usd = total_climate * 1e6,
#     
#     ihs_adaptation    = asinh(adaptation_usd),
#     ihs_mitigation    = asinh(mitigation_usd),
#     ihs_total         = asinh(total_climate_usd),
#     
#     ln_gdp_pc         = log(gdp_pc),
#     ln_pop            = log(as.numeric(population)),
#     
#     income_group      = factor(income_group,
#                                levels = c("Low", "Lower middle",
#                                           "Upper middle", "High"))
#   )
m_phase1 <- feols(
  c(ihs_adaptation, ihs_mitigation, ihs_total) ~
    readiness + ln_gdp_pc + ln_pop +
    vulnerability * governance +
    vulnerability * income_group
  | ISOcode + Year,
  data    = panel_model,
  cluster = ~ISOcode
)

etable(m_phase1)

panel_model <- panel_analysis %>%
  mutate(
    adaptation_usd    = adaptation    * 1e6,
    mitigation_usd    = mitigation    * 1e6,
    total_climate_usd = total_climate * 1e6,
    
    ihs_adaptation    = asinh(adaptation_usd),
    ihs_mitigation    = asinh(mitigation_usd),
    ihs_total         = asinh(total_climate_usd),
    
    ln_gdp_pc         = log(gdp_pc),
    ln_pop            = log(as.numeric(population)),
    
    income_group      = factor(income_group,
                               levels = c("Low", "Lower middle",
                                          "Upper middle", "High")),
    
    vuln_c            = vulnerability - mean(vulnerability, na.rm = TRUE),
    gov_c             = governance    - mean(governance,    na.rm = TRUE)
  )
dim(panel_model)   # 1870 x 23
c(sum(panel_model$ihs_adaptation == 0),
  sum(panel_model$ihs_mitigation == 0),
  sum(panel_model$ihs_total == 0))   # 242 228 114
sum(is.na(panel_model$ln_gdp_pc))    # 9
range(panel_model$ihs_total)         # 0 to 23.4256
m_phase1_c <- feols(
  c(ihs_adaptation, ihs_mitigation, ihs_total) ~
    readiness + ln_gdp_pc + ln_pop +
    vuln_c * gov_c +
    vuln_c * income_group
  | ISOcode + Year,
  data    = panel_model,
  cluster = ~ISOcode
)

etable(m_phase1_c)
# install.packages("plm")      # run 2026-07-31
pdat <- pdata.frame(panel_model, index = c("ISOcode", "Year"))

fml_total <- ihs_total ~ readiness + ln_gdp_pc + ln_pop +
  vuln_c * gov_c +
  vuln_c * income_group

fe_total <- plm(fml_total, data = pdat, model = "within", effect = "twoways")

summary(fe_total)
sapply(c("tidyverse", "data.table", "WDI", "readxl", "janitor", "fixest", "plm",
         "xgboost", "ranger", "shapviz", "rsample", "cluster", "factoextra",
         "shiny", "plotly"),
       requireNamespace, quietly = TRUE)
renv::status()
renv::project()
.libPaths()
file.exists("renv.lock")
file.info("renv.lock")$size
lock <- renv::lockfile_read()
lock$R$Version
length(lock$Packages)
names(lock$Packages)
# renv::snapshot(type = "all")
lock <- renv::lockfile_read()
length(lock$Packages)

setup <- readLines("src/00_setup.R")
pm  <- grep("^panel_model <- ",  setup)
pmg <- grep("^panel_merged <- ", setup)
vin <- grep("^# Vintage",        setup)

data.frame(
  edit = c("Block C", "Block B", "Block A", "S4"),
  from = c(pm[2],    pm[1],     pmg[1],    vin),
  to   = c(pm[2]+16, pm[1]+12,  pmg[1]+15, vin)
)
sapply(c("panel_model", "pdat", "fml_total", "fe_total"), exists)

setup <- readLines("src/00_setup.R")
c(panel_model_builds  = length(grep("^panel_model <- ",  setup)),
  panel_merged_builds = length(grep("^panel_merged <- ", setup)))
re_total <- plm(fml_total, data = pdat, model = "random", effect = "twoways")
summary(re_total)

fml_yr <- ihs_total ~ readiness + ln_gdp_pc + ln_pop +
  vuln_c * gov_c +
  vuln_c * income_group +
  factor(Year)

fe_yr <- plm(fml_yr, data = pdat, model = "within",  effect = "individual")
# ---- FAILED BY DESIGN 2026-07-31 — DO NOT RUN ----
# RE with factor(Year) is impossible: Swamy-Arora's between regression takes
# country means of the year dummies (constant 1/14), collinear with the
# intercept. Kept as audit trail. Hausman resolved below via fe_ind/re_ind.
#re_yr <- plm(fml_yr, data = pdat, model = "random",  effect = "individual")

common <- intersect(names(coef(fe_total)), names(coef(fe_yr)))
round(cbind(two_way = coef(fe_total)[common],
            indiv_yr = coef(fe_yr)[common]), 6)
fml_ind <- ihs_total ~ readiness + ln_gdp_pc + ln_pop +
  vuln_c * gov_c +
  vuln_c * income_group

fe_ind <- plm(fml_ind, data = pdat, model = "within",  effect = "individual")
re_ind <- plm(fml_ind, data = pdat, model = "random",  effect = "individual")

ercomp(re_ind)
c(N = nobs(fe_ind), n = pdim(fe_ind)$nT$n)

h_classic <- phtest(fe_ind, re_ind)
h_classic



levels(panel_model$income_group)

panel_h <- panel_model
levels(panel_h$income_group) <- c("Low", "LowerMid", "UpperMid", "High")
pdat_h  <- pdata.frame(panel_h, index = c("ISOcode", "Year"))
panel_h <- panel_model %>%
  mutate(income_group = factor(
    recode(as.character(income_group),
           "Low" = "Low", "Lower middle" = "LowerMid",
           "Upper middle" = "UpperMid", "High" = "High"),
    levels = c("Low", "LowerMid", "UpperMid", "High")))

pdat_h <- pdata.frame(panel_h, index = c("ISOcode", "Year"))
fe_h <- plm(fml_ind, data = pdat_h, model = "within", effect = "individual")
all.equal(unname(coef(fe_h)), unname(coef(fe_ind)))   # TRUE
fe_h <- plm(fml_ind, data = pdat_h, model = "within", effect = "individual")
all.equal(unname(coef(fe_h)), unname(coef(fe_ind)))
h_robust <- phtest(fml_ind, data = pdat_h, method = "aux", vcov = vcovHC)
h_robust

phtest(fml_ind, data = pdat_h, method = "aux", vcov = vcovHC)

setup <- readLines("src/00_setup.R")
c(model_builds  = length(grep("^panel_model <- ",  setup)),
  merged_builds = length(grep("^panel_merged <- ", setup)),
  live_renv     = length(grep("^renv::",           setup)),
  banners       = length(grep("SUPERSEDED",        setup)))

setup <- readLines("src/00_setup.R")
c(length(grep("^panel_model <- ", setup)), length(grep("^panel_merged <- ", setup)))

process_crs_year <- function(filepath) {
  
  d <- fread(filepath, select = c("Year", "RecipientCode", "RecipientName",
                                  "Bi_Multi", "Category",
                                  "ClimateMitigation", "ClimateAdaptation",
                                  "USD_Commitment_Defl"))
  
  d_f <- d[Bi_Multi == 1 & Category == 10]
  
  d_f[, adapt_principal         := ClimateAdaptation == 2]
  d_f[, mitig_principal         := ClimateMitigation == 2]
  d_f[, total_climate_principal := (ClimateAdaptation == 2) | (ClimateMitigation == 2)]
  
  d_f[, adapt_incl_sig          := ClimateAdaptation %in% c(1, 2)]
  d_f[, mitig_incl_sig          := ClimateMitigation %in% c(1, 2)]
  d_f[, total_climate_incl_sig  := (ClimateAdaptation %in% c(1, 2)) |
        (ClimateMitigation %in% c(1, 2))]
  
  dv <- d_f[, .(
    adaptation        = sum(USD_Commitment_Defl[adapt_principal],         na.rm = TRUE),
    mitigation        = sum(USD_Commitment_Defl[mitig_principal],         na.rm = TRUE),
    total_climate     = sum(USD_Commitment_Defl[total_climate_principal], na.rm = TRUE),
    adaptation_sig    = sum(USD_Commitment_Defl[adapt_incl_sig],          na.rm = TRUE),
    mitigation_sig    = sum(USD_Commitment_Defl[mitig_incl_sig],          na.rm = TRUE),
    total_climate_sig = sum(USD_Commitment_Defl[total_climate_incl_sig],  na.rm = TRUE)
  ), by = .(RecipientCode, RecipientName, Year)]
  
  dv_iso <- merge(dv, crosswalk, by.x = "RecipientCode", by.y = "Recipient code", all.x = TRUE)
  
  unmatched  <- dv_iso$RecipientCode[is.na(dv_iso$ISOcode)]
  unexpected <- setdiff(unmatched, known_noncountry_codes)
  
  if (length(unexpected) > 0) {
    stop("Unexpected unmatched RecipientCode(s) in ", basename(filepath), ": ",
         paste(unexpected, collapse = ", "))
  }
  
  country  <- dv_iso[!is.na(ISOcode)]
  excluded <- dv_iso[is.na(ISOcode), .(RecipientCode, RecipientName, Year,
                                       adaptation, mitigation, total_climate,
                                       adaptation_sig, mitigation_sig, total_climate_sig)]
  
  return(list(country = country, excluded = excluded))
}
if (exists("d_f")) rm(d_f)

test23 <- process_crs_year("data/raw/crs/CRS 2023 data.txt")
names(test23$country)

test23$country[, .(
  adapt_p = round(sum(adaptation)/1000, 1),
  adapt_s = round(sum(adaptation_sig)/1000, 1),
  tot_p   = round(sum(total_climate)/1000, 1),
  tot_s   = round(sum(total_climate_sig)/1000, 1)
)]

old_dv <- fread("data/interim/crs_dv_panel_2010_2023.csv")
setorder(old_dv, ISOcode, Year)
nrow(old_dv)
all_years <- list()

for (f in crs_files) {
  
  result <- process_crs_year(f)
  yr <- unique(result$country$Year)
  
  all_years[[as.character(yr)]] <- result
  
  total_bn    <- sum(result$country$total_climate, result$excluded$total_climate) / 1000
  excluded_bn <- sum(result$excluded$total_climate) / 1000
  
  cat(yr,
      "| countries:", nrow(result$country),
      "| excluded entities:", nrow(result$excluded),
      "| excluded $bn:", round(excluded_bn, 2),
      "| excluded %:", round(100 * excluded_bn / total_bn, 1), "\n")
}
dv_panel <- rbindlist(lapply(all_years, function(x) x$country))
new_dv <- copy(dv_panel)
setorder(new_dv, ISOcode, Year)

c(rows_old = nrow(old_dv), rows_new = nrow(new_dv))
all.equal(old_dv$adaptation,    new_dv$adaptation)
all.equal(old_dv$mitigation,    new_dv$mitigation)
all.equal(old_dv$total_climate, new_dv$total_climate)

fwrite(dv_panel, "data/interim/crs_dv_panel_2010_2023.csv")

excluded_detail <- rbindlist(lapply(all_years, function(x) x$excluded))
fwrite(excluded_detail, "data/interim/crs_excluded_2010_2023.csv")

names(dv_panel)
panel_merged <- dv_panel %>%
  as_tibble() %>%
  select(ISOcode, RecipientCode, RecipientName, Year,
         adaptation, mitigation, total_climate,
         adaptation_sig, mitigation_sig, total_climate_sig) %>%
  left_join(vuln_long  %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  left_join(readi_long %>% rename(ISOcode = ISO3), by = c("ISOcode", "Year")) %>%
  left_join(wgi_composite %>% select(ISOcode = `Economy (code)`, Year, governance),
            by = c("ISOcode", "Year")) %>%
  left_join(wb_clean, by = c("ISOcode", "Year")) %>%
  left_join(oghist_ig, by = c("ISOcode", "Year"))

nrow(panel_merged)
ncol(panel_merged)
sum(duplicated(panel_merged[, c("ISOcode", "Year")]))
sum(complete.cases(panel_merged[, c("vulnerability","readiness","governance",
                                    "gdp_pc","population","income_group")]))
fwrite(panel_merged, "data/interim/panel_merged_2010_2023.csv")
panel_analysis <- panel_merged %>%
  filter(!(ISOcode %in% drop_step6))

nrow(panel_analysis)
n_distinct(panel_analysis$ISOcode)
sum(complete.cases(panel_analysis[, model_vars]))
panel_model <- panel_analysis %>%
  mutate(
    adaptation_usd        = adaptation        * 1e6,
    mitigation_usd        = mitigation        * 1e6,
    total_climate_usd     = total_climate     * 1e6,
    adaptation_sig_usd    = adaptation_sig    * 1e6,
    mitigation_sig_usd    = mitigation_sig    * 1e6,
    total_climate_sig_usd = total_climate_sig * 1e6,
    
    ihs_adaptation        = asinh(adaptation_usd),
    ihs_mitigation        = asinh(mitigation_usd),
    ihs_total             = asinh(total_climate_usd),
    ihs_adaptation_sig    = asinh(adaptation_sig_usd),
    ihs_mitigation_sig    = asinh(mitigation_sig_usd),
    ihs_total_sig         = asinh(total_climate_sig_usd),
    
    ln_gdp_pc             = log(gdp_pc),
    ln_pop                = log(as.numeric(population)),
    
    income_group          = factor(income_group,
                                   levels = c("Low", "Lower middle",
                                              "Upper middle", "High")),
    
    vuln_c                = vulnerability - mean(vulnerability, na.rm = TRUE),
    gov_c                 = governance    - mean(governance,    na.rm = TRUE)
  )
m_phase1_c <- feols(
  c(ihs_adaptation, ihs_mitigation, ihs_total) ~
    readiness + ln_gdp_pc + ln_pop +
    vuln_c * gov_c +
    vuln_c * income_group
  | ISOcode + Year,
  data    = panel_model,
  cluster = ~ISOcode
)

etable(m_phase1_c)
m_rob1 <- feols(
  c(ihs_adaptation_sig, ihs_mitigation_sig, ihs_total_sig) ~
    readiness + ln_gdp_pc + ln_pop +
    vuln_c * gov_c +
    vuln_c * income_group
  | ISOcode + Year,
  data    = panel_model,
  cluster = ~ISOcode
)

etable(m_phase1_c, m_rob1)
sapply(panel_model[, c("adaptation_usd", "mitigation_usd", "total_climate_usd")],
       quantile, probs = c(0, 0.01, 0.99, 1), na.rm = TRUE)
winsorise <- function(x, p = 0.01) {
  lo <- quantile(x, p,     na.rm = TRUE)
  hi <- quantile(x, 1 - p, na.rm = TRUE)
  pmin(pmax(x, lo), hi)
}

panel_model <- panel_analysis %>%
  mutate(
    adaptation_usd        = adaptation        * 1e6,
    mitigation_usd        = mitigation        * 1e6,
    total_climate_usd     = total_climate     * 1e6,
    adaptation_sig_usd    = adaptation_sig    * 1e6,
    mitigation_sig_usd    = mitigation_sig    * 1e6,
    total_climate_sig_usd = total_climate_sig * 1e6,
    
    adaptation_w_usd      = winsorise(adaptation_usd),
    mitigation_w_usd      = winsorise(mitigation_usd),
    total_climate_w_usd   = winsorise(total_climate_usd),
    
    ihs_adaptation        = asinh(adaptation_usd),
    ihs_mitigation        = asinh(mitigation_usd),
    ihs_total             = asinh(total_climate_usd),
    ihs_adaptation_sig    = asinh(adaptation_sig_usd),
    ihs_mitigation_sig    = asinh(mitigation_sig_usd),
    ihs_total_sig         = asinh(total_climate_sig_usd),
    ihs_adaptation_w      = asinh(adaptation_w_usd),
    ihs_mitigation_w      = asinh(mitigation_w_usd),
    ihs_total_w           = asinh(total_climate_w_usd),
    
    ln_gdp_pc             = log(gdp_pc),
    ln_pop                = log(as.numeric(population)),
    
    income_group          = factor(income_group,
                                   levels = c("Low", "Lower middle",
                                              "Upper middle", "High")),
    
    vuln_c                = vulnerability - mean(vulnerability, na.rm = TRUE),
    gov_c                 = governance    - mean(governance,    na.rm = TRUE)
  )

c(adapt_capped = sum(panel_model$adaptation_w_usd    != panel_model$adaptation_usd,    na.rm = TRUE),
  mitig_capped = sum(panel_model$mitigation_w_usd    != panel_model$mitigation_usd,    na.rm = TRUE),
  total_capped = sum(panel_model$total_climate_w_usd != panel_model$total_climate_usd, na.rm = TRUE))
m_rob4 <- feols(
  c(ihs_adaptation_w, ihs_mitigation_w, ihs_total_w) ~
    readiness + ln_gdp_pc + ln_pop +
    vuln_c * gov_c +
    vuln_c * income_group
  | ISOcode + Year,
  data    = panel_model,
  cluster = ~ISOcode
)

etable(m_phase1_c, m_rob4)
gap_check <- panel_analysis %>%
  group_by(ISOcode) %>%
  summarise(n_years = n(),
            span    = max(Year) - min(Year) + 1,
            .groups = "drop") %>%
  mutate(has_gap = n_years < span)

sum(gap_check$has_gap)
table(gap_check$n_years)

lagged_predictors <- panel_model %>%
  select(ISOcode, Year, readiness, ln_gdp_pc, ln_pop,
         vuln_c, gov_c, income_group) %>%
  mutate(Year = Year + 1) %>%
  rename(readiness_lag    = readiness,
         ln_gdp_pc_lag    = ln_gdp_pc,
         ln_pop_lag       = ln_pop,
         vuln_c_lag       = vuln_c,
         gov_c_lag        = gov_c,
         income_group_lag = income_group)

panel_lag <- panel_model %>%
  left_join(lagged_predictors, by = c("ISOcode", "Year"))
c(rows = nrow(panel_lag),
  with_lag = sum(!is.na(panel_lag$gov_c_lag)))

panel_lag %>%
  filter(ISOcode == "IND") %>%
  select(Year, gov_c, gov_c_lag) %>%
  head(4)
m_rob2 <- feols(
  c(ihs_adaptation, ihs_mitigation, ihs_total) ~
    readiness_lag + ln_gdp_pc_lag + ln_pop_lag +
    vuln_c_lag * gov_c_lag +
    vuln_c_lag * income_group_lag
  | ISOcode + Year,
  data    = panel_lag,
  cluster = ~ISOcode
)

etable(m_phase1_c, m_rob2)
# ==== PHASE 2, STEP 1: modelling frame + grouped 5-fold assignment ====
set.seed(20260805)

p2_features <- c("vulnerability", "readiness", "ln_pop", "ln_gdp_pc")

p2_targets  <- c("ihs_adaptation",     "ihs_mitigation",     "ihs_total",
                 "ihs_adaptation_sig", "ihs_mitigation_sig", "ihs_total_sig")

panel_p2 <- panel_model %>%
  select(ISOcode, Year, all_of(p2_features), all_of(p2_targets)) %>%
  filter(if_all(all_of(p2_features), ~ !is.na(.x)))

p2_countries <- sort(unique(panel_p2$ISOcode))

p2_folds <- tibble(
  ISOcode = sample(p2_countries),
  fold    = rep_len(1:5, length(p2_countries))
)

panel_p2 <- panel_p2 %>% left_join(p2_folds, by = "ISOcode")
# ---- Phase 2 step 1 sanity checks ----
dim(panel_p2)
length(p2_countries)
sum(is.na(panel_p2))
table(p2_folds$fold)
table(panel_p2$fold)
panel_p2 %>% count(ISOcode, fold) %>% count(ISOcode) %>% filter(n > 1) %>% nrow()

oof_predict <- function(data, target, features, fit_predict) {
  
  preds <- rep(NA_real_, nrow(data))
  
  for (k in sort(unique(data$fold))) {
    in_test <- data$fold == k
    preds[in_test] <- fit_predict(data[!in_test, ], data[in_test, ], target, features)
  }
  
  preds
}
fp_lm <- function(train, test, target, features) {
  fml <- as.formula(paste(target, "~", paste(features, collapse = " + ")))
  m   <- lm(fml, data = train)
  as.numeric(predict(m, newdata = test))
}
# ---- Phase 2 step 2: linear baseline, out-of-fold, ihs_total ----
sd(panel_p2$ihs_total)

pred_lm_total <- oof_predict(panel_p2, "ihs_total", p2_features, fp_lm)

sum(is.na(pred_lm_total))
oof_metrics <- function(actual, predicted) { resid <- actual - predicted; c(rmse = sqrt(mean(resid^2)), r2 = 1 - sum(resid^2) / sum((actual - mean(actual))^2)) }
oof_metrics(panel_p2$ihs_total, pred_lm_total)

# ---- Phase 2 step 2b: linear baseline, all six targets ----
baseline_lm <- bind_rows(lapply(p2_targets, function(tg) {
  p <- oof_predict(panel_p2, tg, p2_features, fp_lm)
  m <- oof_metrics(panel_p2[[tg]], p)
  tibble(target    = tg,
         sd_target = sd(panel_p2[[tg]]),
         rmse      = unname(m["rmse"]),
         r2        = unname(m["r2"]))
}))

baseline_lm

fp_rf <- function(train, test, target, features) { fml <- as.formula(paste(target, "~", paste(features, collapse = " + "))); m <- ranger(fml, data = train, num.trees = 500, mtry = 2, min.node.size = 5, seed = 20260805); as.numeric(predict(m, data = test)$predictions) }
exists("fp_rf")
pred_rf_total <- oof_predict(panel_p2, "ihs_total", p2_features, fp_rf)
sum(is.na(pred_rf_total))
oof_metrics(panel_p2$ihs_total, pred_rf_total)
# ---- Phase 2 step 3: Random Forest, all six targets ----
rf_oof <- bind_rows(lapply(p2_targets, function(tg) {
  p <- oof_predict(panel_p2, tg, p2_features, fp_rf)
  m <- oof_metrics(panel_p2[[tg]], p)
  tibble(target = tg, rmse_rf = unname(m["rmse"]), r2_rf = unname(m["r2"]))
}))

left_join(baseline_lm, rf_oof, by = "target") %>%
  mutate(r2_gain = r2_rf - r2)
# ---- Phase 2 step 3b: EXPLORATORY hyperparameter sweep, ihs_total only ----
# NOT a reportable result — selects on outer folds. Used only to locate the grid.
rf_sweep <- bind_rows(lapply(c(2, 4), function(mt) {
  bind_rows(lapply(c(5, 20, 50, 100, 200), function(mn) {
    fp <- function(train, test, target, features) { fml <- as.formula(paste(target, "~", paste(features, collapse = " + "))); m <- ranger(fml, data = train, num.trees = 500, mtry = mt, min.node.size = mn, seed = 20260805); as.numeric(predict(m, data = test)$predictions) }
    p <- oof_predict(panel_p2, "ihs_total", p2_features, fp)
    tibble(mtry = mt, min_node = mn,
           r2 = unname(oof_metrics(panel_p2$ihs_total, p)["r2"]))
  }))
}))

rf_sweep %>% arrange(desc(r2))
# ---- Phase 2 step 3c: EXPLORATORY XGBoost sweep, ihs_total only ----
# NOT a reportable result — selects on outer folds. Locating the grid only.
xgb_sweep <- bind_rows(lapply(c(1, 2, 3, 4), function(md) {
  bind_rows(lapply(c(5, 20, 50), function(mc) {
    fp <- function(train, test, target, features) { dtr <- xgb.DMatrix(data = as.matrix(train[, features]), label = train[[target]]); m <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.05, max_depth = md, min_child_weight = mc, subsample = 0.8, colsample_bytree = 0.8), data = dtr, nrounds = 300, verbose = 0); as.numeric(predict(m, as.matrix(test[, features]))) }
    p <- oof_predict(panel_p2, "ihs_total", p2_features, fp)
    tibble(max_depth = md, min_child = mc,
           r2 = unname(oof_metrics(panel_p2$ihs_total, p)["r2"]))
  }))
}))

xgb_sweep %>% arrange(desc(r2))
inner_tune <- function(train, target, features, grid, fit_predict) {
  scores <- numeric(nrow(grid))
  for (g in seq_len(nrow(grid))) {
    preds <- rep(NA_real_, nrow(train))
    for (k in sort(unique(train$inner_fold))) {
      it <- train$inner_fold == k
      preds[it] <- fit_predict(train[!it, ], train[it, ], target, features, grid[g, ])
    }
    scores[g] <- mean((train[[target]] - preds)^2)
  }
  grid[which.min(scores), ]
}
nested_oof <- function(data, target, features, grid, fit_predict, seed = 20260805) {
  preds  <- rep(NA_real_, nrow(data))
  chosen <- vector("list", length(unique(data$fold)))
  for (k in sort(unique(data$fold))) {
    in_test <- data$fold == k
    train   <- data[!in_test, ]
    set.seed(seed + k)
    tc <- sort(unique(train$ISOcode))
    train <- left_join(train,
                       tibble(ISOcode = sample(tc), inner_fold = rep_len(1:5, length(tc))),
                       by = "ISOcode")
    best <- inner_tune(train, target, features, grid, fit_predict)
    preds[in_test] <- fit_predict(train, data[in_test, ], target, features, best)
    chosen[[k]] <- tibble(fold = k) %>% bind_cols(best)
  }
  list(pred = preds, chosen = bind_rows(chosen))
}
fp_rf_p <- function(train, test, target, features, p) { fml <- as.formula(paste(target, "~", paste(features, collapse = " + "))); m <- ranger(fml, data = train, num.trees = 500, mtry = p$mtry, min.node.size = p$min_node, seed = 20260805); as.numeric(predict(m, data = test)$predictions) }
grid_rf <- expand_grid(mtry = c(1, 2, 3), min_node = c(20, 50, 100, 200))
exists("inner_tune"); exists("nested_oof"); exists("fp_rf_p"); dim(grid_rf)

rf_nested_total <- nested_oof(panel_p2, "ihs_total", p2_features, grid_rf, fp_rf_p)

sum(is.na(rf_nested_total$pred))
rf_nested_total$chosen
oof_metrics(panel_p2$ihs_total, rf_nested_total$pred)

fp_xgb_p <- function(train, test, target, features, p) { dtr <- xgb.DMatrix(data = as.matrix(train[, features]), label = train[[target]]); m <- xgb.train(params = list(objective = "reg:squarederror", eta = p$eta, max_depth = p$max_depth, min_child_weight = p$min_child, subsample = 0.8, colsample_bytree = 0.8), data = dtr, nrounds = p$nrounds, verbose = 0); as.numeric(predict(m, as.matrix(test[, features]))) }
grid_xgb <- expand_grid(max_depth = c(1, 2, 3), min_child = c(20, 50), eta = c(0.03, 0.1), nrounds = c(300, 600))
dim(grid_xgb)

xgb_nested_total <- nested_oof(panel_p2, "ihs_total", p2_features, grid_xgb, fp_xgb_p)

sum(is.na(xgb_nested_total$pred))
xgb_nested_total$chosen
oof_metrics(panel_p2$ihs_total, xgb_nested_total$pred)
grid_xgb2 <- expand_grid(max_depth = c(1, 2), min_child = c(20, 50), eta = c(0.01, 0.03), nrounds = c(150, 300, 600))
dim(grid_xgb2)

xgb_nested_total2 <- nested_oof(panel_p2, "ihs_total", p2_features, grid_xgb2, fp_xgb_p)

sum(is.na(xgb_nested_total2$pred))
xgb_nested_total2$chosen
oof_metrics(panel_p2$ihs_total, xgb_nested_total2$pred)
dim(grid_xgb2)

xgb_nested_total2 <- nested_oof(panel_p2, "ihs_total", p2_features, grid_xgb2, fp_xgb_p)

sum(is.na(xgb_nested_total2$pred))
xgb_nested_total2$chosen
oof_metrics(panel_p2$ihs_total, xgb_nested_total2$pred)
# ---- Phase 2 step 5: nested comparison, all six targets ----
p2_fits <- lapply(p2_targets, function(tg) {
  list(target = tg,
       lm  = oof_predict(panel_p2, tg, p2_features, fp_lm),
       rf  = nested_oof(panel_p2, tg, p2_features, grid_rf,   fp_rf_p),
       xgb = nested_oof(panel_p2, tg, p2_features, grid_xgb2, fp_xgb_p))
})
names(p2_fits) <- p2_targets
model_compare <- bind_rows(lapply(p2_fits, function(f) {
  a <- panel_p2[[f$target]]
  tibble(target = f$target,
         r2_lm  = unname(oof_metrics(a, f$lm)["r2"]),
         r2_rf  = unname(oof_metrics(a, f$rf$pred)["r2"]),
         r2_xgb = unname(oof_metrics(a, f$xgb$pred)["r2"]))
}))

model_compare %>% print(width = Inf)
# ---- Phase 2 step 6: does averaging beat its members? ----
ens_compare <- bind_rows(lapply(p2_fits, function(f) {
  a    <- panel_p2[[f$target]]
  ens2 <- (f$rf$pred + f$xgb$pred) / 2
  ens3 <- (f$rf$pred + f$xgb$pred + f$lm) / 3
  tibble(target = f$target,
         r2_lm   = unname(oof_metrics(a, f$lm)["r2"]),
         r2_rf   = unname(oof_metrics(a, f$rf$pred)["r2"]),
         r2_xgb  = unname(oof_metrics(a, f$xgb$pred)["r2"]),
         r2_ens2 = unname(oof_metrics(a, ens2)["r2"]),
         r2_ens3 = unname(oof_metrics(a, ens3)["r2"]))
}))

ens_compare %>% print(width = Inf)
# ---- Phase 2 step 7: the Justice Gap Metric ----
justice_gap <- bind_rows(lapply(p2_fits, function(f) {
  tibble(ISOcode    = panel_p2$ISOcode,
         Year       = panel_p2$Year,
         target     = f$target,
         actual_ihs = panel_p2[[f$target]],
         pred_ens2  = (f$rf$pred + f$xgb$pred) / 2,
         pred_ens3  = (f$rf$pred + f$xgb$pred + f$lm) / 3)
})) %>%
  mutate(gap_ens3 = pred_ens3 - actual_ihs,
         gap_ens2 = pred_ens2 - actual_ihs)
nrow(justice_gap)

justice_gap %>%
  group_by(target) %>%
  summarise(mean_gap  = mean(gap_ens3),
            sd_gap    = sd(gap_ens3),
            pct_under = mean(gap_ens3 > 0) * 100)
justice_gap %>%
  mutate(zero_flow = actual_ihs == 0) %>%
  group_by(target, zero_flow) %>%
  summarise(n          = n(),
            mean_gap   = mean(gap_ens3),
            median_gap = median(gap_ens3),
            .groups    = "drop") %>%
  print(n = 12)

justice_gap <- justice_gap %>%
  mutate(pred_usd   = sinh(pred_ens3),
         actual_usd = sinh(actual_ihs),
         gap_usd    = pred_usd - actual_usd)
gap_by_country <- justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(ISOcode) %>%
  summarise(mean_gap_ihs  = mean(gap_ens3),
            total_gap_usd = sum(gap_usd),
            n_zero        = sum(actual_ihs == 0),
            .groups       = "drop")

gap_by_country %>% arrange(desc(mean_gap_ihs))  %>% slice_head(n = 10)
gap_by_country %>% arrange(desc(total_gap_usd)) %>% slice_head(n = 10)
justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(Year) %>%
  summarise(gap_usd_bn  = sum(gap_usd) / 1e9,
            pred_usd_bn = sum(pred_usd) / 1e9,
            act_usd_bn  = sum(actual_usd) / 1e9,
            .groups     = "drop") %>%
  print(n = 14)
# ---- Phase 2 step 8: share-based need allocation ----
justice_gap <- justice_gap %>%
  mutate(pred_raw = pmax(sinh(pred_ens3), 0)) %>%
  group_by(target, Year) %>%
  mutate(need_share    = pred_raw / sum(pred_raw),
         need_usd      = need_share * sum(actual_usd),
         gap_usd_share = need_usd - actual_usd) %>%
  ungroup()
# --- verification ---
sum(sinh(justice_gap$pred_ens3) < 0)

justice_gap %>%
  group_by(target, Year) %>%
  summarise(share_sum = sum(need_share),
            gap_sum   = sum(gap_usd_share),
            .groups   = "drop") %>%
  summarise(min_share_sum = min(share_sum),
            max_share_sum = max(share_sum),
            max_abs_gap   = max(abs(gap_sum)))
# --- concentration, and the RQ4 headline ---
justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(Year) %>%
  summarise(top10_actual_pct = sum(sort(actual_usd, decreasing = TRUE)[1:10]) / sum(actual_usd) * 100,
            top10_need_pct   = sum(sort(need_usd,   decreasing = TRUE)[1:10]) / sum(need_usd)   * 100,
            redistrib_bn     = sum(gap_usd_share[gap_usd_share > 0]) / 1e9,
            .groups          = "drop") %>%
  print(n = 14)
justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(Year) %>%
  summarise(redistrib_bn  = sum(gap_usd_share[gap_usd_share > 0]) / 1e9,
            redistrib_pct = sum(gap_usd_share[gap_usd_share > 0]) / sum(actual_usd) * 100,
            .groups       = "drop") %>%
  print(n = 14)
justice_gap %>%
  filter(target == "ihs_total", Year == 2023) %>%
  arrange(desc(actual_usd)) %>%
  transmute(ISOcode,
            actual_bn = actual_usd / 1e9,
            need_bn   = need_usd   / 1e9,
            gap_bn    = gap_usd_share / 1e9) %>%
  slice_head(n = 10)
justice_gap %>%
  filter(target == "ihs_total", Year == 2023) %>%
  arrange(desc(need_usd)) %>%
  transmute(ISOcode,
            actual_bn = actual_usd / 1e9,
            need_bn   = need_usd   / 1e9,
            gap_bn    = gap_usd_share / 1e9) %>%
  slice_head(n = 10)

panel_model %>%
  filter(ISOcode == "CHN") %>%
  transmute(Year, ihs_total, usd_from_panel = sinh(ihs_total)) %>%
  print(n = 14)
justice_gap %>%
  filter(target == "ihs_total", ISOcode == "CHN") %>%
  transmute(Year, actual_ihs, actual_usd, need_usd, gap_usd_share) %>%
  print(n = 14)
exists("panel_p2"); exists("p2_fits"); exists("justice_gap"); exists("nested_oof")
"treeshap" %in% rownames(installed.packages())
"fastshap" %in% rownames(installed.packages())
# ==== PHASE 2, STEP 9: refit the ihs_total fold-models from stored hyperparameters ====
tg <- "ihs_total"

fold_models <- lapply(sort(unique(panel_p2$fold)), function(k) {
  train <- panel_p2[panel_p2$fold != k, ]
  test  <- panel_p2[panel_p2$fold == k, ]
  prf   <- p2_fits[[tg]]$rf$chosen[p2_fits[[tg]]$rf$chosen$fold == k, ]
  pxg   <- p2_fits[[tg]]$xgb$chosen[p2_fits[[tg]]$xgb$chosen$fold == k, ]
  fml   <- as.formula(paste(tg, "~", paste(p2_features, collapse = " + ")))
  list(fold  = k,
       train = train,
       test  = test,
       lm    = lm(fml, data = train),
       rf    = ranger(fml, data = train, num.trees = 500,
                      mtry = prf$mtry, min.node.size = prf$min_node,
                      seed = 20260805),
       xgb   = xgb.train(params  = list(objective = "reg:squarederror",
                                        eta = pxg$eta, max_depth = pxg$max_depth,
                                        min_child_weight = pxg$min_child,
                                        subsample = 0.8, colsample_bytree = 0.8),
                         data    = xgb.DMatrix(data  = as.matrix(train[, p2_features]),
                                               label = train[[tg]]),
                         nrounds = pxg$nrounds, verbose = 0))
})
refit_check <- bind_rows(lapply(fold_models, function(f) {
  idx <- panel_p2$fold == f$fold
  tibble(fold = f$fold,
         d_lm  = max(abs(as.numeric(predict(f$lm,  newdata = f$test)) -
                           p2_fits[[tg]]$lm[idx])),
         d_rf  = max(abs(as.numeric(predict(f$rf,  data = f$test)$predictions) -
                           p2_fits[[tg]]$rf$pred[idx])),
         d_xgb = max(abs(as.numeric(predict(f$xgb, as.matrix(f$test[, p2_features]))) -
                           p2_fits[[tg]]$xgb$pred[idx])))
}))
refit_check
d1   <- xgb.DMatrix(data  = as.matrix(fold_models[[1]]$train[, p2_features]),
                    label = fold_models[[1]]$train[[tg]])
newx <- as.matrix(fold_models[[1]]$test[, p2_features])
prm  <- list(objective = "reg:squarederror", eta = 0.03, max_depth = 2,
             min_child_weight = 20, subsample = 0.8, colsample_bytree = 0.8)

a  <- predict(xgb.train(prm, d1, nrounds = 150, verbose = 0), newx)
b  <- predict(xgb.train(prm, d1, nrounds = 150, verbose = 0), newx)
set.seed(99); c1 <- predict(xgb.train(prm, d1, nrounds = 150, verbose = 0), newx)
set.seed(99); c2 <- predict(xgb.train(prm, d1, nrounds = 150, verbose = 0), newx)

c(back_to_back = max(abs(a - b)), same_R_seed = max(abs(c1 - c2)))
p2_fits[[tg]]$xgb$chosen
fp_xgb_pm <- function(train, test, target, features, p) { dtr <- xgb.DMatrix(data = as.matrix(train[, features]), label = train[[target]]); m <- xgb.train(params = list(objective = "reg:squarederror", eta = p$eta, max_depth = p$max_depth, min_child_weight = p$min_child, subsample = 0.8, colsample_bytree = 0.8), data = dtr, nrounds = p$nrounds, verbose = 0); list(pred = as.numeric(predict(m, as.matrix(test[, features]))), model = m) }
nested_oof_keep <- function(data, target, features, grid, fit_predict, fit_predict_m, seed = 20260805) {
  preds  <- rep(NA_real_, nrow(data))
  chosen <- vector("list", length(unique(data$fold)))
  models <- vector("list", length(unique(data$fold)))
  for (k in sort(unique(data$fold))) {
    in_test <- data$fold == k
    train   <- data[!in_test, ]
    set.seed(seed + k)
    tc <- sort(unique(train$ISOcode))
    train <- left_join(train,
                       tibble(ISOcode = sample(tc), inner_fold = rep_len(1:5, length(tc))),
                       by = "ISOcode")
    best <- inner_tune(train, target, features, grid, fit_predict)
    out  <- fit_predict_m(train, data[in_test, ], target, features, best)
    preds[in_test] <- out$pred
    models[[k]]    <- out$model
    chosen[[k]]    <- tibble(fold = k) %>% bind_cols(best)
  }
  list(pred = preds, chosen = bind_rows(chosen), models = models)
}
exists("nested_oof_keep"); exists("fp_xgb_pm")
xgb_keep_total <- nested_oof_keep(panel_p2, tg, p2_features, grid_xgb2, fp_xgb_p, fp_xgb_pm)

c(pred_diff   = max(abs(xgb_keep_total$pred - p2_fits[[tg]]$xgb$pred)),
  chosen_same = isTRUE(all.equal(as.data.frame(xgb_keep_total$chosen),
                                 as.data.frame(p2_fits[[tg]]$xgb$chosen))))
shap_exact <- function(x_row, bg, pred_fun) {
  p   <- ncol(bg)
  ss  <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), p)))
  key <- function(r) 1 + sum(r * 2^(seq_along(r) - 1))
  v   <- numeric(nrow(ss))
  for (s in seq_len(nrow(ss))) {
    M <- bg
    on <- ss[s, ]
    if (any(on)) M[, on] <- rep(as.numeric(x_row)[on], each = nrow(bg))
    v[s] <- mean(pred_fun(M))
  }
  sz  <- rowSums(ss)
  phi <- numeric(p)
  for (j in seq_len(p)) {
    for (s in which(!ss[, j])) {
      w <- factorial(sz[s]) * factorial(p - sz[s] - 1) / factorial(p)
      phi[j] <- phi[j] + w * (v[key(replace(ss[s, ], j, TRUE))] - v[key(ss[s, ])])
    }
  }
  names(phi) <- colnames(bg)
  list(phi = phi, baseline = v[1], full = v[nrow(ss)])
}
exists("shap_exact")
f1     <- fold_models[[1]]
bg1    <- as.matrix(f1$train[, p2_features])
pf_lm1 <- function(M) as.numeric(predict(f1$lm, newdata = as.data.frame(M)))

test_rows    <- as.matrix(f1$test[1:5, p2_features])
shap_lm_test <- t(sapply(1:5, function(i) shap_exact(test_rows[i, ], bg1, pf_lm1)$phi))

beta     <- coef(f1$lm)[p2_features]
analytic <- t(apply(test_rows, 1, function(x) beta * (x - colMeans(bg1))))

c(vs_analytic  = max(abs(shap_lm_test - analytic)),
  additivity   = max(abs(rowSums(shap_lm_test) + mean(pf_lm1(bg1)) - pf_lm1(test_rows))))

pf_rf1 <- function(M) predict(f1$rf, data = as.data.frame(M))$predictions

set.seed(20260809)
bg_small <- bg1[sample(nrow(bg1), 100), ]
rows10   <- as.matrix(f1$test[1:10, p2_features])

t_full  <- system.time(
  shap_rf_full  <- t(sapply(1:10, function(i) shap_exact(rows10[i, ], bg1,      pf_rf1)$phi)))
t_small <- system.time(
  shap_rf_small <- t(sapply(1:10, function(i) shap_exact(rows10[i, ], bg_small, pf_rf1)$phi)))

c(sec_full     = unname(t_full["elapsed"]),
  sec_small    = unname(t_small["elapsed"]),
  mean_abs_phi = mean(abs(shap_rf_full)),
  max_bg_diff  = max(abs(shap_rf_full - shap_rf_small)),
  additivity   = max(abs(rowSums(shap_rf_full) + mean(pf_rf1(bg1)) - pf_rf1(rows10))))

shap_batch <- function(X, bg, pred_fun) {
  n <- nrow(X); nb <- nrow(bg); p <- ncol(bg)
  ss  <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), p)))
  key <- function(r) 1 + sum(r * 2^(seq_along(r) - 1))
  idx  <- rep(seq_len(n), each = nb)
  base <- bg[rep(seq_len(nb), times = n), , drop = FALSE]
  V <- matrix(NA_real_, nrow = n, ncol = nrow(ss))
  for (s in seq_len(nrow(ss))) {
    M  <- base
    on <- ss[s, ]
    if (any(on)) M[, on] <- X[idx, on, drop = FALSE]
    V[, s] <- as.numeric(rowsum(pred_fun(M), idx, reorder = FALSE)) / nb
  }
  sz  <- rowSums(ss)
  phi <- matrix(0, nrow = n, ncol = p, dimnames = list(NULL, colnames(bg)))
  for (j in seq_len(p)) {
    for (s in which(!ss[, j])) {
      w <- factorial(sz[s]) * factorial(p - sz[s] - 1) / factorial(p)
      phi[, j] <- phi[, j] + w * (V[, key(replace(ss[s, ], j, TRUE))] - V[, key(ss[s, ])])
    }
  }
  phi
}
exists("shap_batch")
t_batch <- system.time(shap_rf_batch <- shap_batch(rows10, bg1, pf_rf1))

c(sec_loop  = unname(t_full["elapsed"]),
  sec_batch = unname(t_batch["elapsed"]),
  vs_loop   = max(abs(shap_rf_batch - shap_rf_full)))
colMeans(abs(shap_rf_full))
shap_lm_fold <- function(f, X) { b <- coef(f$lm)[p2_features]; m <- colMeans(as.matrix(f$train[, p2_features])); t(apply(X, 1, function(x) b * (x - m))) }
f1_X    <- as.matrix(f1$test[, p2_features])
pf_xgb1 <- function(M) as.numeric(predict(xgb_keep_total$models[[1]], M))

t_f1 <- system.time({
  shap_f1_lm  <- shap_lm_fold(f1, f1_X)
  shap_f1_xgb <- shap_batch(f1_X, bg1, pf_xgb1)
  shap_f1_rf  <- shap_batch(f1_X, bg1, pf_rf1)
})
t_f1["elapsed"]
shap_f1_ens3 <- (shap_f1_lm + shap_f1_rf + shap_f1_xgb) / 3

round(rbind(lm   = colMeans(abs(shap_f1_lm)),
            rf   = colMeans(abs(shap_f1_rf)),
            xgb  = colMeans(abs(shap_f1_xgb)),
            ens3 = colMeans(abs(shap_f1_ens3))), 4)

idx1 <- panel_p2$fold == 1
base_ens3 <- (mean(pf_lm1(bg1)) + mean(pf_rf1(bg1)) + mean(pf_xgb1(bg1))) / 3
pred_ens3 <- (p2_fits[[tg]]$lm[idx1] + p2_fits[[tg]]$rf$pred[idx1] +
                p2_fits[[tg]]$xgb$pred[idx1]) / 3

max(abs(rowSums(shap_f1_ens3) + base_ens3 - pred_ens3))
grep("crs|CRS|raw", ls(), value = TRUE)
sapply(list(crs23 = crs23, crs23_f = crs23_f, crs23_iso = crs23_iso, crs23_both = crs23_both),
       function(x) paste(dim(x), collapse = " x "))
names(crs23)
chk23 <- crs23 %>%
  filter(Bi_Multi == 1, Category == 10) %>%
  summarise(n_rows   = n(),
            adapt_bn = sum(USD_Commitment_Defl[ClimateAdaptation == 2], na.rm = TRUE) / 1000,
            mitig_bn = sum(USD_Commitment_Defl[ClimateMitigation == 2], na.rm = TRUE) / 1000,
            total_bn = sum(USD_Commitment_Defl[ClimateAdaptation == 2 |
                                                 ClimateMitigation == 2], na.rm = TRUE) / 1000)
chk23
names(panel_model)

panel_model %>%
  filter(Year == 2023) %>%
  summarise(n        = n(),
            adapt_bn = sum(sinh(ihs_adaptation)) / 1e9,
            mitig_bn = sum(sinh(ihs_mitigation)) / 1e9,
            total_bn = sum(sinh(ihs_total))      / 1e9)
panel_model %>%
  count(ISOcode) %>%
  filter(n < 14) %>%
  left_join(panel_model %>%
              group_by(ISOcode) %>%
              summarise(first = min(Year), last = max(Year), .groups = "drop"),
            by = "ISOcode")
panel_model %>%
  filter(ISOcode %in% c("IND", "BGD", "KEN"), Year == 2022) %>%
  select(ISOcode, vulnerability, readiness, governance, gdp_pc, population, income_group)
panel_model %>%
  filter(ISOcode == "IND", Year %in% c(2022, 2023)) %>%
  select(Year, vulnerability, readiness) %>%
  mutate(across(everything(), as.numeric))

panel_model %>%
  filter(ISOcode == "IND", Year == 2022) %>%
  pull(population) %>%
  as.numeric()
panel_model %>%
  filter(ISOcode == "IND") %>%
  select(Year, vulnerability, readiness) %>%
  print(n = 14)
panel_model %>%
  filter(Year %in% c(2022, 2023)) %>%
  select(ISOcode, Year, vulnerability, readiness) %>%
  tidyr::pivot_wider(names_from = Year, values_from = c(vulnerability, readiness)) %>%
  summarise(n_countries = n(),
            same_vuln   = sum(vulnerability_2022 == vulnerability_2023),
            same_read   = sum(readiness_2022 == readiness_2023))
panel_model %>%
  arrange(ISOcode, Year) %>%
  group_by(ISOcode) %>%
  mutate(d_read = readiness - lag(readiness),
         d_vuln = vulnerability - lag(vulnerability)) %>%
  group_by(Year) %>%
  summarise(mean_d_read  = mean(d_read, na.rm = TRUE),
            mean_abs_read = mean(abs(d_read), na.rm = TRUE),
            mean_abs_vuln = mean(abs(d_vuln), na.rm = TRUE),
            .groups = "drop") %>%
  print(n = 14)
find("lag")
grep("lag\\(", readLines("src/00_setup.R"), value = TRUE)
panel_model %>%
  arrange(ISOcode, Year) %>%
  group_by(ISOcode) %>%
  mutate(d_read = readiness - dplyr::lag(readiness),
         d_vuln = vulnerability - dplyr::lag(vulnerability)) %>%
  group_by(Year) %>%
  summarise(mean_d_read   = mean(d_read, na.rm = TRUE),
            mean_abs_read = mean(abs(d_read), na.rm = TRUE),
            mean_abs_vuln = mean(abs(d_vuln), na.rm = TRUE),
            .groups = "drop") %>%
  print(n = 14)
# ==== PHASE 2, STEP 15: full-panel SHAP for ihs_total, fold by fold ====
shap_folds <- vector("list", 5)

for (k in 1:5) {
  fk  <- fold_models[[k]]
  mk  <- xgb_keep_total$models[[k]]
  bgk <- as.matrix(fk$train[, p2_features])
  Xk  <- as.matrix(fk$test[,  p2_features])
  
  pf_lm_k  <- function(M) as.numeric(predict(fk$lm, newdata = as.data.frame(M)))
  pf_rf_k  <- function(M) predict(fk$rf, data = as.data.frame(M))$predictions
  pf_xgb_k <- function(M) as.numeric(predict(mk, M))
  
  s_lm  <- shap_lm_fold(fk, Xk)
  s_xgb <- shap_batch(Xk, bgk, pf_xgb_k)
  s_rf  <- shap_batch(Xk, bgk, pf_rf_k)
  
  shap_folds[[k]] <- tibble(
    ISOcode  = fk$test$ISOcode,
    Year     = fk$test$Year,
    fold     = k,
    baseline = (mean(pf_lm_k(bgk)) + mean(pf_rf_k(bgk)) + mean(pf_xgb_k(bgk))) / 3
  ) %>%
    bind_cols(as_tibble((s_lm + s_rf + s_xgb) / 3))
  
  saveRDS(shap_folds[[k]], sprintf("data/interim/shap_ihs_total_fold%d.rds", k))
  cat("fold", k, "done", format(Sys.time(), "%H:%M:%S"), "\n")
}
shap_total <- bind_rows(shap_folds)

pred_all <- (p2_fits[[tg]]$lm + p2_fits[[tg]]$rf$pred + p2_fits[[tg]]$xgb$pred) / 3
chk <- panel_p2 %>%
  select(ISOcode, Year) %>%
  mutate(pred = pred_all) %>%
  inner_join(shap_total, by = c("ISOcode", "Year"))

c(rows        = nrow(shap_total),
  fold1_repro = max(abs(as.matrix(shap_total[shap_total$fold == 1, p2_features]) - shap_f1_ens3)),
  additivity  = max(abs(rowSums(as.matrix(chk[, p2_features])) + chk$baseline - chk$pred)))

round(colMeans(abs(as.matrix(shap_total[, p2_features]))), 4)

shap_lm_all <- bind_rows(lapply(1:5, function(k) {
  fk <- fold_models[[k]]
  as_tibble(shap_lm_fold(fk, as.matrix(fk$test[, p2_features]))) %>%
    mutate(ISOcode = fk$test$ISOcode, Year = fk$test$Year, .before = 1)
}))

shap_xgb_all <- bind_rows(lapply(1:5, function(k) {
  fk <- fold_models[[k]]; mk <- xgb_keep_total$models[[k]]
  as_tibble(shap_batch(as.matrix(fk$test[, p2_features]),
                       as.matrix(fk$train[, p2_features]),
                       function(M) as.numeric(predict(mk, M)))) %>%
    mutate(ISOcode = fk$test$ISOcode, Year = fk$test$Year, .before = 1)
}))
feat <- p2_features
Lm <- as.matrix(shap_lm_all[,  feat])
Xm <- as.matrix(shap_xgb_all[, feat])
Em <- as.matrix(shap_total[,   feat])

Rm <- 3 * Em - Lm - Xm

c(rows_lm  = nrow(Lm),
  rows_xgb = nrow(Xm),
  keys_ok  = all(shap_lm_all$ISOcode  == shap_total$ISOcode &
                   shap_xgb_all$ISOcode == shap_total$ISOcode &
                   shap_lm_all$Year     == shap_total$Year),
  rf_check = max(abs(Rm[1:nrow(shap_f1_rf), ] - shap_f1_rf)))
a_lm <- colMeans(abs(Lm)); a_rf <- colMeans(abs(Rm))
a_xg <- colMeans(abs(Xm)); a_en <- colMeans(abs(Em))
mem  <- (a_lm + a_rf + a_xg) / 3

round(rbind(lm = a_lm, rf = a_rf, xgb = a_xg, ens3 = a_en,
            members_mean = mem, retention_pct = 100 * a_en / mem), 4)
c(nrow(shap_lm_all), nrow(shap_xgb_all))
tg2 <- "ihs_adaptation"

xgb_keep_adapt <- nested_oof_keep(panel_p2, tg2, p2_features, grid_xgb2, fp_xgb_p, fp_xgb_pm)

fold_models_adapt <- lapply(sort(unique(panel_p2$fold)), function(k) {
  train <- panel_p2[panel_p2$fold != k, ]
  test  <- panel_p2[panel_p2$fold == k, ]
  prf   <- p2_fits[[tg2]]$rf$chosen[p2_fits[[tg2]]$rf$chosen$fold == k, ]
  fml   <- as.formula(paste(tg2, "~", paste(p2_features, collapse = " + ")))
  list(fold = k, train = train, test = test,
       lm = lm(fml, data = train),
       rf = ranger(fml, data = train, num.trees = 500,
                   mtry = prf$mtry, min.node.size = prf$min_node, seed = 20260805))
})

c(xgb_repro = max(abs(xgb_keep_adapt$pred - p2_fits[[tg2]]$xgb$pred)),
  lm_repro  = max(sapply(fold_models_adapt, function(f)
    max(abs(predict(f$lm, newdata = f$test) -
              p2_fits[[tg2]]$lm[panel_p2$fold == f$fold])))),
  rf_repro  = max(sapply(fold_models_adapt, function(f)
    max(abs(predict(f$rf, data = f$test)$predictions -
              p2_fits[[tg2]]$rf$pred[panel_p2$fold == f$fold])))))
shap_folds_a <- vector("list", 5)

for (k in 1:5) {
  fk  <- fold_models_adapt[[k]]
  mk  <- xgb_keep_adapt$models[[k]]
  bgk <- as.matrix(fk$train[, p2_features])
  Xk  <- as.matrix(fk$test[,  p2_features])
  
  pf_lm_k  <- function(M) as.numeric(predict(fk$lm, newdata = as.data.frame(M)))
  pf_rf_k  <- function(M) predict(fk$rf, data = as.data.frame(M))$predictions
  pf_xgb_k <- function(M) as.numeric(predict(mk, M))
  
  s_lm  <- shap_lm_fold(fk, Xk)
  s_xgb <- shap_batch(Xk, bgk, pf_xgb_k)
  s_rf  <- shap_batch(Xk, bgk, pf_rf_k)
  
  shap_folds_a[[k]] <- tibble(
    ISOcode = fk$test$ISOcode, Year = fk$test$Year, fold = k,
    baseline = (mean(pf_lm_k(bgk)) + mean(pf_rf_k(bgk)) + mean(pf_xgb_k(bgk))) / 3) %>%
    bind_cols(as_tibble((s_lm + s_rf + s_xgb) / 3),
              as_tibble(s_lm)  %>% rename_with(~paste0(.x, "_lm")),
              as_tibble(s_xgb) %>% rename_with(~paste0(.x, "_xgb")))
  
  saveRDS(shap_folds_a[[k]], sprintf("data/interim/shap_ihs_adaptation_fold%d.rds", k))
  cat("fold", k, "done", format(Sys.time(), "%H:%M:%S"), "\n")
}
shap_adapt <- bind_rows(shap_folds_a)

Ea <- as.matrix(shap_adapt[, p2_features])
La <- as.matrix(shap_adapt[, paste0(p2_features, "_lm")])
Xa <- as.matrix(shap_adapt[, paste0(p2_features, "_xgb")])
Ra <- 3 * Ea - La - Xa

pred_a <- (p2_fits[[tg2]]$lm + p2_fits[[tg2]]$rf$pred + p2_fits[[tg2]]$xgb$pred) / 3
chk_a  <- panel_p2 %>% select(ISOcode, Year) %>% mutate(pred = pred_a) %>%
  inner_join(shap_adapt, by = c("ISOcode", "Year"))

c(rows       = nrow(shap_adapt),
  additivity = max(abs(rowSums(as.matrix(chk_a[, p2_features])) +
                         chk_a$baseline - chk_a$pred)))

al <- colMeans(abs(La)); ar <- colMeans(abs(Ra))
ax <- colMeans(abs(Xa)); ae <- colMeans(abs(Ea))
mm <- (al + ar + ax) / 3

round(rbind(lm = al, rf = ar, xgb = ax, ens3 = ae,
            members_mean  = mm,
            retention_pct = 100 * ae / mm,
            share_pct     = 100 * ae / sum(ae)), 4)
clust_raw <- panel_model %>%
  group_by(ISOcode, RecipientName) %>%
  summarise(n_years   = n(),
            vuln      = mean(vulnerability),
            read      = mean(readiness),
            pop_mean  = mean(as.numeric(population)),
            usd_total = sum(total_climate_usd),
            .groups   = "drop") %>%
  mutate(usd_pc = usd_total / pop_mean)

nrow(clust_raw)
round(quantile(clust_raw$usd_pc, c(0, .1, .25, .5, .75, .9, 1)), 2)
sum(clust_raw$usd_pc == 0)
clust_dat <- clust_raw %>%
  mutate(log_pc = log(usd_pc)) %>%
  mutate(across(c(vuln, read, log_pc), ~ as.numeric(scale(.x)), .names = "z_{.col}"))

round(sapply(clust_dat[, c("vuln", "read", "log_pc")],
             function(x) c(min = min(x), med = median(x), max = max(x), sd = sd(x))), 3)

round(cor(clust_dat[, c("z_vuln", "z_read", "z_log_pc")]), 3)

clust_dat %>% arrange(desc(usd_pc)) %>%
  select(RecipientName, vuln, read, usd_pc) %>% head(8)
clust_dat %>% arrange(usd_pc) %>%
  select(RecipientName, vuln, read, usd_pc) %>% head(8)
"cluster" %in% rownames(installed.packages())
Z <- as.matrix(clust_dat[, c("z_vuln", "z_read", "z_log_pc")])
rownames(Z) <- clust_dat$ISOcode

set.seed(20260810)
km_scan <- lapply(2:8, function(k) kmeans(Z, centers = k, nstart = 50, iter.max = 50))

dZ <- dist(Z)
scan_tab <- tibble(
  k   = 2:8,
  wss = sapply(km_scan, function(m) m$tot.withinss),
  sil = sapply(km_scan, function(m) mean(cluster::silhouette(m$cluster, dZ)[, 3])))
round(scan_tab, 4)

# ==== RQ3: cluster profile with the Justice Gap as descriptor ====
tg <- "ihs_total"

pred_ens3_all <- (p2_fits[[tg]]$lm + p2_fits[[tg]]$rf$pred + p2_fits[[tg]]$xgb$pred) / 3
gap_all       <- pred_ens3_all - panel_p2[[tg]]

c(n = length(gap_all), mean_gap = mean(gap_all), sd_gap = sd(gap_all))

gap_ctry <- tibble(ISOcode = panel_p2$ISOcode, gap = gap_all) %>%
  group_by(ISOcode) %>%
  summarise(gap_ihs = mean(gap), .groups = "drop")
set.seed(20260810)
km4 <- kmeans(Z, 4, nstart = 50, iter.max = 50)
clust_ctry <- clust_dat %>%
  mutate(cl = km4$cluster) %>%
  left_join(gap_ctry, by = "ISOcode")
cl_names <- c("48" = "C1 middle-income moderates",
              "24" = "C2 well-served small states",
              "51" = "C3 low funding trap",
              "12" = "C4 resource-rich and isolated")

cl_key <- clust_ctry %>%
  count(cl) %>%
  mutate(cluster = unname(cl_names[as.character(n)])) %>%
  select(cl, cluster)

clust_ctry <- clust_ctry %>%
  select(-any_of("cluster")) %>%
  left_join(cl_key, by = "cl")

table(clust_ctry$cluster)
c(rows = nrow(clust_ctry), missing_gap = sum(is.na(clust_ctry$gap_ihs)))

clust_prof <- clust_ctry %>%
  group_by(cluster) %>%
  summarise(n          = n(),
            vuln       = round(mean(vuln), 3),
            read       = round(mean(read), 3),
            usd_pc_med = round(median(usd_pc), 1),
            pop_med    = round(median(pop_mean)),
            gap_mean   = round(mean(gap_ihs), 3),
            gap_sd     = round(sd(gap_ihs), 3),
            pct_under  = round(100 * mean(gap_ihs > 0), 1),
            .groups    = "drop")

as.data.frame(clust_prof)
clust_prof %>%
  select(cluster, n, gap_mean, gap_sd, pct_under) %>%
  as.data.frame()

trend_diag <- panel_model %>%
  select(ISOcode, Year, vulnerability, readiness, ln_pop, ln_gdp_pc) %>%
  pivot_longer(c(vulnerability, readiness, ln_pop, ln_gdp_pc),
               names_to = "feature", values_to = "value") %>%
  group_by(ISOcode, feature) %>%
  filter(n() >= 8) %>%
  summarise(r2 = summary(lm(value ~ Year))$r.squared, .groups = "drop")

trend_diag %>%
  group_by(feature) %>%
  summarise(med_r2      = round(median(r2), 3),
            pct_over_70 = round(100 * mean(r2 > 0.7), 1),
            pct_over_90 = round(100 * mean(r2 > 0.9), 1),
            .groups     = "drop") %>%
  as.data.frame()
# ==== PHASE 3, STEP 1: project need predictors to 2035, rule (b) ====
drop_iso <- c("ATG", "CHL", "SYC", "URY")
horizon  <- 2024:2035

feat_long <- panel_model %>%
  filter(!ISOcode %in% drop_iso) %>%
  select(ISOcode, Year, vulnerability, readiness, ln_pop, ln_gdp_pc) %>%
  pivot_longer(-c(ISOcode, Year), names_to = "feature", values_to = "value")

fit_par <- feat_long %>%
  filter(!is.na(value)) %>%
  group_by(ISOcode, feature) %>%
  summarise(b1       = coef(lm(value ~ Year))[2],
            last_val = value[which.max(Year)],
            last_yr  = max(Year),
            .groups  = "drop")
rule_b <- c(ln_pop = TRUE, ln_gdp_pc = FALSE,
            vulnerability = FALSE, readiness = FALSE)
proj_feat <- fit_par %>%
  tidyr::crossing(Year = horizon) %>%
  mutate(value = ifelse(rule_b[feature], last_val + b1 * (Year - 2023), last_val),
         value = ifelse(feature %in% c("vulnerability", "readiness"),
                        pmin(pmax(value, 0), 1), value)) %>%
  select(ISOcode, Year, feature, value) %>%
  pivot_wider(names_from = feature, values_from = value)

c(rows = nrow(proj_feat), n_na = sum(is.na(proj_feat)))

fit_par %>% filter(last_yr < 2023) %>%
  select(ISOcode, feature, last_yr) %>% as.data.frame()

bind_rows(
  panel_model %>% filter(Year == 2023, !ISOcode %in% drop_iso) %>%
    summarise(when = "2023 actual", across(c(vulnerability, readiness, ln_pop, ln_gdp_pc), mean)),
  proj_feat %>% filter(Year == 2035) %>%
    summarise(when = "2035 proj",   across(c(vulnerability, readiness, ln_pop, ln_gdp_pc), mean))
) %>% as.data.frame()

proj_feat %>% filter(Year == 2035) %>% select(ISOcode, ln_pop) %>%
  inner_join(panel_model %>% filter(Year == 2023) %>% select(ISOcode, lp23 = ln_pop),
             by = "ISOcode") %>%
  summarise(min_growth_pct = round(100 * (min(exp(ln_pop - lp23)) - 1), 1),
            med_growth_pct = round(100 * (median(exp(ln_pop - lp23)) - 1), 1),
            max_growth_pct = round(100 * (max(exp(ln_pop - lp23)) - 1), 1))
sum(is.na(proj_feat$ln_gdp_pc))
proj_feat %>% filter(is.na(ln_gdp_pc)) %>% distinct(ISOcode)
panel_model %>% filter(is.na(ln_gdp_pc)) %>% select(ISOcode, Year) %>% as.data.frame()

proj_feat %>% filter(Year == 2035) %>% select(ISOcode, ln_pop) %>%
  inner_join(panel_model %>% filter(Year == 2023) %>%
               select(ISOcode, RecipientName, lp23 = ln_pop), by = "ISOcode") %>%
  mutate(growth_pct = round(100 * (exp(ln_pop - lp23) - 1), 1)) %>%
  arrange(growth_pct) %>% select(RecipientName, growth_pct) %>%
  slice(c(1:5, (n() - 4):n()))
grep("grid", ls(), value = TRUE)
# ==== PHASE 3, STEP 2: final need model on all 1,861 rows ====
set.seed(20260810)
tc_all    <- sort(unique(panel_p2$ISOcode))
train_all <- left_join(panel_p2,
                       tibble(ISOcode    = sample(tc_all),
                              inner_fold = rep_len(1:5, length(tc_all))),
                       by = "ISOcode")

best_rf_f  <- inner_tune(train_all, tg, p2_features, grid_rf,   fp_rf_p)
best_xgb_f <- inner_tune(train_all, tg, p2_features, grid_xgb2, fp_xgb_p)
best_rf_f; best_xgb_f
fml_tg  <- as.formula(paste(tg, "~", paste(p2_features, collapse = " + ")))

m_lm_f  <- lm(fml_tg, data = panel_p2)
m_rf_f  <- ranger(fml_tg, data = panel_p2, num.trees = 500,
                  mtry = best_rf_f$mtry, min.node.size = best_rf_f$min_node,
                  seed = 20260805)
m_xgb_f <- xgb.train(params  = list(objective = "reg:squarederror",
                                    eta = best_xgb_f$eta,
                                    max_depth = best_xgb_f$max_depth,
                                    min_child_weight = best_xgb_f$min_child,
                                    subsample = 0.8, colsample_bytree = 0.8,
                                    seed = 20260810),
                     data    = xgb.DMatrix(data  = as.matrix(panel_p2[, p2_features]),
                                           label = panel_p2[[tg]]),
                     nrounds = best_xgb_f$nrounds, verbose = 0)
pred_final_hist <- (as.numeric(predict(m_lm_f, newdata = panel_p2)) +
                      predict(m_rf_f, data = panel_p2)$predictions +
                      as.numeric(predict(m_xgb_f, as.matrix(panel_p2[, p2_features])))) / 3

c(cor_with_oof = round(cor(pred_final_hist, pred_ens3_all), 4),
  sd_final     = round(sd(pred_final_hist), 4),
  sd_oof       = round(sd(pred_ens3_all), 4))
# ==== PHASE 3, STEP 3: need shares 2010-2035 on one estimator ====
X_proj <- as.data.frame(proj_feat[, p2_features])

pred_proj <- (as.numeric(predict(m_lm_f, newdata = X_proj)) +
                predict(m_rf_f, data = X_proj)$predictions +
                as.numeric(predict(m_xgb_f, as.matrix(X_proj)))) / 3

need_series <- bind_rows(
  tibble(ISOcode = panel_p2$ISOcode, Year = panel_p2$Year,
         pred = pred_final_hist, period = "observed") %>%
    filter(!ISOcode %in% drop_iso),
  tibble(ISOcode = proj_feat$ISOcode, Year = proj_feat$Year,
         pred = pred_proj, period = "projected")) %>%
  mutate(need_raw = pmax(sinh(pred), 0)) %>%
  group_by(Year) %>%
  mutate(need_share = need_raw / sum(need_raw)) %>%
  ungroup()

c(rows        = nrow(need_series),
  share_check = max(abs(tapply(need_series$need_share, need_series$Year, sum) - 1)),
  n_zero      = sum(need_series$need_raw == 0))

need_series %>%
  group_by(Year) %>%
  summarise(n      = n(),
            top10  = round(100 * sum(sort(need_share, decreasing = TRUE)[1:10]), 1),
            period = first(period), .groups = "drop") %>%
  as.data.frame()


table(clust_ctry$cluster)
glob_tot <- tibble(ISOcode = panel_p2$ISOcode,
                   Year    = panel_p2$Year,
                   usd     = sinh(panel_p2[[tg]])) %>%
  filter(!ISOcode %in% drop_iso) %>%
  group_by(Year) %>%
  summarise(n = n(), total_bn = sum(usd) / 1e9, .groups = "drop")

print(glob_tot, n = 14)
sum(glob_tot$n)
g_obs <- coef(lm(log(total_bn) ~ Year, data = glob_tot))[2]
c(growth_pct_per_yr = 100 * (exp(g_obs) - 1))
anchor_bn <- glob_tot$total_bn[glob_tot$Year == 2023]
g_pledge  <- 3^(1/15) - 1
g_trend   <- unname(exp(g_obs) - 1)

scen_tot <- tibble(Year = 2024:2035) %>%
  mutate(pledge = anchor_bn * (1 + g_pledge)^(Year - 2023),
         trend  = anchor_bn * (1 + g_trend)^(Year - 2023))

c(anchor = anchor_bn, g_pledge = round(g_pledge, 5), g_trend = round(g_trend, 5))
round(as.data.frame(scen_tot), 1)

act_share <- tibble(ISOcode = panel_p2$ISOcode,
                    Year    = panel_p2$Year,
                    usd     = sinh(panel_p2[[tg]])) %>%
  filter(!ISOcode %in% drop_iso) %>%
  group_by(Year) %>%
  mutate(share = usd / sum(usd)) %>%
  group_by(ISOcode) %>%
  slice_max(Year, n = 5) %>%
  summarise(actual_share = mean(share),
            from_yr = min(Year), to_yr = max(Year), .groups = "drop") %>%
  mutate(actual_share = actual_share / sum(actual_share))

c(n = nrow(act_share), sums_to = sum(act_share$actual_share))
act_share %>% filter(to_yr < 2023) %>% as.data.frame()

gap_proj <- need_series %>%
  filter(period == "projected") %>%
  select(ISOcode, Year, need_share) %>%
  left_join(act_share %>% select(ISOcode, actual_share), by = "ISOcode") %>%
  left_join(scen_tot, by = "Year") %>%
  mutate(gap_share  = need_share - actual_share,
         gap_pledge = gap_share * pledge,
         gap_trend  = gap_share * trend)

c(rows            = nrow(gap_proj),
  n_na            = sum(is.na(gap_proj)),
  zero_sum_pledge = max(abs(tapply(gap_proj$gap_pledge, gap_proj$Year, sum))),
  zero_sum_trend  = max(abs(tapply(gap_proj$gap_trend,  gap_proj$Year, sum))))
gap_proj %>%
  filter(Year == 2035) %>%
  left_join(panel_model %>% distinct(ISOcode, RecipientName), by = "ISOcode") %>%
  arrange(desc(gap_pledge)) %>%
  transmute(RecipientName,
            need_pct   = round(100 * need_share, 2),
            actual_pct = round(100 * actual_share, 2),
            gap_bn     = round(gap_pledge, 2)) %>%
  slice(c(1:10, (n() - 9):n())) %>%
  as.data.frame()

gap_proj %>%
  filter(Year == 2030) %>%
  left_join(panel_model %>% distinct(ISOcode, RecipientName), by = "ISOcode") %>%
  arrange(desc(gap_pledge)) %>%
  transmute(RecipientName,
            need_pct   = round(100 * need_share, 2),
            actual_pct = round(100 * actual_share, 2),
            gap_bn     = round(gap_pledge, 2)) %>%
  slice(c(1:10, (n() - 9):n())) %>%
  as.data.frame()
band <- gap_proj %>%
  group_by(Year) %>%
  summarise(redist_pledge = sum(pmax(gap_pledge, 0)),
            redist_trend  = sum(pmax(gap_trend,  0)),
            .groups = "drop") %>%
  left_join(scen_tot, by = "Year") %>%
  mutate(pct_of_pot = round(100 * redist_pledge / pledge, 1))

round(as.data.frame(band), 2)

need_series %>%
  filter(ISOcode %in% c("TZA", "MOZ")) %>%
  left_join(bind_rows(panel_model %>% select(ISOcode, Year, ln_pop),
                      proj_feat  %>% select(ISOcode, Year, ln_pop)),
            by = c("ISOcode", "Year")) %>%
  transmute(ISOcode, Year, period,
            share_pct = round(100 * need_share, 3),
            ln_pop    = round(ln_pop, 4)) %>%
  arrange(ISOcode, Year) %>%
  filter(Year >= 2023) %>%
  as.data.frame()
jump_diag <- need_series %>%
  filter(period == "projected") %>%
  arrange(ISOcode, Year) %>%
  group_by(ISOcode) %>%
  mutate(pct_chg = 100 * (need_share / dplyr::lag(need_share) - 1)) %>%
  summarise(max_jump = max(abs(pct_chg), na.rm = TRUE),
            tot_chg  = 100 * (need_share[Year == 2035] / need_share[Year == 2024] - 1),
            .groups  = "drop")

c(n            = nrow(jump_diag),
  med_max_jump = round(median(jump_diag$max_jump), 1),
  over_10pct   = sum(jump_diag$max_jump > 10),
  over_25pct   = sum(jump_diag$max_jump > 25))
jump_diag %>%
  filter(max_jump > 25) %>%
  left_join(gap_proj %>% filter(Year == 2035) %>%
              mutate(rank35 = rank(-gap_pledge)) %>%
              select(ISOcode, rank35, gap35 = gap_pledge), by = "ISOcode") %>%
  left_join(panel_model %>% distinct(ISOcode, RecipientName), by = "ISOcode") %>%
  transmute(RecipientName,
            max_jump = round(max_jump, 1),
            tot_chg  = round(tot_chg, 1),
            rank35   = round(rank35),
            gap35    = round(gap35, 2)) %>%
  arrange(rank35) %>%
  as.data.frame()
fig_band <- ggplot(band, aes(x = Year)) +
  geom_ribbon(aes(ymin = redist_trend, ymax = redist_pledge),
              fill = "grey75", alpha = 0.5) +
  geom_line(aes(y = redist_pledge), linewidth = 0.9) +
  geom_line(aes(y = redist_trend), linewidth = 0.9, linetype = "dashed") +
  scale_x_continuous(breaks = seq(2024, 2035, 2)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL,
       y = "Redistribution required (USD bn)",
       title = "The Justice Gap under two post-COP29 scenarios",
       subtitle = "Solid: pledge growth (7.6%/yr). Dashed: observed trend (5.0%/yr)") +
  theme_minimal(base_size = 11)

fig_band
fig_pct <- ggplot(band, aes(x = Year, y = pct_of_pot)) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = seq(2024, 2035, 2)) +
  scale_y_continuous(limits = c(0, 40)) +
  labs(x = NULL, y = "% of the pot misallocated relative to need",
       title = "Growing the pot does not close the gap") +
  theme_minimal(base_size = 11)

fig_pct
slope_iso <- gap_proj %>%
  filter(Year %in% c(2030, 2035)) %>%
  group_by(Year) %>%
  mutate(r_hi = rank(-gap_pledge), r_lo = rank(gap_pledge)) %>%
  filter(r_hi <= 10 | r_lo <= 10) %>%
  ungroup() %>%
  distinct(ISOcode)

slope_dat <- gap_proj %>%
  filter(Year %in% c(2030, 2035), ISOcode %in% slope_iso$ISOcode) %>%
  left_join(panel_model %>% distinct(ISOcode, RecipientName), by = "ISOcode") %>%
  mutate(side = ifelse(gap_pledge > 0, "Underfunded", "Overfunded"))

c(n_countries = nrow(slope_iso), n_rows = nrow(slope_dat))
fig_slope <- ggplot(slope_dat, aes(x = factor(Year), y = gap_pledge, group = RecipientName)) +
  geom_line(colour = "grey60") +
  geom_point(size = 1.8) +
  geom_text(data = subset(slope_dat, Year == 2035),
            aes(label = RecipientName), hjust = -0.15, size = 3) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  scale_x_discrete(expand = expansion(mult = c(0.1, 0.55))) +
  facet_wrap(~ side, scales = "free_y") +
  labs(x = NULL, y = "Justice Gap, pledge scenario (USD bn)",
       title = "Country-level gaps at 2030 and 2035",
       subtitle = "Positive = underfunded relative to need") +
  theme_minimal(base_size = 11)

fig_slope
slope_dat <- slope_dat %>%
  mutate(side  = factor(side, levels = c("Underfunded", "Overfunded")),
         label = ifelse(RecipientName == "China (People's Republic of)",
                        "China", RecipientName))

fig_slope <- ggplot(slope_dat, aes(x = factor(Year), y = gap_pledge, group = label)) +
  geom_line(colour = "grey60") +
  geom_point(size = 1.8) +
  ggrepel::geom_text_repel(data = subset(slope_dat, Year == 2035),
                           aes(label = label),
                           hjust = 0, direction = "y", nudge_x = 0.12,
                           segment.size = 0.2, min.segment.length = 0,
                           size = 3, seed = 1) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  scale_x_discrete(expand = expansion(mult = c(0.1, 0.6))) +
  facet_wrap(~ side, scales = "free_y") +
  labs(x = NULL, y = "Justice Gap, pledge scenario (USD bn)",
       title = "Country-level gaps at 2030 and 2035",
       subtitle = "Positive = underfunded relative to need. Note the two panels use different scales.") +
  theme_minimal(base_size = 11)

fig_slope
ggsave("figs/fig_band.png",  fig_band,  width = 8, height = 4.5, dpi = 300)
ggsave("figs/fig_pct.png",   fig_pct,   width = 8, height = 4.5, dpi = 300)
ggsave("figs/fig_slope.png", fig_slope, width = 10, height = 6,  dpi = 300)


tg_mit <- "ihs_mitigation"

xgb_keep_mit <- nested_oof_keep(panel_p2, tg_mit, p2_features, grid_xgb2, fp_xgb_p, fp_xgb_pm)
fold_models_mit <- lapply(sort(unique(panel_p2$fold)), function(k) {
  train <- panel_p2[panel_p2$fold != k, ]
  test  <- panel_p2[panel_p2$fold == k, ]
  prf   <- p2_fits[[tg_mit]]$rf$chosen[p2_fits[[tg_mit]]$rf$chosen$fold == k, ]
  fml   <- as.formula(paste(tg_mit, "~", paste(p2_features, collapse = " + ")))
  list(fold = k, train = train, test = test,
       lm = lm(fml, data = train),
       rf = ranger(fml, data = train, num.trees = 500,
                   mtry = prf$mtry, min.node.size = prf$min_node, seed = 20260805))
})

c(xgb_repro = max(abs(xgb_keep_mit$pred - p2_fits[[tg_mit]]$xgb$pred)),
  lm_repro  = max(sapply(fold_models_mit, function(f)
    max(abs(predict(f$lm, newdata = f$test) -
              p2_fits[[tg_mit]]$lm[panel_p2$fold == f$fold])))),
  rf_repro  = max(sapply(fold_models_mit, function(f)
    max(abs(predict(f$rf, data = f$test)$predictions -
              p2_fits[[tg_mit]]$rf$pred[panel_p2$fold == f$fold])))))
shap_folds_m <- vector("list", 5)

for (k in 1:5) {
  fk  <- fold_models_mit[[k]]
  mk  <- xgb_keep_mit$models[[k]]
  bgk <- as.matrix(fk$train[, p2_features])
  Xk  <- as.matrix(fk$test[,  p2_features])
  
  pf_lm_k  <- function(M) as.numeric(predict(fk$lm, newdata = as.data.frame(M)))
  pf_rf_k  <- function(M) predict(fk$rf, data = as.data.frame(M))$predictions
  pf_xgb_k <- function(M) as.numeric(predict(mk, M))
  
  s_lm  <- shap_lm_fold(fk, Xk)
  s_xgb <- shap_batch(Xk, bgk, pf_xgb_k)
  s_rf  <- shap_batch(Xk, bgk, pf_rf_k)
  
  shap_folds_m[[k]] <- tibble(
    ISOcode = fk$test$ISOcode, Year = fk$test$Year, fold = k,
    baseline = (mean(pf_lm_k(bgk)) + mean(pf_rf_k(bgk)) + mean(pf_xgb_k(bgk))) / 3) %>%
    bind_cols(as_tibble((s_lm + s_rf + s_xgb) / 3),
              as_tibble(s_lm)  %>% rename_with(~paste0(.x, "_lm")),
              as_tibble(s_xgb) %>% rename_with(~paste0(.x, "_xgb")))
  
  saveRDS(shap_folds_m[[k]], sprintf("data/interim/shap_ihs_mitigation_fold%d.rds", k))
  cat("fold", k, "done", format(Sys.time(), "%H:%M:%S"), "\n")
}

shap_mit <- bind_rows(shap_folds_m)
Em <- as.matrix(shap_mit[, p2_features])
Lm2 <- as.matrix(shap_mit[, paste0(p2_features, "_lm")])
Xm2 <- as.matrix(shap_mit[, paste0(p2_features, "_xgb")])
Rm2 <- 3 * Em - Lm2 - Xm2

pred_m <- (p2_fits[[tg_mit]]$lm + p2_fits[[tg_mit]]$rf$pred + p2_fits[[tg_mit]]$xgb$pred) / 3
chk_m  <- panel_p2 %>% select(ISOcode, Year) %>% mutate(pred = pred_m) %>%
  inner_join(shap_mit, by = c("ISOcode", "Year"))

c(rows       = nrow(shap_mit),
  additivity = max(abs(rowSums(as.matrix(chk_m[, p2_features])) +
                         chk_m$baseline - chk_m$pred)))
lm2 <- colMeans(abs(Lm2)); rm2 <- colMeans(abs(Rm2))
xm2 <- colMeans(abs(Xm2)); em2 <- colMeans(abs(Em))
mm2 <- (lm2 + rm2 + xm2) / 3

round(rbind(lm = lm2, rf = rm2, xgb = xm2, ens3 = em2,
            members_mean = mm2, retention_pct = 100 * em2 / mm2), 4)
round(100 * em2 / sum(em2), 1)
rule_a <- trend_diag %>%
  mutate(trend_it = r2 > 0.7) %>%
  select(ISOcode, feature, trend_it)

proj_a <- fit_par %>%
  tidyr::crossing(Year = horizon) %>%
  left_join(rule_a, by = c("ISOcode", "feature")) %>%
  mutate(trend_it = ifelse(is.na(trend_it), FALSE, trend_it),
         value = ifelse(trend_it, last_val + b1 * (Year - 2023), last_val),
         value = ifelse(feature %in% c("vulnerability", "readiness"),
                        pmin(pmax(value, 0), 1), value)) %>%
  select(ISOcode, Year, feature, value) %>%
  pivot_wider(names_from = feature, values_from = value)

c(rows = nrow(proj_a), n_na = sum(is.na(proj_a)),
  n_trended = sum(rule_a$trend_it), n_series = nrow(rule_a))
X_a <- as.data.frame(proj_a[, p2_features])
pred_a2 <- (as.numeric(predict(m_lm_f, newdata = X_a)) +
              predict(m_rf_f, data = X_a)$predictions +
              as.numeric(predict(m_xgb_f, as.matrix(X_a)))) / 3

share_a <- tibble(ISOcode = proj_a$ISOcode, Year = proj_a$Year,
                  need_raw = pmax(sinh(pred_a2), 0)) %>%
  group_by(Year) %>%
  mutate(share_a = need_raw / sum(need_raw)) %>%
  ungroup() %>%
  select(ISOcode, Year, share_a)

cmp <- need_series %>%
  filter(period == "projected") %>%
  select(ISOcode, Year, share_b = need_share) %>%
  left_join(share_a, by = c("ISOcode", "Year")) %>%
  filter(Year == 2035) %>%
  mutate(diff_pp = 100 * (share_a - share_b))

c(n           = nrow(cmp),
  corr        = round(cor(cmp$share_a, cmp$share_b), 4),
  max_abs_pp  = round(max(abs(cmp$diff_pp)), 3),
  sum_abs_pp  = round(sum(abs(cmp$diff_pp)), 2))
cmp %>%
  left_join(panel_model %>% distinct(ISOcode, RecipientName), by = "ISOcode") %>%
  arrange(desc(abs(diff_pp))) %>%
  transmute(RecipientName,
            share_b_pct = round(100 * share_b, 2),
            share_a_pct = round(100 * share_a, 2),
            diff_pp     = round(diff_pp, 2)) %>%
  head(12) %>%
  as.data.frame()
tun <- panel_model %>%
  filter(ISOcode == "TUN") %>%
  transmute(Year,
            adapt_m = round(sinh(ihs_adaptation) / 1e6, 1),
            mitig_m = round(sinh(ihs_mitigation) / 1e6, 1),
            total_m = round(sinh(ihs_total) / 1e6, 1),
            vuln    = round(vulnerability, 3),
            read    = round(readiness, 3))

as.data.frame(tun)



clust_ctry %>% filter(ISOcode == "TUN") %>%
  transmute(cluster, vuln = round(vuln, 3), read = round(read, 3),
            usd_pc = round(usd_pc, 1), gap_ihs = round(gap_ihs, 3)) %>%
  as.data.frame()

sapply(p2_targets, function(t) c(sd_dv = sd(panel_p2[[t]]), sd_gap = sd(p2_fits[[t]]$gap)))
ls()
names(dv_panel)
length(all_years)
exists("d_f")
any(grepl("adaptation_sig", deparse(process_crs_year)))
f52_dat <- justice_gap %>%
  filter(target %in% c("ihs_adaptation", "ihs_mitigation", "ihs_total")) %>%
  mutate(receipt = ifelse(actual_ihs == 0, "Zero receipt", "Positive receipt"),
         flow    = recode(target,
                          ihs_adaptation = "Adaptation",
                          ihs_mitigation = "Mitigation",
                          ihs_total      = "Total"))

f52_means <- f52_dat %>%
  group_by(flow, receipt) %>%
  summarise(mean_gap = mean(gap_ens3), n = n(), .groups = "drop")

fig_5_2 <- ggplot(f52_dat, aes(x = gap_ens3, fill = receipt)) +
  geom_density(alpha = 0.5, colour = NA) +
  geom_vline(data = f52_means, aes(xintercept = mean_gap, colour = receipt),
             linetype = "dashed", linewidth = 0.7, show.legend = FALSE) +
  facet_wrap(~flow, ncol = 1, scales = "free_y") +
  scale_fill_grey(start = 0.25, end = 0.7) +
  scale_colour_grey(start = 0.25, end = 0.7) +
  labs(x = "Justice Gap (IHS scale)", y = NULL, fill = NULL,
       title = "The gap is a detector of exclusion, not under-provision") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top")

fig_5_2
f52_means
f53_dat <- clust_ctry %>%
  mutate(is_c4 = grepl("^C4", cluster))

fig_5_3 <- ggplot(f53_dat, aes(x = reorder(cluster, gap_ihs, FUN = mean),
                               y = gap_ihs, fill = is_c4)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_boxplot(outlier.size = 0.8, width = 0.6) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3) +
  scale_fill_manual(values = c(`FALSE` = "grey85", `TRUE` = "grey55"),
                    guide = "none") +
  coord_flip() +
  labs(x = NULL, y = "Country mean Justice Gap (IHS scale)",
       title = "One cluster of twelve drives nearly the whole signal",
       subtitle = "Diamonds mark cluster means") +
  theme_minimal(base_size = 11)

fig_5_3
justice_gap %>%
  group_by(target) %>%
  summarise(sd_dv = sd(actual_ihs), sd_gap = sd(gap_ens3))
justice_gap %>%
  mutate(zero = actual_ihs == 0) %>%
  group_by(target, zero) %>%
  summarise(mean_gap = mean(gap_ens3), n = n(), .groups = "drop") %>%
  as.data.frame()
fig_5_4a <- ggplot(band, aes(x = Year, y = redist_pledge)) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = seq(2024, 2035, 2)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = "Redistribution required (USD bn)",
       title = "The dollars grow") +
  theme_minimal(base_size = 11)

fig_5_4b <- ggplot(band, aes(x = Year, y = pct_of_pot)) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = seq(2024, 2035, 2)) +
  scale_y_continuous(limits = c(0, 40)) +
  labs(x = NULL, y = "Share of the pot to be moved (%)",
       title = "The share does not") +
  theme_minimal(base_size = 11)

fig_5_4a
fig_5_4b

ggsave("figs/fig_5_4a.png", fig_5_4a, width = 6.5, height = 3.2, dpi = 300)
ggsave("figs/fig_5_4b.png", fig_5_4b, width = 6.5, height = 3.2, dpi = 300)
ggsave("figs/fig_5_2.png", fig_5_2, width = 6.5, height = 7, dpi = 300)
ggsave("figs/fig_5_3.png", fig_5_3, width = 6.5, height = 4, dpi = 300)
model_compare %>% print(width = Inf)     # Table 4.4 — did it match?
as.data.frame(clust_prof)                # Table 4.6
table(clust_ctry$cluster)                # 48/24/51/12
names(gap_by_country)                    # before building Table 4.5
tab_4_5 <- bind_rows(
  tab_4_5_dat %>% slice_max(gap_ihs, n = 5) %>% mutate(block = "A. Most under-funded, IHS scale"),
  tab_4_5_dat %>% slice_min(gap_ihs, n = 5) %>% mutate(block = "B. Most over-funded, IHS scale"),
  tab_4_5_dat %>% slice_max(gap_bn,  n = 5) %>% mutate(block = "C. Most under-funded, USD"),
  tab_4_5_dat %>% slice_min(gap_bn,  n = 5) %>% mutate(block = "D. Most over-funded, USD")
) %>%
  transmute(block,
            Country = RecipientName,
            `Mean gap (IHS)`          = round(gap_ihs, 2),
            `Cumulative gap (USD bn)` = round(gap_bn, 2),
            `Zero-receipt years`      = n_zero)
print(tab_4_5, n = 20)
tab_4_5 %>% select(4:5) %>% print(n = 20)
saveRDS(list(model_compare = model_compare,
             clust_prof    = clust_prof,
             gap_by_country = gap_by_country,
             band          = band,
             justice_gap   = justice_gap),
        "data/interim/writeup_objects.rds")
obj_names <- ls()
obj_sizes <- sapply(obj_names, function(x) as.numeric(object.size(get(x))))
length(obj_names)
round(sum(obj_sizes) / 1e6, 1)
round(sort(obj_sizes, decreasing = TRUE)[1:20] / 1e6, 1)
grep("shap|phase1|proj|gap|band|clust|compare|need|fit", obj_names, value = TRUE)
keep <- c("m_phase1_c", "model_compare", "ens_compare", "p2_fits",
          "justice_gap", "gap_all", "gap_by_country", "gap_ctry",
          "clust_ctry", "clust_dat", "clust_prof",
          "shap_total", "shap_adapt", "shap_mit", "shap_exact",
          "band", "gap_proj", "proj_feat", "pred_proj", "proj_a",
          "fit_par", "X_proj", "need_series",
          "panel_analysis", "panel_model", "panel_p2")
setdiff(keep, obj_names)
dir.create("data/interim", recursive = TRUE, showWarnings = FALSE)
writeup <- mget(keep)
saveRDS(writeup, "data/interim/writeup_objects.rds")
round(file.size("data/interim/writeup_objects.rds") / 1e6, 1)
names(readRDS("data/interim/writeup_objects.rds"))
nrow(gap_by_country)
summary(gap_by_country$total_gap_usd)
names(panel_analysis)
tab_4_5_dat <- justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(ISOcode) %>%
  summarise(gap_ihs = mean(gap_ens3),
            gap_bn  = sum(gap_usd_share) / 1e9,
            n_zero  = sum(actual_ihs == 0),
            .groups = "drop") %>%
  left_join(panel_analysis %>% distinct(ISOcode, RecipientName), by = "ISOcode")
nrow(tab_4_5_dat)
round(sum(tab_4_5_dat$gap_bn), 6)
tab_4_5_dat %>% arrange(desc(gap_ihs)) %>% slice_head(n = 10)
tab_4_5_dat %>% arrange(desc(gap_bn)) %>% slice_head(n = 10)
tab_4_5_dat %>% arrange(gap_ihs) %>% slice_head(n = 10)
tab_4_5_dat %>% arrange(gap_bn)  %>% slice_head(n = 10)

class(m_phase1_c)
length(m_phase1_c)
names(m_phase1_c)
ls(pattern = "^m_|^fe_|^re_|^rob")

keep2 <- c(keep, "m_phase1", "m_rob1", "m_rob2", "m_rob4",
           "fe_ind", "re_ind", "fe_h", "fe_total", "re_total",
           "m_lm_f", "m_rf_f", "m_xgb_f", "tab_4_5_dat")
setdiff(keep2, ls())
saveRDS(mget(keep2), "data/interim/writeup_objects.rds")
round(file.size("data/interim/writeup_objects.rds") / 1e6, 1)
length(readRDS("data/interim/writeup_objects.rds"))
etable(m_phase1_c)
etable(m_rob2)
etable(m_rob1)
etable(m_rob4)

ct <- coeftable(m_phase1_c)
class(ct); dim(ct); names(ct)
head(ct, 3)
head(confint(m_phase1_c), 3)
class(shap_total); dim(shap_total); names(shap_total)
head(shap_total, 4)
"patchwork" %in% rownames(installed.packages())
names(shap_adapt); names(shap_mit)
shap_long <- bind_rows(total = shap_total, adaptation = shap_adapt, mitigation = shap_mit, .id = "flow") %>%
  select(flow, vulnerability, readiness, ln_pop, ln_gdp_pc) %>%
  pivot_longer(-flow, names_to = "feature", values_to = "phi") %>%
  group_by(flow, feature) %>%
  summarise(mean_abs = mean(abs(phi)), .groups = "drop") %>%
  group_by(flow) %>%
  mutate(share = 100 * mean_abs / sum(mean_abs)) %>%
  ungroup()
shap_long %>% arrange(flow, desc(share)) %>% print(n = 12)
coef_panel <- bind_rows(
  Principal   = left_join(coeftable(m_phase1_c), confint(m_phase1_c), by = c("id", "lhs", "coefficient")),
  Significant = left_join(coeftable(m_rob1),     confint(m_rob1),     by = c("id", "lhs", "coefficient")),
  .id = "coding"
) %>%
  filter(coefficient == "vuln_c") %>%
  transmute(coding,
            flow = factor(sub("^ihs_", "", sub("_sig$", "", lhs)),
                          levels = c("total", "mitigation", "adaptation"),
                          labels = c("Total", "Mitigation", "Adaptation")),
            est = Estimate, lo = `2.5 %`, hi = `97.5 %`)
library(ggplot2)
library(patchwork)

p_left <- ggplot(coef_panel, aes(x = flow, y = est, colour = coding)) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.4, colour = "grey30") +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.5), size = 0.45) +
  coord_flip() +
  scale_colour_manual(values = c(Principal = "#1f4e79", Significant = "#c05640")) +
  labs(subtitle = "Panel regression: vulnerability coefficient", x = NULL, y = "Coefficient (IHS scale), 95% CI", colour = "Rio Marker coding") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
p_left
shap_plot <- bind_rows(total = shap_total, adaptation = shap_adapt, mitigation = shap_mit, .id = "flow") %>%
  select(flow, vulnerability, readiness, ln_pop, ln_gdp_pc) %>%
  pivot_longer(-flow, names_to = "feature", values_to = "phi") %>%
  group_by(flow, feature) %>%
  summarise(mean_abs = mean(abs(phi)), .groups = "drop") %>%
  group_by(flow) %>%
  mutate(share = 100 * mean_abs / sum(mean_abs)) %>%
  ungroup() %>%
  mutate(feature = factor(feature,
                          levels = c("vulnerability", "ln_gdp_pc", "readiness", "ln_pop"),
                          labels = c("Vulnerability", "ln GDP pc", "Readiness", "ln Population")),
         flow = factor(flow, levels = c("total", "mitigation", "adaptation"),
                       labels = c("Total", "Mitigation", "Adaptation")))
p_right <- ggplot(shap_plot, aes(x = flow, y = share, fill = feature)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = ifelse(feature == "Vulnerability", sprintf("%.1f%%", share), "")),
            position = position_stack(vjust = 0.5), size = 3, colour = "white") +
  coord_flip() +
  scale_fill_manual(values = c(Vulnerability = "#c05640", `ln GDP pc` = "#8aa9c4", Readiness = "#5b8ba8", `ln Population` = "#1f4e79")) +
  labs(subtitle = "Need-only ensemble: SHAP attribution", x = NULL, y = "Share of mean absolute attribution (%)", fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
p_right


fig_5_1 <- (p_left | p_right) +
  plot_annotation(title = "Two methods, one verdict on vulnerability",
                  theme = theme(plot.title = element_text(size = 13, face = "bold")))
ggsave("figs/fig_5_1.png", fig_5_1, width = 11, height = 4.5, dpi = 300)
round(file.size("figs/fig_5_1.png") / 1e6, 2)

library(fixest)

list2env(readRDS("data/interim/writeup_objects.rds"), envir = .GlobalEnv)

sapply(list(m_phase1_c = m_phase1_c,
            m_rob1     = m_rob1,
            m_rob2     = m_rob2,
            m_rob4     = m_rob4), length)

names(m_phase1_c)
names(m_rob2)

names(coef(m_phase1_c[[1]]))
names(coef(m_rob1[[1]]))
names(coef(m_rob2[[1]]))
names(coef(m_rob4[[1]]))
round(coef(m_phase1_c[[1]])[c("vuln_c", "gov_c", "vuln_c:gov_c")], 3)

library(fixest)

tab_4_1_rows <- c("vuln_c", "gov_c", "income_groupUpper middle", "vuln_c:gov_c")
tab_4_1_labs <- c("Vulnerability (centred)", "Governance (centred)",
                  "Upper-middle income", "Vulnerability x governance")

fmt_cell <- function(model, term) {
  ct <- coeftable(model)
  if (!term %in% rownames(ct)) return(NA_character_)
  b <- ct[term, "Estimate"]
  s <- ct[term, "Std. Error"]
  p <- ct[term, "Pr(>|t|)"]
  mark <- if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else ""
  paste0(sprintf("%.3f", b), mark, " (", sprintf("%.3f", s), ")")
}

tab_4_1 <- data.frame(
  Coefficient = c(tab_4_1_labs, "Observations", "Within R2"),
  Adaptation = c(sapply(tab_4_1_rows, fmt_cell, model = m_phase1_c[[1]]),
                 format(nobs(m_phase1_c[[1]]), big.mark = ","),
                 sprintf("%.4f", r2(m_phase1_c[[1]], "wr2"))),
  Mitigation = c(sapply(tab_4_1_rows, fmt_cell, model = m_phase1_c[[2]]),
                 format(nobs(m_phase1_c[[2]]), big.mark = ","),
                 sprintf("%.4f", r2(m_phase1_c[[2]], "wr2"))),
  Total = c(sapply(tab_4_1_rows, fmt_cell, model = m_phase1_c[[3]]),
            format(nobs(m_phase1_c[[3]]), big.mark = ","),
            sprintf("%.4f", r2(m_phase1_c[[3]], "wr2"))),
  row.names = NULL, stringsAsFactors = FALSE
)

print(tab_4_1, right = FALSE)


library(fixest); library(ggplot2)

fig_4_1_specs <- list(
  list(label = "Main",               model = m_phase1_c[[1]], main = "vuln_c",     inter = "vuln_c:gov_c"),
  list(label = "Winsorised",         model = m_rob4[[1]],     main = "vuln_c",     inter = "vuln_c:gov_c"),
  list(label = "Significant-marked", model = m_rob1[[1]],     main = "vuln_c",     inter = "vuln_c:gov_c"),
  list(label = "Lagged",             model = m_rob2[[1]],     main = "vuln_c_lag", inter = "vuln_c_lag:gov_c_lag")
)

grab <- function(model, term) {
  ct <- coeftable(model); ci <- confint(model)
  if (!term %in% rownames(ct)) stop(paste("term not found:", term))
  data.frame(estimate = ct[term, "Estimate"],
             lo = as.numeric(ci[term, 1]), hi = as.numeric(ci[term, 2]),
             p  = ct[term, "Pr(>|t|)"])
}

fig_4_1_dat <- do.call(rbind, lapply(fig_4_1_specs, function(s)
  rbind(cbind(spec = s$label, term = "Vulnerability",              grab(s$model, s$main)),
        cbind(spec = s$label, term = "Vulnerability x governance", grab(s$model, s$inter)))))

fig_4_1_dat <- transform(fig_4_1_dat,
                         spec = factor(spec, levels = rev(c("Main", "Winsorised", "Significant-marked", "Lagged"))),
                         term = factor(term, levels = c("Vulnerability", "Vulnerability \u00d7 governance"),
                                       labels = c("Vulnerability", "Vulnerability \u00d7 governance")),
                         sig3 = factor(ifelse(p < 0.05, "p < 0.05", ifelse(p < 0.10, "p < 0.10", "not significant")),
                                       levels = c("p < 0.05", "p < 0.10", "not significant")))

fig_4_1_dat$term <- factor(rep(c("Vulnerability", "Vulnerability \u00d7 governance"), 4),
                           levels = c("Vulnerability", "Vulnerability \u00d7 governance"))

fig_4_1 <- ggplot(fig_4_1_dat, aes(x = estimate, y = spec, colour = sig3)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4, colour = "grey40") +
  geom_pointrange(aes(xmin = lo, xmax = hi), linewidth = 0.6, size = 0.45) +
  facet_wrap(~ term, scales = "free_x") +
  scale_colour_manual(values = c("p < 0.05" = "#B2182B", "p < 0.10" = "#EF8A62",
                                 "not significant" = "grey45"), name = NULL) +
  labs(x = "Coefficient (IHS scale), 95% confidence interval", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

ggsave("figs/fig_4_1.png", fig_4_1, width = 9, height = 4.2, dpi = 300)

fig_4_1_dat[, c("spec", "estimate", "lo", "hi", "sig3")]

file.exists(c("figs/fig_4_1.png", "figs/fig_band.png",
              "figs/fig_pct.png", "figs/fig_slope.png"))

list2env(readRDS("data/interim/writeup_objects.rds"), envir = .GlobalEnv)

names(justice_gap)
table(justice_gap$target)
intersect(c("ISOcode", "RecipientName"), names(panel_analysis))
f42_dat <- justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(ISOcode) %>%
  summarise(gap_ihs = mean(gap_ens3),
            gap_bn  = sum(gap_usd_share) / 1e9,
            n_zero  = sum(actual_ihs == 0),
            .groups = "drop") %>%
  left_join(panel_analysis %>% distinct(ISOcode, RecipientName),
            by = "ISOcode") %>%
  mutate(country = RecipientName,
         country = ifelse(country == "China (People's Republic of)",
                          "China", country),
         country = ifelse(country == "Syrian Arab Republic",
                          "Syria", country))

f42_top <- bind_rows(
  f42_dat %>% slice_max(gap_ihs, n = 10) %>%
    transmute(country, n_zero, value = gap_ihs,
              panel = "A. Ten most under-funded, IHS scale"),
  f42_dat %>% slice_max(gap_bn, n = 10) %>%
    transmute(country, n_zero, value = gap_bn,
              panel = "B. Ten most under-funded, cumulative USD bn")
)

f42_both <- intersect(
  f42_top$country[f42_top$panel == "A. Ten most under-funded, IHS scale"],
  f42_top$country[f42_top$panel == "B. Ten most under-funded, cumulative USD bn"])

f42_top <- f42_top %>%
  mutate(in_both = country %in% f42_both,
         key = paste(panel, country, sep = " | ")) %>%
  arrange(panel, value)
f42_top$key <- factor(f42_top$key, levels = f42_top$key)
f42_lab <- setNames(f42_top$country, f42_top$key)
nrow(f42_dat)
round(sum(f42_dat$gap_bn), 6)
f42_both
f42_top %>% select(panel, country, value, n_zero) %>% print(n = 20)
fig_4_2 <- ggplot(f42_top, aes(x = value, y = key, fill = n_zero)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = round(value, 2)), hjust = -0.2, size = 3) +
  scale_y_discrete(labels = f42_lab) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
  scale_fill_gradient(low = "grey80", high = "grey20", limits = c(0, 10),
                      name = "Years receiving\nno climate finance\n(out of 14)") +
  facet_wrap(~ panel, scales = "free") +
  labs(x = NULL, y = NULL,
       title = "One metric, two entirely different sets of countries",
       subtitle = "No country appears in both rankings") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank())

fig_4_2
ggsave("figs/fig_4_2_rankings.png", fig_4_2, width = 10, height = 4.5, dpi = 300)
round(file.size("figs/fig_4_2_rankings.png") / 1e6, 2)
f42_top %>% count(panel, wt = n_zero, name = "total_zero_years")
range(f42_top$value[f42_top$panel == "A. Ten most under-funded, IHS scale"])

names(clust_ctry)
names(clust_dat)
head(clust_ctry, 3)
summary(clust_dat[, sapply(clust_dat, is.numeric)])
ok_pal <- c("#0072B2", "#E69F00", "#009E73", "#D55E00")

f43_dat <- clust_ctry %>%
  mutate(side = factor(ifelse(gap_ihs > 0, "Under-funded", "Over-funded"),
                       levels = c("Under-funded", "Over-funded")),
         absgap = abs(gap_ihs),
         label = ifelse(grepl("^C4", cluster), RecipientName, NA_character_),
         label = ifelse(label == "China (People's Republic of)", "China", label),
         label = ifelse(label == "Syrian Arab Republic", "Syria", label))

f43_base <- function(yvar, ylab, sub) {
  ggplot(f43_dat, aes(x = vuln, y = .data[[yvar]],
                      colour = cluster, size = absgap, shape = side)) +
    geom_point(alpha = 0.85) +
    scale_colour_manual(values = ok_pal, name = NULL) +
    scale_shape_manual(values = c(`Under-funded` = 16, `Over-funded` = 1),
                       name = NULL) +
    scale_size_continuous(range = c(1.2, 6), name = "Gap size\n(IHS scale)") +
    labs(x = "Vulnerability (ND-GAIN)", y = ylab, subtitle = sub) +
    theme_minimal(base_size = 11)
}

f43_a <- f43_base("read", "Readiness (ND-GAIN)",
                  "A. The two ND-GAIN dimensions")

f43_b <- f43_base("usd_pc", "Climate finance per capita (USD, log scale)",
                  "B. Receipts separate C1 from C4") +
  scale_y_log10(breaks = c(1, 10, 100, 1000),
                labels = c("1", "10", "100", "1,000")) +
  ggrepel::geom_text_repel(aes(label = label), size = 2.8, colour = "grey25",
                           na.rm = TRUE, max.overlaps = 20, seed = 1,
                           min.segment.length = 0, segment.size = 0.2,
                           segment.colour = "grey55", box.padding = 0.45,
                           show.legend = FALSE)

fig_4_3 <- f43_a + f43_b + patchwork::plot_layout(guides = "collect") +
  patchwork::plot_annotation(
    title = "Four country types, and why C4 is not simply a vulnerable group")

fig_4_3
ggsave("figs/fig_4_3_clusters.png", fig_4_3, width = 11, height = 4.8, dpi = 300)
sum(!is.na(f43_dat$label))
nrow(f43_dat)
ls(pattern = "proj|need|act_share|gap_proj")

str(proj_a)
str(act_share)
ls(pattern = "fit|mod|rf|xgb|lin|ens|final")

str(pred_proj)
str(X_proj)
head(need_series)
class(m_rf_f)
class(m_xgb_f)
class(baseline_lm)

formula(baseline_lm)
nobs(baseline_lm)
str(panel_model)
grep("panel|dat|p2", ls(), value = TRUE)
str(panel_p2, max.level = 1, list.len = 12)
nrow(panel_p2)
p2_features
m_lin_f <- lm(reformulate(p2_features, response = "ihs_total"),
              data = panel_p2)

nobs(m_lin_f)
round(coef(m_lin_f), 4)
round(coef(m_lin_f)[-1] * sapply(panel_p2[p2_features], sd), 4)
X_proj_a <- as.data.frame(proj_a[, p2_features])

pred_lin_a <- predict(m_lin_f, newdata = X_proj_a)
pred_rf_a  <- predict(m_rf_f, data = X_proj_a)$predictions
pred_xgb_a <- predict(m_xgb_f, newdata = as.matrix(X_proj_a))

identical(names(X_proj_a), names(X_proj))
c(length(pred_lin_a), length(pred_rf_a), length(pred_xgb_a))
pred_ens_a <- (pred_lin_a + pred_rf_a + pred_xgb_a) / 3

length(pred_ens_a)
summary(pred_ens_a)
summary(pred_proj)
round(cor(pred_ens_a, pred_proj), 4)

library(dplyr)

need_a <- tibble(ISOcode = proj_a$ISOcode,
                 Year    = proj_a$Year,
                 pred    = pred_ens_a) |>
  mutate(need_raw = sinh(pred)) |>
  group_by(Year) |>
  mutate(need_share = need_raw / sum(need_raw)) |>
  ungroup()

need_a |> group_by(Year) |> summarise(s = sum(need_share), n = n())
agg_a <- need_a |>
  select(ISOcode, Year, need_share) |>
  left_join(act_share |> select(ISOcode, actual_share), by = "ISOcode") |>
  group_by(Year) |>
  summarise(
    n        = n(),
    n_miss   = sum(is.na(actual_share)),
    pct_pos  = 100 * sum(pmax(need_share - actual_share, 0)),
    pct_half = 100 * 0.5 * sum(abs(need_share - actual_share))
  )

print(as.data.frame(agg_a), digits = 4)

str(ens_compare)
str(model_compare)
str(pred_ens3_all)
print(as.data.frame(ens_compare), digits = 3)

str(f52_dat)
head(f52_dat)
grep("gap|oof", ls(), value = TRUE)

gap_recap <- f52_dat |>
  group_by(target, receipt) |>
  summarise(n = n(),
            mean_gap = mean(gap_ens3),
            .groups = "drop") |>
  arrange(target, receipt)

print(as.data.frame(gap_recap), digits = 4)

f52_dat |>
  group_by(target) |>
  summarise(n = n(),
            overall_mean = mean(gap_ens3),
            pct_positive = 100 * mean(gap_ens3 > 0),
            .groups = "drop") |>
  as.data.frame() |>
  print(digits = 4)
fig_4_1_dat |> filter(grepl("agg|vuln", term, ignore.case = TRUE)) |> as.data.frame()
f52_dat |> group_by(target) |>
  summarise(sd_gap = sd(gap_ens3), sd_actual = sd(actual_ihs),
            ratio = sd(gap_ens3)/sd(actual_ihs), .groups="drop") |>
  as.data.frame() |> print(digits = 4)
str(justice_gap)
str(gap_ctry)
justice_gap |> group_by(target) |>
  summarise(sd_actual = sd(actual_ihs),
            sd_gap    = sd(gap_ens3),
            ratio     = sd(gap_ens3)/sd(actual_ihs),
            var_expl  = 1 - (sd(gap_ens3)/sd(actual_ihs))^2,
            .groups = "drop") |>
  as.data.frame() |> print(digits = 4)
f42_dat |> select(any_of(c("ISOcode","country","panel","zero_years","n_zero"))) |> as.data.frame()

grep("need|share|proj|alt|rule", ls(), value = TRUE, ignore.case = TRUE)
dim(chk)
names(chk)
for (nm in c("rule_a", "rule_b", "need_a", "share_a", "proj_a",
             "gap_proj", "pred_proj", "act_share", "need_series")) {
  if (!exists(nm)) { cat("\n---", nm, "--- NOT FOUND\n"); next }
  obj <- get(nm)
  cat("\n---", nm, "---\n")
  cat("class:", class(obj), "\n")
  cat("dim:  ", dim(obj), "\n")
  cat("names:", names(obj), "\n")
}

library(dplyr)

cmp <- full_join(
  select(need_a,  ISOcode, Year, ns_alt1 = need_share),
  select(share_a, ISOcode, Year, ns_alt2 = share_a),
  by = c("ISOcode", "Year")
) %>%
  full_join(
    select(gap_proj, ISOcode, Year, ns_rep = need_share),
    by = c("ISOcode", "Year")
  )

cat("rows after join:", nrow(cmp), "(expect 1572)\n")
cat("NAs by column:  ", sum(is.na(cmp$ns_alt1)),
    sum(is.na(cmp$ns_alt2)),
    sum(is.na(cmp$ns_rep)), "\n")
cat("alt1 vs alt2, max abs diff:", max(abs(cmp$ns_alt1 - cmp$ns_alt2)), "\n")
cat("alt1 vs rep,  max abs diff:", max(abs(cmp$ns_alt1 - cmp$ns_rep)), "\n\n")

cmp %>%
  group_by(Year) %>%
  summarise(sum_rep  = sum(ns_rep),
            sum_alt1 = sum(ns_alt1),
            n        = n()) %>%
  as.data.frame() %>%
  print()
reloc <- cmp %>%
  mutate(delta_pp = (ns_alt1 - ns_rep) * 100) %>%
  group_by(Year) %>%
  summarise(
    max_move   = max(abs(delta_pp)),
    reloc      = sum(pmax(delta_pp, 0)),
    net        = sum(delta_pp),
    n_gainers  = sum(delta_pp > 0),
    .groups = "drop"
  )

print(as.data.frame(reloc))

cat("\nmax single-country move, any year:", max(reloc$max_move), "\n")
cat("relocation 2024:", reloc$reloc[reloc$Year == 2024], "\n")
cat("relocation 2035:", reloc$reloc[reloc$Year == 2035], "\n")


length(unique(chk$baseline))
table(chk$Year, chk$baseline == chk$baseline[match(chk$Year, chk$Year)])[, 1][1:3]
chk %>%
  group_by(Year) %>%
  summarise(n_distinct_baseline = n_distinct(baseline),
            first_baseline      = first(baseline),
            .groups = "drop") %>%
  as.data.frame()
grep("gap|actual|receipt|flow|ihs|obs|panel|dat", ls(), value = TRUE, ignore.case = TRUE)
chk %>%
  group_by(fold) %>%
  summarise(n_distinct_baseline = n_distinct(baseline),
            baseline_val        = first(baseline),
            n                   = n(),
            .groups = "drop") %>%
  as.data.frame()
for (nm in c("justice_gap", "gap_all", "gap_by_country", "gap_ctry",
             "gap_check", "gap_recap")) {
  if (!exists(nm)) { cat("\n---", nm, "--- NOT FOUND\n"); next }
  obj <- get(nm)
  cat("\n---", nm, "---\n")
  cat("dim:  ", dim(obj), "\n")
  cat("names:", names(obj), "\n")
}
jg_tot <- justice_gap %>% filter(target == "ihs_total")
stopifnot(nrow(jg_tot) == 1861)

recon <- jg_tot %>%
  group_by(ISOcode) %>%
  summarise(mean_gap_ihs = mean(gap_ens3),
            total_gap_usd = sum(gap_usd),
            n_zero = sum(actual_usd == 0),
            .groups = "drop")

cmp2 <- recon %>%
  inner_join(gap_by_country, by = "ISOcode", suffix = c("_new", "_old")) %>%
  inner_join(gap_ctry, by = "ISOcode")
stopifnot(nrow(cmp2) == 135)

cat("max diff vs gap_by_country (ihs):",
    max(abs(cmp2$mean_gap_ihs_new - cmp2$mean_gap_ihs_old)), "\n")
cat("max diff vs gap_by_country (usd):",
    max(abs(cmp2$total_gap_usd_new - cmp2$total_gap_usd_old)), "\n")
cat("max diff vs gap_ctry:",
    max(abs(cmp2$mean_gap_ihs_new - cmp2$gap_ihs)), "\n")

cat("\nzero-receipt country-years:", sum(jg_tot$actual_usd == 0),
    "=", round(100 * mean(jg_tot$actual_usd == 0), 1), "% (text: 112, 6.0%)\n")
cat("sd(actual_ihs):", sd(jg_tot$actual_ihs), "(text: 4.772)\n")
cat("sd(gap_ens3):  ", sd(jg_tot$gap_ens3), "(text: 4.215)\n")
cat("ratio:", sd(jg_tot$gap_ens3) / sd(jg_tot$actual_ihs), "(text: 0.883)\n")
cat("positive gap share:", round(100 * mean(jg_tot$gap_ens3 > 0), 1), "% (text: 33.5)\n")

cat("\ntop 5 by cumulative USD gap (text: Pakistan 8.33bn):\n")
print(as.data.frame(head(arrange(recon, desc(total_gap_usd)), 5)))

recon2 <- jg_tot %>%
  group_by(ISOcode) %>%
  summarise(gap_usd_sum       = sum(gap_usd),
            gap_usd_share_sum = sum(gap_usd_share),
            mean_gap_ihs      = mean(gap_ens3),
            n_zero            = sum(actual_usd == 0),
            .groups = "drop")

cat("TOP 5 by gap_usd_share:\n")
print(as.data.frame(head(arrange(recon2, desc(gap_usd_share_sum)), 5)))

cat("\nPakistan:\n")
print(as.data.frame(filter(recon2, ISOcode == "PAK")))

cat("\nyearly sums, actual vs the two predicted scales (USD bn):\n")
jg_tot %>%
  group_by(Year) %>%
  summarise(actual = sum(actual_usd)/1e9,
            pred_usd = sum(pred_usd)/1e9,
            need_usd = sum(need_usd)/1e9,
            .groups = "drop") %>%
  as.data.frame() %>% print()
grep("fit|mod|ens|tune|best|param|xgb|rf|learner", ls(), value = TRUE, ignore.case = TRUE)
for (nm in c("best_rf_f", "best_xgb_f", "m_rf_f", "m_xgb_f",
             "base_ens3", "fit_par", "model_vars")) {
  if (!exists(nm)) { cat("\n---", nm, "--- NOT FOUND\n"); next }
  obj <- get(nm)
  cat("\n---", nm, "--- class:", class(obj)[1], "\n")
  if (is.data.frame(obj)) print(as.data.frame(obj)) else str(obj, max.level = 1)
}
ls(pattern = "lm|lin|glm|ols")

fml_tg
dim(panel_p2); names(panel_p2)
model_vars
head(as.data.frame(panel_p2), 3)
cor(pred_ens3, jg_tot$pred_ens3)
head(pred_ens3, 3)
length(pred_ens3)

class(m_lin_f); class(m_lm_f)
coef(m_lm_f)
coef(m_lin_f)
d <- panel_p2 %>%
  left_join(select(jg_tot, ISOcode, Year, pred_ens3_stored = pred_ens3),
            by = c("ISOcode", "Year"))
stopifnot(nrow(d) == 1861, sum(is.na(d$pred_ens3_stored)) == 0)

p_rf  <- predict(m_rf_f, data = d)$predictions
p_xgb <- predict(m_xgb_f, newdata = as.matrix(d[, c("vulnerability","readiness","ln_pop","ln_gdp_pc")]))
p_lm  <- predict(m_lm_f, newdata = d)

p_eq <- (p_rf + p_xgb + p_lm) / 3

cat("equal-weight vs stored — cor:", cor(p_eq, d$pred_ens3_stored),
    " max abs diff:", max(abs(p_eq - d$pred_ens3_stored)), "\n")

feat <- c("vulnerability","readiness","ln_pop","ln_gdp_pc")

t0 <- Sys.time()
for (k in 1:5) {
  tr <- panel_p2[panel_p2$fold != k, ]
  te <- panel_p2[panel_p2$fold == k, ]
  r <- ranger::ranger(fml_tg, data = tr, num.trees = 500,
                      mtry = 2, min.node.size = 100)
  x <- xgboost::xgb.train(
    params = list(objective = "reg:squarederror", eta = 0.01,
                  max_depth = 2, min_child_weight = 20),
    data = xgboost::xgb.DMatrix(as.matrix(tr[, feat]), label = tr$ihs_total),
    nrounds = 600, verbose = 0)
  l <- lm(fml_tg, data = tr)
}
cat("one replicate (5 folds, 3 learners):",
    round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "sec\n")

library(ranger); library(xgboost)

feat <- c("vulnerability","readiness","ln_pop","ln_gdp_pc")
countries <- unique(panel_p2$ISOcode)
stopifnot(length(countries) == 135)

oof_predict <- function(dat) {
  out <- numeric(nrow(dat))
  for (k in sort(unique(dat$fold))) {
    itr <- dat$fold != k; ite <- dat$fold == k
    tr <- dat[itr, ]; te <- dat[ite, ]
    p_rf <- predict(ranger(fml_tg, data = tr, num.trees = 500,
                           mtry = 2, min.node.size = 100),
                    data = te)$predictions
    p_xg <- predict(xgb.train(
      params = list(objective = "reg:squarederror", eta = 0.01,
                    max_depth = 2, min_child_weight = 20),
      data = xgb.DMatrix(as.matrix(tr[, feat]), label = tr$ihs_total),
      nrounds = 600, verbose = 0),
      newdata = as.matrix(te[, feat]))
    p_lm <- predict(lm(fml_tg, data = tr), newdata = te)
    out[ite] <- (p_rf + p_xg + p_lm) / 3
  }
  out
}

# CORRECTNESS TEST: no resampling — should reproduce the stored gaps
p_check <- oof_predict(panel_p2)
g_check <- p_check - panel_p2$ihs_total
cat("wrapper vs stored gap_ens3 — cor:", cor(g_check, d$pred_ens3_stored - d$ihs_total),
    " max abs diff:", max(abs(g_check - (d$pred_ens3_stored - d$ihs_total))), "\n")
panel_p2 %>% group_by(ISOcode) %>%
  summarise(n_folds = n_distinct(fold)) %>%
  count(n_folds)
set.seed(2026)
B <- 200
boot <- vector("list", B)
t0 <- Sys.time()

for (b in seq_len(B)) {
  pick <- sample(countries, length(countries), replace = TRUE)
  dat <- do.call(rbind, lapply(seq_along(pick), function(i) {
    z <- panel_p2[panel_p2$ISOcode == pick[i], ]
    z$rep_id <- i
    z
  }))
  dat$fold <- ((match(dat$rep_id, unique(dat$rep_id)) - 1) %% 5) + 1
  
  p <- oof_predict(dat)
  boot[[b]] <- data.frame(ISOcode = dat$ISOcode, b = b,
                          gap = p - dat$ihs_total)
  if (b %% 10 == 0) cat("replicate", b, "of", B, "—",
                        round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
}
saveRDS(boot, "boot_gaps_total.rds")
cat("done:", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")

gap_ci <- bind_rows(boot) %>%
  group_by(b, ISOcode) %>% summarise(mg = mean(gap), .groups = "drop") %>%
  group_by(ISOcode) %>%
  summarise(lo = quantile(mg, 0.05), hi = quantile(mg, 0.95),
            n_reps = n(), .groups = "drop")

point <- jg_tot %>% group_by(ISOcode) %>%
  summarise(point = mean(gap_ens3), .groups = "drop")

res <- inner_join(point, gap_ci, by = "ISOcode") %>%
  mutate(width = hi - lo) %>% arrange(desc(point))

print(as.data.frame(head(res, 12)))
cat("\npanel median point gap:", median(point$point), "\n")
cat("top-10 whose 5th pct exceeds the panel median:",
    sum(head(res$lo, 10) > median(point$point)), "of 10\n")

obj <- readRDS("data/interim/writeup_objects.rds")
names(obj)
exists("m_rob1"); exists("m_rob2"); exists("m_rob4")
m_main <- obj$m_phase1_c
m_sig  <- obj$m_rob1
m_lag  <- obj$m_rob2
m_win  <- obj$m_rob4
length(m_main); length(m_sig); length(m_lag); length(m_win)
names(m_main)
library(fixest)
etable(m_main, digits = 3)
names(m_sig)
etable(m_main, digits = 3)
library(fixest)
tab_A1 <- etable(m_main, digits = 3)
tab_A2 <- etable(m_sig,  digits = 3)
tab_A3 <- etable(m_lag,  digits = 3)
tab_A4 <- etable(m_win,  digits = 3)
write.csv(tab_A1, "appendix_A1.csv")
write.csv(tab_A2, "appendix_A2.csv")
write.csv(tab_A3, "appendix_A3.csv")
write.csv(tab_A4, "appendix_A4.csv")
list.files(pattern = "^appendix_A")
lab <- c(
  readiness                  = "Readiness",
  ln_gdp_pc                  = "Log GDP per capita",
  ln_pop                     = "Log population",
  vuln_c                     = "Vulnerability (centred)",
  gov_c                      = "Governance (centred)",
  "income_groupLower middle" = "Lower-middle income",
  "income_groupUpper middle" = "Upper-middle income",
  income_groupHigh           = "High income",
  ISOcode                    = "Country",
  ihs_adaptation             = "Adaptation",
  ihs_mitigation             = "Mitigation",
  ihs_total                  = "Total",
  ihs_adaptation_sig         = "Adaptation",
  ihs_mitigation_sig         = "Mitigation",
  ihs_total_sig              = "Total"
)
write.csv(etable(m_main, digits = 3, dict = lab), "appendix_A1.csv")
write.csv(etable(m_sig,  digits = 3, dict = lab), "appendix_A2.csv")
write.csv(etable(m_lag,  digits = 3, dict = lab), "appendix_A3.csv")
write.csv(etable(m_win,  digits = 3, dict = lab), "appendix_A4.csv")
etable(m_sig, digits = 3, dict = lab)
etable(m_lag, digits = 3, dict = lab)
etable(m_win, digits = 3, dict = lab)

lab <- c(lab,
         readiness_lag = "Readiness", ln_gdp_pc_lag = "Log GDP per capita",
         ln_pop_lag = "Log population", vuln_c_lag = "Vulnerability (centred)",
         gov_c_lag = "Governance (centred)",
         "income_group_lagLower middle" = "Lower-middle income",
         "income_group_lagUpper middle" = "Upper-middle income",
         income_group_lagHigh = "High income",
         ihs_adaptation_w = "Adaptation", ihs_mitigation_w = "Mitigation",
         ihs_total_w = "Total")
write.csv(etable(m_lag, digits = 3, dict = lab), "appendix_A3.csv")
write.csv(etable(m_win, digits = 3, dict = lab), "appendix_A4.csv")

library(tidyverse)
library(data.table)

sapply(c("f42_dat", "jg_tot", "boot", "res", "point"), exists)
list2env(readRDS("data/interim/writeup_objects.rds"), envir = .GlobalEnv)

sapply(c("justice_gap", "panel_analysis"), exists)
f42_dat <- justice_gap %>%
  filter(target == "ihs_total") %>%
  group_by(ISOcode) %>%
  summarise(gap_ihs = mean(gap_ens3),
            gap_bn  = sum(gap_usd_share) / 1e9,
            n_zero  = sum(actual_ihs == 0),
            .groups = "drop") %>%
  left_join(panel_analysis %>% distinct(ISOcode, RecipientName),
            by = "ISOcode") %>%
  mutate(country = RecipientName,
         country = ifelse(country == "China (People's Republic of)", "China", country),
         country = ifelse(country == "Syrian Arab Republic", "Syria", country))

jg_tot <- justice_gap %>% filter(target == "ihs_total")

boot <- readRDS("boot_gaps_total.rds")

gap_ci <- bind_rows(boot) %>%
  group_by(b, ISOcode) %>% summarise(mg = mean(gap), .groups = "drop") %>%
  group_by(ISOcode) %>%
  summarise(lo = quantile(mg, 0.05), hi = quantile(mg, 0.95), .groups = "drop")

point <- jg_tot %>% group_by(ISOcode) %>%
  summarise(point = mean(gap_ens3), .groups = "drop")

res <- inner_join(point, gap_ci, by = "ISOcode") %>%
  mutate(width = hi - lo) %>% arrange(desc(point))
nrow(f42_dat)                                # expect 135
nrow(res)                                    # expect 135
median(point$point)                          # §4.2.2 reports -0.65
sum(head(res$lo, 10) > median(point$point))  # expect 10

f42_top <- bind_rows(
  f42_dat %>% slice_max(gap_ihs, n = 10) %>%
    transmute(ISOcode, country, n_zero, value = gap_ihs,
              panel = "A. Ten most under-funded, IHS scale"),
  f42_dat %>% slice_max(gap_bn, n = 10) %>%
    transmute(ISOcode, country, n_zero, value = gap_bn,
              panel = "B. Ten most under-funded, cumulative USD bn")
)
f42_both <- intersect(
  f42_top$country[f42_top$panel == "A. Ten most under-funded, IHS scale"],
  f42_top$country[f42_top$panel == "B. Ten most under-funded, cumulative USD bn"])

f42_top <- f42_top %>%
  left_join(res %>% select(ISOcode, lo, hi), by = "ISOcode") %>%
  mutate(in_both = country %in% f42_both,
         # intervals apply to Panel A only; Panel B is a dollar quantity
         lo = ifelse(grepl("^A\\.", panel), lo, NA_real_),
         hi = ifelse(grepl("^A\\.", panel), hi, NA_real_),
         lab_x = ifelse(is.na(hi), value, hi),
         key = paste(panel, country, sep = " | ")) %>%
  arrange(panel, value)
f42_top$key <- factor(f42_top$key, levels = f42_top$key)

# n_zero moves out of the fill and into the axis label
f42_lab <- setNames(paste0(f42_top$country, "  (", f42_top$n_zero, ")"),
                    f42_top$key)

panel_med <- median(point$point)   # -0.65 in the text; confirm below

fig_4_2 <- ggplot(f42_top, aes(x = value, y = key)) +
  geom_blank(data = subset(f42_top, grepl("^A\\.", panel)),
             aes(x = -2)) +
  geom_vline(data = subset(f42_top, grepl("^A\\.", panel)),
             aes(xintercept = panel_med),
             linetype = "dotted", colour = "grey45", linewidth = 0.5) +
  geom_col(width = 0.72, fill = "grey72") +
  geom_errorbar(aes(xmin = lo, xmax = hi),
                orientation = "y", width = 0.25, linewidth = 0.5,
                colour = "grey20", na.rm = TRUE) +
  geom_text(aes(x = lab_x, label = sprintf("%.2f", value)),
            hjust = -0.25, size = 3) +
  scale_y_discrete(labels = f42_lab) +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.22))) +
  facet_wrap(~ panel, scales = "free") +
  labs(x = NULL, y = NULL,
       title = "One metric, two entirely different sets of countries",
       subtitle = paste("No country appears in both rankings.",
                        "Brackets after each country give years of zero receipt out of 14.",
                        "\nPanel A carries 90% country-bootstrap intervals;",
                        "the dotted line is the panel median gap.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(),
        plot.subtitle = element_text(size = 9, colour = "grey30"))

fig_4_2
ggsave("figs/fig_4_2_rankings.png", fig_4_2, width = 10, height = 5, dpi = 300)
f42_top %>% count(panel, wt = n_zero, name = "total_zero_years")
median(point$point)   # §4.2.2 reports -0.65
sum(head(res$lo, 10) > median(point$point))   # should be 10


exists("panel_model")
trend_diag <- panel_model %>%
  select(ISOcode, Year, vulnerability, readiness, ln_pop, ln_gdp_pc) %>%
  pivot_longer(c(vulnerability, readiness, ln_pop, ln_gdp_pc),
               names_to = "feature", values_to = "value") %>%
  group_by(ISOcode, feature) %>%
  filter(n() >= 8) %>%
  summarise(r2 = summary(lm(value ~ Year))$r.squared, .groups = "drop")
head(trend_diag)
nrow(trend_diag)
trend_diag %>%
  group_by(feature) %>%
  summarise(med_r2 = round(median(r2), 3),
            pct_over_70 = round(100 * mean(r2 > 0.7), 1), .groups = "drop") %>%
  as.data.frame()

