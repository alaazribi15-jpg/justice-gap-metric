# Data

The raw data is not included in this repository: the OECD CRS files alone are about 3.7 GB, and GitHub accepts no file over 100 MB. All four sources are public and free to download.

Put the files in these folders so that `src/00_setup.R` finds them:

```
data/raw/
├── crs/          # OECD Creditor Reporting System
│   ├── CRS 2010 data.txt … CRS 2023 data.txt   (one file per year)
│   ├── DAC-CRS-CODES.xlsx                       (codebook, used to drop non-country recipients)
│   └── Deflators-base-2024.xlsx                 (DAC deflators, base year 2024)
├── ndgain/
│   └── resources/    # ND-GAIN Country Index download, unzipped (vulnerability/ and readiness/ folders)
├── wgi/
│   └── wgidataset_with_sourcedata-2025.xlsx     # Worldwide Governance Indicators, 2025 release
└── worldbank/
    ├── wb_gdppc_pop_20260716.csv                # GDP per capita (NY.GDP.PCAP.KD) and population
    ├── CLASS_2026_07_15.xlsx                    # current income classification
    └── OGHIST_2026_07_15.xlsx                   # historical income classification
```

## Sources

| Folder | Source | Notes |
| --- | --- | --- |
| `crs/` | OECD Creditor Reporting System, bulk download (OECD Data Explorer) | Release downloaded 21 July 2026. The OECD rebased its deflators in 2026, so the deflator file's base year (2024) fixes the price basis: all amounts are constant 2024 USD. |
| `ndgain/` | ND-GAIN Country Index, University of Notre Dame (gain.nd.edu) | Vulnerability and readiness scores by country and year. |
| `wgi/` | World Bank Worldwide Governance Indicators, 2025 release | Governance = unweighted mean of the six estimates. |
| `worldbank/` | World Bank World Development Indicators (via the R `WDI` package) and World Bank income classifications | GDP per capita in constant 2015 USD; the download step is commented out in the script so the verified file is never overwritten. |

Intermediate files in `data/interim/` are rebuilt by the script and are not tracked.
