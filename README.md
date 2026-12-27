# Recorded gestational hypertension and the 2021 increase in the WIC fruit and vegetable benefit: analysis code, analysis plan, and aggregated outputs

Version 1.1.0 (2026-12-27), archived on Zenodo at https://doi.org/10.5281/zenodo.25694734

Authors:

- Sena Sayan, Prof. Dr. Cemil Taşcıoğlu City Hospital, ORCID [0000-0001-6758-1127](https://orcid.org/0000-0001-6758-1127)
- Salim Yılmaz, Acibadem Mehmet Ali Aydinlar University, ORCID [0000-0003-2405-5084](https://orcid.org/0000-0003-2405-5084)
- Ahmet Murat Günal, Haliç University, ORCID [0000-0001-9109-1080](https://orcid.org/0000-0001-9109-1080)

This package contains the R and Python code of a comparative interrupted time series of recorded gestational hypertension among singleton births in the United States that were financed by Medicaid, the analysis plan with the dated record of its changes, and the aggregated outputs of the analysis: tables, figures, figure data, and the file of reported numbers. Women who received food from the Special Supplemental Nutrition Program for Women, Infants, and Children (WIC) during pregnancy are compared with women who did not, before and after the monthly fruit and vegetable benefit for pregnant participants rose from $11 to $43 in 2021. The outcome is gestational hypertension as recorded on the birth certificate, per 1000 births. The primary model estimates the mean deviation of the gap between the two groups (participants minus nonparticipants) from its prior trend in August 2022–December 2024. Further analyses use counts by state for 2016–2025.

## Data

No data file of the National Center for Health Statistics (NCHS) or of CDC WONDER is distributed with this package. Both sources are public.

- **Natality public-use files, 2016–2024.** One ZIP file per year from NCHS (https://www.cdc.gov/nchs/data_access/vitalstatsonline.htm). `Girdi/cdc_manifest.csv` lists the address, size, and SHA-256 checksum of each file that was used, and of the user guides. The files are kept zipped in `Girdi/CDC/`. The code finds each file by the year in its name.
- **Counts by state, 2016–2025.** Seven tables from CDC WONDER, Natality 2016–2025 expanded (https://wonder.cdc.gov/natality-expanded-current.html), saved in `Girdi/WONDER_Eyalet/` under the names below, with the extension `.txt`, `.tsv`, or `.csv`. "Show Totals" is off, and "Show Zero Values" and "Show Suppressed" are on. Users of CDC WONDER accept its data use restrictions (https://wonder.cdc.gov/datause.html).

| File | Years | Filter | Grouped by |
|---|---|---|---|
| `W0_eyalet_yil`, `W0_2025` | 2016–2024; 2025 | Singleton, Medicaid | State of Residence; Year; WIC; Gestational Hypertension |
| `W1_eyalet_yil_bki` | 2016–2024 | Singleton, Medicaid, WIC and outcome Yes or No | State of Residence; Year; WIC; Gestational Hypertension; Mother's Pre-pregnancy BMI |
| `W2_eyalet_ay`, `W2_2025` | 2016–2024; 2025 | Singleton, Medicaid, WIC and outcome Yes or No | State of Residence; Year; Month; WIC; Gestational Hypertension |
| `W3_eyalet_yil_kronik` | 2016–2024 | Singleton, Medicaid | State of Residence; Year; WIC; Pre-pregnancy Hypertension |
| `W4_eyalet_yil_odeme` | 2016–2024 | Singleton | State of Residence; Year; Source of Payment for Delivery Expanded |

Two small aggregated input files are included: `Veri/wic_politika_fiyat.csv` (the monthly fruit and vegetable benefit for pregnant participants and consumer price indexes, by month) and `Denetim/wic_wonder_totals.csv` (annual national totals from CDC WONDER, used to check the counts from the natality files).

All files of this package are aggregated. The package contains no record-level data and no count of births or events below 10. The cell files that the first step of the code writes to `R_Data ve Python Data/turetilmis/` are not distributed.

## Repository structure

```
README.md, LICENSE, CITATION.cff, .zenodo.json
Codes/
  hucre_uret.py               step 1: reads the natality files once and writes aggregated cell counts
  analiz.R                    step 2: single entry point of all models, tables, and reported numbers
  R/                          modules called by analiz.R (see below)
  figurler.py                 step 3: Figures 1–4, S1, and S2
  figur_stili.py              style of the figures (font, palette, sizes, number formatters)
  figur_denetim.py            step 4: figure checks (color vision, grayscale, resolution, fonts, metadata)
  etiketler.json              all labels of the figures
  paket_karsilastirma.R       optional: recomputes the tests of modules 66–69 with urca, strucchange, vars, and plm
  fonts/                      Hanken Grotesk, the font of the figures, with its license (HankenGrotesk-OFL.txt)
docs/
  Analysis_Plan.md            analysis plan with the dated record of its changes (Section 9)
Girdi/
  cdc_manifest.csv            addresses, sizes, and checksums of the natality files and user guides
Veri/
  wic_politika_fiyat.csv      monthly benefit and price indexes
Denetim/
  wic_wonder_totals.csv       annual national totals from CDC WONDER
Results/
  sayilar.json                every reported number, keyed by analysis code, as an unrounded value and as printed text
  Tables/                     Table_1–Table_11: csv and structure file (_yapi.json: title, headings, footnotes, row types)
  Supplementary/              Table_S1–Table_S10: csv and structure file
  tablolar_tumu.xlsx          all tables, one sheet per table
  paket_atiflari.txt          citations of the R packages
  sessionInfo.txt             R session information of the last run
Figures/
  Figure_1–Figure_4, Figure_S1, Figure_S2   PNG and TIFF (600 dpi) and PDF (vector, fonts embedded)
  figur_altyazilari.md        captions
R_Data ve Python Data/figur_verileri/      aggregated data read by figurler.py
```

Modules in `Codes/R/`:

| File | Content |
|---|---|
| `00_ortak.R` | Packages, seeds, paths, number formatter, and the recording of reported numbers |
| `01_model.R` | The primary model, Newey–West covariance with lags counted on the calendar, and standardization |
| `05_kapi.R`, `06_hucre.R` | Reading of the cells, construction of the series, and checks of the cells |
| `10_P.R` | Primary model, models of the two groups, start and end of the late period, diagnostics |
| `20_D1.R` | Standardization with race and ethnicity and with education added |
| `30_E.R` | Checks of the state tables and the within-state comparison |
| `40_M1_S.R` | First and later births, other outcomes, obesity |
| `50_V1.R`, `55_V1_ayni_eyaletler.R` | 2025, and the 2016–2024 results in the states of the 2025 model |
| `60_R.R` | Sensitivity analyses |
| `65_K1.R` | Number and percentage of nonparticipants |
| `66_TS.R` | Properties of the monthly series: calendar-month terms, stationarity, stability of the preperiod, residual autocorrelation, two further intervals of the primary estimate, and the decomposition of the three series |
| `67_PN.R` | Dependence between states and the panel unit root test |
| `68_BR.R` | Month and number of changes when the date is not taken from the policy |
| `69_GC.R` | Precedence between the participation share and the gap (exploratory) |
| `70_sinama_kapisi.R` | Comparison of the results of modules 66–69 with reference values |
| `80_tablolar.R`, `85_altyazilar.R`, `90_cikti.R` | Tables, figure captions, and output files |

The first part of each key in `Results/sayilar.json` is the analysis code: `P0`–`P2` primary model, `D1` standardization steps, `E0`–`E3` states, `V1` 2025, `M1` live-birth order, `S1` other outcomes, `S2` obesity, `R0`–`R5` sensitivity analyses, `K1` nonparticipants, `TS` properties of the monthly series, `PN` dependence between states, `BR` month of the change, and `GC` precedence.

Figure data: `decomposition.csv` is read for Figure 2, `fig1.csv` for Figure 3 and Figure S2, `fig2a.csv` and `fig2b.csv` for Figure 4, `duyarlilik.csv` for Figure S1, and `acf.csv` for Figure S2. Figure 1 shows the design of the study and is drawn from `Results/sayilar.json` and `Veri/wic_politika_fiyat.csv`.

File and variable names in the code are in Turkish. The most frequent words are: `hucre` cell, `sayilar` numbers, `tablolar` tables, `figurler` figures, `altyazilar` captions, `etiketler` labels, `denetim` check, `kapi` check against reference values, `duyarlilik` sensitivity, `eyalet` state, `yil` year, `ay` month, `bki` BMI, `kronik` chronic, `odeme` payment, `girdi` input, `veri` data, `turetilmis` derived.

## How to run

All commands are run from the root of the package.

1. `python3 Codes/hucre_uret.py` reads the natality files in `Girdi/CDC/`, checks their size and CRC, and writes aggregated counts to `R_Data ve Python Data/turetilmis/`.
2. `Rscript Codes/analiz.R` fits all models and writes the tables, `Results/sayilar.json`, `Results/tablolar_tumu.xlsx`, the figure data, and the figure captions. Without the state tables in `Girdi/WONDER_Eyalet/`, the state and 2025 analyses are skipped.
3. `python3 Codes/figurler.py` draws all figures. A single figure is drawn with, for example, `python3 Codes/figurler.py Figure_3`.
4. `python3 Codes/figur_denetim.py --hepsi` checks the figures.

Figures 1–4, S1, and S2 can be redrawn from the files of this package without the natality files (step 3).

## Environment

- R 4.6.1 with data.table, jsonlite, fixest, sandwich, and writexl. `Results/sessionInfo.txt` gives the versions of the last run. `Codes/paket_karsilastirma.R` also needs urca, strucchange, vars, and plm.
- Python 3.13 with numpy 2.5.4, pandas 3.0.6, inflate64 1.1.1, matplotlib 3.11.2, colorspacious 1.1.2, and Pillow 12.3.0.

## License

The code and the aggregated outputs are released under the MIT License (`LICENSE`). The font Hanken Grotesk in `Codes/fonts/` is distributed under the SIL Open Font License 1.1 (`Codes/fonts/HankenGrotesk-OFL.txt`).
