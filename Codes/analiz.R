BASLANGIC <- Sys.time()
dir.create("Figures", showWarnings = FALSE)
ADIMLAR <- c("00_ortak.R", "01_model.R", "05_kapi.R", "06_hucre.R", "10_P.R", "20_D1.R", "30_E.R", "40_M1_S.R", "50_V1.R", "55_V1_ayni_eyaletler.R", "60_R.R", "65_K1.R", "66_TS.R", "67_PN.R", "68_BR.R", "69_GC.R", "70_sinama_kapisi.R", "80_tablolar.R", "85_altyazilar.R", "90_cikti.R")
for (adim in ADIMLAR) source(file.path("Codes", "R", adim), encoding = "UTF-8")
