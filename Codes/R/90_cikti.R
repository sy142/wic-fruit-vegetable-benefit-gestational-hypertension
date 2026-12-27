takvimli_kovaryans <- function() {
  gir <- c(ON, GEC)
  X <- matrix(0, 108, P0$k)
  ay <- T_TAKVIM %% 12L + 1L
  J <- as.numeric(T_TAKVIM %in% GEC)
  Z <- cbind(1, T_TAKVIM - MERKEZ_EGIM, vapply(2:12, function(m) as.numeric(ay == m), numeric(108)), as.numeric(T_TAKVIM >= PANDEMI), J * (T_TAKVIM - 93), J)
  X[gir + 1L, ] <- Z[gir + 1L, ]
  y <- ifelse(T_TAKVIM %in% gir, seri18$fark, 0)
  m <- lm(y ~ X - 1)
  V <- sandwich::NeweyWest(m, lag = ESAS_GECIKME, prewhite = FALSE, adjust = FALSE, sandwich = TRUE)
  sqrt(V[P0$k, P0$k] * P0$n / (P0$n - P0$k))
}
sandwich_se <- takvimli_kovaryans()
if (abs(sandwich_se - P0$SE) > 1e-10) stop("Kovaryans sandwich paketiyle eşleşmiyor.")
csv_yaz(data.table(kontrol = "P0 standart hatası, sandwich::NeweyWest (108 aylık takvim, dışarıdaki ay sıfır)", kendi = P0$SE, sandwich = sandwich_se, fark = P0$SE - sandwich_se),
        file.path(YOL$denetim, "kovaryans_kontrol.csv"))

SAYILAR$liste <- SAYILAR$liste[!duplicated(names(SAYILAR$liste))]
n_sayi <- sayilari_kaydet()

sayfalar <- lapply(TABLOLAR, function(x) as.data.frame(x$d))
names(sayfalar) <- names(TABLOLAR)
icerik <- data.frame(Table = names(TABLOLAR), Title = vapply(TABLOLAR, function(x) x$baslik, ""), Notes = vapply(TABLOLAR, function(x) paste(x$dipnot, collapse = " "), ""))
sayilar_sayfa <- data.frame(Key = names(SAYILAR$liste)[order(names(SAYILAR$liste))])
sayilar_sayfa$Value <- vapply(SAYILAR$liste[sayilar_sayfa$Key], function(x) if (length(x$value) == 1L) as.numeric(x$value) else NA_real_, 0)
sayilar_sayfa$Lower <- vapply(SAYILAR$liste[sayilar_sayfa$Key], function(x) if (length(x$value) == 2L) as.numeric(x$value[1L]) else NA_real_, 0)
sayilar_sayfa$Upper <- vapply(SAYILAR$liste[sayilar_sayfa$Key], function(x) if (length(x$value) == 2L) as.numeric(x$value[2L]) else NA_real_, 0)
sayilar_sayfa$Text <- vapply(SAYILAR$liste[sayilar_sayfa$Key], function(x) x$text, "")
writexl::write_xlsx(c(list(Contents = icerik), sayfalar, list(Numbers = sayilar_sayfa)), file.path(YOL$results, "tablolar_tumu.xlsx"))

writeLines(capture.output(print(sessionInfo())), file.path(YOL$results, "sessionInfo.txt"))
atif <- unlist(lapply(c("base", "data.table", "fixest", "sandwich"), function(p) c(paste0("== ", p), capture.output(print(citation(p), style = "text")), "")))
atif_python <- c(
  "== Python",
  "Python Software Foundation (2026). Python Language Reference, version 3.13. <https://www.python.org/>.", "",
  "== NumPy",
  "Harris CR, Millman KJ, van der Walt SJ, et al. (2020). Array programming with NumPy. Nature, 585(7825), 357–362. doi:10.1038/s41586-020-2649-2", "",
  "== pandas",
  "McKinney W (2010). Data Structures for Statistical Computing in Python. Proceedings of the 9th Python in Science Conference, 56–61. doi:10.25080/Majora-92bf1922-00a", "",
  "== Matplotlib",
  "Hunter JD (2007). Matplotlib: A 2D Graphics Environment. Computing in Science & Engineering, 9(3), 90–95. doi:10.1109/MCSE.2007.55")
writeLines(c(atif, atif_python), file.path(YOL$results, "paket_atiflari.txt"))
jsonlite::write_json(ek, file.path(YOL$denetim, "ek_tablo_numaralari.json"), auto_unbox = TRUE, pretty = TRUE)
jsonlite::write_json(sekil, file.path(YOL$denetim, "ek_sekil_numaralari.json"), auto_unbox = TRUE, pretty = TRUE)
jsonlite::write_json(ana_sekil, file.path(YOL$denetim, "ana_sekil_numaralari.json"), auto_unbox = TRUE, pretty = TRUE)

toplam_sure <- as.numeric(difftime(Sys.time(), BASLANGIC, units = "secs"))
log_yaz("sayilar.json: ", n_sayi, " anahtar; toplam süre ", round(toplam_sure, 1), " sn")
writeLines(LOG$satir, file.path(YOL$log, "analiz.log"))
