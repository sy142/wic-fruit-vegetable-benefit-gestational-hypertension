if (!file.exists(file.path("Codes", "R", "00_ortak.R"))) {
  stop("Betikler proje kökünden çalıştırılır: Rscript Codes/analiz.R")
}

invisible(Sys.setlocale("LC_COLLATE", "C"))
options(stringsAsFactors = FALSE, scipen = 999, warn = 1, encoding = "UTF-8", width = 140)

PAKETLER <- c("data.table", "jsonlite", "fixest", "sandwich", "writexl")
eksik <- PAKETLER[!vapply(PAKETLER, requireNamespace, logical(1), quietly = TRUE)]
if (length(eksik) > 0) stop("Kurulu olmayan paket: ", paste(eksik, collapse = ", "))
suppressPackageStartupMessages(for (p in PAKETLER) library(p, character.only = TRUE))
data.table::setDTthreads(4L)

RNGkind(kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
TOHUM <- list(genel = 20261226L, wild = 20261227L, benzetim = 20261228L, blok = 20261229L)
set.seed(TOHUM$genel)

YOL <- list(
  veri = "Veri",
  denetim_pilot = "Denetim",
  hucre_pilot = file.path("Denetim", "yerel_hucreler"),
  hucre_ayrinti = file.path("Denetim", "pay_detail", "yerel_hucreler"),
  wonder = file.path("Girdi", "WONDER_Eyalet"),
  turetilmis = file.path("R_Data ve Python Data", "turetilmis"),
  onbellek = file.path("R_Data ve Python Data", "onbellek"),
  figur_verileri = file.path("R_Data ve Python Data", "figur_verileri"),
  results = "Results",
  tables = file.path("Results", "Tables"),
  supplementary = file.path("Results", "Supplementary"),
  denetim = file.path("Results", "denetim"),
  log = file.path("Results", "log"),
  sayilar = file.path("Results", "sayilar.json"),
  etiketler = file.path("Codes", "etiketler.json")
)
for (k in unlist(YOL[c("turetilmis", "onbellek", "figur_verileri", "results", "tables", "supplementary", "denetim", "log")])) {
  dir.create(k, recursive = TRUE, showWarnings = FALSE)
}

EKSI <- "−"
YARIM_CIZGI <- "–"
EN_KUCUK_HUCRE <- 10L

sayi_yaz <- function(x, basamak = 2L) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    r <- round(v, basamak)
    if (r == 0) r <- 0
    metin <- formatC(abs(r), format = "f", digits = basamak)
    parca <- strsplit(metin, ".", fixed = TRUE)[[1]]
    if (nchar(parca[1]) >= 5L) parca[1] <- formatC(as.numeric(parca[1]), format = "d", big.mark = ",")
    metin <- paste(parca, collapse = ".")
    if (r < 0) paste0(EKSI, metin) else metin
  }, character(1), USE.NAMES = FALSE)
}

aralik_yaz <- function(alt, ust, basamak = 2L) {
  a <- sayi_yaz(alt, basamak)
  u <- sayi_yaz(ust, basamak)
  ayrac <- ifelse(startsWith(a, EKSI) | startsWith(u, EKSI), " to ", YARIM_CIZGI)
  ifelse(is.na(alt) | is.na(ust), "", paste0(a, ayrac, u))
}

tahmin_yaz <- function(b, alt, ust, basamak = 2L) paste0(sayi_yaz(b, basamak), " (", aralik_yaz(alt, ust, basamak), ")")

p_yaz <- function(p) {
  vapply(p, function(v) {
    if (is.na(v)) return("")
    if (v < 0.001) return("<0.001")
    if (v >= 0.995) return(">0.99")
    sayi_yaz(v, if (v < 0.01) 3L else 2L)
  }, character(1), USE.NAMES = FALSE)
}

SAYILAR <- new.env()
SAYILAR$liste <- list()

say <- function(anahtar, deger, basamak = 2L, metin = NULL) {
  if (!is.null(SAYILAR$liste[[anahtar]])) stop("Anahtar iki kez yazıldı: ", anahtar)
  if (length(deger) != 1L) stop("Tek değer beklenir: ", anahtar)
  SAYILAR$liste[[anahtar]] <- list(value = unname(deger), text = if (is.null(metin)) sayi_yaz(deger, basamak) else metin)
  invisible(deger)
}

say_aralik <- function(anahtar, alt, ust, basamak = 2L) {
  if (!is.null(SAYILAR$liste[[anahtar]])) stop("Anahtar iki kez yazıldı: ", anahtar)
  SAYILAR$liste[[anahtar]] <- list(value = unname(c(alt, ust)), text = aralik_yaz(alt, ust, basamak))
  invisible(c(alt, ust))
}

say_model <- function(kok, m, basamak = 2L, nokta = paste0(kok, ".B")) {
  say(nokta, m$B, basamak)
  say(paste0(kok, ".SE"), m$SE, basamak)
  say(paste0(kok, ".t"), m$B / m$SE)
  say(paste0(kok, ".lo95"), m$alt, basamak)
  say(paste0(kok, ".hi95"), m$ust, basamak)
  say_aralik(paste0(kok, ".ci95"), m$alt, m$ust, basamak)
  say(paste0(kok, ".p"), m$p, metin = p_yaz(m$p))
  invisible(m)
}

say_duzey <- function(kok, d) {
  ad <- c(evet = "participants", hayir = "nonparticipants", fark = "gap")
  for (g in names(ad)) {
    say(paste0(kok, ".mean_pre.", ad[[g]]), d[[g]][["once"]])
    say(paste0(kok, ".mean_late.", ad[[g]]), d[[g]][["sonra"]])
  }
  say(paste0(kok, ".period_difference"), d$fark[["sonra"]] - d$fark[["once"]])
  for (g in c("evet", "hayir")) say(paste0(kok, ".period_difference.", ad[[g]]), d[[g]][["sonra"]] - d[[g]][["once"]])
  invisible(d)
}

say_fark_duzeyi <- function(kok, d) {
  say(paste0(kok, ".mean_pre.gap"), d[["once"]])
  say(paste0(kok, ".mean_late.gap"), d[["sonra"]])
  invisible(d)
}

sayilari_kaydet <- function() {
  sirali <- SAYILAR$liste[order(names(SAYILAR$liste))]
  jsonlite::write_json(sirali, YOL$sayilar, auto_unbox = TRUE, digits = NA, pretty = TRUE)
  invisible(length(sirali))
}

LOG <- new.env()
LOG$satir <- character()
log_yaz <- function(...) {
  s <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", paste0(..., collapse = ""))
  LOG$satir <- c(LOG$satir, s)
  message(s)
}

csv_yaz <- function(dt, yol) {
  data.table::fwrite(dt, yol, quote = "auto", bom = FALSE)
  invisible(yol)
}
