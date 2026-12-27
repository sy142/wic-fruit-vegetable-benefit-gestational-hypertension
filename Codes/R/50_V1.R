V1_ON <- 0:62
V1_GEC <- 108:119
V1_WIC_BILINMEYEN <- 58790

v1_guc <- function(egim, L) {
  y <- rep(NA_real_, 120L)
  y[1:63] <- P0$uyum[1:63] + P0$artik[1:63]
  y[V1_GEC + 1L] <- 0
  gir <- c(V1_ON, V1_GEC)
  takvim <- 0:119
  ay <- takvim %% 12L + 1L
  X <- cbind(1, if (egim) takvim - MERKEZ_EGIM, vapply(2:12, function(m) as.numeric(ay == m), numeric(120)), as.numeric(takvim >= PANDEMI), as.numeric(takvim %in% V1_GEC))
  Xg <- X[gir + 1L, ]
  A <- solve(crossprod(Xg))
  k <- ncol(Xg)
  on <- V1_ON + 1L
  Xo <- X[on, -k]
  u <- drop(y[on] - Xo %*% solve(crossprod(Xo), crossprod(Xo, y[on])))
  s2 <- vapply(0:L, function(g) sum(u[seq_len(63 - g)] * u[(1 + g):63]) / 63, 0)
  S <- matrix(0, k, k)
  for (g in 0:L) {
    M <- matrix(0, k, k)
    for (i in seq_along(takvim)) {
      j <- i + g
      if (j <= 120L && takvim[i] %in% gir && takvim[j] %in% gir) M <- M + X[i, ] %o% X[j, ]
    }
    S <- S + s2[g + 1L] * (1 - g / (L + 1)) * (if (g == 0L) M else M + t(M))
  }
  se <- sqrt((A %*% S %*% A)[k, k] * 63 / (63 - ncol(Xo)))
  sd <- length(gir) - k
  data.table(egim_terimi = egim, gecikme = L, sd = sd, beklenen_SH = se, en_kucuk_sapma = (qt(0.975, sd) + qt(0.80, sd)) * se)
}
v1_beklenen <- rbindlist(list(v1_guc(TRUE, 0L), v1_guc(FALSE, 0L), v1_guc(TRUE, ESAS_GECIKME), v1_guc(FALSE, ESAS_GECIKME)))
csv_yaz(v1_beklenen, file.path(YOL$denetim, "v1_beklenen_guc.csv"))
for (e in c(TRUE, FALSE)) {
  kok <- if (e) "V1.expected" else "V1.no_slope.expected"
  x <- v1_beklenen[egim_terimi == e & gecikme == 0L]
  say(paste0(kok, "_SE"), x$beklenen_SH)
  say(paste0(kok, "_smallest_detectable"), x$en_kucuk_sapma)
}

V1_VAR <- E_HAZIR && !E_DUR && length(wonder_dosyalari("W2_2025")) > 0L && length(wonder_dosyalari("W0_2025")) > 0L

if (!V1_VAR) {
  log_yaz("V1 atlandı: ", if (E_DUR) "theta sıfır ya da pozitif." else "2025 eyalet tabloları yok.", " 2025 dosyaları açılmadı.")
} else {
  NY <- "New York"
  w0_25 <- wonder_oku("W0_2025", c("wic", "gh"))
  w2_25 <- wonder_oku("W2_2025", c("ay", "wic", "gh"))
  stopifnot(all(w0_25$yil == 2025L), all(w2_25$yil == 2025L))
  medicaid25 <- fread(file.path(YOL$denetim_pilot, "wic_wonder_totals.csv"))[year == 2025, medicaid]
  v1_kapi <- rbind(
    data.table(tanim = "Medicaid tekil doğum", eyalet = "", beklenen = medicaid25, bulunan = w0_25[, sum(n, na.rm = TRUE)], baskili_hucre = w0_25[, sum(baskili)]),
    data.table(tanim = "WIC bilinmeyen", eyalet = "", beklenen = V1_WIC_BILINMEYEN, bulunan = w0_25[wic == 2L, sum(n, na.rm = TRUE)], baskili_hucre = w0_25[wic == 2L, sum(baskili)]))
  v1_kapi[, tuttu := bulunan <= beklenen & beklenen - bulunan <= 9 * baskili_hucre]
  v1_es <- merge(w0_25[wic < 2L & gh < 2L, list(yillik = sum(n, na.rm = TRUE), b0 = sum(baskili)), by = eyalet],
                 w2_25[wic < 2L & gh < 2L, list(aylik = sum(n, na.rm = TRUE), b2 = sum(baskili)), by = eyalet], by = "eyalet", all = TRUE)
  v1_es <- v1_es[, list(tanim = "Yıllık ve aylık tablo", eyalet, beklenen = yillik, bulunan = aylik, baskili_hucre = b0 + b2,
                        tuttu = !is.na(yillik) & !is.na(aylik) & abs(yillik - aylik) <= 9 * (b0 + b2))]
  v1_kapi <- rbind(v1_kapi, v1_es)
  csv_yaz(v1_kapi, file.path(YOL$denetim, "v1_kapisi.csv"))
  if (!isTRUE(all(v1_kapi$tuttu))) {
    print(v1_kapi[is.na(tuttu) | tuttu == FALSE, list(tanim, eyalet, baskili_hucre)])
    stop("2025 tablosu kapısı tutmadı.")
  }
  wic_eksik <- rbind(w0, w0_25)[, list(bilinmeyen = sum(n[wic == 2L], na.rm = TRUE) / sum(n, na.rm = TRUE)), by = list(eyalet, yil)]
  bildirmeyen <- wic_eksik[bilinmeyen > 0.10]
  bildirmeyen25 <- bildirmeyen[yil == 2025]
  csv_yaz(bildirmeyen, file.path(YOL$denetim, "v1_wic_bilinmeyen.csv"))
  sayim25 <- w2_25[wic < 2L & gh < 2L, list(hucre = .N, baskili = any(baskili)), by = eyalet]
  aday <- setdiff(tam_ay, c(NY, bildirmeyen$eyalet))
  v1_eyalet <- intersect(aday, sayim25[hucre == 48L & baskili == FALSE, eyalet])
  a25 <- w0[yil <= 2019 & eyalet %in% v1_eyalet, list(w = sum(n, na.rm = TRUE)), by = eyalet][, w := w / sum(w)][]
  p25 <- genis_oran(rbind(w2, w2_25)[eyalet %in% v1_eyalet], c("eyalet", "yil", "ay"))
  p25[, t := (yil - 2016L) * 12L + ay - 1L]
  v1_seri <- merge(dcast(p25, eyalet + t ~ wic, value.var = "oran"), a25, by = "eyalet")
  v1_seri <- v1_seri[, list(evet = sum(w * `1`), hayir = sum(w * `0`)), keyby = t][, fark := evet - hayir][]
  stopifnot(nrow(v1_seri) == 120L)
  V1 <- kts(v1_seri$fark, on = V1_ON, gec = V1_GEC, gec_egim = FALSE)
  V1_evet <- kts(v1_seri$evet, on = V1_ON, gec = V1_GEC, gec_egim = FALSE)
  V1_hayir <- kts(v1_seri$hayir, on = V1_ON, gec = V1_GEC, gec_egim = FALSE)
  V1_egimsiz <- kts(v1_seri$fark, on = V1_ON, gec = V1_GEC, gec_egim = FALSE, egim = FALSE)
  ulusal25 <- dcast(p25[, list(o = 1000 * sum(var) / sum(payda)), by = list(t, wic)], t ~ wic, value.var = "o")[, fark := `1` - `0`]
  setorder(ulusal25, t)
  V1_ulusal <- kts(ulusal25$fark, on = V1_ON, gec = V1_GEC, gec_egim = FALSE)

  y25 <- genis_oran(rbind(w0, w0_25)[eyalet %in% v1_eyalet], c("eyalet", "yil"))
  stopifnot(y25[, .N, by = eyalet]$N == 20L, !any(y25$eksik))
  panel25 <- merge(dcast(y25, eyalet + yil ~ wic, value.var = "oran")[, list(eyalet, yil, D = `1` - `0`)], a25, by = "eyalet")
  panel25[, `:=`(son = as.integer(yil %in% 2023:2024), y21 = as.integer(yil == 2021), y22 = as.integer(yil == 2022), y25 = as.integer(yil == 2025))]
  m25 <- fixest::feols(D ~ son + y21 + y22 + y25 | eyalet, data = panel25, weights = ~w, cluster = ~eyalet, notes = FALSE)
  G25 <- uniqueN(panel25$eyalet)
  b25 <- coef(m25)[["y25"]]
  s25 <- fixest::se(m25)[["y25"]]
  V1_yillik <- list(B = b25, SE = s25, alt = b25 - qt(0.975, G25 - 1) * s25, ust = b25 + qt(0.975, G25 - 1) * s25, p = 2 * pt(-abs(b25 / s25), G25 - 1), G = G25)
  o25 <- copy(panel25)[, yil_f := relevel(factor(yil), ref = "2019")]
  o25m <- fixest::feols(D ~ yil_f | eyalet, data = o25, weights = ~w, cluster = ~eyalet, notes = FALSE)
  nokta25 <- data.table(yil = 2025L, b = coef(o25m)[["yil_f2025"]], se = fixest::se(o25m)[["yil_f2025"]])
  nokta25[, `:=`(alt = b - qt(0.975, G25 - 1) * se, ust = b + qt(0.975, G25 - 1) * se)]
  csv_yaz(rbind(olay_t, nokta25), file.path(YOL$figur_verileri, "fig2a.csv"))

  V1_duzey <- say_duzey("V1", donem_duzeyi(v1_seri, V1_ON, V1_GEC))
  say_model("V1.B2025", V1, nokta = "V1.B2025")
  say_model("V1.participants", V1_evet)
  say_model("V1.nonparticipants", V1_hayir)
  say_model("V1.no_slope", V1_egimsiz)
  say_model("V1.national_crude", V1_ulusal)
  say_model("V1.annual", V1_yillik)
  say("V1.states", length(v1_eyalet), 0L)
  say("V1.states_wic_unknown_2025", nrow(bildirmeyen25), 0L)
  say("V1.states_wic_unknown_any_year", uniqueN(bildirmeyen$eyalet), 0L)
  say("V1.births_2025", p25[yil == 2025, sum(payda)], 0L)
  say("V1.births", p25[t %in% c(V1_ON, V1_GEC), sum(payda)], 0L)
  say("V1.smallest_detectable", en_kucuk_sapma(V1))
  say("V1.no_slope.smallest_detectable", en_kucuk_sapma(V1_egimsiz))
  log_yaz("V1: B2025 = ", tahmin_yaz(V1$B, V1$alt, V1$ust), "; eyalet ", length(v1_eyalet))
}
