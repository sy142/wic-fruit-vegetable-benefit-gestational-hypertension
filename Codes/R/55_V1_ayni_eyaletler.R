if (V1_VAR) {
  V1_ayni <- kts(v1_seri$fark[1:AY_SAYISI])
  V1_ayni_son <- nokta_sapma(V1_ayni, 107)
  V1_sade <- kts(v1_seri$fark, on = V1_ON, gec = V1_GEC, gec_egim = FALSE, egim = FALSE, pandemi = FALSE)
  yillik_katsayi <- function(m, k) {
    V <- vcov(m)[names(k), names(k), drop = FALSE]
    b <- sum(k * coef(m)[names(k)])
    se <- sqrt(drop(t(k) %*% V %*% k))
    q <- qt(0.975, G25 - 1)
    list(B = b, SE = se, alt = b - q * se, ust = b + q * se, p = 2 * pt(-abs(b / se), G25 - 1), G = G25)
  }
  V1_yillik_gec <- yillik_katsayi(m25, c(son = 1))
  V1_yillik_fark <- yillik_katsayi(m25, c(y25 = 1, son = -1))
  stopifnot(abs(yillik_katsayi(m25, c(y25 = 1))$B - V1_yillik$B) < 1e-10, abs(yillik_katsayi(m25, c(y25 = 1))$SE - V1_yillik$SE) < 1e-10)
  say("V1.months_2025", length(V1_GEC), 0L)
  say_model("V1.same_states", V1_ayni)
  say_model("V1.same_states.dec2024", V1_ayni_son)
  say("V1.same_states.lambda", V1_ayni$katsayi[["lambda"]], 3L)
  say_model("V1.same_states.annual_late", V1_yillik_gec)
  say_model("V1.same_states.annual_2025_minus_late", V1_yillik_fark)
  say_model("V1.no_slope_no_level", V1_sade)
  V1_ulusal_duzey <- say_fark_duzeyi("V1.national_crude", donem_duzeyi(ulusal25[, list(evet = `1`, hayir = `0`, fark)], V1_ON, V1_GEC)$fark)
  v1_yil <- panel25[, list(fark = sum(w * D)), by = yil]
  V1_yillik_duzey <- say_fark_duzeyi("V1.annual", v1_yil[, c(once = mean(fark[yil <= 2020]), sonra = fark[yil == 2025])])
  stopifnot(abs(diff(V1_yillik_duzey) - V1_yillik$B) < 1e-8)
  for (y in c(2024L, 2025L)) {
    m <- yillik_katsayi(o25m, setNames(1, paste0("yil_f", y)))
    kok <- if (y == 2025L) "V1.annual_vs_2019.2025" else "V1.same_states.annual_vs_2019.2024"
    say(paste0(kok, ".B"), m$B)
    say_aralik(paste0(kok, ".ci95"), m$alt, m$ust)
  }
  ulusal25_yil <- dcast(y25[yil <= 2024, list(o = 1000 * sum(var) / sum(payda)), by = list(yil, wic)], yil ~ wic, value.var = "o")[, list(yil, ulusal = `1` - `0`)]
  V1_yillik_ay <- ayristir(ulusal25_yil, panel25[yil <= 2024, list(ic = sum(w * D)), by = yil])
  stopifnot(abs(V1_yillik_ay$degisim[["ic"]] - V1_yillik_gec$B) < 1e-8)
  V1_yillik_vahsi <- vahsi_ortalama(eyalet_farki(panel25[yil <= 2024]))
  say("V1.same_states.annual_late.national_change", V1_yillik_ay$degisim[["ulusal"]])
  say("V1.same_states.annual_late.composition_part", V1_yillik_ay$degisim[["bilesim"]])
  say("V1.same_states.annual_late.wild_p", V1_yillik_vahsi, metin = p_yaz(V1_yillik_vahsi))
  V1_yuzde <- say("V1.births_percent", 100 * bilinen_dogum(v1_eyalet) / BILINEN_TOPLAM, 1L)
  V1_duz <- duzeltmesiz(V1)
  say("V1.SE_uncorrected", V1_duz$SE)
  say_aralik("V1.ci95_uncorrected", V1_duz$alt, V1_duz$ust)
  say("V1.smallest_detectable_uncorrected", en_kucuk_sapma(V1_duz))
  log_yaz("V1, aynı eyaletler 2016-2024: B = ", tahmin_yaz(V1_ayni$B, V1_ayni$alt, V1_ayni$ust), "; Aralık 2024 ", tahmin_yaz(V1_ayni_son$B, V1_ayni_son$alt, V1_ayni_son$ust))
}
