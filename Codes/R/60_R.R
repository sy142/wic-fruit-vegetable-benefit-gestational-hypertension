duyarlilik <- list()
duy_ekle <- function(kod, m, on_ay, pandemi_ay, olcek = "per1000", yazili = FALSE) {
  duyarlilik[[length(duyarlilik) + 1L]] <<- data.table(kod = kod, olcek = olcek, B = m$B, SE = m$SE, alt = m$alt, ust = m$ust, p = m$p,
                                                       ay = m$n, on_ay = on_ay, pandemi_ay = pandemi_ay, gecikme = m$L, sd = m$sd)
  if (!yazili) say_model(kod, m)
  say(paste0(kod, ".months_preperiod"), on_ay, 0L)
  say(paste0(kod, ".months_preperiod_from_march2020"), pandemi_ay, 0L)
  say(paste0(kod, ".months_model"), m$n, 0L)
}
salgin_ayi <- function(on) sum(on >= PANDEMI)

duy_ekle("R0.primary", P0, 63L, salgin_ayi(ON))
for (r in R1) {
  yil <- 2016L + r$bas %/% 12L
  on <- r$bas:62
  if (r$bas > 0L) duy_ekle(paste0("R1.slope.", yil), r$egimli, length(on), salgin_ayi(on))
  duy_ekle(paste0("R1.no_slope.", yil), r$egimsiz, length(on), salgin_ayi(on))
  duy_ekle(paste0("R1.no_slope_no_level.", yil), kts(seri18$fark, on = on, egim = FALSE, pandemi = FALSE), length(on), salgin_ayi(on))
}
R3_egim <- kts(seri18$fark, pandemi_egim = TRUE)
R3_cikar <- kts(seri18$fark, on = 0:49, pandemi = FALSE)
R3_L3 <- kts(seri18$fark, L = 3L)
R3_L12 <- kts(seri18$fark, L = 12L)
R3_nisan <- kts(seri18$fark, ek = list(nisan2023 = function(x) as.numeric(x >= 87)))
duy_ekle("R3.pandemic_slope", R3_egim, 63L, 13L)
duy_ekle("R3.pandemic_months_excluded", R3_cikar, 50L, 0L)
duy_ekle("R3.lag3", R3_L3, 63L, 13L)
duy_ekle("R3.lag12", R3_L12, 63L, 13L)
duy_ekle("R3.uncorrected", P0_duz, 63L, 13L)
duy_ekle("R3.april2023_level", R3_nisan, 63L, 13L)
R5_ekim <- kts(seri18$fark, gec = 69:107)
R5_ocak <- kts(seri18$fark, gec = 84:107)
duy_ekle("R5.late_from_october2021", R5_ekim, 63L, 13L)
duy_ekle("R5.late_from_january2023", R5_ocak, 63L, 13L)
duy_ekle("R4.placebo2018", R4_2018, 24L, 0L)
duy_ekle("R4.placebo2019", R4_2019, 36L, 0L)
R4_2018_duz <- duzeltmesiz(R4_2018)
say("R4.placebo2018.p_uncorrected", R4_2018_duz$p, metin = p_yaz(R4_2018_duz$p))
say_aralik("R4.placebo2018.ci95_uncorrected", R4_2018_duz$alt, R4_2018_duz$ust)
say("R3.pandemic_slope.SE_uncorrected", duzeltmesiz(R3_egim)$SE)
duy_ekle("S1.chronic", S1_kronik, 63L, 13L, "other_outcome", yazili = TRUE)
duy_ekle("S1.chronic.no_slope", S1_kronik_egimsiz, 63L, 13L, "other_outcome")
duy_ekle("P0.payment_detail_reported", KY_var, 63L, 13L, yazili = TRUE)
duy_ekle("P0.payment_detail_not_reported", KY_yok, 63L, 13L, yazili = TRUE)
duy_ekle("R2.log_ratio", R2, 63L, 13L, "log1000")
duyarlilik <- rbindlist(duyarlilik)
say("R2.ratio_percent", 100 * (exp(R2$B / 1000) - 1), 1L)
say_aralik("R2.ratio_percent_ci95", 100 * (exp(R2$alt / 1000) - 1), 100 * (exp(R2$ust / 1000) - 1), 1L)
say("R2.ratio_mean_pre", seri18[t %in% ON, mean(evet / hayir)], 3L)
say("R2.ratio_mean_late", seri18[t %in% GEC, mean(evet / hayir)], 3L)
csv_yaz(duyarlilik, file.path(YOL$figur_verileri, "duyarlilik.csv"))

log_yaz("R tamam: ", nrow(duyarlilik), " satır")
PILOT_SONUC <- file.path(YOL$denetim_pilot, "wic_pilot.csv")
if (file.exists(PILOT_SONUC)) {
  pilot <- fread(PILOT_SONUC)
  pilot_eslesme <- rbind(
    pilot[series == "std" & model == "covid_slope", list(kod = "R3.pandemic_slope", pB = B, pSE = SE)],
    pilot[series == "std" & model == "pre_covid", list(kod = "R3.pandemic_months_excluded", pB = B, pSE = SE)],
    pilot[series == "std" & model == "main" & hac == 3, list(kod = "R3.lag3", pB = B, pSE = SE)],
    pilot[series == "std" & model == "main" & hac == 12, list(kod = "R3.lag12", pB = B, pSE = SE)],
    pilot[series == "std" & model == "apr23", list(kod = "R3.april2023_level", pB = B, pSE = SE)],
    pilot[series == "std" & model == "from2018", list(kod = "R1.slope.2018", pB = B, pSE = SE)],
    pilot[series == "std" & model == "no_pretrend", list(kod = "R1.no_slope.2016", pB = B, pSE = SE)],
    pilot[series == "std" & model == "placebo_24", list(kod = "R4.placebo2018", pB = B, pSE = SE)],
    pilot[series == "std" & model == "placebo_36", list(kod = "R4.placebo2019", pB = B, pSE = SE)])
  pilot_eslesme <- merge(pilot_eslesme, duyarlilik[, list(kod, B, SE)], by = "kod")
  pilot_eslesme[, en_buyuk_fark := pmax(abs(B - pB), abs(SE - pSE))]
  if (any(pilot_eslesme$en_buyuk_fark > 1e-6)) stop("Duyarlılık pilotla eşleşmiyor.")
  csv_yaz(pilot_eslesme, file.path(YOL$denetim, "duyarlilik_pilot_karsilastirma.csv"))
  log_yaz("R pilotla karşılaştırıldı: en büyük fark ", format(max(pilot_eslesme$en_buyuk_fark), digits = 2))
} else log_yaz("Pilot sonuçları yok, R karşılaştırması atlandı")
