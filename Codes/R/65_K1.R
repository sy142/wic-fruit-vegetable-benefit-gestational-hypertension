K1_yil <- akis[, list(n_non = sum(wic_n), n_all = sum(wic_y + wic_n), n_unknown = sum(wic_na)), keyby = yil]
K1_yil[, pay := 100 * n_non / n_all]
for (i in seq_len(nrow(K1_yil))) {
  say(paste0("K1.share_nonwic.", K1_yil$yil[i]), K1_yil$pay[i], 1L)
  say(paste0("K1.births_nonwic.", K1_yil$yil[i]), K1_yil$n_non[i], 0L)
  say(paste0("K1.births_known.", K1_yil$yil[i]), K1_yil$n_all[i], 0L)
  say(paste0("K1.births_unknown.", K1_yil$yil[i]), K1_yil$n_unknown[i], 0L)
  say(paste0("K1.percent_unknown.", K1_yil$yil[i]), 100 * K1_yil$n_unknown[i] / (K1_yil$n_all[i] + K1_yil$n_unknown[i]), 1L)
}
if (E_HAZIR) {
  ke <- w0[yil == 2024 & wic < 2L & gh < 2L, list(non = sum(n[wic == 0L], na.rm = TRUE), hepsi = sum(n, na.rm = TRUE), b = any(baskili)), by = eyalet][b == FALSE]
  ke[, pay := 100 * non / hepsi]
  setorder(ke, -non)
  K1_yari_eyalet <- ke[, which(cumsum(non) >= sum(non) / 2)[1L]]
  say("K1.states_with_half_of_nonwic.2024", K1_yari_eyalet, 0L)
  say("K1.states_over_half_nonwic.2024", ke[, sum(pay > 50)], 0L)
  setorder(ke, pay)
}

marjin2[, yil := 2016L + t %/% 12L]
K1_KAT <- list(
  age = list(ad = c("under25", "25to34", "35plus"), bilinen = 0:2),
  order = list(ad = c("first", "later", "unknown"), bilinen = 0:1),
  bmi = list(ad = c("under25", "25to29.9", "30plus", "unknown"), bilinen = 0:2),
  race = list(ad = c("nh_white", "nh_black", "nh_aian", "nh_asian", "nh_nhopi", "nh_multiple", "hispanic", "unknown"), bilinen = 0:6),
  education = list(ad = c("less_than_high_school", "high_school", "more_than_high_school", "unknown"), bilinen = 0:2),
  care = list(ad = c("month1to3", "month4to6", "month7plus", "none", "unknown"), bilinen = 0:3)
)
k1 <- marjin2[base == "medicaid" & yil == 2024 & wic < 2 & variable %in% names(K1_KAT), list(n = sum(n)), by = list(variable, category, wic)]
k1 <- dcast(k1, variable + category ~ wic, value.var = "n")
setnames(k1, c("0", "1"), c("non", "part"))
k1[, all := non + part]
k1[, pay_non := 100 * non / all]
k1[, kategori := mapply(function(v, c) K1_KAT[[v]]$ad[c + 1L], variable, category)]
k1[, bilinen := mapply(function(v, c) c %in% K1_KAT[[v]]$bilinen, variable, category)]
k1[, sutun_pay := 100 * non / sum(non[bilinen]), by = variable]
stopifnot(all(k1[, list(s = sum(non)), by = variable]$s == g24$n))
if (any(k1$non < EN_KUCUK_HUCRE | k1$part < EN_KUCUK_HUCRE)) stop("K1 içinde küçük hücre var.")
for (i in seq_len(nrow(k1))) {
  kok <- paste0("K1.2024.", k1$variable[i], ".", k1$kategori[i])
  say(paste0(kok, ".births_nonwic"), k1$non[i], 0L)
  say(paste0(kok, ".births"), k1$all[i], 0L)
  if (k1$bilinen[i]) {
    say(paste0(kok, ".share_nonwic"), k1$pay_non[i], 1L)
    say(paste0(kok, ".percent_of_nonwic"), k1$sutun_pay[i], 1L)
  }
}
ilk_uc_ay <- k1[variable == "care" & kategori == "month1to3"]
say("K1.first_trimester_care.births_nonwic.2024", ilk_uc_ay$non, 0L)
say("K1.first_trimester_care.percent_of_nonwic.2024", ilk_uc_ay$sutun_pay, 1L)
bakim_bilinen <- k1[variable == "care" & bilinen == TRUE, sum(non)]
say("K1.first_trimester_care.percent_of_all_nonwic.2024", 100 * ilk_uc_ay$non / g24$n, 1L)
say("K1.care_known.births_nonwic.2024", bakim_bilinen, 0L)
say("K1.any_prenatal_care.percent_of_nonwic.2024", 100 * k1[variable == "care" & kategori %in% c("month1to3", "month4to6", "month7plus"), sum(non)] / bakim_bilinen, 1L)
log_yaz("K1 tamam: 2024 WIC almayan ", sayi_yaz(g24$n, 0), " doğum (%", sayi_yaz(K1_yil[yil == 2024, pay], 1), "); ilk üç ayda bakım %",
        sayi_yaz(ilk_uc_ay$sutun_pay, 1))
