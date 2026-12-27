stopifnot(abs((P1_evet$B - P1_hayir$B) - P0$B) < 1e-10)

say_model("P0", P0)
say("P0.births", hucre[t %in% model_ay, sum(n)], 0L)
say("P0.cases", hucre[t %in% model_ay, sum(gh)], 0L)
say("P0.months", P0$n, 0L)
say("P0.months_pre", length(ON), 0L)
say("P0.months_late", length(GEC), 0L)
say("P0.months_transition", length(setdiff(T_TAKVIM, model_ay)), 0L)
say("P0.df", P0$sd, 0L)
say("P0.partial_r", P0$kismi_r)
say("P0.pretrend_slope", P0$katsayi[["egim"]], 4L)
say("P0.pretrend_slope_SE", sqrt(P0$V["egim", "egim"]), 4L)
egim_q <- qt(0.975, P0$sd) * sqrt(P0$V["egim", "egim"])
say_aralik("P0.pretrend_slope_ci95", P0$katsayi[["egim"]] - egim_q, P0$katsayi[["egim"]] + egim_q, 3L)
say("P0.pretrend_slope_p", 2 * pt(-abs(P0$katsayi[["egim"]] / sqrt(P0$V["egim", "egim"])), P0$sd),
    metin = p_yaz(2 * pt(-abs(P0$katsayi[["egim"]] / sqrt(P0$V["egim", "egim"])), P0$sd)))
say("P0.smallest_detectable", en_kucuk_sapma(P0))
say("P0.lambda", P0$katsayi[["lambda"]], 3L)
say("P0.lambda_SE", sqrt(P0$V["lambda", "lambda"]), 3L)
lam_p <- 2 * pt(-abs(P0$katsayi[["lambda"]] / sqrt(P0$V["lambda", "lambda"])), P0$sd)
say("P0.lambda_p", lam_p, metin = p_yaz(lam_p))
lam_q <- qt(0.975, P0$sd) * sqrt(P0$V["lambda", "lambda"])
say_aralik("P0.lambda_ci95", P0$katsayi[["lambda"]] - lam_q, P0$katsayi[["lambda"]] + lam_q, 3L)
P0_duz <- duzeltmesiz(P0)
say("P0.SE_uncorrected", P0_duz$SE)
say("P0.smallest_detectable_uncorrected", en_kucuk_sapma(P0_duz))

P0_duzey <- say_duzey("P0", donem_duzeyi(seri18))
say("P0.expected_late_gap", mean(P0$uzanti[GEC + 1L]))
say("P0.expected_late_participants", mean(P1_evet$uzanti[GEC + 1L]))
say("P0.expected_late_nonparticipants", mean(P1_hayir$uzanti[GEC + 1L]))

say_model("P1.participants", P1_evet)
say_model("P1.nonparticipants", P1_hayir)
say_model("P2.aug2022", P2_bas)
say_model("P2.dec2024", P2_son)

for (i in seq_len(nrow(yillik18_ay_ortalamasi))) {
  r <- yillik18_ay_ortalamasi[i]
  say(paste0("P0.annual.participants.", r$yil), r$evet)
  say(paste0("P0.annual.nonparticipants.", r$yil), r$hayir)
  say(paste0("P0.annual.gap.", r$yil), r$fark)
  say(paste0("E0.annual_crude_gap.", r$yil), yillik_bilinen$fark[i])
}

artik_tam <- P0$artik
akf <- function(x, g) {
  a <- x[seq_len(length(x) - g)]
  b <- x[(g + 1L):length(x)]
  m <- mean(x, na.rm = TRUE)
  sum((a - m) * (b - m), na.rm = TRUE) / sum((x - m)^2, na.rm = TRUE)
}
tani_acf <- data.table(gecikme = 1:24, acf = vapply(1:24, function(g) akf(artik_tam, g), 0),
                       cift = vapply(1:24, function(g) sum(!is.na(artik_tam[seq_len(108 - g)]) & !is.na(artik_tam[(g + 1):108])), 0L))
tani_acf[, sinir := 1.96 / sqrt(P0$n)]
csv_yaz(tani_acf, file.path(YOL$figur_verileri, "acf.csv"))
say("P0.residual_lag1_correlation", tani_acf[gecikme == 1L, acf])
say("P0.design_rank", P0$rank, 0L)
say("P0.residual_SD", sqrt(sum(artik_tam^2, na.rm = TRUE) / P0$sd))

esas_katsayi <- data.table(terim = names(P0$katsayi), b = unname(P0$katsayi), se = sqrt(diag(P0$V)))
esas_katsayi[, `:=`(alt = b - qt(0.975, P0$sd) * se, ust = b + qt(0.975, P0$sd) * se, p = 2 * pt(-abs(b / se), P0$sd))]

fig1 <- data.table(month = AYLAR, t = T_TAKVIM, participants = seri18$evet, nonparticipants = seri18$hayir, gap = seri18$fark,
                   period = fifelse(T_TAKVIM %in% ON, "pre", fifelse(T_TAKVIM %in% GEC, "late", "transition")),
                   fitted = P0$uyum, extension = P0$uzanti)
fig1[period == "transition", fitted := NA_real_]
ext_x <- P0$Vuzanti_x
fig1[, ext_se := sqrt(rowSums((ext_x %*% P0$V) * ext_x))]
fig1[, `:=`(ext_lo = extension - qt(0.975, P0$sd) * ext_se, ext_hi = extension + qt(0.975, P0$sd) * ext_se)]
mevsimsiz <- rowMeans(vapply(1:12, function(m) {
  x <- P0$Vuzanti_x
  for (k in 2:12) x[, paste0("ay", k)] <- as.numeric(m == k)
  drop(x %*% P0$katsayi)
}, numeric(108)))
fig1[, extension_sa := mevsimsiz]
sapma <- P0$katsayi[["B"]] + (T_TAKVIM - P0$merkez) * P0$katsayi[["lambda"]]
fig1[, fitted_sa := fifelse(period == "late", mevsimsiz + sapma, fifelse(period == "pre", mevsimsiz, NA_real_))]
ort_x <- P0$Vuzanti_x
for (k in 2:12) ort_x[, paste0("ay", k)] <- 1 / 12
ort_se <- sqrt(rowSums((ort_x %*% P0$V) * ort_x))
fig1[, `:=`(ext_sa_lo = extension_sa - qt(0.975, P0$sd) * ort_se, ext_sa_hi = extension_sa + qt(0.975, P0$sd) * ort_se)]
odenek <- fread(file.path(YOL$veri, "wic_politika_fiyat.csv"))
stopifnot(identical(odenek$month, AYLAR))
fig1[, benefit := odenek$cvb_reference_usd]
ODENEK_BAS <- c(january2016 = 0L, june2021 = 65L, october2021 = 69L, october2022 = 81L, october2023 = 93L)
for (b in names(ODENEK_BAS)) say(paste0("P0.benefit.from_", b), odenek$cvb_reference_usd[ODENEK_BAS[[b]] + 1L], 0L)
ODENEK_2025 <- 47
say("P0.benefit.january_september2025", ODENEK_2025, 0L)
csv_yaz(fig1, file.path(YOL$figur_verileri, "fig1.csv"))
log_yaz("P tamam: B = ", sayi_yaz(P0$B, 3), ", en küçük saptanabilir sapma ", sayi_yaz(en_kucuk_sapma(P0), 2))
