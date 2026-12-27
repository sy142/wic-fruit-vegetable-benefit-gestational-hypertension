ETIKET <- jsonlite::fromJSON(YOL$etiketler, simplifyVector = TRUE)
SAYFA <- 10466L
TABLOLAR <- list()
WIC_ACIK <- "WIC, Special Supplemental Nutrition Program for Women, Infants, and Children. "

duz_baslik <- function(alt, ust) {
  alt <- gsub("\n", " ", alt)
  if (length(ust) == 0L) return(make.unique(alt))
  grup <- unlist(lapply(ust, function(u) rep(u$metin, u$span)))
  make.unique(ifelse(grup == "" | alt == "", alt, paste0(grup, ": ", alt)))
}

tablo_yaz <- function(sayfa, d, baslik, alt_baslik, genislik, hiza = NULL, ust_baslik = list(), tur = NULL, girinti = NULL,
                      dipnot = character(), klasor = YOL$supplementary, yatay = FALSE, boyut = 18L) {
  d <- as.data.table(d)
  d[, names(d) := lapply(.SD, function(x) fifelse(is.na(x), "", as.character(x)))]
  if (length(alt_baslik) != ncol(d)) stop("Başlık sayısı tutmuyor: ", sayfa)
  hedef <- if (yatay) 15398L else SAYFA
  g <- floor(genislik / sum(genislik) * hedef)
  g[1] <- g[1] + hedef - sum(g)
  if (is.null(hiza)) hiza <- c("left", rep("center", ncol(d) - 1L))
  if (is.null(tur)) tur <- rep("veri", nrow(d))
  if (is.null(girinti)) girinti <- rep(0L, nrow(d))
  ad <- gsub(" ", "_", sayfa)
  yol <- file.path(klasor, paste0(ad, ".csv"))
  cikti <- copy(d)
  setnames(cikti, duz_baslik(alt_baslik, ust_baslik))
  csv_yaz(cikti, yol)
  yapi <- list(csv = yol, sayfa = sayfa, baslik = baslik, ust_baslik = ust_baslik, alt_baslik = I(gsub("\n", " ", alt_baslik)), genislikler = I(as.integer(g)),
               hiza = I(hiza), satir_turleri = I(tur), girintiler = I(as.integer(girinti)), dipnotlar = I(dipnot), yatay = yatay, yazi_boyutu = boyut)
  jsonlite::write_json(yapi, file.path(klasor, paste0(ad, "_yapi.json")), auto_unbox = TRUE, pretty = TRUE)
  TABLOLAR[[sayfa]] <<- list(d = cikti, baslik = baslik, dipnot = dipnot)
  invisible(yol)
}

yuzde <- function(x, b = 1L) sayi_yaz(x, b)
say_n <- function(x) sayi_yaz(x, 0L)
ga <- function(m, b = 2L) tahmin_yaz(m$B, m$alt, m$ust, b)
ga_not <- function(m, b = 2L) paste0(sayi_yaz(m$B, b), " (95% CI, ", aralik_yaz(m$alt, m$ust, b), ")")
YOK <- YARIM_CIZGI
YOK_ACIK <- paste0(YOK, ", not applicable; ")
EYALET_ACIK <- "States are the 50 states and the District of Columbia. "
NUFUS <- paste0("Medicaid-financed singleton births, United States, 2016", YARIM_CIZGI)

donem <- function(t) fifelse(t %in% ON, "pre", fifelse(t %in% GEC, "late", "transition"))
marjin2[, donem := donem(t)]
t1h <- marjin2[base == "medicaid" & wic < 2 & donem != "transition", list(n = sum(n)), by = list(variable, category, wic, donem)]
SUTUN <- list(c(1L, "pre"), c(0L, "pre"), c(1L, "late"), c(0L, "late"))
SUTUN_AD <- c("pre.participants", "pre.nonparticipants", "late.participants", "late.nonparticipants")
t1_kaydet <- function(ad, x, basamak) {
  for (i in seq_along(x)) say(paste0("P0.characteristics.", ad, ".", SUTUN_AD[i]), x[i], basamak)
  sayi_yaz(x, basamak)
}
hucre_t1 <- function(v, kat, bilinen, ad) t1_kaydet(paste0(v, ".", ad), vapply(SUTUN, function(s) {
  x <- t1h[variable == v & wic == as.integer(s[1]) & donem == s[2]]
  100 * x[category %in% kat, sum(n)] / x[category %in% bilinen, sum(n)]
}, 0), 1L)
oran_t1 <- function(seri) vapply(SUTUN, function(s) {
  aylar <- if (s[2] == "pre") ON else GEC
  sayi_yaz(seri[t %in% aylar, mean(if (s[1] == "1") evet else hayir)], 1L)
}, "")
havuz_oran <- function(pay, payda) vapply(SUTUN, function(s) {
  x <- marjin[wic == as.integer(s[1]) & t %in% (if (s[2] == "pre") ON else GEC)]
  1000 * sum(x[[pay]]) / sum(x[[payda]])
}, 0)
n_t1 <- t1_kaydet("births", vapply(SUTUN, function(s) as.numeric(t1h[variable == "age" & wic == as.integer(s[1]) & donem == s[2], sum(n)]), 0), 0L)
bil_t1 <- c(lapply(K1_KAT, `[[`, "bilinen"), list(chronic = 0:1))
kr <- ETIKET$characteristics
satirlar <- list(list("Births, n", n_t1, 0L))
blok <- function(v, katlar, etiket, ad = K1_KAT[[v]]$ad[bil_t1[[v]] + 1L]) {
  satirlar[[length(satirlar) + 1L]] <<- list(paste0(kr[[v]]$title, ", %"), rep("", 4L), 0L)
  for (i in seq_along(katlar)) satirlar[[length(satirlar) + 1L]] <<- list(etiket[i], hucre_t1(v, katlar[[i]], bil_t1[[v]], ad[i]), 1L)
}
blok("age", list(0, 1, 2), kr$age$levels)
satirlar[[length(satirlar) + 1L]] <- list("First birth, %", hucre_t1("order", 0, bil_t1$order, "first"), 0L)
blok("bmi", list(0, 1, 2), kr$bmi$levels[1:3])
blok("race", list(0, 1, 6, 2:5), c(kr$race$levels[c(1, 2, 7)], "Other"), c("nh_white", "nh_black", "hispanic", "other"))
blok("education", list(0, 1, 2), kr$education$levels[1:3])
satirlar[[length(satirlar) + 1L]] <- list("Prenatal care started in months 1–3, %", hucre_t1("care", 0, bil_t1$care, "month1to3"), 0L)
satirlar[[length(satirlar) + 1L]] <- list("Chronic hypertension, %", hucre_t1("chronic", 1, bil_t1$chronic, "yes"), 0L)
satirlar[[length(satirlar) + 1L]] <- list("Recorded gestational hypertension, per 1000 births", rep("", 4L), 0L)
satirlar[[length(satirlar) + 1L]] <- list("Crude", t1_kaydet("crude_rate", havuz_oran("gh", "gh_n"), 1L), 1L)
satirlar[[length(satirlar) + 1L]] <- list("Standardized", oran_t1(seri18), 1L)
gec_tutar <- odenek[GEC + 1L, unique(cvb_reference_usd)]
satirlar[[length(satirlar) + 1L]] <- list("Monthly fruit and vegetable benefit, $", c("11", YARIM_CIZGI, paste0(min(gec_tutar), YARIM_CIZGI, max(gec_tutar)), YARIM_CIZGI), 0L)
t1 <- rbindlist(lapply(satirlar, function(s) as.data.table(as.list(c(s[[1]], s[[2]])))))
bilinmeyen_t1 <- marjin2[base == "medicaid" & wic < 2 & donem != "transition" & variable %in% names(bil_t1), list(n = sum(n)), by = list(variable, category, wic, donem)]
bilinmeyen_t1[, bil := mapply(function(v, k) k %in% bil_t1[[v]], variable, category)]
bilinmeyen_pay_t1 <- bilinmeyen_t1[, list(p = 100 * sum(n[!bil]) / sum(n)), by = list(variable, wic, donem)]
EK_BILINMEYEN <- "Table S3"
tablo_yaz("Table 1", t1, "Characteristics of WIC participants and nonparticipants among Medicaid-financed singleton births, by period.",
          c("Characteristic", "Participants", "Nonparticipants", "Participants", "Nonparticipants"), c(40, 15, 15, 15, 15),
          ust_baslik = list(list(metin = "", span = 1), list(metin = ETIKET$periods$pre, span = 2), list(metin = ETIKET$periods$late, span = 2)),
          girinti = vapply(satirlar, function(s) s[[3]], 0L),
          dipnot = c(paste0("BMI, body mass index; GED, General Educational Development; ", YOK_ACIK, WIC_ACIK,
                            "Births are all those with known WIC receipt. Percentages are among births with known information, which was missing for ", sayi_yaz(min(bilinmeyen_pay_t1[p > 0, p]), 1L), YARIM_CIZGI,
                            sayi_yaz(max(bilinmeyen_pay_t1$p), 1L), "% of births by group and period for the characteristics with unknown values (", EK_BILINMEYEN, "). ",
                            "Other: non-Hispanic American Indian or Alaska Native, Asian, Native Hawaiian or Other Pacific Islander, or more than one race. ",
                            "The crude rate is pooled over the months of the period, among births with known gestational hypertension. The standardized rate is the mean of the monthly rates with the 2016", YARIM_CIZGI,
                            "2019 distribution of age, live-birth order, and BMI, among the ", say_n(hucre[t %in% model_ay, sum(n)]), " births with these also known, which enter the primary model. ",
                            "Recorded gestational hypertension includes preeclampsia. The benefit is the national monthly amount for pregnant participants.")),
          klasor = YOL$tables)

KATSAYI_BASLIK <- c("B", "SE", "t", "95% CI", "p")
SERI_BASLIK <- c("Series", "Preperiod mean", "Late-period mean", KATSAYI_BASLIK)
SERI_GENISLIK <- c(35, 9.5, 9.5, 7.5, 6.5, 7.5, 17, 7.5)
katsayi <- function(m, b = 2L) c(sayi_yaz(m$B, b), sayi_yaz(m$SE, b), sayi_yaz(m$B / m$SE), aralik_yaz(m$alt, m$ust, b), p_yaz(m$p))
satir_tablo <- function(l) rbindlist(lapply(l, function(s) as.data.table(as.list(s[[1]]))))
satir_tur <- function(l) vapply(l, function(s) s[[2]], "")
satir_girinti <- function(l) vapply(l, function(s) s[[3]], 0L)
blok_satir <- function(ad, n) list(c(ad, rep("", n - 1L)), "bolum", 0L)
seri_satir <- function(ad, m, d = NULL) list(c(ad, if (is.null(d)) c(YOK, YOK) else sayi_yaz(d, 1L), katsayi(m)), "veri", 1L)
seri_uclu <- function(evet, hayir, fark, d, ek = "") {
  list(seri_satir(ETIKET$groups$participants, evet, d$evet), seri_satir(ETIKET$groups$nonparticipants, hayir, d$hayir), seri_satir(paste0(ETIKET$groups$gap_short, ek), fark, d$fark))
}
seri_blok <- function(ad, dogum, ay = NULL, eyalet = NULL, sonuc = FALSE) {
  blok_satir(paste0(ad, " (", paste(c(if (sonuc) "outcome", if (!is.null(ay)) paste(say_n(ay), "months"), if (!is.null(eyalet)) paste(say_n(eyalet), "states"), paste(say_n(dogum), "births")), collapse = "; "), ")"), length(SERI_BASLIK))
}
sirala <- function(x) if (length(x) < 3L) paste(x, collapse = " and ") else paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
HAM_AD <- "National crude gap, same states"
AGUSTOS_AD <- "Gap, August 2022"
ARALIK_AD <- "Gap, December 2024"
t2l <- c(list(seri_blok(ETIKET$models$primary, hucre[t %in% model_ay, sum(n)], P0$n)), seri_uclu(P1_evet, P1_hayir, P0, P0_duzey, " (H1)"),
         list(seri_satir(AGUSTOS_AD, P2_bas), seri_satir(ARALIK_AD, P2_son)),
         list(seri_blok(ETIKET$models$adjusted, yeni[t %in% model_ay, sum(n)], D1$tam$fark$n)), seri_uclu(D1$tam$evet, D1$tam$hayir, D1$tam$fark, D1_duzey),
         list(seri_satir(AGUSTOS_AD, D1_bas), seri_satir(ARALIK_AD, D1_son)))
t2_model <- list(P0, D1$tam$fark)
if (E_HAZIR) {
  t2l <- c(t2l, list(seri_blok(ETIKET$models$within_annual, p0y[eyalet %in% tam_eyalet, sum(payda)], eyalet = E1$G)), seri_uclu(E1_gruplar$evet, E1_gruplar$hayir, E1, E1_duzey),
           list(list(c(HAM_AD, sayi_yaz(E0_yillik_duzey, 1L), sayi_yaz(E1_ay$degisim[["ulusal"]]), rep(YOK, 4L)), "veri", 1L)),
           list(seri_blok(ETIKET$models$within_monthly, p2a[eyalet %in% tam_ay & t %in% model_ay, sum(payda)], E2$fark$n, length(tam_ay))), seri_uclu(E2$evet, E2$hayir, E2$fark, E2_duzey),
           list(seri_satir(AGUSTOS_AD, E2_bas), seri_satir(ARALIK_AD, E2_son), seri_satir(HAM_AD, E0_ay, E0_aylik_duzey)))
  t2_model <- c(t2_model, list(E1, E2$fark))
}
if (V1_VAR) {
  t2l <- c(t2l, list(seri_blok(ETIKET$models$y2025, p25[t %in% c(V1_ON, V1_GEC), sum(payda)], V1$n, length(v1_eyalet))), seri_uclu(V1_evet, V1_hayir, V1, V1_duzey, " (H5)"),
           list(seri_satir(HAM_AD, V1_ulusal, V1_ulusal_duzey), seri_satir("Gap, no slope term", V1_egimsiz), seri_satir("Gap, no slope term and no March 2020 level", V1_sade),
                seri_satir(paste0("Gap, annual model, 2025 compared with 2016", YARIM_CIZGI, "2020"), V1_yillik, V1_yillik_duzey)))
  t2_model <- c(t2_model, list(V1))
}
V1_EYALET_TANIMI <- paste0("with no suppressed monthly count in 2016", YARIM_CIZGI, "2025 and with WIC receipt unknown for no more than 10% of births in any year, without New York")
stopifnot(D1$tam$fark$sd == P0$sd, P2_bas$sd == P0$sd, !E_HAZIR || (E2$fark$sd == P0$sd && E0_ay$sd == P0$sd && E1$sd == E1$G - 1L), !V1_VAR || (V1_ulusal$sd == V1$sd && abs(V1_yillik$ust - V1_yillik$B - qt(0.975, V1_yillik$G - 1L) * V1_yillik$SE) < 1e-10))
t2_not <- c(paste0("CI, confidence interval; SE, standard error; ", WIC_ACIK, "Where the means are not shown (", YOK, "), they are those of the gap row of the same block. ",
                   if (E_HAZIR) "No SE was calculated for the annual national crude gap. " else "", "Means and B are per 1000 births. Recorded gestational hypertension includes preeclampsia. The preperiod is January 2016", YARIM_CIZGI,
                   "March 2021 and the late period is August 2022", YARIM_CIZGI, "December 2024. The gap is the rate among participants minus the rate among nonparticipants. ",
                   "B is the mean deviation from the prior trend over the late period, or in the month named", if (E_HAZIR) ", and in the annual within-state models it is the change between the two period means, without a trend" else "", ". ",
                   "SEs are Newey", YARIM_CIZGI, "West with 6 lags, and the t statistic has ", P0$sd, " degrees of freedom",
                   if (V1_VAR) paste0(" (in the 2025 model ", V1$sd, ", without the slope ", V1_egimsiz$sd, ", and without the slope and the March 2020 level ", V1_sade$sd, ")") else "", ". ",
                   if (E_HAZIR) "In the annual models SEs are clustered by state, with degrees of freedom equal to the number of states minus 1. " else "",
                   "The primary model is standardized for age, live-birth order, and body mass index. ",
                   "In the second block, a logistic model for each month and group is averaged over the 2016", YARIM_CIZGI, "2019 distribution. ",
                   "Births are those in the months of the model. The smallest detectable deviation of the gap, for 80% power and a two-sided 0.05 level, is ",
                   sirala(vapply(t2_model, function(m) sayi_yaz(en_kucuk_sapma(m), 1L), "")), " in the order of the blocks. Without the correction of the SE for autocorrelation it is ",
                   sayi_yaz(en_kucuk_sapma(P0_duz), 1L), " in the primary model", if (V1_VAR) paste0(" and ", sayi_yaz(en_kucuk_sapma(V1_duz), 1L), " in the 2025 model") else "", "."),
            if (E_HAZIR) paste0("The within-state blocks use crude rates in each state among births with known WIC receipt and gestational hypertension, averaged with the share of each state in the births of 2016", YARIM_CIZGI,
                                "2019 as a fixed weight. Their level therefore differs from that of the first two blocks, and they are compared with the national crude gap of the same states. ",
                                "In the annual block the periods are 2016", YARIM_CIZGI, "2020 and 2023", YARIM_CIZGI, "2024. The monthly block covers ",
                                length(tam_ay), " states with ", sayi_yaz(E2_yuzde, 1L), "% of births. ", trimws(EYALET_ACIK)),
            if (V1_VAR) paste0("In the last block the late period is the 12 months of 2025, and April 2021", YARIM_CIZGI, "December 2024 is not in the model. The ", length(v1_eyalet), " states, with ", sayi_yaz(V1_yuzde, 1L), "% of births, are those ", V1_EYALET_TANIMI,
                               ". In these states the primary model for 2016", YARIM_CIZGI, "2024 gives ", ga_not(V1_ayni), " for the late period and ", ga_not(V1_ayni_son),
                               " for December 2024. Without the slope, 2025 is compared with the level of March 2020", YARIM_CIZGI, "March 2021, and without the slope and that level, with the whole preperiod."))
tablo_yaz("Table 2", satir_tablo(t2l), paste0("Deviation of recorded gestational hypertension from the prior trend among WIC participants and nonparticipants, ", NUFUS, if (V1_VAR) "2025." else "2024."),
          SERI_BASLIK, SERI_GENISLIK, tur = satir_tur(t2l), girinti = satir_girinti(t2l), dipnot = t2_not, klasor = YOL$tables, boyut = 16L)

dogum_ay <- function(pay) hucre[t %in% model_ay, sum(get(pay))]
t3_blok <- function(ad, dogum, s, evet, hayir, fark, sonuc = FALSE) c(list(seri_blok(ad, dogum, sonuc = sonuc)), seri_uclu(evet, hayir, fark, donem_duzeyi(s)))
t3_diger <- function(ad, k, sonuc = TRUE) t3_blok(ad, dogum_ay(S1[[k]]$n), S1[[k]]$s, S1[[k]]$evet, S1[[k]]$hayir, S1[[k]]$m, sonuc)
t3l <- c(
  t3_blok("First births", hucre[par2 == 0 & t %in% model_ay, sum(n)], ilk, M1_gruplar$ilk$evet, M1_gruplar$ilk$hayir, M1_ilk),
  t3_blok("Later births", hucre[par2 == 1 & t %in% model_ay, sum(n)], sonraki, M1_gruplar$sonraki$evet, M1_gruplar$sonraki$hayir, M1_sonraki),
  list(seri_satir("Later minus first (H4)", M1_fark, M1_fark_duzey)),
  t3_diger(ETIKET$outcomes$chronic, "chronic"),
  t3_diger(ETIKET$outcomes$diabetes, "diabetes"),
  t3_diger(ETIKET$outcomes$male, "male"),
  t3_diger("No chronic hypertension", "gh_without_chronic", FALSE),
  t3_blok("Obesity", hucre[bmi3 == 2 & t %in% model_ay, sum(n)], obez, S2_gruplar$obez$evet, S2_gruplar$obez$hayir, S2_obez),
  t3_blok("No obesity", hucre[bmi3 < 2 & t %in% model_ay, sum(n)], obez_degil, S2_gruplar$degil$evet, S2_gruplar$degil$hayir, S2_degil),
  list(seri_satir("Obesity minus no obesity (H2)", S2_fark, S2_fark_duzey)))
stopifnot(vapply(c(list(M1_ilk, M1_sonraki, M1_fark, S2_obez, S2_degil, S2_fark), lapply(S1, `[[`, "m")), function(m) m$sd == P0$sd, TRUE))
tablo_yaz("Table 3", satir_tablo(t3l), "Deviation of the gap in recorded gestational hypertension between WIC participants and nonparticipants from the prior trend, by live-birth order and health before pregnancy, and the same deviation for other outcomes, Medicaid-financed singleton births, United States, 2016–2024.",
          SERI_BASLIK, SERI_GENISLIK, tur = satir_tur(t3l), girinti = satir_girinti(t3l),
          dipnot = c(paste0("CI, confidence interval; SE, standard error; ", WIC_ACIK, "Means and B are per 1000 births. The gap is participants minus nonparticipants, the preperiod is January 2016", YARIM_CIZGI, "March 2021, and the late period is August 2022", YARIM_CIZGI,
                            "December 2024. Each block applies the primary model to the named group or outcome, and B is the mean deviation from the prior trend over the late period. SEs are Newey", YARIM_CIZGI, "West with 6 lags, and the t statistic has ", P0$sd, " degrees of freedom. ",
                            "In the three blocks marked as an outcome, the outcome is the one named, among all births of the primary model. In the other blocks it is gestational hypertension, which includes preeclampsia. ",
                            "Rates are standardized for age, live-birth order, and body mass index, but live-birth order is left out in the blocks for first and later births and body mass index in the obesity block. ",
                            "The blocks for live-birth order and obesity use the 2016", YARIM_CIZGI, "2019 distribution within the named group, and the other blocks use the weights of the primary model. ",
                            "Obesity is a prepregnancy body mass index of 30 kg/m² or more. The smallest detectable difference, for 80% power and a two-sided 0.05 level, is ",
                            sayi_yaz(en_kucuk_sapma(M1_fark), 1L), " for later minus first births and ", sayi_yaz(en_kucuk_sapma(S2_fark), 1L), " for obesity minus no obesity."),
                     paste0("Because chronic hypertension precedes pregnancy, it is not expected to change with the benefit, and a deviation there points to the composition or the recording of the two groups. ",
                            "The gap in chronic hypertension rose during the preperiod by ", sayi_yaz(S1_kronik$katsayi[["egim"]], 3L), " per 1000 births a month, so its deviation depends on the extended trend. Without the slope term it is ",
                            ga_not(S1_kronik_egimsiz), ", and the difference between the two period means is ", sayi_yaz(kronik[t %in% GEC, mean(fark)] - kronik[t %in% ON, mean(fark)], 1L), ".")),
          klasor = YOL$tables, boyut = 16L)

ek <- list()
ek_no <- 0L
ek_tablo <- function(kod, ...) {
  ek_no <<- ek_no + 1L
  ek[[kod]] <<- paste0("Table S", ek_no)
  tablo_yaz(paste0("Table S", ek_no), ...)
}

af <- akis[, lapply(.SD, sum), .SDcols = c("n", "resident", "rsingle", "medicaid", "known", "full", "full_gh")]
af[, wicb := akis[, sum(wic_y + wic_n)]]
akis_adim <- c(all_records = af$n, us_residents = af$resident, singleton = af$rsingle, medicaid = af$medicaid, wic_known = af$wicb, outcome_known = af$known, complete = af$full,
               primary_model = hucre[t %in% model_ay, sum(n)])
for (i in seq_along(akis_adim)) {
  say(paste0("P0.flow.", names(akis_adim)[i], ".births"), akis_adim[[i]], 0L)
  if (i > 1L) say(paste0("P0.flow.", names(akis_adim)[i], ".excluded"), akis_adim[[i - 1L]] - akis_adim[[i]], 0L)
}
say("P0.flow.complete.cases", af$full_gh, 0L)
s1 <- data.table(
  a = c("All birth records", "Births to US residents", "Singleton births", "Delivery financed by Medicaid", "WIC receipt known", "Gestational hypertension known",
        "Age, live-birth order, and BMI known", "In the primary model (92 months)"),
  n = say_n(c(af$n, af$resident, af$rsingle, af$medicaid, af$wicb, af$known, af$full, hucre[t %in% model_ay, sum(n)])),
  c = c(YOK, say_n(c(af$n - af$resident, af$resident - af$rsingle, af$rsingle - af$medicaid, af$medicaid - af$wicb, af$wicb - af$known, af$known - af$full,
                    af$full - hucre[t %in% model_ay, sum(n)]))))
ek_tablo("flow", s1, "Selection of births, 2016–2024.", c("Step", "Births", "Excluded at this step"), c(50, 25, 25),
         dipnot = c(paste0("BMI, body mass index; ", YOK_ACIK, WIC_ACIK, "Recorded gestational hypertension was present in ", say_n(af$full_gh), " of the ", say_n(af$full),
                           " complete records and in ", say_n(hucre[t %in% model_ay, sum(gh)]), " of the births in the primary model. The last step leaves out the transition period (April 2021", YARIM_CIZGI, "July 2022).")))

s2 <- data.table(
  d = c("January 2016–March 2021", "April–May 2021", "June–September 2021", "October 2021–September 2022", "October 2022–September 2023", "October 2023–December 2024", "January–September 2025"),
  t = c("11", "No single national amount", "35", "43", "44", "47", as.character(ODENEK_2025)),
  p = c("Preperiod", "Transition", "Transition", "Transition until July 2022; late period from August 2022", "Late period", "Late period", "2025 model"),
  k = c("USDA Economic Information Bulletin 267", "Public Law 117-2, Section 1105", "USDA Economic Information Bulletin 237", "USDA Economic Information Bulletin 255",
        "USDA Economic Information Bulletin 274", "USDA Economic Information Bulletins 291 and 304; 89 FR 28488 (April 18, 2024)", "USDA Economic Information Bulletin 304"))
ek_tablo("benefit", s2, "Monthly fruit and vegetable benefit for pregnant WIC participants.", c("Months", "Amount, $", "Period in the model", "Source"), c(25, 18, 25, 32),
         hiza = c("left", "center", "left", "left"),
         dipnot = paste0("USDA, United States Department of Agriculture; ", WIC_ACIK, "The amount in June–September 2021 applied in most states. The amounts from October 2022 follow the annual adjustment for inflation and are shown until September 2025, the end of the 2025 fiscal year. The amount does not enter the model."))

s3 <- data.table(
  v = c("Year and month of birth", "Residence", "Plurality", "Payment for the delivery", "WIC receipt", "Gestational hypertension", "Chronic (prepregnancy) hypertension", "Gestational diabetes", "Age", "Live-birth order",
        "Prepregnancy BMI", "Race and ethnicity", "Education", "Start of prenatal care", "Sex of the infant"),
  p = c(paste0("9", YARIM_CIZGI, "12; 13", YARIM_CIZGI, "14"), "104", "454", "436; 438", "251; 252", "316; 322", "315; 321", "314; 320", "79", "179", "287; 282, 295", "117; 116", "124; 126", "224–225; 226", "475"),
  k = c("Calendar month of birth", "Codes 1–3: US resident", "Code 1: singleton", "Payment recode 1: Medicaid", "Y or N: received WIC food for herself during this pregnancy",
        "Y or N; includes preeclampsia", "Y or N", "Y; other codes counted as not recorded", "<25, 25–34, ≥35 years", "First; second or later", "<25, 25–<30, ≥30 kg/m²",
        "Standardization: non-Hispanic White; non-Hispanic Black; Hispanic; all other or unknown. Description of nonparticipants: seven race and Hispanic-origin groups and unknown", "No high school diploma; high school diploma or GED; some college or more; unknown",
        "Months 1–3; months 4–6; month 7 or later; none", "M: male"))
BIL_S3 <- list(ght = c(6L, 0:1), chronic = c(7L, 0:1), diabetes = c(8L, 0:1), age = c(9L, 0:2), order = c(10L, 0:1), bmi = c(11L, 0:2), race = c(12L, 0:6), education = c(13L, 0:2), care = c(14L, 0:3))
s3[, paste0("u", 1:4) := YOK]
for (v in names(BIL_S3)) {
  oran <- vapply(SUTUN, function(s) {
    x <- t1h[variable == v & wic == as.integer(s[1]) & donem == s[2]]
    100 * x[!(category %in% BIL_S3[[v]][-1L]), sum(n)] / sum(x$n)
  }, 0)
  for (i in 1:4) say(paste0("P0.unknown.", v, ".", SUTUN_AD[i]), oran[i], 2L)
  set(s3, i = BIL_S3[[v]][1L], j = paste0("u", 1:4), value = as.list(sayi_yaz(oran[c(1L, 3L, 2L, 4L)], 2L)))
}
ek_tablo("variables", s3, "Variables, their positions in the public-use natality files, and births with unknown values.",
         c("Variable", "Position; reporting flag", "Categories used", "Preperiod", "Late period", "Preperiod", "Late period"), c(18, 14, 31, 9, 9.5, 9, 9.5), hiza = c("left", "left", "left", rep("center", 4L)),
         ust_baslik = list(list(metin = "", span = 3), list(metin = "Unknown, %, participants", span = 2), list(metin = "Unknown, %, nonparticipants", span = 2)), boyut = 16L,
         dipnot = paste0("BMI, body mass index; GED, General Educational Development; ", YOK_ACIK, WIC_ACIK, "Positions are the same in all annual files, 2016–2024. A value is used only if its reporting flag shows that the item was reported. ",
                         "Percentages are among Medicaid-financed singleton births with known WIC receipt. The preperiod is January 2016", YARIM_CIZGI, "March 2021 and the late period is August 2022", YARIM_CIZGI, "December 2024. Eclampsia is a separate item (position 317) and is not used."))

stopifnot(ek$variables == EK_BILINMEYEN)

wt <- fread(file.path(YOL$denetim_pilot, "wic_wonder_totals.csv"))[year <= 2024]
kf <- akis[, list(resident = sum(resident), med_resident = sum(med_resident), med_unknown = sum(med_unknown), rsingle = sum(rsingle), medicaid = sum(medicaid), pay_na = sum(pay_na)), keyby = yil]
wonder_ayni <- sum(as.matrix(kf[, -1]) == as.matrix(wt[, c("resident", "med_resident", "med_unknown", "rsingle", "medicaid", "pay_na"), with = FALSE]))
stopifnot(wonder_ayni == 54L)
for (k in names(kf)[-1]) for (i in seq_len(nrow(kf))) {
  say(paste0("P0.flow.annual.", c(resident = "us_residents", med_resident = "us_residents_medicaid", med_unknown = "us_residents_payment_unknown", rsingle = "singleton",
                                  medicaid = "singleton_medicaid", pay_na = "singleton_payment_unknown")[[k]], ".", kf$yil[i]), kf[[k]][i], 0L)
}
s4 <- kf[, list(as.character(yil), say_n(resident), say_n(med_resident), say_n(med_unknown), say_n(rsingle), say_n(medicaid), say_n(pay_na))]
ek_tablo("totals", s4, "Annual totals from the public-use natality files compared with CDC WONDER.", c("Year", "All", "Medicaid", "Payment unknown", "All", "Medicaid", "Payment unknown"), c(10, 15, 15, 15, 15, 15, 15),
         ust_baslik = list(list(metin = "", span = 1), list(metin = "Births to US residents", span = 3), list(metin = "Singleton births", span = 3)),
         dipnot = "CDC WONDER, Centers for Disease Control and Prevention Wide-ranging Online Data for Epidemiologic Research. Medicaid and unknown payment follow the common payment recode. All 54 totals are identical in the two sources.")

s5 <- merge(agirlik18, hucre[t < 48, list(n = sum(n)), by = TABAKA18], by = TABAKA18)
setorder(s5, age3, par2, bmi3)
for (i in seq_len(nrow(s5))) {
  kok <- paste("P0.weights", K1_KAT$age$ad[s5$age3[i] + 1L], K1_KAT$order$ad[s5$par2[i] + 1L], K1_KAT$bmi$ad[s5$bmi3[i] + 1L], sep = ".")
  say(paste0(kok, ".births"), s5$n[i], 0L)
  say(paste0(kok, ".weight"), s5$a[i], 4L)
}
s5 <- s5[, list(kr$age$levels[age3 + 1L], kr$order$levels[par2 + 1L], kr$bmi$levels[bmi3 + 1L], say_n(n), sayi_yaz(a, 4L))]
ek_tablo("weights", s5, "Fixed weights of the 18 strata.", c("Age, years", "Live-birth order", "Prepregnancy BMI, kg/m²", "Births, 2016–2019", "Weight"), c(18, 20, 24, 20, 18),
         dipnot = paste0("BMI, body mass index. The weights are the combined distribution of participants and nonparticipants in 2016", YARIM_CIZGI, "2019 (", say_n(hucre[t < 48, sum(n)]), " births)."))

y6 <- merge(yillik18_ay_ortalamasi, dcast(d1_yillik[adim %in% c("crude", "regression_race_education")], yil ~ adim, value.var = "fark"), by = "yil")
y6 <- merge(y6, hucre[, list(ny = sum(n[wic == 1]), nn = sum(n[wic == 0])), by = yil], by = "yil")
for (i in seq_len(nrow(y6))) {
  say(paste0("P0.annual.births.participants.", y6$yil[i]), y6$ny[i], 0L)
  say(paste0("P0.annual.births.nonparticipants.", y6$yil[i]), y6$nn[i], 0L)
}
s6 <- y6[, list(as.character(yil), say_n(ny), say_n(nn), sayi_yaz(evet, 1L), sayi_yaz(hayir, 1L), sayi_yaz(crude, 1L), sayi_yaz(fark, 1L), sayi_yaz(regression_race_education, 1L))]
ek_tablo("annual", s6, "Annual recorded gestational hypertension per 1000 births and the gap between WIC participants and nonparticipants, Medicaid-financed singleton births.",
         c("Year", "Participants", "Nonparticipants", "Participants", "Nonparticipants", "Crude", "Standardized", "Race, ethnicity, and education added"), c(8, 13, 14, 12, 14, 9, 13, 17),
         ust_baslik = list(list(metin = "", span = 1), list(metin = "Births", span = 2), list(metin = "Standardized rate", span = 2), list(metin = "Gap", span = 3)),
         dipnot = paste0("BMI, body mass index; ", WIC_ACIK, "Births are annual totals with WIC receipt, gestational hypertension, age, live-birth order, and BMI known. ",
                         "Rates and gaps are means of the 12 monthly values. The gap is participants minus nonparticipants."))

terim_ad <- c(sabit = "Intercept", egim = "Slope in the preperiod, per month (β)", setNames(paste0("Month: ", month.name[2:12]), paste0("ay", 2:12)),
              pandemi = "Level from March 2020 (γ)", lambda = "Change of slope in the late period, per month (λ)", B = "Mean deviation from the prior trend, B (H1)")
katsayi_ad <- c(sabit = "intercept", egim = "slope", setNames(tolower(month.name[2:12]), paste0("ay", 2:12)), pandemi = "level_march2020", lambda = "slope_change_late", B = "deviation")
for (i in seq_len(nrow(esas_katsayi))) {
  kok <- paste0("P0.coefficients.", katsayi_ad[[esas_katsayi$terim[i]]])
  say(paste0(kok, ".estimate"), esas_katsayi$b[i], 3L)
  say(paste0(kok, ".SE"), esas_katsayi$se[i], 3L)
  say(paste0(kok, ".t"), esas_katsayi$b[i] / esas_katsayi$se[i])
  say_aralik(paste0(kok, ".ci95"), esas_katsayi$alt[i], esas_katsayi$ust[i], 3L)
  say(paste0(kok, ".p"), esas_katsayi$p[i], metin = p_yaz(esas_katsayi$p[i]))
}
ek7 <- esas_katsayi[, list(terim_ad[terim], sayi_yaz(b, 3L), sayi_yaz(se, 3L), sayi_yaz(b / se), aralik_yaz(alt, ust, 3L), p_yaz(p))]
s7not <- paste0("CI, confidence interval; SE, standard error. The outcome is the gap per 1000 births in ", P0$n, " months. The column B gives the coefficients. SEs are Newey", YARIM_CIZGI,
                "West with 6 lags on the calendar scale, and the t statistic has ", P0$sd, " degrees of freedom. January is the reference month. Time is centered at February 2020 and, in the late period, at October 2023, so that the last coefficient is the mean deviation over the late period. ",
                "The partial correlation between the late-period indicator and the gap, given the other terms, is ", sayi_yaz(P0$kismi_r), ".")
ek_tablo("coefficients", ek7, "All coefficients of the primary model.", c("Term", KATSAYI_BASLIK), c(44, 10, 9, 9, 19, 9), dipnot = s7not)

SINAMA_BASLIK <- c("Test", "Terms or lags", "Statistic", "p")
SINAMA_GENISLIK <- c(32, 33, 28, 7)
sinama_satir <- function(...) list(c(...), "veri", 1L)
sinama_bolum <- function(ad, h0 = NULL, n = length(SINAMA_BASLIK)) {
  blok_satir(paste0(ad, if (!is.null(h0)) paste0(" (null hypothes", if (length(h0) > 1L) "es" else "is", ": ", paste(h0, collapse = ", "), ")")), n)
}
sinama_tablo <- function(kod, l, baslik, dipnot, alt = SINAMA_BASLIK, genislik = SINAMA_GENISLIK) {
  ek_tablo(kod, satir_tablo(l), baslik, alt, genislik, boyut = 16L, tur = satir_tur(l), girinti = satir_girinti(l), dipnot = dipnot)
}
gecikme_yaz <- function(q, ek = "") paste0(q, if (q == 1L) " lag" else " lags", ek)
b_yaz <- function(m) paste0("B = ", sayi_yaz(m$B), " (SE ", sayi_yaz(m$SE), "), t(", m$sd, ") = ", sayi_yaz(m$B / m$SE))
f_yaz <- function(x) paste0("F = ", sayi_yaz(x))
tekrar_yaz <- say_n(TEKRAR)
ADF_KPSS_H0 <- c("unit root for ADF", "stationarity for KPSS")
DEGISIM_H0 <- "no change in level or slope"
adf_satir <- function(x, ek = "") sinama_satir("ADF", gecikme_yaz(x$q, ek), sayi_yaz(x$ist), p_yaz(x$p))
kpss_satir <- function(x) sinama_satir("KPSS", gecikme_yaz(x$q), sayi_yaz(x$ist, 3L), p_yaz(x$p))
ay_satir <- function(ad, x) sinama_satir(ad, "11 month terms, 92 months", f_yaz(x$ist), p_yaz(x$p))
pay_satir <- function(ad, x) sinama_satir(ad, "11 month terms, 92 months", paste0(sayi_yaz(x$pay, 0L), "%; ", sayi_yaz(x$genlik)), YOK)

red <- function(x) x$p < 0.05
karar_denetle <- function(kosul) if (!all(kosul)) stop("Modelleme kararı sınamanın sonucuyla uyuşmuyor: ", paste(names(kosul)[!kosul], collapse = ", "))
karar_denetle(c(ay_participants = red(TS_mevsim$participants), ay_nonparticipants = red(TS_mevsim$nonparticipants), ay_gap = !red(TS_mevsim$gap),
                ay_kalibi = !red(TS_kararli), sapma_ay_kalibi = red(TS_kararli_m), sapma_aysiz = red(TS_aysiz),
                adf_pre = red(TS_adf$pre), adf_pre_4 = !red(TS_adf$pre_4lags), kpss_pre = !red(TS_kpss$pre), adf_all = red(TS_adf$all), adf_all_4 = red(TS_adf$all_4lags), kpss_all = !red(TS_kpss$all),
                adf_nobreak = red(TS_adf$nobreak), kpss_nobreak = red(TS_kpss$nobreak), zivot_andrews = red(TS_za), on_donem = !red(TS_on),
                if (E_HAZIR) c(adf_within = red(TS_adf$within_state_pre), kpss_within = !red(TS_kpss$within_state_pre))))
ss <- list(
  sinama_bolum("Calendar-month terms, tested jointly", "all 11 terms are zero"),
  ay_satir(ETIKET$groups$participants, TS_mevsim$participants),
  ay_satir(ETIKET$groups$nonparticipants, TS_mevsim$nonparticipants),
  ay_satir(ETIKET$groups$gap_short, TS_mevsim$gap),
  sinama_bolum("Variation explained by the month terms; range of the month terms"),
  pay_satir(ETIKET$groups$participants, TS_mevsim$participants),
  pay_satir(ETIKET$groups$nonparticipants, TS_mevsim$nonparticipants),
  pay_satir(ETIKET$groups$gap_short, TS_mevsim$gap),
  sinama_bolum("Month pattern of the gap in the late period, tested jointly", "same pattern as in the other months"),
  sinama_satir(ETIKET$groups$gap_short, "11 month terms × late period", f_yaz(TS_kararli$ist), p_yaz(TS_kararli$p)),
  sinama_bolum("Deviation of the gap from the prior trend with other month terms", "no deviation"),
  sinama_satir("Separate month pattern in the late period", "11 month terms × late period", b_yaz(TS_kararli_m), p_yaz(TS_kararli_m$p)),
  sinama_satir("No month pattern", "No month terms", b_yaz(TS_aysiz), p_yaz(TS_aysiz$p)),
  sinama_bolum("Gap, preperiod (63 months), with the terms of the primary model", ADF_KPSS_H0),
  adf_satir(TS_adf$pre, " (BIC)"),
  adf_satir(TS_adf$pre_4lags),
  kpss_satir(TS_kpss$pre),
  sinama_bolum("Gap, 108 months, with the level and slope terms of the transition and late periods", ADF_KPSS_H0),
  adf_satir(TS_adf$all, " (BIC)"),
  adf_satir(TS_adf$all_4lags),
  kpss_satir(TS_kpss$all),
  sinama_bolum("Gap, 108 months, without these terms", ADF_KPSS_H0),
  adf_satir(TS_adf$nobreak, " (BIC)"),
  kpss_satir(TS_kpss$nobreak),
  sinama_bolum("Gap, 108 months, with one change placed by the data", "unit root and no change"),
  sinama_satir("Zivot–Andrews", paste0("Level and slope, ", ay_adi(min(aday_aylar(T_TAKVIM))), YARIM_CIZGI, ay_adi(max(aday_aylar(T_TAKVIM))), "; ", gecikme_yaz(TS_za$q, " (BIC)")), paste0(sayi_yaz(TS_za$ist), ", ", ay_adi(TS_za$ay)), p_yaz(TS_za$p)))
if (E_HAZIR) ss <- c(ss, list(
  sinama_bolum(paste0("Within-state monthly gap (", length(tam_ay), " states), preperiod"), ADF_KPSS_H0),
  adf_satir(TS_adf$within_state_pre, " (BIC)"),
  kpss_satir(TS_kpss$within_state_pre)))
ss <- c(ss, list(
  sinama_bolum("Stability of the prior trend, preperiod", DEGISIM_H0),
  sinama_satir("Largest F over all months searched", paste0("Level and slope, ", ay_adi(min(TS_on_aday)), YARIM_CIZGI, ay_adi(max(TS_on_aday))),
               paste0(f_yaz(TS_on$ist), ", ", ay_adi(TS_on$ay)), p_yaz(TS_on$p))))
kural_al <- function(k, d) TS_kural[kume == k & kayma == d]
sinama_tablo("series", ss, "Seasonality, stationarity, and stability of the monthly series.",
             paste0("ADF, augmented Dickey", YARIM_CIZGI, "Fuller; B, mean deviation from the prior trend; BIC, Bayesian information criterion; KPSS, Kwiatkowski", YARIM_CIZGI, "Phillips", YARIM_CIZGI, "Schmidt", YARIM_CIZGI, "Shin; SD, standard deviation; SE, standard error; ", YOK_ACIK, WIC_ACIK,
                    "Values are per 1000 births, and the gap is participants minus nonparticipants. ",
                    "The tests of the month terms and the two estimates (B) use Newey", YARIM_CIZGI, "West SEs with 6 lags. The p values of the joint tests are simulated because a joint test of 11 terms gives small p values too often in a series of this length. ",
                    "The variation explained is the share of the variation left after the other terms, and the range is the difference between the highest and the lowest month. ",
                    "ADF and KPSS are used together because their null hypotheses are opposite. A series with a unit root does not return to its trend after a shock, and a stationary series does. ",
                    "The tests are applied to what is left of the gap after the terms named in the block. Published critical values do not cover these terms, so the p values are simulated with them, from random walks (series with a unit root) for ADF and Zivot", YARIM_CIZGI, "Andrews and from independent errors for KPSS. ",
                    "Over 108 months the level and slope terms are included because an omitted change can be mistaken for a unit root, and the Zivot", YARIM_CIZGI, "Andrews test lets the data place one such change, in the month shown. ",
                    "The tests do not exclude a slow drift. In simulated series with the residual SD of the primary model and a random walk whose SD after ", TS_KURAL_SURE, " months is ", sayi_yaz(kural_al("pre", "full")$ss), ", the size of the primary estimate, the two tests still gave the pattern of a stationary series (p < 0.05 for ADF and p ≥ 0.05 for KPSS) in ",
                    sayi_yaz(kural_al("pre", "full")$duzey, 0L), "% of the series of 63 months and ", sayi_yaz(kural_al("all", "full")$duzey, 0L), "% of those of 108 months. ",
                    "The search of the preperiod does not take the month as given, so its p value comes from a block bootstrap with 6-month blocks. March 2020 is not searched because the model already has a level from that month. ",
                    "Simulations and bootstraps have ", tekrar_yaz, " repetitions."))

s8 <- rbindlist(lapply(names(d1_adim), function(ad) {
  x <- d1_adim[[ad]]
  as.data.table(as.list(c(ETIKET$steps[[ad]], sayi_yaz(x$evet$B), sayi_yaz(x$hayir$B), katsayi(x$m))))
}))
stopifnot(vapply(d1_adim, function(x) x$m$sd == P0$sd, TRUE))
ek_tablo("steps", s8, "Deviation of the gap in recorded gestational hypertension from the prior trend at each step of the standardization.", c("Standardized for", "B", "B", KATSAYI_BASLIK),
         c(34, 12.5, 12.5, 6.5, 6, 7, 14, 7.5), boyut = 16L,
         ust_baslik = list(list(metin = "", span = 1), list(metin = "WIC participants", span = 1), list(metin = "Nonparticipants", span = 1), list(metin = "Gap", span = 5)),
         dipnot = paste0("BMI, body mass index; CI, confidence interval; SE, standard error; ", WIC_ACIK, "B is the mean deviation from the prior trend per 1000 births. SEs are Newey", YARIM_CIZGI, "West with 6 lags, and the t statistic has ", P0$sd, " degrees of freedom. ",
                         "All rows use the same births and the same model form. In the regression rows, a logistic model for each month and group is averaged over the 2016",
                         YARIM_CIZGI, "2019 distribution. Unknown values form a separate group for education (", yuzde(bilinmeyen_pay$egitim), "% of births) and are grouped with other for race and ethnicity (", yuzde(bilinmeyen_pay$koken), "%). ",
                         "The CIs of the two groups are in the aggregated results deposited with the analysis code, under the keys that start with D1 and end in participants.ci95 or nonparticipants.ci95."))

if (E_HAZIR) {
  cd_satir <- function(ad, x, zaman) sinama_satir(ad, paste0(x$N, " states, ", x$T, " ", zaman), paste0("CD = ", sayi_yaz(x$ist)), p_yaz(x$p))
  aralik_satir <- function(ad, m) sinama_satir(ad, paste0(PN_cd$annual.raw$N, " states, ", PN_cd$annual.raw$T, " years"), b_yaz(m), p_yaz(m$p))
  BAGIMSIZ_H0 <- "states are independent"
  karar_denetle(c(cd_participants = red(PN_cd$annual.participants), cd_nonparticipants = red(PN_cd$annual.nonparticipants), cd_fark = red(PN_cd$annual.raw), cd_artik = !red(PN_cd$annual.resid),
                  yil_tek = red(PN_yil_tek), iki_yon = red(PN_iki_yon), cd_aylik = red(PN_cd$monthly.raw), cd_aylik_artik = !red(PN_cd$monthly.resid), vapply(PN_cips, red, TRUE)))
  sp0 <- c(list(
    sinama_bolum("Dependence between states, annual panel", BAGIMSIZ_H0),
    cd_satir("Rate among WIC participants", PN_cd$annual.participants, "years"),
    cd_satir("Rate among nonparticipants", PN_cd$annual.nonparticipants, "years"),
    cd_satir("Within-state gap", PN_cd$annual.raw, "years"),
    cd_satir("Residuals of the within-state model", PN_cd$annual.resid, "years"),
    sinama_bolum("Change in the within-state gap, annual panel", "no change"),
    aralik_satir("Each year as one observation", PN_yil_tek),
    aralik_satir("Clustering by state and year", PN_iki_yon),
    sinama_bolum("Dependence between states, monthly gaps", BAGIMSIZ_H0),
    cd_satir("Within-state gap", PN_cd$monthly.raw, "months"),
    cd_satir("Residuals of the primary model in each state", PN_cd$monthly.resid, "months"),
    sinama_bolum("Unit root in the monthly within-state gaps, preperiod", "unit root in every state")),
    unname(lapply(PN_cips, function(x) sinama_satir("CIPS", gecikme_yaz(x$q), sayi_yaz(x$ist), cips_p(x$p)))))
  sinama_tablo("paneltests", sp0, "Dependence between states and panel unit root test.",
               paste0("CD, cross-sectional dependence test; CI, confidence interval; CIPS, cross-sectionally augmented panel unit root test; SE, standard error; ", WIC_ACIK, "B is the change per 1000 births from 2016", YARIM_CIZGI, "2020 to 2023", YARIM_CIZGI, "2024. Its 95% CI is ",
                      aralik_yaz(PN_yil_tek$alt, PN_yil_tek$ust), " with each year as one observation and ", aralik_yaz(PN_iki_yon$alt, PN_iki_yon$ust), " with clustering by state and year. ",
                      "The CD test is used because clustering by state does not cover a shock that reaches all states in the same year. ",
                      "No unit root test is given for the annual panel because nine years are too few for the CIPS test and clustering by state allows any correlation over time within a state. Driscoll", YARIM_CIZGI, "Kraay SEs are not used because they also need a longer panel. ",
                      "The CIPS test allows for a common factor, that is, a shock shared by all states. A unit root means no return to the trend after a shock. The test includes the terms of the primary model for the preperiod, and its p values come from ",
                      say_n(CIPS_TEKRAR), " simulations with the same terms and a common factor. ", trimws(EYALET_ACIK)))
  PANEL_BASLIK <- c("Panel", "States", "Births, %", "National crude estimate", KATSAYI_BASLIK, "p, wild cluster bootstrap", "Part from the distribution across states")
  panel_satir <- function(ad, m, yuzde, bolum, vahsi) {
    stopifnot(m$sd == m$G - 1L)
    list(c(ETIKET$panels[[ad]], say_n(m$G), sayi_yaz(yuzde, 1L), sayi_yaz(bolum[["ulusal"]]), katsayi(m), p_yaz(vahsi), sayi_yaz(bolum[["bilesim"]])), "veri", 1L)
  }
  panel_bolum <- function(ad) blok_satir(ETIKET$panel_blocks[[ad]], length(PANEL_BASLIK))
  E1_yuzde <- 100 * bilinen_dogum(tam_eyalet) / BILINEN_TOPLAM
  sp <- list(panel_bolum("change"), panel_satir("all", E1, E1_yuzde, E1_ay$degisim, E1_vahsi), panel_satir("bmi_fixed", E1_bki, E1_bki_yuzde, E1_bki_ay$degisim, E1_bki_vahsi))
  if (E_VAR[["W4_eyalet_yil_odeme"]]) for (h in names(E1_alan)) if (!is.null(E1_alan[[h]])) {
    sp <- c(sp, list(panel_satir(c(hep = "payment_all_years", degil = "payment_not_all_years")[[h]], E1_alan[[h]], 100 * E1_alan[[h]]$dogum / BILINEN_TOPLAM, E1_alan[[h]]$ay$degisim, E1_alan[[h]]$vahsi)))
  }
  if (V1_VAR) sp <- c(sp, list(panel_satir("states_2025", V1_yillik_gec, V1_yuzde, V1_yillik_ay$degisim, V1_yillik_vahsi)))
  if (E_VAR[["W3_eyalet_yil_kronik"]]) sp <- c(sp, list(panel_satir("chronic", E1_kronik, E1_kronik_yuzde, E1_kronik_ay$degisim, E1_kronik_vahsi)))
  sp <- c(sp, list(panel_bolum("trend"), panel_satir("all", E1_egilim, E1_yuzde, E1_ay$egilimden, E1_egilim_vahsi)))
  if (E_VAR[["W3_eyalet_yil_kronik"]]) sp <- c(sp, list(panel_satir("chronic", E1_kronik_egilim, E1_kronik_yuzde, E1_kronik_ay$egilimden, E1_kronik_egilim_vahsi)))
  ek_tablo("panels", satir_tablo(sp), "Change in the gap in recorded gestational hypertension between 2016–2020 and 2023–2024 and its deviation from the 2016–2020 trend, nationally and within states, with chronic hypertension as a second outcome.",
           PANEL_BASLIK, c(23, 6.5, 7, 9, 6.5, 5.5, 6.5, 14, 7.5, 9.5, 11.5), boyut = 16L,
           ust_baslik = list(list(metin = "", span = 4), list(metin = "Within-state estimate", span = 6), list(metin = "", span = 1)),
           tur = satir_tur(sp), girinti = satir_girinti(sp),
           dipnot = paste0("BMI, body mass index; CI, confidence interval; SE, standard error; ", WIC_ACIK, "Values are per 1000 Medicaid-financed singleton births. The gap is participants minus nonparticipants, and all rates are crude. ", EYALET_ACIK,
                           "Births are those in the included states as a percentage of all births with the same information known, 2016–2024. ",
                           "The within-state estimate (B) uses fixed state weights, and the rest of the national estimate comes from the distribution of participants and nonparticipants across states. ",
                           "With the BMI distribution fixed, the national estimate has it fixed as well. The detailed payment item counts as reported in a year if it was missing for fewer than half of the singleton births. ",
                           "In the first block SEs are clustered by state. ",
                           "In the second block the linear trend of the annual gap is extended separately in each state, and nationally for the national estimate. The estimate is the weighted mean of the state values, and its SE comes from their variation between states. The t statistic has degrees of freedom equal to the number of states minus 1. States with a suppressed count in any year are not included."))
  s9 <- eyalet_degisim[order(degisim), list(eyalet, say_n(dogum), sayi_yaz(once, 1L), sayi_yaz(sonra, 1L), sayi_yaz(degisim, 1L), sayi_yaz(disarida))]
  ek_tablo("states", s9, "Within-state gap in recorded gestational hypertension by state, and the change between periods when each state is left out.", c("State", "Births", "2016–2020", "2023–2024", "Change", "Estimate without this state"), c(26, 16, 14, 14, 12, 18), boyut = 16L,
           ust_baslik = list(list(metin = "", span = 2), list(metin = "Mean annual gap per 1000 births", span = 3), list(metin = "", span = 1)),
           dipnot = paste0(WIC_ACIK, "Values are crude rates per 1000 Medicaid-financed singleton births with known WIC receipt and gestational hypertension. The gap is participants minus nonparticipants. Births are totals for 2016–2024. ",
                           "The last column is the weighted mean change in the other states, which is ", sayi_yaz(E1$B), " with all states and ranges from ", aralik_yaz(min(eyalet_degisim$disarida), max(eyalet_degisim$disarida)), ". ",
                           "The gap moved in the negative direction in ", eyalet_degisim[, sum(degisim < 0)], " states with ", sayi_yaz(eyalet_degisim[, 100 * sum(dogum[degisim < 0]) / sum(dogum)], 1L), "% of births. ",
                           if (E1$G == 51L) "The 50 states and the District of Columbia are shown." else "States with a suppressed count in any year are not shown."))
}

duy_grup <- function(k) {
  ozel <- unlist(ETIKET$sensitivity_group_of)
  fifelse(k %in% names(ozel), unname(ozel[k]), substr(k, 1L, 2L))
}
if (length(setdiff(duyarlilik$kod, names(ETIKET$sensitivity))) > 0L) stop("Etiketi olmayan duyarlılık satırı var.")
DUYARLILIK_BASLIK <- c("Model", "Months in the preperiod", "Of these, from March 2020", "Months in the model", KATSAYI_BASLIK)
DUYARLILIK_DEGISEN <- list("TS.inference.simcrit" = c("95% CI", "p"), "TS.inference.block" = c("95% CI", "p"), "R3.uncorrected" = c("SE", "t", "95% CI", "p"))
s10l <- list()
for (g in names(ETIKET$sensitivity_groups)) {
  x <- duyarlilik[duy_grup(kod) == g]
  x <- x[match(intersect(names(ETIKET$sensitivity), x$kod), kod)]
  if (g != "R0") s10l[[length(s10l) + 1L]] <- blok_satir(ETIKET$sensitivity_groups[[g]], length(DUYARLILIK_BASLIK))
  for (i in seq_len(nrow(x))) {
    satir <- c(ETIKET$sensitivity[[x$kod[i]]], say_n(x$on_ay[i]), say_n(x$pandemi_ay[i]), say_n(x$ay[i]), katsayi(as.list(x[i])))
    degisen <- DUYARLILIK_DEGISEN[[x$kod[i]]]
    if (!is.null(degisen)) {
      stopifnot(abs(x$B[i] - P0$B) < 1e-10, "SE" %in% degisen || abs(x$SE[i] - P0$SE) < 1e-10)
      satir[!(DUYARLILIK_BASLIK %in% c("Model", degisen))] <- YOK
    }
    s10l[[length(s10l) + 1L]] <- list(satir, "veri", if (g == "R0") 0L else 1L)
  }
}
sd_diger <- duyarlilik[!(kod %in% c("R0.primary", names(DUYARLILIK_DEGISEN))), range(sd)]
ek_tablo("sensitivity", satir_tablo(s10l), "Sensitivity of the deviation of the gap in recorded gestational hypertension from the prior trend.",
         DUYARLILIK_BASLIK, c(30, 9, 10, 8.5, 7.5, 6.5, 7, 14, 7.5), boyut = 16L,
         tur = satir_tur(s10l), girinti = satir_girinti(s10l),
         dipnot = paste0("CI, confidence interval; SE, standard error; ", YOK, ", the same as in the primary model. B is the mean deviation of the gap from the prior trend over the late period. SEs are Newey", YARIM_CIZGI, "West with 6 lags unless the row says otherwise. The t statistic has degrees of freedom equal to the months in the model minus its terms, ",
                         P0$sd, " in the primary model and ", sd_diger[1L], YARIM_CIZGI, sd_diger[2L], " in the other models. ",
                         "Without the slope term, the level from March 2020 makes March 2020", YARIM_CIZGI, "March 2021 the comparison period, so the four rows with no slope term do not depend on the first year of the data. Without the slope and that level, the comparison is with the mean of the preperiod. ",
                         "The last three rows keep the primary estimate and change only the values shown. The first takes the critical value from ", say_n(TEKRAR_KRITIK),
                         " simulations of the t statistic for the design of the model, because Newey", YARIM_CIZGI, "West intervals can be too narrow in a series of this length, and the second uses a circular block bootstrap of the t statistic with 6-month blocks and ", tekrar_yaz, " repetitions. In the placebo rows the preperiod ends before the placebo start. The detailed payment item was reported for ", say_n(yok[t %in% model_ay, sum(n_ay)]), " births in the months of the model and not reported for ",
                         say_n(yok[t %in% model_ay, sum(n_yok)]), ", and both rows use the weights of the primary model. Values are deviations of the gap per 1000 births, except on the ratio scale, where ", sayi_yaz(R2$B, 1L), " corresponds to a ratio of the two rates ",
                         sayi_yaz(abs(100 * (exp(R2$B / 1000) - 1)), 1L), "% below its prior trend (95% CI, ", sayi_yaz(abs(100 * (exp(R2$ust / 1000) - 1)), 1L), YARIM_CIZGI, sayi_yaz(abs(100 * (exp(R2$alt / 1000) - 1)), 1L), "%)."))

tarih_satir <- function(x) list(
  sinama_satir("Largest F over all months searched", paste0("Level and slope, ", ay_adi(min(BR_ADAY)), YARIM_CIZGI, ay_adi(max(BR_ADAY))), f_yaz(x$ist), p_yaz(x$p)),
  sinama_satir("Best-fitting month (95% interval)", YOK, paste0(ay_adi(x$ay), " (", ay_adi(x$alt), YARIM_CIZGI, ay_adi(x$ust), ")"), YOK),
  sinama_satir("Change in level; change in slope per month", "At the best-fitting month", paste0(sayi_yaz(x$duzey), "; ", sayi_yaz(x$egim, 3L)), YOK),
  sinama_satir("Next best month", YOK, paste0(ay_adi(x$ikinci), ", ", f_yaz(x$ikinci_F)), YOK))
karar_denetle(c(belli_tarih = red(BR_belli), tek_degisim = red(BR_tek), salgin_degisim = red(BR_salgin), tek_aralik = BR_tek$alt <= min(GECIS) && BR_tek$ust >= min(GECIS),
                salgin_aralik = BR_salgin$alt < PANDEMI && BR_salgin$ust >= min(GECIS)))
stopifnot(BR_sayi$sayi[which.min(BR_sayi$bic)] == BR_secilen)
sb <- c(list(
  sinama_bolum("Change dated by the policy, primary model, 92 months", "no change in level or slope in the late period"),
  sinama_satir("Change in level and slope", "6 lags", paste0("F(2, ", P0$sd, ") = ", sayi_yaz(BR_belli$ist)), p_yaz(BR_belli$p)),
  sinama_satir("Same, no correction for autocorrelation (Chow)", YOK, paste0("F(2, ", P0$sd, ") = ", sayi_yaz(BR_belli$duz_F)), p_yaz(BR_belli$duz_p)),
  sinama_bolum("One change at a month chosen by the data, 108 months", DEGISIM_H0)), tarih_satir(BR_tek),
  list(sinama_bolum("Same, with the level from March 2020 in the model", DEGISIM_H0)), tarih_satir(BR_salgin),
  list(sinama_bolum("Number of changes in level and slope, 108 months, compared by BIC")),
  lapply(seq_len(nrow(BR_sayi)), function(i) {
    x <- BR_sayi[i]
    aylar <- x$aylar[[1L]]
    sinama_satir(paste0(c("No change", "One change", "Two changes", "Three changes")[x$sayi + 1L], if (x$sayi == BR_secilen) " (lowest BIC)"),
                 if (length(aylar) == 0L) YOK else paste(vapply(aylar, ay_adi, ""), collapse = ", "), paste0("BIC = ", sayi_yaz(x$bic, 3L)), YOK)
  }))
sinama_tablo("breaks", sb, "Month of the change when it is not taken from the policy.",
             paste0("BIC, Bayesian information criterion; ", YOK, ", not applicable. The series is the gap per 1000 births, participants minus nonparticipants. ",
                    "The month of the policy change is known, so the first test takes it as given, with Newey", YARIM_CIZGI, "West standard errors and a p value simulated for the design of the model. The Chow test ignores autocorrelation and is shown for comparison. ",
                    "The next blocks ask where the series alone would place the change. A search is used because the month is then unknown, with an intercept, a trend, and calendar months in the model. March 2020 is not searched where the model already has a level from that month. ",
                    "The p values (", tekrar_yaz, " repetitions) and the intervals for the month (", say_n(BR_TARIH_TEKRAR), " repetitions) come from a circular block bootstrap with 6-month blocks. The interval runs from the 2.5th to the 97.5th percentile of the best-fitting months in the resampled series, and its ends can move by one month from one set of repetitions to another. ",
                    "In the last block all combinations of months were compared, with at least ", BR_PARCA, " months between changes. A lower BIC means a better fit for the number of terms."))

ONCELIK_BASLIK <- c("Test", "Terms or lags", "Months", "Statistic", "p", "p, chi-square", paste0("p, Ljung", YARIM_CIZGI, "Box"))
yon_denklem <- c(share_to_gap = "gap", gap_to_share = "share")
yon_ad <- c(share_to_gap = "Participation precedes the gap", gap_to_share = "The gap precedes participation")
yon_h0 <- c(share_to_gap = "participation lags are zero in the gap equation", gap_to_share = "gap lags are zero in the participation equation")
gc_satir <- function(...) list(c(...), "veri", 1L)
gc_bolum <- function(ad, h0) sinama_bolum(ad, h0, length(ONCELIK_BASLIK))
yon_satir <- function(x, yon, terim, ad = paste0("Toda", YARIM_CIZGI, "Yamamoto")) {
  gc_satir(ad, terim, say_n(x$n), sayi_yaz(x[[yon]]$ist), p_yaz(x[[yon]]$p), p_yaz(x[[yon]]$p_asimptotik), p_yaz(x$lb[[yon_denklem[[yon]]]]$p))
}
gc_kok <- function(ad, x, basamak, ay) gc_satir(ad, gecikme_yaz(x$q, if (ad == "ADF") " (BIC)" else ""), say_n(ay), sayi_yaz(x$ist, basamak), p_yaz(x$p), YOK, YOK)
gc_isaret <- function(p) {
  i <- c(if (p == GC_bic) "BIC", if (p == GC_aic) "AIC", if (p == GC_p) "used")
  if (length(i) == 0L) "" else paste0(" (", paste(i, collapse = ", "), ")")
}
gc_derece_ad <- c(all = "Participation, with the level and slope terms of the transition and late periods", nobreak = "Participation, without these terms", difference = "Monthly change in participation")
sg <- list()
for (k in names(gc_derece_ad)) {
  ay <- AY_SAYISI - (k == "difference")
  sg <- c(sg, list(gc_bolum(gc_derece_ad[[k]], ADF_KPSS_H0), gc_kok("ADF", GC_derece$adf[[k]], 2L, ay), gc_kok("KPSS", GC_derece$kpss[[k]], 3L, ay)))
}
for (y in names(GC_YON)) sg <- c(sg, list(gc_bolum(yon_ad[[y]], yon_h0[[y]])), lapply(GC_sonuc, function(x) yon_satir(x, y, gecikme_yaz(x$p, gc_isaret(x$p)))))
sg <- c(sg, list(gc_bolum("Fourier term in place of the level and slope terms", "the same as in the two blocks above")),
        lapply(names(GC_YON), function(y) yon_satir(GC_fourier, y, gecikme_yaz(GC_p, paste0(", frequency ", GC_k)), yon_ad[[y]])))
sinama_tablo("precedence", unname(sg), "Tests of precedence between participation and the gap.",
             paste0("ADF, augmented Dickey", YARIM_CIZGI, "Fuller; AIC, Akaike information criterion; BIC, Bayesian information criterion; KPSS, Kwiatkowski", YARIM_CIZGI, "Phillips", YARIM_CIZGI, "Schmidt", YARIM_CIZGI, "Shin; ", YOK_ACIK, WIC_ACIK,
                    "Exploratory analysis. Participation is the percentage with WIC among Medicaid-financed singleton births with known WIC receipt, by month. ",
                    "The Toda", YARIM_CIZGI, "Yamamoto test is valid whether or not participation is stationary, that is, returns to its trend after a shock. It adds one lag to the lags tested and gives a Wald statistic, and it is used in the last three blocks. ",
                    "The model includes the terms of the primary model and the level and slope of the transition period, so that the dated changes are not read as precedence. ",
                    "The first p value is from a bootstrap of the residuals under the null hypothesis (", tekrar_yaz, " repetitions; simulated for ADF and KPSS) and the second from the chi-square distribution. ",
                    "The last p value is the Ljung", YARIM_CIZGI, "Box test with ", GC_LB, " lags for autocorrelation in the residuals of the equation tested. The lag used is the smallest that is not below the choice of BIC and leaves no autocorrelation at the 0.05 level in either equation. ",
                    "In the last block one sine and one cosine wave replace the dated level and slope terms, to show whether the result depends on these dates. The frequency is the number of cycles over the 108 months, the best fitting of 1", YARIM_CIZGI, "3. ",
                    "The test cannot see a change in the composition of the two groups that occurs in the same month as the change in the gap."),
             alt = ONCELIK_BASLIK, genislik = c(26, 23, 9, 10, 8, 12, 12))

k11 <- list()
for (i in seq_len(nrow(K1_yil))) k11[[length(k11) + 1L]] <- list(c(as.character(K1_yil$yil[i]), say_n(K1_yil$n_all[i]), say_n(K1_yil$n_non[i]), sayi_yaz(K1_yil$pay[i], 1L), YOK), 1L, "veri")
k11 <- c(list(list(c("Year", rep("", 4L)), 0L, "bolum")), k11)
for (v in names(K1_KAT)) {
  k11[[length(k11) + 1L]] <- list(c(paste0(kr[[v]]$title, ", 2024"), rep("", 4L)), 0L, "bolum")
  x <- k1[variable == v][order(category)]
  for (i in seq_len(nrow(x))) k11[[length(k11) + 1L]] <- list(c(kr[[v]]$levels[x$category[i] + 1L], say_n(x$all[i]), say_n(x$non[i]), sayi_yaz(x$pay_non[i], 1L), if (x$bilinen[i]) sayi_yaz(x$sutun_pay[i], 1L) else YOK), 1L, "veri")
}
if (E_HAZIR) {
  sec <- ke[c(1L, ceiling(.N / 2), .N)]
  k11[[length(k11) + 1L]] <- list(c("State, 2024", rep("", 4L)), 0L, "bolum")
  for (i in 1:3) {
    k11[[length(k11) + 1L]] <- list(c(paste0(c("Lowest: ", "Median: ", "Highest: ")[i], sec$eyalet[i]), say_n(sec$hepsi[i]), say_n(sec$non[i]), sayi_yaz(sec$pay[i], 1L), YOK), 1L, "veri")
    say(paste0("K1.state.2024.", c("lowest", "median", "highest")[i], ".births"), sec$hepsi[i], 0L)
    say(paste0("K1.state.2024.", c("lowest", "median", "highest")[i], ".births_nonwic"), sec$non[i], 0L)
    say(paste0("K1.state_share_nonwic.2024.", c("lowest", "median", "highest")[i]), sec$pay[i], metin = paste0(sec$eyalet[i], ", ", sayi_yaz(sec$pay[i], 1L)))
  }
}
ek_tablo("nonparticipants", rbindlist(lapply(k11, function(s) as.data.table(as.list(s[[1]])))), "Nonparticipants among Medicaid-financed singleton births with known WIC receipt.",
         c("", "Births", "Nonparticipants, n", "Nonparticipants, %", "Distribution, %"), c(38, 13, 17, 17, 15), boyut = 16L,
         tur = vapply(k11, function(s) s[[3]], ""), girinti = vapply(k11, function(s) s[[2]], 0L),
         dipnot = paste0("BMI, body mass index; GED, General Educational Development; ", YOK_ACIK, WIC_ACIK, "The distribution is that of nonparticipants with known information within each characteristic. ",
                         "WIC receipt was unknown for a further ", say_n(min(K1_yil$n_unknown)), YARIM_CIZGI, say_n(max(K1_yil$n_unknown)), " births a year (", say_n(K1_yil[yil == 2024, n_unknown]), " in 2024), which are not counted here.",
                         if (E_HAZIR) paste0(" State rows are births with known WIC receipt and known gestational hypertension in ", if (nrow(ke) == 51L) "the 50 states and the District of Columbia" else paste("the", nrow(ke), "states without a suppressed count"),
                                             ". The percentage of nonparticipants was above 50% in ", ke[, sum(pay > 50)], " states, and the ", K1_yari_eyalet, " states with the most nonparticipants had half of them all.")))

for (i in seq_len(nrow(tani_acf))) say(sprintf("P0.residual_autocorrelation.lag%02d", tani_acf$gecikme[i]), tani_acf$acf[i])
s12 <- tani_acf[gecikme <= 24, list(as.character(gecikme), as.character(cift), sayi_yaz(acf, 2L))]
bg_satir <- rbindlist(lapply(TS_bg, function(x) list(paste("Up to", x$q), paste0("LM = ", sayi_yaz(x$ist)), paste0("p = ", p_yaz(x$p)))))
s12 <- rbind(s12, list("Breusch–Godfrey test of no autocorrelation", "", ""), bg_satir, use.names = FALSE)
ek_tablo("diagnostics", s12, "Residual autocorrelation of the primary model.", c("Lag, months", "Pairs of months", "Autocorrelation"), c(34, 33, 33),
         tur = c(rep("veri", nrow(s12) - nrow(bg_satir) - 1L), "bolum", rep("veri", nrow(bg_satir))), girinti = c(rep(0L, nrow(s12) - nrow(bg_satir)), rep(1L, nrow(bg_satir))),
         dipnot = paste0("Lags follow the calendar, so that pairs across the transition period are counted at their true distance. The design matrix has full rank (", P0$rank, "). The approximate 95% limits are ±", sayi_yaz(1.96 / sqrt(P0$n)), ". LM is the Lagrange multiplier statistic, and lags that reach across the transition period are set to zero in this test. ",
                         "Because some autocorrelation remains, ", ek$sensitivity, " gives the interval of the primary estimate under three other treatments of it."))

surum <- function(p) as.character(utils::packageVersion(p))
py <- jsonlite::fromJSON(file.path(YOL$turetilmis, "hucre_uret_ozet.json"))
s13 <- data.table(a = c("R", "data.table (R)", "fixest (R)", "sandwich (R)", "Python", "NumPy (Python)", "pandas (Python)", "Matplotlib (Python)", "inflate64 (Python)"),
                  s = c(paste(R.version$major, R.version$minor, sep = "."), surum("data.table"), surum("fixest"), surum("sandwich"), py$python, py$numpy, py$pandas, py$matplotlib, py$inflate64),
                  i = c("All models and tables", "Cell counts and rates", "Within-state panel", "Check of the covariance matrix", "Reading of the natality files and figures", "Cell counts", "Cell counts", "Figures",
                        "Decompression of the natality files"))
if (!E_HAZIR) s13 <- s13[a != "fixest (R)"]
ek_tablo("software", s13, "Software used in the analysis.", c("Software", "Version", "Use"), c(30, 20, 50), hiza = c("left", "center", "left"))
log_yaz("Tablolar yazıldı: 3 ana, ", ek_no, " ek")
