ADIMLAR <- c("00_ortak.R", "01_model.R", "05_kapi.R", "06_hucre.R", "10_P.R", "20_D1.R", "30_E.R", "40_M1_S.R", "50_V1.R", "55_V1_ayni_eyaletler.R", "60_R.R", "65_K1.R", "66_TS.R", "67_PN.R", "68_BR.R", "69_GC.R")
for (adim in ADIMLAR) source(file.path("Codes", "R", adim), encoding = "UTF-8")
stopifnot(all(vapply(c("urca", "strucchange", "vars", "plm"), requireNamespace, TRUE, quietly = TRUE)))

satirlar <- list()
yaz <- function(sinama, paket, kendi, paketin, kurulus) satirlar[[length(satirlar) + 1L]] <<- data.table(sinama = sinama, paket = paket, kendi = kendi, paketin = paketin, fark = kendi - paketin, kurulus = kurulus)

e_on <- arindir(terim_kumesi("pre"), TS_fark_on)
e_tum <- arindir(terim_kumesi("all"), seri18$fark)
e_yalin <- arindir(terim_kumesi("nobreak"), seri18$fark)
adf_paket <- function(e, q) urca::ur.df(e, type = "none", lags = q)@teststat[1L]
kpss_paket <- function(e) urca::ur.kpss(e, type = "mu", use.lag = KPSS_GECIKME)@teststat
yaz("ADF, ön dönem, 4 gecikme", "urca::ur.df", TS_adf$pre_4lags$ist, adf_paket(e_on, 4L), "aynı")
yaz("ADF, 108 ay, 4 gecikme", "urca::ur.df", TS_adf$all_4lags$ist, adf_paket(e_tum, 4L), "aynı")
yaz("ADF, ön dönem, BIC gecikmesi", "urca::ur.df", TS_adf$pre$ist, adf_paket(e_on, TS_adf$pre$q), "paket ortak etkin örneklem kullanmaz")
yaz("ADF, 108 ay, BIC gecikmesi", "urca::ur.df", TS_adf$all$ist, adf_paket(e_tum, TS_adf$all$q), "paket ortak etkin örneklem kullanmaz")
yaz("KPSS, ön dönem", "urca::ur.kpss", TS_kpss$pre$ist, kpss_paket(e_on), "aynı")
yaz("KPSS, 108 ay", "urca::ur.kpss", TS_kpss$all$ist, kpss_paket(e_tum), "aynı")
yaz("KPSS, 108 ay, değişim terimi yok", "urca::ur.kpss", TS_kpss$nobreak$ist, kpss_paket(e_yalin), "aynı")
za <- urca::ur.za(e_yalin, model = "both", lag = TS_za$q)
yaz("Zivot–Andrews, istatistik", "urca::ur.za", TS_za$ist, za@teststat, "paket terimleri önceden çıkarılmış seride çalışır ve tek adımda tahmin eder")
yaz("Zivot–Andrews, değişim ayı (t)", "urca::ur.za", TS_za$ay, za@bpoint, "paket tek adımda tahmin eder ve değişimi bir ay önce bulur")

aysiz <- data.frame(y = seri18$fark - drop(ay_terimleri(T_TAKVIM) %*% qr.coef(qr(terim_kumesi("nobreak")), seri18$fark)[3:13]), t = T_TAKVIM)
fs <- strucchange::Fstats(y ~ t, data = aysiz, from = BR_PARCA, to = AY_SAYISI - BR_PARCA)
yaz("Tek değişim, en yüksek F", "strucchange::Fstats", BR_tek$ist, max(fs$Fstats) / 2, "paket ay etkileri sabit tutulmuş seride çalışır")
yaz("Tek değişim, ay (t)", "strucchange::Fstats", BR_tek$ay, fs$breakpoint, "aynı ay")
bp <- summary(strucchange::breakpoints(y ~ t, data = aysiz, h = BR_PARCA, breaks = 3L))$RSS["BIC", ]
yaz("BIC'in seçtiği değişim sayısı", "strucchange::breakpoints", BR_secilen, as.numeric(names(which.min(bp))), "paket ay etkileri sabit tutulmuş seride çalışır")

D <- GC_D[, -1L]
colnames(D) <- paste0("d", seq_len(ncol(D)))
sec <- vars::VARselect(GC_Z, lag.max = GC_EN_COK, type = "const", exogen = D)$selection
yaz("Gecikme, BIC", "vars::VARselect", GC_bic, unname(sec[["SC(n)"]]), "aynı")
yaz("Gecikme, AIC", "vars::VARselect", GC_aic, unname(sec[["AIC(n)"]]), "aynı")
for (p in GC_GECIKMELER) {
  v <- vars::VAR(GC_Z, p = p + GC_EK, type = "const", exogen = D)
  for (y in names(GC_YON)) {
    f <- v$varresult[[c("gap", "share")[GC_YON[[y]][["sonuc"]]]]]
    ad <- paste0(c("gap", "share")[GC_YON[[y]][["once"]]], ".l", seq_len(p))
    b <- coef(f)[ad]
    yaz(paste0("Toda–Yamamoto, p = ", p, ", ", y), "vars::VAR", GC_sonuc[[paste0("p", p)]][[y]]$ist, sum(b * solve(vcov(f)[ad, ad, drop = FALSE], b)), "aynı")
  }
}

if (E_HAZIR) {
  yillik <- plm::pdata.frame(as.data.frame(PN_panel[, list(eyalet, yil, D, artik)]), index = c("eyalet", "yil"))
  yaz("CD, yıllık ham fark", "plm::pcdtest", PN_cd$annual.raw$ist, unname(plm::pcdtest(yillik$D, test = "cd")$statistic), "aynı")
  yaz("CD, yıllık artık", "plm::pcdtest", PN_cd$annual.resid$ist, unname(plm::pcdtest(yillik$artik, test = "cd")$statistic), "aynı")
  aylik <- plm::pdata.frame(as.data.frame(PN_aylik), index = c("eyalet", "t"))
  yaz("CD, aylık ham fark", "plm::pcdtest", PN_cd$monthly.raw$ist, unname(plm::pcdtest(aylik$fark, test = "cd")$statistic), "aynı")
  G <- arindir(terim_kumesi("pre"), PN_G[ON + 1L, ])
  uzun <- plm::pdata.frame(data.frame(eyalet = rep(colnames(PN_G), each = length(ON)), t = rep(ON, ncol(PN_G)), g = as.vector(G)), index = c("eyalet", "t"))
  for (q in c(1L, 3L)) {
    k <- suppressWarnings(plm::cipstest(uzun$g, lags = q, type = "drift", model = "cmg", truncated = TRUE))
    yaz(paste0("CIPS, ", q, " gecikme"), "plm::cipstest", PN_cips[[paste0("lag", q)]]$ist, unname(k$statistic), "paket çıkarılan terimleri serbestlik derecesinde saymaz")
  }
  donemli <- copy(PN_panel)[, `:=`(son = as.integer(yil %in% 2023:2024), y21 = as.integer(yil == 2021), y22 = as.integer(yil == 2022))][]
  iki <- fixest::feols(D ~ son + y21 + y22 | eyalet, data = donemli, weights = ~w, notes = FALSE)
  yaz("İki yönlü kümeleme, SH", "fixest", PN_iki_yon$SE, suppressWarnings(unname(fixest::se(iki, vcov = ~eyalet + yil)[["son"]])), "paket kovaryans matrisini yarı tanımlı yapmak için düzeltir")
}
sonuc <- rbindlist(satirlar)
csv_yaz(sonuc, file.path(YOL$denetim, "paket_karsilastirma.csv"))
print(sonuc[, list(sinama, paket, kendi = round(kendi, 4), paketin = round(paketin, 4), fark = signif(fark, 2))], nrows = 100)
