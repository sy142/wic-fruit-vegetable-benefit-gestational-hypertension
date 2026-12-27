TABAKA18 <- c("age3", "par2", "bmi3")

HUCRE_DOSYA <- file.path(YOL$turetilmis, paste0(c("hucreler", "marjinler", "akis", "odeme_hucreleri"), ".csv"))
if (!all(file.exists(HUCRE_DOSYA))) stop("Hücre dosyaları yok. Önce: python3 Codes/hucre_uret.py")
yeni <- fread(HUCRE_DOSYA[1])
marjin2 <- fread(HUCRE_DOSYA[2])
akis <- fread(HUCRE_DOSYA[3])
ayrinti <- fread(HUCRE_DOSYA[4])
for (d in list(yeni, marjin2, akis, ayrinti)) {
  if (any(substr(d$month, 1, 4) == "2025")) stop("2025 satırı okunmamalı.")
  d[, t := ay_sirasi(month)]
}
setorder(akis, t)
OLCUMLER <- c("n", "gh", "pht", "gd", "male", "ht_n", "at_risk", "gh_noph")
hucre <- yeni[, lapply(.SD, sum), by = c("t", "wic", TABAKA18), .SDcols = OLCUMLER]
setorderv(hucre, c("t", "wic", TABAKA18))
marjin <- marjin2[base == "medicaid" & variable == "ght", list(n = sum(n), gh = sum(n[category == 1L]), gh_n = sum(n[category < 2L])), by = list(t, wic)]
setorder(marjin, t, wic)

stopifnot(nrow(hucre) == 3888L, identical(akis$month, AYLAR), all(hucre$n > 0),
          all(hucre[, .N, by = list(t, wic)]$N == 18L), uniqueN(hucre$t) == 108L)

agirlik18 <- standart_agirlik(hucre, TABAKA18)
stopifnot(nrow(agirlik18) == 18L, abs(sum(agirlik18$a) - 1) < 1e-12)

ay_toplam <- hucre[, list(n = sum(n), gh = sum(gh)), keyby = t]
stopifnot(all(ay_toplam$n == akis$full), all(ay_toplam$gh == akis$full_gh),
          all(akis$known + akis$gh_na_knownwic + akis$wic_na == akis$medicaid),
          all(akis$wic_y + akis$wic_n + akis$wic_na == akis$medicaid))

seri18 <- seri_kur(hucre, "gh", "n", TABAKA18, agirlik18)
ham <- seri_kur(hucre, "gh", "n")
bilinen <- seri_kur(marjin[wic < 2], "gh", "gh_n")
kronik <- seri_kur(hucre, "pht", "ht_n", TABAKA18, agirlik18)
kroniksiz <- seri_kur(hucre, "gh_noph", "at_risk", TABAKA18, agirlik18)
diyabet <- seri_kur(hucre, "gd", "n", TABAKA18, agirlik18)

P0 <- kts(seri18$fark)
P0_ham <- kts(ham$fark)
P0_bilinen <- kts(bilinen$fark)
P1_evet <- kts(seri18$evet)
P1_hayir <- kts(seri18$hayir)
P2_bas <- nokta_sapma(P0, 79)
P2_son <- nokta_sapma(P0, 107)
R1 <- lapply(c(0L, 12L, 24L, 36L), function(b) list(bas = b, egimli = kts(seri18$fark, on = b:62),
                                                    egimsiz = kts(seri18$fark, on = b:62, egim = FALSE)))
seri18[, log_oran := 1000 * log(evet / hayir)]
R2 <- kts(seri18$log_oran)
R4_2018 <- kts(seri18$fark, on = 0:23, gec = 24:49, pandemi = FALSE)
R4_2019 <- kts(seri18$fark, on = 0:35, gec = 36:49, pandemi = FALSE)
S1_kronik <- kts(kronik$fark)
S1_kroniksiz <- kts(kroniksiz$fark)
S1_diyabet <- kts(diyabet$fark)

yok <- merge(hucre[, c("t", "wic", TABAKA18, "n", "gh"), with = FALSE],
             ayrinti[, c("t", "wic", TABAKA18, "n", "gh"), with = FALSE], by = c("t", "wic", TABAKA18), suffixes = c("", "_ay"))
stopifnot(nrow(yok) == 3888L, all(yok$n >= yok$n_ay), all(yok$gh >= yok$gh_ay))
yok[, `:=`(n_yok = n - n_ay, gh_yok = gh - gh_ay)]
KY_var <- kts(seri_kur(yok, "gh_ay", "n_ay", TABAKA18, agirlik18)$fark)
KY_yok <- kts(seri_kur(yok, "gh_yok", "n_yok", TABAKA18, agirlik18)$fark)

seri18[, yil := 2016L + t %/% 12L]
yillik18_ay_ortalamasi <- seri18[, list(evet = mean(evet), hayir = mean(hayir), fark = mean(fark)), keyby = yil]
hucre[, yil := 2016L + t %/% 12L]
yil_havuz <- hucre[, list(gh = sum(gh), n = sum(n)), by = c("yil", "wic", TABAKA18)]
yil_havuz <- merge(yil_havuz, agirlik18, by = TABAKA18)[, list(o = 1000 * sum(a * gh / n)), by = list(yil, wic)]
yillik18_havuz <- dcast(yil_havuz, yil ~ wic, value.var = "o")[, list(yil, evet = `1`, hayir = `0`, fark = `1` - `0`)]
marjin[, yil := 2016L + t %/% 12L]
yillik_bilinen <- dcast(marjin[wic < 2, list(o = 1000 * sum(gh) / sum(gh_n)), by = list(yil, wic)], yil ~ wic, value.var = "o")
yillik_bilinen <- yillik_bilinen[, list(yil, evet = `1`, hayir = `0`, fark = `1` - `0`)]
akis[, yil := 2016L + t %/% 12L]

donem_farki <- function(d) d[yil >= 2023, mean(fark)] - d[yil <= 2020, mean(fark)]

model_ay <- c(ON, GEC)
g24 <- akis[yil == 2024, list(y = sum(wic_y), n = sum(wic_n))]

kapi <- list()
kapi_ekle <- function(ad, beklenen, bulunan, basamak) {
  kapi[[length(kapi) + 1L]] <<- data.table(kapi = ad, beklenen = beklenen, bulunan = bulunan, basamak = basamak)
}
kapi_ekle(c("Bütün kayıtlar", "ABD yerleşik", "Tekil"), c(33589282, 33511275, 32418071), c(sum(akis$n), sum(akis$resident), sum(akis$rsingle)), 0L)
kapi_ekle(c("Medicaid tekil", "WIC bilinen", "Sonuç da bilinen"), c(13488286, 13322530, 13308512),
          c(sum(akis$medicaid), sum(akis$wic_y + akis$wic_n), sum(akis$known)), 0L)
kapi_ekle(c("Eksiksiz kayıt, 108 ay", "Olay, 108 ay"), c(12959975, 1017520), c(sum(hucre$n), sum(hucre$gh)), 0L)
kapi_ekle(c("Doğum, 92 ay", "Olay, 92 ay"), c(11104980, 854010), c(hucre[t %in% model_ay, sum(n)], hucre[t %in% model_ay, sum(gh)]), 0L)
kapi_ekle("Referans dağılımı, 2016-2019 doğum", 6036879, hucre[t < 48, sum(n)], 0L)
kapi_ekle(c("P0 B", "P0 SH"), c(-4.4769, 0.5181), c(P0$B, P0$SE), 4L)
kapi_ekle(c("P0 alt", "P0 üst"), c(-5.509, -3.445), c(P0$alt, P0$ust), 3L)
kapi_ekle(c("P1 WIC evet", "P1 WIC hayır"), c(-7.468, -2.991), c(P1_evet$B, P1_hayir$B), 3L)
kapi_ekle(paste("P2 Ağustos 2022", c("B", "alt", "üst")), c(-2.84, -3.69, -1.98), c(P2_bas$B, P2_bas$alt, P2_bas$ust), 2L)
kapi_ekle(paste("P2 Aralık 2024", c("B", "alt", "üst")), c(-6.11, -7.69, -4.54), c(P2_son$B, P2_son$alt, P2_son$ust), 2L)
kapi_ekle(c("Ön dönem eğimi", "Ön dönem eğimi SH"), c(-0.0034, 0.0136), c(P0$katsayi[["egim"]], sqrt(P0$V["egim", "egim"])), 4L)
kapi_ekle(paste("R1 eğimsiz, başlangıç", 2016:2019), c(-4.60, -4.59, -4.61, -4.59), vapply(R1, function(r) r$egimsiz$B, 0), 2L)
kapi_ekle(paste("R1 eğimli, başlangıç", 2016:2019), c(-4.48, -5.04, -2.73, 0.69), vapply(R1, function(r) r$egimli$B, 0), 2L)
kapi_ekle(c("R2 1000 x log oran", "R2 SH"), c(-55.89, 7.28), c(R2$B, R2$SE), 2L)
kapi_ekle(c("Kronik hipertansiyon", "Kronik hipertansiyonu olmayanlar"), c(-2.677, -4.904), c(S1_kronik$B, S1_kroniksiz$B), 3L)
kapi_ekle(c("Gebelik diyabeti", "Gebelik diyabeti SH"), c(1.483, 0.712), c(S1_diyabet$B, S1_diyabet$SE), 3L)
kapi_ekle(c("R4 2018", "R4 2019"), c(2.406, 0.201), c(R4_2018$B, R4_2019$B), 3L)
kapi_ekle(paste("Yıllık fark", 2016:2024), c(-2.57, -3.59, -2.56, -2.54, -2.98, -4.35, -5.14, -6.74, -8.34), yillik18_ay_ortalamasi$fark, 2L)
kapi_ekle(c("Ham fark, eksiksiz, B", "Ham fark, eksiksiz, SH"), c(-6.063, 0.450), c(P0_ham$B, P0_ham$SE), 3L)
kapi_ekle(c("Ham fark, known, B", "Ham fark, known, SH"), c(-5.608, 0.495), c(P0_bilinen$B, P0_bilinen$SE), 3L)
kapi_ekle(paste("Yıllık havuz ham fark, known,", 2016:2024), c(2.525, 1.375, 2.524, 2.884, 2.578, 0.959, -0.059, -1.800, -3.735), yillik_bilinen$fark, 3L)
kapi_ekle("Known tabanı, 2023-2024 eksi 2016-2020", -5.145, donem_farki(yillik_bilinen), 3L)
kapi_ekle("18 tabaka, 2023-2024 eksi 2016-2020", -4.69, donem_farki(yillik18_ay_ortalamasi), 2L)
kapi_ekle(c("Ayrıntılı ödeme alanı var, kayıt", "Ayrıntılı ödeme alanı yok, kayıt"), c(8331822, 4628153), c(sum(yok$n_ay), sum(yok$n_yok)), 0L)
kapi_ekle(c("Ayrıntılı ödeme alanı var, B", "Ayrıntılı ödeme alanı yok, B"), c(-1.954, -8.680), c(KY_var$B, KY_yok$B), 3L)
say("P0.payment_detail_reported.births", sum(yok$n_ay), 0L)
say("P0.payment_detail_not_reported.births", sum(yok$n_yok), 0L)
say("P0.payment_detail_reported.births_model", yok[t %in% model_ay, sum(n_ay)], 0L)
say("P0.payment_detail_not_reported.births_model", yok[t %in% model_ay, sum(n_yok)], 0L)
say_model("P0.payment_detail_reported", KY_var)
say_model("P0.payment_detail_not_reported", KY_yok)
kapi_ekle("2024 WIC almayan, doğum", 528959, g24$n, 0L)
kapi_ekle("2024 WIC almayan, yüzde", 38.2, 100 * g24$n / (g24$y + g24$n), 1L)
kapi <- rbindlist(kapi)
kapi[, fark := bulunan - beklenen]
kapi[, tuttu := abs(round(bulunan, basamak) - beklenen) <= 10^(-basamak) + 1e-9]
csv_yaz(kapi, file.path(YOL$denetim, "kapi.csv"))
log_yaz("Kapı: ", sum(kapi$tuttu), "/", nrow(kapi), " satır tuttu")
if (!all(kapi$tuttu)) print(kapi[tuttu == FALSE])
