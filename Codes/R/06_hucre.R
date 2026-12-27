kapi_w1 <- fread(file.path(YOL$turetilmis, "w1_kapisi.csv"))
kapi_w3 <- fread(file.path(YOL$turetilmis, "w3_kapisi.csv"))
kapi_w4 <- fread(file.path(YOL$turetilmis, "w4_kapisi.csv"))
bayraklar <- fread(file.path(YOL$turetilmis, "bayraklar.csv"))
yeni[, race4 := fifelse(race5 >= 3L, 3L, race5)]

PILOT <- c(hucre = file.path(YOL$hucre_pilot, "wic_std.csv"), ayrinti = file.path(YOL$hucre_ayrinti, "wic_std.csv"), akis = file.path(YOL$veri, "wic_flow.csv"),
           marjin = file.path(YOL$veri, "wic_margins.csv"), agirlik = file.path(YOL$denetim_pilot, "wic_standard_weights.csv"))
pilot_fark <- function(ad, bizim, anahtar, olcum) {
  if (!file.exists(PILOT[[ad]])) return(NA_real_)
  p <- fread(PILOT[[ad]])
  if ("month" %in% names(p)) p[, t := ay_sirasi(month)]
  x <- merge(bizim[, c(anahtar, olcum), with = FALSE], p[, c(anahtar, olcum), with = FALSE], by = anahtar, suffixes = c("", "_pilot"), all = TRUE)
  if (nrow(x) != nrow(bizim)) stop("Pilot satırları eşleşmiyor: ", ad)
  sum(vapply(olcum, function(o) sum(abs(x[[o]] - x[[paste0(o, "_pilot")]])), 0))
}
pilot_farklari <- c(
  hucre = pilot_fark("hucre", hucre, c("t", "wic", TABAKA18), OLCUMLER),
  ayrinti = pilot_fark("ayrinti", ayrinti, c("t", "wic", TABAKA18), c("n", "gh")),
  akis = pilot_fark("akis", akis, "t", c("n", "resident", "med_resident", "med_unknown", "rsingle", "medicaid", "pay_na", "wic_y", "wic_n", "wic_na", "gh_na_knownwic", "known", "full", "full_gh")),
  marjin = pilot_fark("marjin", marjin, c("t", "wic"), c("n", "gh", "gh_n")),
  agirlik = pilot_fark("agirlik", copy(agirlik18)[, weight := a], TABAKA18, "weight"))
if (anyNA(pilot_farklari)) log_yaz("Pilot dosyası yok, karşılaştırma atlandı: ", paste(names(pilot_farklari)[is.na(pilot_farklari)], collapse = ", "))

TABAKA72 <- c(TABAKA18, "race4")
seri72 <- seri_kur(yeni, "gh", "n", TABAKA72)
P0_72 <- kts(seri72$fark)

marjin_kontrol <- merge(marjin2[base == "medicaid" & variable == "age", list(n = sum(n)), by = list(t, wic)],
                        melt(akis[, list(t, `1` = wic_y, `0` = wic_n, `2` = wic_na)], id.vars = "t", variable.name = "wic", value.name = "n_akis")[, wic := as.integer(as.character(wic))], by = c("t", "wic"))
toplam_kontrol <- data.table(
  kontrol = c("72 tabaka B", "72 tabaka SH", "Medicaid tekil marjinleri ile akış, ay x WIC",
              "W1 kapısı toplamı", "W3 kapısı toplamı", "W4 kapısı toplamı", "Bayrak dışı kod taşıyan kayıt",
              "Pilotla fark: 18 tabaka hücreleri, sekiz sayım", "Pilotla fark: ayrıntılı ödeme hücreleri", "Pilotla fark: aylık akış, on dört sayım",
              "Pilotla fark: ay x WIC marjinleri", "Pilotla fark: tabaka ağırlıkları"),
  beklenen = c(-2.998, 0.543, 0, 13308512, 13488286, 32418071, 0, rep(0, 5L)),
  bulunan = c(P0_72$B, P0_72$SE, sum(abs(marjin_kontrol$n - marjin_kontrol$n_akis)), sum(kapi_w1$n), sum(kapi_w3$n), sum(kapi_w4$n),
              sum(bayraklar[, list(koken_bayrak_disi, egitim_bayrak_disi, gd_bayrak_disi, bakim_bayrak_disi)]), pilot_farklari))
toplam_kontrol <- toplam_kontrol[!is.na(bulunan)]
toplam_kontrol[, tuttu := abs(bulunan - beklenen) <= c(rep(0.001, 7L), rep(1e-9, 5L))[seq_len(.N)]]
csv_yaz(toplam_kontrol, file.path(YOL$denetim, "hucre_kapisi.csv"))
log_yaz("Hücre kapısı: ", sum(toplam_kontrol$tuttu), "/", nrow(toplam_kontrol), " satır tuttu; 72 tabaka B = ", round(P0_72$B, 4))
if (!all(toplam_kontrol$tuttu)) stop("Hücre kapısı tutmadı.")
