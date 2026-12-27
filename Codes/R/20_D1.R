D1_DEGISKEN <- list(
  temel = c("age3", "par2", "bmi3"),
  koken = c("age3", "par2", "bmi3", "race4"),
  tam = c("age3", "par2", "bmi3", "race4", "edu4")
)

regresyon_serisi <- function(h, degisken) {
  g <- h[, list(n = sum(n), gh = sum(gh)), by = c("t", "wic", degisken)]
  hedef <- h[t < 48L, list(a = sum(n)), by = degisken]
  hedef[, a := a / sum(a)]
  formul <- as.formula(paste("cbind(gh, n - gh) ~", paste0("factor(", degisken, ")", collapse = " + ")))
  sonuc <- CJ(t = T_TAKVIM, wic = 0:1)
  sonuc[, c("o", "yakinsadi", "enaz") := {
    d <- g[t == .BY$t & wic == .BY$wic]
    m <- suppressWarnings(glm(formul, family = binomial(), data = d, control = glm.control(epsilon = 1e-10, maxit = 50)))
    list(1000 * sum(hedef$a * predict(m, newdata = hedef, type = "response")), m$converged, max(abs(coef(m)[-1])))
  }, by = list(t, wic)]
  if (!all(sonuc$yakinsadi)) stop("Yakınsamayan aylık model var.")
  s <- dcast(sonuc, t ~ wic, value.var = "o")
  setnames(s, c("0", "1"), c("hayir", "evet"))
  s[, fark := evet - hayir]
  attr(s, "en_buyuk_katsayi") <- max(sonuc$enaz)
  s[]
}

d1_seri <- lapply(D1_DEGISKEN, function(v) regresyon_serisi(yeni, v))
D1 <- lapply(d1_seri, function(s) list(fark = kts(s$fark), evet = kts(s$evet), hayir = kts(s$hayir)))

d1_adim <- list(
  crude = list(seri = ham, m = P0_ham),
  strata18 = list(seri = seri18, m = P0),
  regression18 = list(seri = d1_seri$temel, m = D1$temel$fark),
  strata72 = list(seri = seri72, m = P0_72),
  regression_race = list(seri = d1_seri$koken, m = D1$koken$fark),
  regression_race_education = list(seri = d1_seri$tam, m = D1$tam$fark)
)
for (ad in names(d1_adim)) {
  s <- d1_adim[[ad]]$seri
  kok <- paste0("D1.", ad)
  say_model(kok, d1_adim[[ad]]$m)
  ma <- kts(s$evet)
  mh <- kts(s$hayir)
  d1_adim[[ad]]$evet <- ma
  d1_adim[[ad]]$hayir <- mh
  say_model(paste0(kok, ".participants"), ma)
  say_model(paste0(kok, ".nonparticipants"), mh)
  say(paste0(kok, ".max_month_difference_from_18"), max(abs(s$fark - seri18$fark)))
}
for (d in list(list("mean_pre", ON), list("mean_late", GEC))) {
  say(paste0("D1.crude.", d[[1]], ".participants"), ham[t %in% d[[2]], mean(evet)], 1L)
  say(paste0("D1.crude.", d[[1]], ".nonparticipants"), ham[t %in% d[[2]], mean(hayir)], 1L)
  say(paste0("D1.crude.", d[[1]], ".gap"), ham[t %in% d[[2]], mean(fark)], 1L)
}
say("D1.adjusted.smallest_detectable", en_kucuk_sapma(D1$tam$fark))
say("D1.adjusted.share_of_primary", 100 * D1$tam$fark$B / P0$B, 0L)
D1_son <- nokta_sapma(D1$tam$fark, 107)
D1_bas <- nokta_sapma(D1$tam$fark, 79)
D1_duzey <- say_duzey("D1.adjusted", donem_duzeyi(d1_seri$tam))
say_model("D1.adjusted.aug2022", D1_bas)
say_model("D1.adjusted.dec2024", D1_son)

d1_yillik <- rbindlist(lapply(names(d1_adim), function(ad) {
  s <- copy(d1_adim[[ad]]$seri)[, yil := 2016L + t %/% 12L]
  s[, list(adim = ad, fark = mean(fark), evet = mean(evet), hayir = mean(hayir)), by = yil]
}))
for (i in seq_len(nrow(d1_yillik))) if (d1_yillik$adim[i] %in% c("crude", "regression_race_education")) {
  say(paste0("D1.annual_gap.", d1_yillik$adim[i], ".", d1_yillik$yil[i]), d1_yillik$fark[i])
}
bilinmeyen_pay <- yeni[, list(koken = 100 * sum(n[race5 == 4L]) / sum(n), egitim = 100 * sum(n[edu4 == 3L]) / sum(n),
                              koken_n = sum(n[race5 == 4L]), egitim_n = sum(n[edu4 == 3L]))]
say("D1.unknown_race_percent", bilinmeyen_pay$koken, 1L)
say("D1.unknown_education_percent", bilinmeyen_pay$egitim, 1L)
say("D1.unknown_race_births", bilinmeyen_pay$koken_n, 0L)
say("D1.unknown_education_births", bilinmeyen_pay$egitim_n, 0L)
log_yaz("D1 tamam: 18 tabaka ", sayi_yaz(P0$B, 3), "; regresyon 18 ", sayi_yaz(D1$temel$fark$B, 3), "; köken ",
        sayi_yaz(D1$koken$fark$B, 3), " (72 tabaka ", sayi_yaz(P0_72$B, 3), "); eğitim de ", sayi_yaz(D1$tam$fark$B, 3))
