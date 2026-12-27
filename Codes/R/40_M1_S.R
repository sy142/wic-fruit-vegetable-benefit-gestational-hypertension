M1_TABAKA <- c("age3", "bmi3")
ilk <- seri_kur(hucre[par2 == 0], "gh", "n", M1_TABAKA)
sonraki <- seri_kur(hucre[par2 == 1], "gh", "n", M1_TABAKA)
M1_ilk <- kts(ilk$fark)
M1_sonraki <- kts(sonraki$fark)
M1_fark <- kts(sonraki$fark - ilk$fark)
stopifnot(abs(M1_fark$B - (M1_sonraki$B - M1_ilk$B)) < 1e-10)
M1_gruplar <- list(ilk = list(evet = kts(ilk$evet), hayir = kts(ilk$hayir)), sonraki = list(evet = kts(sonraki$evet), hayir = kts(sonraki$hayir)))
say_model("M1.first", M1_ilk)
say_model("M1.later", M1_sonraki)
say_model("M1.later_minus_first", M1_fark)
M1_fark_duzey <- say_fark_duzeyi("M1.later_minus_first", donem_duzeyi(sonraki)$fark - donem_duzeyi(ilk)$fark)
say("M1.later_minus_first.smallest_detectable", en_kucuk_sapma(M1_fark))
say("M1.later_minus_first.smallest_detectable_uncorrected", en_kucuk_sapma(duzeltmesiz(M1_fark)))
for (g in c("ilk", "sonraki")) for (w in c("evet", "hayir")) {
  say_model(paste0("M1.", c(ilk = "first", sonraki = "later")[[g]], ".", c(evet = "participants", hayir = "nonparticipants")[[w]]), M1_gruplar[[g]][[w]])
}
for (g in list(list("first", ilk, 0L), list("later", sonraki, 1L))) {
  for (d in list(list("pre", ON), list("late", GEC))) {
    s <- g[[2]][t %in% d[[2]]]
    say(paste0("M1.", g[[1]], ".mean_", d[[1]], ".participants"), mean(s$evet))
    say(paste0("M1.", g[[1]], ".mean_", d[[1]], ".nonparticipants"), mean(s$hayir))
    say(paste0("M1.", g[[1]], ".mean_", d[[1]], ".gap"), mean(s$fark))
  }
  say(paste0("M1.", g[[1]], ".births"), hucre[par2 == g[[3]] & t %in% model_ay, sum(n)], 0L)
}

erkek <- seri_kur(hucre, "male", "n", TABAKA18, agirlik18)
S1_erkek <- kts(erkek$fark)
S1 <- list(
  chronic = list(m = S1_kronik, s = kronik, n = "ht_n", e = "pht"),
  diabetes = list(m = S1_diyabet, s = diyabet, n = "n", e = "gd"),
  male = list(m = S1_erkek, s = erkek, n = "n", e = "male"),
  gh_without_chronic = list(m = S1_kroniksiz, s = kroniksiz, n = "at_risk", e = "gh_noph")
)
for (ad in names(S1)) {
  x <- S1[[ad]]
  x$evet <- kts(x$s$evet)
  x$hayir <- kts(x$s$hayir)
  S1[[ad]] <- x
  kok <- paste0("S1.", ad)
  say_model(kok, x$m)
  say_model(paste0(kok, ".participants"), x$evet)
  say_model(paste0(kok, ".nonparticipants"), x$hayir)
  say(paste0(kok, ".smallest_detectable"), en_kucuk_sapma(x$m))
  say(paste0(kok, ".births"), hucre[t %in% model_ay, sum(get(x$n))], 0L)
  say(paste0(kok, ".events"), hucre[t %in% model_ay, sum(get(x$e))], 0L)
  say(paste0(kok, ".mean_pre.gap"), x$s[t %in% ON, mean(fark)])
  say(paste0(kok, ".mean_late.gap"), x$s[t %in% GEC, mean(fark)])
  say(paste0(kok, ".mean_pre.participants"), x$s[t %in% ON, mean(evet)])
  say(paste0(kok, ".mean_pre.nonparticipants"), x$s[t %in% ON, mean(hayir)])
  say(paste0(kok, ".mean_late.participants"), x$s[t %in% GEC, mean(evet)])
  say(paste0(kok, ".mean_late.nonparticipants"), x$s[t %in% GEC, mean(hayir)])
  say(paste0(kok, ".relative_deviation_percent"), 100 * x$m$B / mean(x$evet$uzanti[GEC + 1L]), 1L)
}
say("P0.relative_deviation_percent", 100 * P0$B / mean(P1_evet$uzanti[GEC + 1L]), 1L)
S1_diyabet_duz <- duzeltmesiz(S1_diyabet)
say("S1.diabetes.p_uncorrected", S1_diyabet_duz$p, metin = p_yaz(S1_diyabet_duz$p))
say_aralik("S1.diabetes.ci95_uncorrected", S1_diyabet_duz$alt, S1_diyabet_duz$ust)
kronik_se <- sqrt(S1_kronik$V["egim", "egim"])
kronik_q <- qt(0.975, S1_kronik$sd) * kronik_se
say("S1.chronic.pretrend_slope", S1_kronik$katsayi[["egim"]], 3L)
say("S1.chronic.pretrend_slope_SE", kronik_se, 3L)
say_aralik("S1.chronic.pretrend_slope_ci95", S1_kronik$katsayi[["egim"]] - kronik_q, S1_kronik$katsayi[["egim"]] + kronik_q, 3L)
kronik_egim_p <- 2 * pt(-abs(S1_kronik$katsayi[["egim"]] / kronik_se), S1_kronik$sd)
say("S1.chronic.pretrend_slope_p", kronik_egim_p, metin = p_yaz(kronik_egim_p))
say("S1.chronic.period_difference", kronik[t %in% GEC, mean(fark)] - kronik[t %in% ON, mean(fark)])
S1_kronik_egimsiz <- kts(kronik$fark, egim = FALSE)
say("S1.chronic.no_slope.relative_deviation_percent", 100 * S1_kronik_egimsiz$B / mean(kts(kronik$evet, egim = FALSE)$uzanti[GEC + 1L]), 1L)
say("P0.no_slope.relative_deviation_percent", 100 * R1[[1]]$egimsiz$B / mean(kts(seri18$evet, egim = FALSE)$uzanti[GEC + 1L]), 1L)

obez <- seri_kur(hucre[bmi3 == 2], "gh", "n", c("age3", "par2"))
obez_degil <- seri_kur(hucre[bmi3 < 2], "gh", "n", TABAKA18)
S2_obez <- kts(obez$fark)
S2_degil <- kts(obez_degil$fark)
S2_fark <- kts(obez$fark - obez_degil$fark)
S2_gruplar <- list(obez = list(evet = kts(obez$evet), hayir = kts(obez$hayir)), degil = list(evet = kts(obez_degil$evet), hayir = kts(obez_degil$hayir)))
for (g in c("obez", "degil")) for (w in c("evet", "hayir")) {
  say_model(paste0("S2.", c(obez = "obesity", degil = "no_obesity")[[g]], ".", c(evet = "participants", hayir = "nonparticipants")[[w]]), S2_gruplar[[g]][[w]])
}
for (g in list(list("obesity", obez), list("no_obesity", obez_degil))) {
  for (d in list(list("pre", ON), list("late", GEC))) {
    s <- g[[2]][t %in% d[[2]]]
    say(paste0("S2.", g[[1]], ".mean_", d[[1]], ".participants"), mean(s$evet))
    say(paste0("S2.", g[[1]], ".mean_", d[[1]], ".nonparticipants"), mean(s$hayir))
    say(paste0("S2.", g[[1]], ".mean_", d[[1]], ".gap"), mean(s$fark))
  }
}
say_model("S2.obesity", S2_obez)
say_model("S2.no_obesity", S2_degil)
say_model("S2.obesity_minus_no_obesity", S2_fark)
S2_fark_duzey <- say_fark_duzeyi("S2.obesity_minus_no_obesity", donem_duzeyi(obez)$fark - donem_duzeyi(obez_degil)$fark)
say("S2.obesity_minus_no_obesity.smallest_detectable", en_kucuk_sapma(S2_fark))
say("S2.obesity_minus_no_obesity.smallest_detectable_uncorrected", en_kucuk_sapma(duzeltmesiz(S2_fark)))
say("S2.obesity.births", hucre[bmi3 == 2 & t %in% model_ay, sum(n)], 0L)
say("S2.no_obesity.births", hucre[bmi3 < 2 & t %in% model_ay, sum(n)], 0L)
stopifnot(abs(S2_fark$B - 0.6226852286) < 1e-6)
log_yaz("M1 tamam: ilk ", sayi_yaz(M1_ilk$B, 3), ", sonraki ", sayi_yaz(M1_sonraki$B, 3), ", fark ",
        tahmin_yaz(M1_fark$B, M1_fark$alt, M1_fark$ust, 2), "; S2 fark ", sayi_yaz(S2_fark$B, 3))
