BR_TARIH_TEKRAR <- 99999L
BR_PARCA <- 14L
BR_ADAY <- BR_PARCA:(AY_SAYISI - BR_PARCA)

BR_g <- model_tasarimi(P0, seri18$fark)
BR_belli <- wald_sinama(tasarim(BR_g), BR_g$y, c("lambda", "B"))

tek_degisim <- function(y, X) {
  s <- sup_f_sinama(y, X, T_TAKVIM, BR_ADAY)
  Z <- cbind(X, degisim_terimi(T_TAKVIM, s$ay))
  e <- arindir(Z, y)
  b <- qr.coef(qr(Z), y)
  set.seed(TOHUM$blok)
  aylar <- unlist(lapply(split(seq_len(BR_TARIH_TEKRAR), (seq_len(BR_TARIH_TEKRAR) - 1L) %/% 20000L), function(i) {
    adet <- ceiling(AY_SAYISI / BLOK)
    bas <- matrix(sample.int(AY_SAYISI, adet * length(i), replace = TRUE), adet)
    k <- (bas[rep(seq_len(adet), each = BLOK), , drop = FALSE] + rep(seq_len(BLOK) - 1L, adet) - 1L) %% AY_SAYISI + 1L
    sup_f(X, y - e + matrix(e[k], AY_SAYISI), T_TAKVIM, BR_ADAY)$ay
  }), use.names = FALSE)
  q <- unname(quantile(aylar, c(0.025, 0.975), type = 1L))
  tepe <- s$hepsi[order(-F)]
  c(s, list(alt = q[1L], ust = q[2L], duzey = b[["duzey"]], egim = b[["egim_degisimi"]], ikinci = tepe[2L, ay], ikinci_F = tepe[2L, F], dagilim = tabulate(aylar + 1L, AY_SAYISI) / length(aylar)))
}
BR_tek <- tek_degisim(seri18$fark, terim_kumesi("nobreak"))
BR_salgin <- tek_degisim(seri18$fark, terim_kumesi("pandemic"))

degisim_sayisi <- function(y, X, en_cok = 3L) {
  taban <- qr.Q(qr(X))
  kalan <- function(M) M - taban %*% crossprod(taban, M)
  W <- kalan(do.call(cbind, lapply(BR_ADAY, function(a) degisim_terimi(T_TAKVIM, a))))
  r <- kalan(matrix(y))
  A <- crossprod(W)
  cz <- drop(crossprod(W, r))
  s0 <- sum(r^2)
  rbindlist(lapply(0:en_cok, function(m) {
    if (m == 0L) {
      ssr <- s0
      yer <- integer()
    } else {
      K <- combn(length(BR_ADAY) - (m - 1L) * (BR_PARCA - 1L), m)
      K <- K + (seq_len(m) - 1L) * (BR_PARCA - 1L)
      dusus <- apply(K, 2L, function(k) {
        j <- as.vector(rbind(2L * k - 1L, 2L * k))
        sum(cz[j] * solve(A[j, j], cz[j]))
      })
      ssr <- s0 - max(dusus)
      yer <- BR_ADAY[K[, which.max(dusus)]]
    }
    k <- ncol(X) + 3L * m
    data.table(sayi = m, ssr = ssr, bic = log(ssr / AY_SAYISI) + k * log(AY_SAYISI) / AY_SAYISI, aylar = list(yer))
  }))
}
BR_sayi <- degisim_sayisi(seri18$fark, terim_kumesi("nobreak"))
BR_secilen <- BR_sayi[which.min(bic), sayi]
SOZCUK <- c("no", "one", "two", "three", "four", "five", "six")

say("BR.known.F", BR_belli$ist)
say("BR.known.p", BR_belli$p, metin = p_yaz(BR_belli$p))
say("BR.known.chow_F", BR_belli$duz_F)
say("BR.known.chow_p", BR_belli$duz_p, metin = p_yaz(BR_belli$duz_p))
for (k in c("single", "pandemic")) {
  x <- list(single = BR_tek, pandemic = BR_salgin)[[k]]
  kok <- paste0("BR.", k)
  say(paste0(kok, ".F"), x$ist)
  say(paste0(kok, ".p"), x$p, metin = p_yaz(x$p))
  for (y in list(c("date", "ay"), c("lo", "alt"), c("hi", "ust"), c("second_date", "ikinci"))) say(paste0(kok, ".", y[1L]), x[[y[2L]]], metin = ay_adi(x[[y[2L]]]))
  say(paste0(kok, ".second_F"), x$ikinci_F)
  say(paste0(kok, ".level"), x$duzey)
  say(paste0(kok, ".slope"), x$egim, 3L)
}
say("BR.single.march2020_F", BR_tek$hepsi[ay == PANDEMI, F])
say("BR.n_breaks.bic", BR_secilen, metin = SOZCUK[BR_secilen + 1L])
for (i in seq_len(nrow(BR_sayi))) {
  kok <- paste0("BR.n_breaks.", BR_sayi$sayi[i])
  say(paste0(kok, ".bic"), BR_sayi$bic[i], 3L)
  for (j in seq_along(BR_sayi$aylar[[i]])) say(paste0(kok, ".date", j), BR_sayi$aylar[[i]][j], metin = ay_adi(BR_sayi$aylar[[i]][j]))
}
log_yaz("BR tamam: tek değişim ", ay_adi(BR_tek$ay), " (", ay_adi(BR_tek$alt), "–", ay_adi(BR_tek$ust), "), salgın düzeyiyle ", ay_adi(BR_salgin$ay), " (",
        ay_adi(BR_salgin$alt), "–", ay_adi(BR_salgin$ust), "); BIC ", BR_secilen, " değişim seçti")
