wonder_dosyalari <- function(kok) {
  if (!dir.exists(YOL$wonder)) return(character())
  list.files(YOL$wonder, pattern = paste0("^", kok, "([_-].*)?\\.(txt|tsv|csv)$"), full.names = TRUE)
}

sutun_bul <- function(adlar, desen, haric = NULL) {
  i <- grepl(desen, adlar, ignore.case = TRUE) & !grepl("code$", adlar, ignore.case = TRUE)
  if (!is.null(haric)) i <- i & !grepl(haric, adlar, ignore.case = TRUE)
  if (sum(i) != 1L) stop("WONDER sütunu bulunamadı ya da birden çok: ", desen)
  adlar[i]
}

evet_hayir <- function(x) fifelse(x == "Yes", 1L, fifelse(x == "No", 0L, 2L))

wonder_oku <- function(kok, alanlar) {
  yollar <- wonder_dosyalari(kok)
  if (length(yollar) == 0L) stop("Dosya yok: ", kok)
  d <- rbindlist(lapply(yollar, function(y) {
    satir <- readLines(y, encoding = "UTF-8", warn = FALSE)
    son <- which(grepl('^"?---"?', satir))
    if (length(son) > 0L) satir <- satir[seq_len(son[1L] - 1L)]
    satir <- satir[nzchar(satir)]
    x <- fread(text = satir, sep = if (endsWith(y, ".csv")) "," else "\t", colClasses = "character", quote = "\"", header = TRUE, fill = TRUE)
    if ("Notes" %in% names(x)) x <- x[is.na(Notes) | Notes == ""]
    x
  }), use.names = TRUE, fill = TRUE)
  cikis <- data.table(eyalet = d[[sutun_bul(names(d), "^state")]], yil = as.integer(d[[sutun_bul(names(d), "^year")]]))
  if ("ay" %in% alanlar) {
    kod <- grep("^month.*code$", names(d), ignore.case = TRUE, value = TRUE)
    cikis[, ay := if (length(kod) == 1L) as.integer(d[[kod]]) else match(substr(d[[sutun_bul(names(d), "^month")]], 1, 3), month.abb)]
  }
  if ("wic" %in% alanlar) cikis[, wic := evet_hayir(d[[sutun_bul(names(d), "WIC")]])]
  if ("gh" %in% alanlar) cikis[, gh := evet_hayir(d[[sutun_bul(names(d), "gestational hypertension")]])]
  if ("kht" %in% alanlar) cikis[, kht := evet_hayir(d[[sutun_bul(names(d), "pre-?pregnancy hypertension")]])]
  if ("bki" %in% alanlar) {
    b <- d[[sutun_bul(names(d), "BMI")]]
    cikis[, bki := fifelse(grepl("^(under|normal)", b, ignore.case = TRUE), 0L, fifelse(grepl("^over", b, ignore.case = TRUE), 1L,
                   fifelse(grepl("^(obes|extreme)", b, ignore.case = TRUE), 2L, 3L)))]
  }
  if ("odeme" %in% alanlar) cikis[, odeme := d[[sutun_bul(names(d), "payment.*expanded|expanded.*payment")]]]
  ham <- d[[sutun_bul(names(d), "^births$")]]
  baskili <- grepl("^suppress", ham, ignore.case = TRUE)
  bos <- is.na(ham) | ham == ""
  if (any(bos)) stop("Boş doğum sayısı var: ", kok)
  cikis[, `:=`(n = suppressWarnings(as.numeric(gsub(",", "", ham))), baskili = baskili)]
  if (any(is.na(cikis$n) & !cikis$baskili)) stop("Okunamayan doğum sayısı: ", kok)
  cikis[]
}

E_DOSYA <- c("W0_eyalet_yil", "W1_eyalet_yil_bki", "W2_eyalet_ay", "W3_eyalet_yil_kronik", "W4_eyalet_yil_odeme")
E_VAR <- vapply(E_DOSYA, function(k) length(wonder_dosyalari(k)) > 0L, logical(1))
E_HAZIR <- all(E_VAR[c("W0_eyalet_yil", "W1_eyalet_yil_bki", "W2_eyalet_ay")])

genis_oran <- function(d, anahtar, sonuc = "gh") {
  x <- d[wic < 2L & get(sonuc) < 2L, list(n = sum(n), baskili = any(baskili)), by = c(anahtar, "wic", sonuc)]
  x <- dcast(x, as.formula(paste(paste(anahtar, collapse = " + "), "+ wic ~", sonuc)), value.var = c("n", "baskili"))
  setnames(x, c("n_0", "n_1", "baskili_0", "baskili_1"), c("yok", "var", "b0", "b1"))
  x[, `:=`(payda = yok + var, oran = 1000 * var / (yok + var), eksik = is.na(yok) | is.na(var) | b0 | b1 | (yok + var) %in% 0)]
  x[]
}

panel_uydur <- function(p, yillar_son = 2023:2024, ek_yil = NULL) {
  d <- copy(p)
  d[, `:=`(son = as.integer(yil %in% yillar_son), y21 = as.integer(yil == 2021), y22 = as.integer(yil == 2022))]
  f <- fixest::feols(D ~ son + y21 + y22 | eyalet, data = d, weights = ~w, cluster = ~eyalet, notes = FALSE)
  G <- uniqueN(d$eyalet)
  b <- coef(f)[["son"]]
  se <- fixest::se(f)[["son"]]
  q <- qt(0.975, G - 1)
  list(B = b, SE = se, alt = b - q * se, ust = b + q * se, p = 2 * pt(-abs(b / se), G - 1), G = G, n = nrow(d), sd = G - 1, model = f)
}

vahsi_p <- function(p, tekrar = 9999L, tohum = TOHUM$wild) {
  d <- copy(p)
  setorder(d, eyalet, yil)
  E <- unique(d$eyalet)
  g <- match(d$eyalet, E)
  X <- cbind(son = as.numeric(d$yil %in% 2023:2024), y21 = as.numeric(d$yil == 2021), y22 = as.numeric(d$yil == 2022))
  kok <- sqrt(d$w)
  ortala <- function(M) {
    M <- as.matrix(M)
    M - (rowsum(M * d$w, g) / rowsum(matrix(d$w, nrow(M), ncol(M)), g))[g, , drop = FALSE]
  }
  Xw <- ortala(X) * kok
  yw <- drop(ortala(d$D)) * kok
  A <- solve(crossprod(Xw))
  h <- drop(Xw %*% A[, 1])
  t_ist <- function(Y) {
    b <- crossprod(Xw, Y)
    b <- A %*% b
    U <- Y - Xw %*% b
    s <- rowsum(h * U, g)
    b[1, ] / sqrt(colSums(s^2))
  }
  t0 <- t_ist(matrix(yw))
  Xr <- Xw[, -1, drop = FALSE]
  yr <- Xr %*% solve(crossprod(Xr), crossprod(Xr, yw))
  ur <- yw - yr
  set.seed(tohum)
  carpan <- matrix(sample(c(-1, 1), length(E) * tekrar, replace = TRUE), length(E), tekrar)
  Y <- drop(yr) + drop(ur) * carpan[g, , drop = FALSE]
  tb <- t_ist(Y)
  (1 + sum(abs(tb) >= abs(t0) - 1e-12)) / (tekrar + 1)
}

eyalet_farki <- function(p, egilim = FALSE) {
  d <- copy(p)[, list(d = if (egilim) {
    x <- yil[yil <= 2020]
    y <- D[yil <= 2020]
    e <- sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
    mean(D[yil >= 2023] - mean(y) - e * (yil[yil >= 2023] - mean(x)))
  } else mean(D[yil >= 2023]) - mean(D[yil <= 2020]), w = w[1L]), keyby = eyalet]
  d[, w := w / sum(w)][]
}

ortalama_model <- function(d) {
  G <- nrow(d)
  b <- sum(d$w * d$d)
  se <- sqrt(G / (G - 1) * sum((d$w * (d$d - b))^2))
  q <- qt(0.975, G - 1)
  list(B = b, SE = se, alt = b - q * se, ust = b + q * se, p = 2 * pt(-abs(b / se), G - 1), G = G, sd = G - 1)
}

vahsi_ortalama <- function(d, sinir = 0, tekrar = 9999L, tohum = TOHUM$wild) {
  set.seed(tohum)
  carpan <- matrix(sample(c(-1, 1), nrow(d) * tekrar, replace = TRUE), nrow(d), tekrar)
  t_ist <- function(M) {
    b <- colSums(d$w * M)
    b / sqrt(colSums((d$w * sweep(M, 2, b))^2))
  }
  vapply(sinir, function(s) {
    e <- d$d - s
    (1 + sum(abs(t_ist(e * carpan)) >= abs(t_ist(matrix(e))) - 1e-12)) / (tekrar + 1)
  }, 0)
}

vahsi_aralik <- function(d, m, adim = 0.01) {
  uc <- function(yon) {
    s <- m$B + yon * m$SE
    while (vahsi_ortalama(d, s) > 0.05) s <- s + yon * m$SE / 2
    ic <- s - yon * m$SE / 2
    while (abs(s - ic) > adim / 2) {
      o <- (s + ic) / 2
      if (vahsi_ortalama(d, o) > 0.05) ic <- o else s <- o
    }
    ic
  }
  c(uc(-1), uc(1))
}

ayristir <- function(ulusal, icerik) {
  x <- merge(ulusal, icerik, by = "yil")
  x[, bilesim := ulusal - ic]
  fark <- function(v) x[yil >= 2023, mean(get(v))] - x[yil <= 2020, mean(get(v))]
  s <- c(ulusal = fark("ulusal"), ic = fark("ic"), bilesim = fark("bilesim"))
  if (abs(s[["ulusal"]] - s[["ic"]] - s[["bilesim"]]) > 1e-9) stop("Ayrıştırma toplamı tutmadı.")
  egilimden <- function(v) {
    f <- lm(y ~ yil, data.frame(y = x[[v]], yil = x$yil)[x$yil <= 2020, ])
    mean(x[[v]][x$yil >= 2023] - predict(f, data.frame(yil = x$yil[x$yil >= 2023])))
  }
  list(yillik = x, degisim = s, egilimden = vapply(c(ulusal = "ulusal", ic = "ic", bilesim = "bilesim"), egilimden, 0))
}

if (!E_HAZIR) {
  log_yaz("E atlandı: eksik eyalet tabloları: ", paste(E_DOSYA[!E_VAR], collapse = ", "))
} else {
  w0 <- wonder_oku("W0_eyalet_yil", c("wic", "gh"))
  w1 <- wonder_oku("W1_eyalet_yil_bki", c("wic", "gh", "bki"))
  w2 <- wonder_oku("W2_eyalet_ay", c("ay", "wic", "gh"))
  stopifnot(all(w0$yil %in% 2016:2024), all(w1$yil %in% 2016:2024), all(w2$yil %in% 2016:2024))

  e_kapi <- list()
  e_kapi_ekle <- function(tablo, tanim, beklenen, bulunan, baskili) {
    e_kapi[[length(e_kapi) + 1L]] <<- data.table(tablo = tablo, tanim = tanim, beklenen = beklenen, bulunan = bulunan, baskili_hucre = baskili,
                                                 kapsanan_yuzde = 100 * bulunan / beklenen,
                                                 tuttu = bulunan <= beklenen & beklenen - bulunan <= 9 * baskili)
  }
  yil_akis <- akis[, list(known = sum(known), medicaid = sum(medicaid), rsingle = sum(rsingle)), keyby = yil]
  for (y in 2016:2024) {
    e_kapi_ekle("W0", paste("known", y), yil_akis[yil == y, known], w0[yil == y & wic < 2 & gh < 2, sum(n, na.rm = TRUE)], w0[yil == y & wic < 2 & gh < 2, sum(baskili)])
    e_kapi_ekle("W0", paste("medicaid", y), yil_akis[yil == y, medicaid], w0[yil == y, sum(n, na.rm = TRUE)], w0[yil == y, sum(baskili)])
    e_kapi_ekle("W1", paste("known", y), yil_akis[yil == y, known], w1[yil == y, sum(n, na.rm = TRUE)], w1[yil == y, sum(baskili)])
    e_kapi_ekle("W2", paste("known", y), yil_akis[yil == y, known], w2[yil == y, sum(n, na.rm = TRUE)], w2[yil == y, sum(baskili)])
  }
  grup_yil <- marjin[wic < 2, list(evet = sum(gh), hayir = sum(gh_n) - sum(gh)), by = list(yil = 2016L + t %/% 12L, wic)]
  for (y in 2016:2024) for (g in 0:1) for (h in 0:1) for (k in c("W0", "W1", "W2")) {
    d <- list(W0 = w0, W1 = w1, W2 = w2)[[k]][yil == y & wic == g & gh == h]
    e_kapi_ekle(k, paste("WIC", g, "hipertansiyon", h, y), grup_yil[yil == y & wic == g, if (h == 1L) evet else hayir], sum(d$n, na.rm = TRUE), sum(d$baskili))
  }
  if (E_VAR[["W3_eyalet_yil_kronik"]]) {
    w3 <- wonder_oku("W3_eyalet_yil_kronik", c("wic", "kht"))
    for (y in 2016:2024) for (g in 0:2) for (h in 0:2) {
      d <- w3[yil == y & wic == g & kht == h]
      e_kapi_ekle("W3", paste("WIC", g, "kronik", h, y), kapi_w3[year == y & wic == g & chronic == h, sum(n)], sum(d$n, na.rm = TRUE), sum(d$baskili))
    }
  }
  if (E_VAR[["W4_eyalet_yil_odeme"]]) {
    w4 <- wonder_oku("W4_eyalet_yil_odeme", "odeme")
    for (y in 2016:2024) {
      e_kapi_ekle("W4", paste("rsingle", y), yil_akis[yil == y, rsingle], w4[yil == y, sum(n, na.rm = TRUE)], w4[yil == y, sum(baskili)])
      ri <- w0[yil == y & y == 2019L & eyalet == "Rhode Island"]
      e_kapi_ekle("W4", paste0("Medicaid, ayrıntılı ", y, if (nrow(ri) > 0L) ", Rhode Island dışında"), kapi_w4[year == y & pay == 1, sum(n)] - ri[, sum(n, na.rm = TRUE)],
                  w4[yil == y & grepl("^medicaid", odeme, ignore.case = TRUE), sum(n, na.rm = TRUE)],
                  w4[yil == y & grepl("^medicaid", odeme, ignore.case = TRUE), sum(baskili)] + ri[, sum(baskili)])
    }
  }
  e_kapi <- rbindlist(e_kapi)
  csv_yaz(e_kapi, file.path(YOL$denetim, "eyalet_kapisi.csv"))
  if (!all(e_kapi$tuttu)) {
    print(e_kapi[tuttu == FALSE])
    stop("Eyalet tablosu kapısı tutmadı.")
  }
  e_ham <- w0[wic < 2L & gh < 2L, list(olay = sum(n[gh == 1L], na.rm = TRUE), dogum = sum(n, na.rm = TRUE), baskili = sum(baskili)), by = list(yil, wic)]
  e_ham <- dcast(e_ham, yil ~ wic, value.var = c("olay", "dogum", "baskili"))
  e_ham <- e_ham[, list(yil, bulunan = 1000 * (olay_1 / dogum_1 - olay_0 / dogum_0), baskili_hucre = baskili_0 + baskili_1)]
  e_ham <- merge(e_ham, yillik_bilinen[, list(yil, beklenen = fark)], by = "yil")
  e_ham[, tuttu := abs(bulunan - beklenen) <= fifelse(baskili_hucre == 0L, 1e-8, 0.05)]
  csv_yaz(e_ham, file.path(YOL$denetim, "eyalet_ham_fark.csv"))
  if (nrow(e_ham) != 9L || !all(e_ham$tuttu)) {
    print(e_ham)
    stop("Eyaletler toplanınca yıllık ulusal ham fark çıkmadı.")
  }
  log_yaz("Eyalet kapısı: ", nrow(e_kapi), " satır tuttu; yıllık ham farkın en büyük ayrılığı ", format(max(abs(e_ham$bulunan - e_ham$beklenen)), digits = 2))

  p0y <- genis_oran(w0, c("eyalet", "yil"))
  tam_eyalet <- p0y[, list(tam = .N == 18L && !any(eksik)), by = eyalet][tam == TRUE, eyalet]
  agirlik_e <- w0[yil <= 2019 & eyalet %in% tam_eyalet, list(w = sum(n, na.rm = TRUE)), by = eyalet]
  agirlik_e[, w := w / sum(w)]
  panel <- dcast(p0y[eyalet %in% tam_eyalet], eyalet + yil ~ wic, value.var = "oran")[, list(eyalet, yil, D = `1` - `0`)]
  panel <- merge(panel, agirlik_e, by = "eyalet")
  E1 <- panel_uydur(panel)
  E1_vahsi <- vahsi_p(panel)
  ulusal_yil <- p0y[eyalet %in% tam_eyalet, list(o = 1000 * sum(var) / sum(payda)), by = list(yil, wic)]
  ulusal_yil <- dcast(ulusal_yil, yil ~ wic, value.var = "o")[, list(yil, ulusal = `1` - `0`)]
  E1_ay <- ayristir(ulusal_yil, panel[, list(ic = sum(w * D)), by = yil])
  stopifnot(abs(E1_ay$degisim[["ic"]] - E1$B) < 1e-8)
  E1_d <- eyalet_farki(panel)
  stopifnot(abs(ortalama_model(E1_d)$B - E1$B) < 1e-8, abs(vahsi_ortalama(E1_d) - E1_vahsi) < 1e-12)
  E1_vahsi_ga <- vahsi_aralik(E1_d, E1)
  E1_egilim_d <- eyalet_farki(panel, egilim = TRUE)
  E1_egilim <- ortalama_model(E1_egilim_d)
  E1_egilim_vahsi <- vahsi_ortalama(E1_egilim_d)
  stopifnot(abs(E1_egilim$B - E1_ay$egilimden[["ic"]]) < 1e-8)

  olay <- copy(panel)[, yil_f := relevel(factor(yil), ref = "2019")]
  olay_m <- fixest::feols(D ~ yil_f | eyalet, data = olay, weights = ~w, cluster = ~eyalet, notes = FALSE)
  olay_t <- data.table(yil = as.integer(sub("yil_f", "", names(coef(olay_m)))), b = unname(coef(olay_m)), se = unname(fixest::se(olay_m)))
  olay_t <- rbind(olay_t, data.table(yil = 2019L, b = 0, se = 0))
  setorder(olay_t, yil)
  olay_t[, `:=`(alt = b - qt(0.975, E1$sd) * se, ust = b + qt(0.975, E1$sd) * se)]

  p1y <- genis_oran(w1[bki < 3L], c("eyalet", "yil", "bki"))
  tam_b <- p1y[, list(tam = .N == 54L && !any(eksik)), by = eyalet][tam == TRUE, eyalet]
  v <- p1y[eyalet %in% tam_b & yil <= 2019, list(v = sum(payda)), by = list(eyalet, bki)]
  v[, v := v / sum(v), by = eyalet]
  panel_b <- merge(p1y[eyalet %in% tam_b], v, by = c("eyalet", "bki"))[, list(o = sum(v * oran)), by = list(eyalet, yil, wic)]
  panel_b <- dcast(panel_b, eyalet + yil ~ wic, value.var = "o")[, list(eyalet, yil, D = `1` - `0`)]
  agirlik_b <- w0[yil <= 2019 & eyalet %in% tam_b, list(w = sum(n, na.rm = TRUE)), by = eyalet][, w := w / sum(w)][]
  panel_b <- merge(panel_b, agirlik_b, by = "eyalet")
  E1_bki <- panel_uydur(panel_b)
  E1_bki_vahsi <- vahsi_p(panel_b)
  vu <- merge(v, agirlik_b, by = "eyalet")[, list(v = sum(v * w)), by = bki]
  ub <- p1y[eyalet %in% tam_b, list(o = 1000 * sum(var) / sum(payda)), by = list(yil, wic, bki)]
  ub <- merge(ub, vu, by = "bki")[, list(o = sum(v * o)), by = list(yil, wic)]
  ub <- dcast(ub, yil ~ wic, value.var = "o")[, list(yil, ulusal = `1` - `0`)]
  E1_bki_ay <- ayristir(ub, panel_b[, list(ic = sum(w * D)), by = yil])

  p2a <- genis_oran(w2, c("eyalet", "yil", "ay"))
  p2a[, t := (yil - 2016L) * 12L + ay - 1L]
  tam_ay <- p2a[, list(tam = .N == 216L && !any(eksik)), by = eyalet][tam == TRUE, eyalet]
  agirlik_a <- w0[yil <= 2019 & eyalet %in% tam_ay, list(w = sum(n, na.rm = TRUE)), by = eyalet][, w := w / sum(w)][]
  aylik_e <- merge(dcast(p2a[eyalet %in% tam_ay], eyalet + t ~ wic, value.var = "oran"), agirlik_a, by = "eyalet")
  aylik_e <- aylik_e[, list(evet = sum(w * `1`), hayir = sum(w * `0`)), keyby = t][, fark := evet - hayir][]
  E2 <- list(fark = kts(aylik_e$fark), evet = kts(aylik_e$evet), hayir = kts(aylik_e$hayir))
  ulusal_ay <- p2a[eyalet %in% tam_ay, list(o = 1000 * sum(var) / sum(payda)), by = list(t, wic)]
  ulusal_ay <- dcast(ulusal_ay, t ~ wic, value.var = "o")[, fark := `1` - `0`]
  setorder(ulusal_ay, t)
  E0_ay <- kts(ulusal_ay$fark)

  eyalet_degisim <- panel[, list(once = mean(D[yil <= 2020]), sonra = mean(D[yil >= 2023]), w = w[1L]), by = eyalet]
  eyalet_degisim[, degisim := sonra - once]
  eyalet_degisim[, disarida := vapply(eyalet, function(e) {
    z <- eyalet_degisim[eyalet != e]
    sum(z$w * z$degisim) / sum(z$w)
  }, 0)]
  eyalet_degisim[, etki := disarida - E1$B]
  setorder(eyalet_degisim, degisim)
  eyalet_n <- p0y[eyalet %in% tam_eyalet, list(dogum = sum(payda)), by = eyalet]
  eyalet_degisim <- merge(eyalet_degisim, eyalet_n, by = "eyalet")

  bilinen_dogum <- function(anahtar) p0y[eyalet %in% anahtar, sum(payda)]
  BILINEN_TOPLAM <- sum(yil_akis$known)
  E1_gruplar <- lapply(c(evet = 1L, hayir = 0L), function(g) {
    q <- merge(p0y[eyalet %in% tam_eyalet & wic == g, list(eyalet, yil, D = oran)], agirlik_e, by = "eyalet")
    panel_uydur(q)
  })

  e1_oran <- merge(p0y[eyalet %in% tam_eyalet, list(eyalet, yil, wic, oran)], agirlik_e, by = "eyalet")[, list(o = sum(w * oran)), by = list(yil, wic)]
  e1_ort <- function(g, y) e1_oran[wic == g & yil %in% y, mean(o)]
  E1_duzey <- list(evet = c(once = e1_ort(1L, 2016:2020), sonra = e1_ort(1L, 2023:2024)), hayir = c(once = e1_ort(0L, 2016:2020), sonra = e1_ort(0L, 2023:2024)))
  E1_duzey$fark <- E1_duzey$evet - E1_duzey$hayir
  stopifnot(abs(E1_duzey$fark[["sonra"]] - E1_duzey$fark[["once"]] - E1$B) < 1e-8)
  say_duzey("E1", E1_duzey)
  E2_duzey <- say_duzey("E2", donem_duzeyi(aylik_e))
  E0_yillik_duzey <- say_fark_duzeyi("E0.annual.national_crude", E1_ay$yillik[, c(once = mean(ulusal[yil <= 2020]), sonra = mean(ulusal[yil >= 2023]))])
  E0_aylik_duzey <- say_fark_duzeyi("E0.monthly.national_crude", donem_duzeyi(ulusal_ay[, list(evet = `1`, hayir = `0`, fark)])$fark)
  stopifnot(abs(diff(E0_yillik_duzey) - E1_ay$degisim[["ulusal"]]) < 1e-10)
  E2_bas <- say_model("E2.aug2022", nokta_sapma(E2$fark, 79))
  E2_son <- say_model("E2.dec2024", nokta_sapma(E2$fark, 107))
  say_model("E1.theta", E1, nokta = "E1.theta")
  say("E1.theta.wild_p", E1_vahsi, metin = p_yaz(E1_vahsi))
  say_aralik("E1.theta.wild_ci95", E1_vahsi_ga[1], E1_vahsi_ga[2])
  say("E1.effective_states", 1 / sum(agirlik_e$w^2), 1L)
  say_model("E1.trend_deviation", E1_egilim)
  say("E1.trend_deviation.wild_p", E1_egilim_vahsi, metin = p_yaz(E1_egilim_vahsi))
  say("E1.trend_deviation.national_crude", E1_ay$egilimden[["ulusal"]])
  say("E1.trend_deviation.composition_part", E1_ay$egilimden[["bilesim"]])
  for (i in seq_len(nrow(olay_t))) if (olay_t$yil[i] != 2019L) {
    say(paste0("E1.annual_vs_2019.", olay_t$yil[i], ".B"), olay_t$b[i])
    say_aralik(paste0("E1.annual_vs_2019.", olay_t$yil[i], ".ci95"), olay_t$alt[i], olay_t$ust[i])
  }
  say("E1.states", E1$G, 0L)
  say("E1.births", p0y[eyalet %in% tam_eyalet, sum(payda)], 0L)
  say("E1.births_percent", 100 * p0y[eyalet %in% tam_eyalet, sum(payda)] / sum(yil_akis$known), 1L)
  say_model("E1.participants", E1_gruplar$evet)
  say_model("E1.nonparticipants", E1_gruplar$hayir)
  say("E1.smallest_detectable", en_kucuk_sapma(E1))
  say("E0.annual.national_crude_change", E1_ay$degisim[["ulusal"]])
  say("E1.within_part", E1_ay$degisim[["ic"]])
  say("E1.composition_part", E1_ay$degisim[["bilesim"]])
  say("E1.composition_percent", 100 * E1_ay$degisim[["bilesim"]] / E1_ay$degisim[["ulusal"]], 0L)
  say_model("E1.bmi_fixed.theta", E1_bki, nokta = "E1.bmi_fixed.theta")
  say("E1.bmi_fixed.theta.wild_p", E1_bki_vahsi, metin = p_yaz(E1_bki_vahsi))
  say("E1.bmi_fixed.states", E1_bki$G, 0L)
  say("E1.bmi_fixed.births", p1y[eyalet %in% tam_b, sum(payda)], 0L)
  E1_bki_yuzde <- say("E1.bmi_fixed.births_percent", 100 * p1y[eyalet %in% tam_b, sum(payda)] / kapi_w1[bmi < 3L, sum(n)], 1L)
  say("E1.bmi_fixed.same_states_not_fixed.theta", ortalama_model(eyalet_farki(panel[eyalet %in% tam_b]))$B)
  say("E1.bmi_fixed.national_change", E1_bki_ay$degisim[["ulusal"]])
  say("E1.bmi_fixed.composition_part", E1_bki_ay$degisim[["bilesim"]])
  say_model("E2", E2$fark)
  say_model("E2.participants", E2$evet)
  say_model("E2.nonparticipants", E2$hayir)
  say_model("E0.monthly.national_crude", E0_ay)
  say("E2.states", length(tam_ay), 0L)
  say("E2.births", p2a[eyalet %in% tam_ay, sum(payda)], 0L)
  say("E2.births_model", p2a[eyalet %in% tam_ay & t %in% model_ay, sum(payda)], 0L)
  E2_duz <- duzeltmesiz(E2$fark)
  say("E2.SE_uncorrected", E2_duz$SE)
  say("E2.smallest_detectable_uncorrected", en_kucuk_sapma(E2_duz))
  say("E2.lambda", E2$fark$katsayi[["lambda"]], 3L)
  E2_yuzde <- say("E2.births_percent", 100 * p2a[eyalet %in% tam_ay, sum(payda)] / sum(yil_akis$known), 1L)
  say("E2.smallest_detectable", en_kucuk_sapma(E2$fark))
  say("E3.states_widened", eyalet_degisim[, sum(degisim < 0)], 0L)
  say("E3.states_widened_birth_percent", eyalet_degisim[, 100 * sum(dogum[degisim < 0]) / sum(dogum)], 1L)
  say("E3.leave_one_out_min", min(eyalet_degisim$disarida))
  say("E3.leave_one_out_max", max(eyalet_degisim$disarida))
  eyalet_adi <- function(x) gsub("[^a-z]+", "_", tolower(x))
  for (i in seq_len(nrow(eyalet_degisim))) {
    kok <- paste0("E3.state.", eyalet_adi(eyalet_degisim$eyalet[i]))
    say(paste0(kok, ".births"), eyalet_degisim$dogum[i], 0L)
    say(paste0(kok, ".mean_pre.gap"), eyalet_degisim$once[i], 1L)
    say(paste0(kok, ".mean_late.gap"), eyalet_degisim$sonra[i], 1L)
    say(paste0(kok, ".change"), eyalet_degisim$degisim[i], 1L)
    say(paste0(kok, ".theta_without"), eyalet_degisim$disarida[i])
  }
  uc <- eyalet_degisim[order(-abs(etki))][1:3]
  for (i in 1:3) say(paste0("E3.most_influential.", i), uc$disarida[i], metin = paste0(uc$eyalet[i], ", ", sayi_yaz(uc$disarida[i])))

  if (E_VAR[["W3_eyalet_yil_kronik"]]) {
    p3y <- genis_oran(w3, c("eyalet", "yil"), "kht")
    tam3 <- p3y[, list(tam = .N == 18L && !any(eksik)), by = eyalet][tam == TRUE, eyalet]
    a3 <- w0[yil <= 2019 & eyalet %in% tam3, list(w = sum(n, na.rm = TRUE)), by = eyalet][, w := w / sum(w)][]
    panel3 <- merge(dcast(p3y[eyalet %in% tam3], eyalet + yil ~ wic, value.var = "oran")[, list(eyalet, yil, D = `1` - `0`)], a3, by = "eyalet")
    E1_kronik <- panel_uydur(panel3)
    say_model("E1.chronic.theta", E1_kronik, nokta = "E1.chronic.theta")
    say("E1.chronic.states", E1_kronik$G, 0L)
    E1_kronik_d <- eyalet_farki(panel3)
    E1_kronik_vahsi <- vahsi_ortalama(E1_kronik_d)
    ulusal3 <- dcast(p3y[eyalet %in% tam3, list(o = 1000 * sum(var) / sum(payda)), by = list(yil, wic)], yil ~ wic, value.var = "o")[, list(yil, ulusal = `1` - `0`)]
    E1_kronik_ay <- ayristir(ulusal3, panel3[, list(ic = sum(w * D)), by = yil])
    stopifnot(abs(E1_kronik_ay$degisim[["ic"]] - E1_kronik$B) < 1e-8)
    E1_kronik_egilim_d <- eyalet_farki(panel3, egilim = TRUE)
    E1_kronik_egilim <- ortalama_model(E1_kronik_egilim_d)
    E1_kronik_egilim_vahsi <- vahsi_ortalama(E1_kronik_egilim_d)
    say("E1.chronic.theta.wild_p", E1_kronik_vahsi, metin = p_yaz(E1_kronik_vahsi))
    say("E1.chronic.national_change", E1_kronik_ay$degisim[["ulusal"]])
    say("E1.chronic.composition_part", E1_kronik_ay$degisim[["bilesim"]])
    say("E1.chronic.births", p3y[eyalet %in% tam3, sum(payda)], 0L)
    E1_kronik_yuzde <- say("E1.chronic.births_percent", 100 * p3y[eyalet %in% tam3, sum(payda)] / kapi_w3[wic < 2L & chronic < 2L, sum(n)], 1L)
    say_model("E1.chronic.trend_deviation", E1_kronik_egilim)
    say("E1.chronic.trend_deviation.wild_p", E1_kronik_egilim_vahsi, metin = p_yaz(E1_kronik_egilim_vahsi))
    say("E1.chronic.trend_deviation.national_crude", E1_kronik_ay$egilimden[["ulusal"]])
    say("E1.chronic.trend_deviation.composition_part", E1_kronik_ay$egilimden[["bilesim"]])
  }
  if (E_VAR[["W4_eyalet_yil_odeme"]]) {
    alan <- w4[, list(bildirmeyen = sum(n[grepl("not reported|not on certificate|unknown|not stated", odeme, ignore.case = TRUE)], na.rm = TRUE) / sum(n, na.rm = TRUE)), by = list(eyalet, yil)]
    alan_hep <- alan[, list(hep = all(bildirmeyen < 0.5)), by = eyalet]
    E1_alan <- lapply(c(hep = TRUE, degil = FALSE), function(h) {
      q <- panel[eyalet %in% alan_hep[hep == h, eyalet]]
      if (uniqueN(q$eyalet) < 3L) return(NULL)
      m <- panel_uydur(q[, w := w / sum(w), by = yil])
      m$vahsi <- vahsi_ortalama(eyalet_farki(q))
      m$dogum <- bilinen_dogum(unique(q$eyalet))
      u <- dcast(p0y[eyalet %in% q$eyalet, list(o = 1000 * sum(var) / sum(payda)), by = list(yil, wic)], yil ~ wic, value.var = "o")[, list(yil, ulusal = `1` - `0`)]
      m$ay <- ayristir(u, q[, list(ic = sum(w * D)), by = yil])
      m
    })
    for (h in names(E1_alan)) if (!is.null(E1_alan[[h]])) {
      kok <- c(hep = "E1.detailed_payment_all_years", degil = "E1.detailed_payment_not_all_years")[[h]]
      say_model(kok, E1_alan[[h]])
      say(paste0(kok, ".states"), E1_alan[[h]]$G, 0L)
      say(paste0(kok, ".births"), E1_alan[[h]]$dogum, 0L)
      say(paste0(kok, ".births_percent"), 100 * E1_alan[[h]]$dogum / BILINEN_TOPLAM, 1L)
      say(paste0(kok, ".wild_p"), E1_alan[[h]]$vahsi, metin = p_yaz(E1_alan[[h]]$vahsi))
      say(paste0(kok, ".national_change"), E1_alan[[h]]$ay$degisim[["ulusal"]])
      say(paste0(kok, ".composition_part"), E1_alan[[h]]$ay$degisim[["bilesim"]])
    }
  }
  csv_yaz(olay_t, file.path(YOL$figur_verileri, "fig2a.csv"))
  csv_yaz(eyalet_degisim[dogum >= EN_KUCUK_HUCRE], file.path(YOL$figur_verileri, "fig2b.csv"))
  log_yaz("E1: theta = ", tahmin_yaz(E1$B, E1$alt, E1$ust), "; eyalet ", E1$G, "; ulusal ham değişim ", sayi_yaz(E1_ay$degisim[["ulusal"]]),
          ", bileşim payı ", sayi_yaz(E1_ay$degisim[["bilesim"]]), "; E2 B = ", sayi_yaz(E2$fark$B))
  if (E1$B >= 0) log_yaz("DUR: theta sıfır ya da pozitif. 2025 tabloları açılmadı, 2025 modeli kurulmadı.")
}
E_DUR <- E_HAZIR && E1$B >= 0
