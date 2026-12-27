TEKRAR <- 9999L
TEKRAR_KRITIK <- 199999L
BLOK <- 6L
EN_BUYUK_GECIKME <- 6L
KPSS_GECIKME <- 6L

ay_terimleri <- function(t) {
  X <- vapply(2:12, function(m) as.numeric(t %% 12L + 1L == m), numeric(length(t)))
  colnames(X) <- paste0("ay", 2:12)
  X
}

terim_kumesi <- function(kume) {
  t <- if (kume == "pre") ON else T_TAKVIM
  X <- cbind(sabit = 1, egim = t - MERKEZ_EGIM, ay_terimleri(t))
  if (kume %in% c("pre", "all", "pandemic")) X <- cbind(X, pandemi = as.numeric(t >= PANDEMI))
  if (kume == "all") {
    g <- as.numeric(t %in% GECIS)
    s <- as.numeric(t %in% GEC)
    X <- cbind(X, gecis = g, gecis_egim = g * (t - mean(GECIS)), gec = s, gec_egim = s * (t - mean(GEC)))
  }
  X
}

arindir <- function(X, Y) qr.resid(qr(X), Y)

benzetim_p <- function(bulunan, sifir, yon = c("ust", "alt")) {
  yon <- match.arg(yon)
  asan <- if (yon == "ust") sum(sifir >= bulunan - 1e-12) else sum(sifir <= bulunan + 1e-12)
  (1 + asan) / (length(sifir) + 1)
}

adf_model <- function(e, q, bas = q + 1L) {
  d <- diff(e)
  i <- bas:length(d)
  Z <- cbind(e[i], if (q > 0L) vapply(seq_len(q), function(j) d[i - j], numeric(length(i))))
  A <- chol2inv(chol(crossprod(Z)))
  b <- A %*% crossprod(Z, d[i])
  ssr <- sum((d[i] - Z %*% b)^2)
  n <- length(i)
  c(t = b[1L] / sqrt(ssr / (n - q - 1L) * A[1L, 1L]), bic = log(ssr / n) + (q + 1L) * log(n) / n)
}
adf_t <- function(e, q, bas = q + 1L) adf_model(e, q, bas)[["t"]]
adf_gecikme <- function(e) which.min(vapply(0:EN_BUYUK_GECIKME, function(q) adf_model(e, q, EN_BUYUK_GECIKME + 1L)[["bic"]], 0)) - 1L

adf_t_sutun <- function(E, q, bas = q + 1L) {
  if (q > 0L) return(apply(E, 2L, adf_t, q = q, bas = bas))
  i <- bas:(nrow(E) - 1L)
  n <- length(i)
  x <- E[i, , drop = FALSE]
  d <- E[i + 1L, , drop = FALSE] - x
  xx <- colSums(x^2)
  b <- colSums(x * d) / xx
  b / sqrt(colSums((d - sweep(x, 2L, b, "*"))^2) / (n - 1L) / xx)
}

adf_secimli <- function(E) {
  d <- diff(E)
  i <- (EN_BUYUK_GECIKME + 1L):nrow(d)
  n <- length(i)
  y <- d[i, , drop = FALSE]
  x <- E[i, , drop = FALSE]
  G <- lapply(seq_len(EN_BUYUK_GECIKME), function(j) d[i - j, , drop = FALSE])
  cikar <- function(a, g) a - sweep(g, 2L, colSums(a * g) / colSums(g^2), "*")
  s <- bic <- matrix(0, ncol(E), EN_BUYUK_GECIKME + 1L)
  for (q in 0:EN_BUYUK_GECIKME) {
    if (q > 0L) {
      y <- cikar(y, G[[q]])
      x <- cikar(x, G[[q]])
      for (j in seq_len(EN_BUYUK_GECIKME - q) + q) G[[j]] <- cikar(G[[j]], G[[q]])
    }
    xx <- colSums(x^2)
    b <- colSums(x * y) / xx
    ssr <- colSums(y^2) - b^2 * xx
    s[, q + 1L] <- b / sqrt(ssr / (n - q - 1L) / xx)
    bic[, q + 1L] <- log(ssr / n) + (q + 1L) * log(n) / n
  }
  list(t = s, q = max.col(-bic, ties.method = "first") - 1L)
}

kpss_ist <- function(E, L = KPSS_GECIKME) {
  E <- as.matrix(E)
  n <- nrow(E)
  v <- colSums(E^2)
  for (j in seq_len(L)) v <- v + 2 * (1 - j / (L + 1)) * colSums(E[(j + 1L):n, , drop = FALSE] * E[seq_len(n - j), , drop = FALSE])
  colSums(apply(E, 2L, cumsum)^2) / (n * v)
}

normal_matris <- function(n, tohum = TOHUM$benzetim) {
  set.seed(tohum)
  matrix(rnorm(n * TEKRAR), n, TEKRAR)
}
yuruyus <- function(n) apply(normal_matris(n), 2L, cumsum)

adf_sinama <- function(y, kume = NULL, q = NULL, X = terim_kumesi(kume)) {
  e <- arindir(X, y)
  bas <- if (is.null(q)) EN_BUYUK_GECIKME + 1L else q + 1L
  if (is.null(q)) q <- adf_gecikme(e)
  s <- adf_t(e, q, bas)
  list(ist = s, q = q, p = benzetim_p(s, adf_t_sutun(arindir(X, yuruyus(length(y))), q, bas), "alt"))
}
kpss_sinama <- function(y, kume = NULL, X = terim_kumesi(kume)) {
  s <- kpss_ist(arindir(X, y))
  list(ist = s, q = KPSS_GECIKME, p = benzetim_p(s, kpss_ist(arindir(X, normal_matris(length(y))))))
}

kural_benzetimi <- function(kume, kayma, gurultu, sure) {
  X <- terim_kumesi(kume)
  n <- nrow(X)
  sinir <- apply(adf_secimli(arindir(X, yuruyus(n)))$t, 2L, quantile, probs = 0.05)
  kpss_sinir <- quantile(kpss_ist(arindir(X, normal_matris(n))), 0.95)
  G <- gurultu * normal_matris(n, TOHUM$blok + 1L)
  W <- apply(normal_matris(n, TOHUM$blok + 2L), 2L, cumsum) / sqrt(sure)
  rbindlist(lapply(names(kayma), function(k) {
    E <- arindir(X, G + kayma[[k]] * W)
    a <- adf_secimli(E)
    red <- a$t[cbind(seq_len(ncol(E)), a$q + 1L)] < sinir[a$q + 1L]
    kpss_red <- kpss_ist(E) > kpss_sinir
    data.table(kume = kume, kayma = k, ss = kayma[[k]], adf = 100 * mean(red), kpss = 100 * mean(kpss_red), duzey = 100 * mean(red & !kpss_red))
  }))
}

aday_aylar <- function(t) t[ceiling(0.15 * length(t)):floor(0.85 * length(t))]
degisim_terimi <- function(t, ay) cbind(duzey = as.numeric(t >= ay), egim_degisimi = pmax(t - ay, 0))

sup_f <- function(X, Y, t, aday) {
  Y <- as.matrix(Y)
  taban <- qr.Q(qr(X))
  kalan <- function(M) M - taban %*% crossprod(taban, M)
  aday <- aday[vapply(aday, function(a) {
    Z <- degisim_terimi(t, a)
    all(colSums(kalan(Z)^2) > 1e-12 * colSums(Z^2))
  }, TRUE)]
  R <- kalan(Y)
  s0 <- colSums(R^2)
  sd <- nrow(X) - ncol(X) - 2L
  en <- rep(-Inf, ncol(Y))
  ay <- rep(NA_integer_, ncol(Y))
  hepsi <- numeric(length(aday))
  for (i in seq_along(aday)) {
    dusus <- colSums(crossprod(qr.Q(qr(kalan(degisim_terimi(t, aday[i])))), R)^2)
    f <- (dusus / 2) / ((s0 - dusus) / sd)
    hepsi[i] <- f[1L]
    yeni_en <- f > en
    en[yeni_en] <- f[yeni_en]
    ay[yeni_en] <- aday[i]
  }
  list(F = en, ay = ay, ilk = hepsi, aday = aday)
}

sup_f_sinama <- function(y, X, t, aday) {
  s <- sup_f(X, y, t, aday)
  e <- arindir(X, y)
  sifir <- sup_f(X, y - e + matrix(e[dairesel_blok(length(y))], length(y)), t, aday)$F
  list(ist = s$F, ay = s$ay, p = benzetim_p(s$F, sifir), hepsi = data.table(ay = s$aday, F = s$ilk))
}

za_sinama <- function(y, X, t) {
  aday <- aday_aylar(t)
  en_iyi <- rbindlist(lapply(aday, function(a) {
    e <- arindir(cbind(X, degisim_terimi(t, a)), y)
    q <- adf_gecikme(e)
    data.table(ay = a, q = q, ist = adf_t(e, q))
  }))
  s <- en_iyi[which.min(ist)]
  Y <- yuruyus(length(y))
  enaz <- rep(Inf, TEKRAR)
  for (a in aday) enaz <- pmin(enaz, adf_t_sutun(arindir(cbind(X, degisim_terimi(t, a)), Y), s$q))
  list(ist = s$ist, q = s$q, ay = s$ay, p = benzetim_p(s$ist, enaz, "alt"))
}

nw_agirlik <- function(L = ESAS_GECIKME) 1 - seq_len(L) / (L + 1)

tasarim <- function(m, tekil = "B") {
  X <- m$tasarim
  n <- nrow(X)
  k <- ncol(X)
  A <- chol2inv(chol(crossprod(X)))
  H <- A %*% t(X)
  rownames(H) <- colnames(X)
  list(X = X, qr = qr(X), H = H, konum = m$konum, uzunluk = m$uzunluk, n = n, k = k, L = m$L)
}

t_benzetim <- function(d, Y, ad = "B", gercek = 0) {
  U <- qr.resid(d$qr, Y)
  h <- d$H[ad, ]
  M <- matrix(0, d$uzunluk, ncol(Y))
  M[d$konum, ] <- h * U
  v <- colSums(M^2)
  w <- nw_agirlik(d$L)
  for (j in seq_along(w)) v <- v + 2 * w[j] * colSums(M[(j + 1L):d$uzunluk, , drop = FALSE] * M[seq_len(d$uzunluk - j), , drop = FALSE])
  (colSums(h * Y) - gercek) / sqrt(v * d$n / (d$n - d$k))
}

wald_f <- function(d, y, adlar) {
  u <- qr.resid(d$qr, y)
  h <- d$H[adlar, , drop = FALSE]
  M <- matrix(0, d$uzunluk, length(adlar))
  M[d$konum, ] <- t(h) * u
  V <- crossprod(M)
  w <- nw_agirlik(d$L)
  for (j in seq_along(w)) {
    G <- crossprod(M[(j + 1L):d$uzunluk, , drop = FALSE], M[seq_len(d$uzunluk - j), , drop = FALSE])
    V <- V + w[j] * (G + t(G))
  }
  b <- drop(h %*% y)
  sum(b * solve(V * d$n / (d$n - d$k), b)) / length(adlar)
}

wald_sinama <- function(d, y, adlar) {
  s <- wald_f(d, y, adlar)
  Y <- normal_matris(d$n)
  sifir <- vapply(seq_len(TEKRAR), function(i) wald_f(d, Y[, i], adlar), 0)
  ssr <- function(X) sum(qr.resid(qr(X), y)^2)
  s0 <- ssr(d$X[, setdiff(colnames(d$X), adlar), drop = FALSE])
  s1 <- ssr(d$X)
  duz <- ((s0 - s1) / length(adlar)) / (s1 / (d$n - d$k))
  list(ist = s, p = benzetim_p(s, sifir), duz_F = duz, duz_p = pf(duz, length(adlar), d$n - d$k, lower.tail = FALSE),
       pay = 100 * (s0 - s1) / s0, sd1 = length(adlar), sd2 = d$n - d$k)
}

dairesel_blok <- function(n, tekrar = TEKRAR, tohum = TOHUM$blok, uzunluk = BLOK) {
  set.seed(tohum)
  adet <- ceiling(n / uzunluk)
  bas <- matrix(sample.int(n, adet * tekrar, replace = TRUE), adet, tekrar)
  i <- bas[rep(seq_len(adet), each = uzunluk), , drop = FALSE] + rep(seq_len(uzunluk) - 1L, adet)
  ((i - 1L) %% n + 1L)[seq_len(n), , drop = FALSE]
}

model_tasarimi <- function(m, y) {
  gir <- which(!is.na(m$artik))
  X <- m$Vuzanti_x
  takvim <- seq_len(length(y)) - 1L
  J <- as.numeric(takvim %in% m$gec)
  X[, "B"] <- J
  if ("lambda" %in% colnames(X)) X[, "lambda"] <- J * (takvim - m$merkez)
  list(tasarim = X[gir, , drop = FALSE], konum = gir, uzunluk = length(y), L = m$L, y = y[gir])
}

benzetim_t <- function(d, tekrar = TEKRAR_KRITIK, dilim = 20000L) {
  set.seed(TOHUM$benzetim)
  unlist(lapply(split(seq_len(tekrar), (seq_len(tekrar) - 1L) %/% dilim), function(i) abs(t_benzetim(d, matrix(rnorm(d$n * length(i)), d$n)))), use.names = FALSE)
}

ek_araliklar <- function(m, y) {
  g <- model_tasarimi(m, y)
  d <- tasarim(g)
  stopifnot(abs(t_benzetim(d, matrix(g$y)) - m$B / m$SE) < 1e-8)
  sifir <- benzetim_t(d)
  kritik <- unname(quantile(sifir, 0.95))
  u <- qr.resid(d$qr, g$y)
  tb <- t_benzetim(d, g$y - u + matrix(u[dairesel_blok(d$n)], d$n), gercek = m$B)
  q <- unname(quantile(tb, c(0.025, 0.975)))
  sonuc <- function(alt, ust, p) replace(m, c("alt", "ust", "p"), list(alt, ust, p))
  list(kritik = kritik, benzetim = sonuc(m$B - kritik * m$SE, m$B + kritik * m$SE, benzetim_p(abs(m$B / m$SE), sifir)),
       blok = sonuc(m$B - q[2L] * m$SE, m$B - q[1L] * m$SE, benzetim_p(abs(m$B / m$SE), abs(tb))))
}

breusch_godfrey <- function(m, y, gecikme) {
  g <- model_tasarimi(m, y)
  u <- numeric(g$uzunluk)
  u[g$konum] <- qr.resid(qr(g$tasarim), g$y)
  Z <- vapply(seq_len(gecikme), function(j) c(numeric(j), u[seq_len(g$uzunluk - j)])[g$konum], numeric(length(g$konum)))
  e <- u[g$konum]
  lm <- length(e) * (1 - sum(qr.resid(qr(cbind(g$tasarim, Z)), e)^2) / sum(e^2))
  list(ist = lm, q = gecikme, p = pchisq(lm, gecikme, lower.tail = FALSE))
}

TS_SERI <- list(participants = seri18$evet, nonparticipants = seri18$hayir, gap = seri18$fark)
TS_AY <- paste0("ay", 2:12)
TS_mevsim <- lapply(TS_SERI, function(y) {
  m <- kts(y)
  g <- model_tasarimi(m, y)
  c(wald_sinama(tasarim(g), g$y, TS_AY), list(genlik = diff(range(c(0, m$katsayi[TS_AY])))))
})
TS_gec_ay <- setNames(lapply(2:12, function(a) {
  force(a)
  function(x) as.numeric(x %in% GEC) * (as.numeric(x %% 12L + 1L == a) - mean(GEC %% 12L + 1L == a))
}), paste0("gec_ay", 2:12))
TS_kararli_m <- kts(seri18$fark, ek = TS_gec_ay)
TS_kararli_g <- model_tasarimi(TS_kararli_m, seri18$fark)
TS_kararli <- wald_sinama(tasarim(TS_kararli_g), TS_kararli_g$y, names(TS_gec_ay))
TS_aysiz <- kts(seri18$fark, ay_terimi = FALSE)

TS_fark_on <- seri18$fark[ON + 1L]
TS_adf <- list(pre = adf_sinama(TS_fark_on, "pre"), pre_4lags = adf_sinama(TS_fark_on, "pre", 4L), all = adf_sinama(seri18$fark, "all"), all_4lags = adf_sinama(seri18$fark, "all", 4L),
               nobreak = adf_sinama(seri18$fark, "nobreak"))
TS_kpss <- list(pre = kpss_sinama(TS_fark_on, "pre"), all = kpss_sinama(seri18$fark, "all"), nobreak = kpss_sinama(seri18$fark, "nobreak"))
TS_KURAL_SURE <- P0$merkez - max(ON)
TS_kural <- rbindlist(lapply(c("pre", "all"), kural_benzetimi, kayma = c(none = 0, half = abs(P0$B) / 2, full = abs(P0$B)),
                             gurultu = sqrt(sum(P0$artik^2, na.rm = TRUE) / P0$sd), sure = TS_KURAL_SURE))
TS_za <- za_sinama(seri18$fark, terim_kumesi("nobreak"), T_TAKVIM)
TS_on_aday <- aday_aylar(ON)
TS_on <- sup_f_sinama(TS_fark_on, terim_kumesi("pre"), ON, TS_on_aday)
TS_bg <- list(lag6 = breusch_godfrey(P0, seri18$fark, 6L), lag12 = breusch_godfrey(P0, seri18$fark, 12L))
TS_aralik <- list(P0 = ek_araliklar(P0, seri18$fark))
if (E_HAZIR) {
  TS_aralik$E2 <- ek_araliklar(E2$fark, aylik_e$fark)
  TS_adf$within_state_pre <- adf_sinama(aylik_e$fark[ON + 1L], "pre")
  TS_kpss$within_state_pre <- kpss_sinama(aylik_e$fark[ON + 1L], "pre")
}
if (V1_VAR) TS_aralik$V1 <- ek_araliklar(V1, v1_seri$fark)

ay_adi <- function(t) paste(month.name[t %% 12L + 1L], 2016L + t %/% 12L)
say_sinama <- function(kok, x, basamak = 2L) {
  say(paste0(kok, ".stat"), x$ist, basamak)
  if (!is.null(x$q)) say(paste0(kok, ".lags"), x$q, 0L)
  say(paste0(kok, ".p"), x$p, metin = p_yaz(x$p))
}
for (g in names(TS_mevsim)) {
  say(paste0("TS.season.", g, ".F"), TS_mevsim[[g]]$ist)
  say(paste0("TS.season.", g, ".p"), TS_mevsim[[g]]$p, metin = p_yaz(TS_mevsim[[g]]$p))
  say(paste0("TS.season.", g, ".share"), TS_mevsim[[g]]$pay, 0L)
  say(paste0("TS.season.", g, ".month_range"), TS_mevsim[[g]]$genlik)
}
say("TS.season.stability.joint_F", TS_kararli$ist)
say("TS.season.stability.joint_p", TS_kararli$p, metin = p_yaz(TS_kararli$p))
say_model("TS.season.stability", TS_kararli_m)
say_model("TS.no_month", TS_aysiz)
for (k in names(TS_adf)) say_sinama(paste0("TS.adf.", k), TS_adf[[k]])
for (k in names(TS_kpss)) say_sinama(paste0("TS.kpss.", k), TS_kpss[[k]], 3L)
say("TS.rule.months", TS_KURAL_SURE, 0L)
for (i in seq_len(nrow(TS_kural))) {
  kok <- paste0("TS.rule.", TS_kural$kume[i], ".", TS_kural$kayma[i])
  say(paste0(kok, ".drift_sd"), TS_kural$ss[i])
  say(paste0(kok, ".adf_rejects"), TS_kural$adf[i], 0L)
  say(paste0(kok, ".kpss_rejects"), TS_kural$kpss[i], 0L)
  say(paste0(kok, ".levels"), TS_kural$duzey[i], 0L)
}
say_sinama("TS.za", TS_za)
say("TS.za.month", TS_za$ay, metin = ay_adi(TS_za$ay))
say("TS.pre_stability.F", TS_on$ist)
say("TS.pre_stability.month", TS_on$ay, metin = ay_adi(TS_on$ay))
say("TS.pre_stability.p", TS_on$p, metin = p_yaz(TS_on$p))
for (k in names(TS_bg)) say_sinama(paste0("TS.bg.", k), TS_bg[[k]])
for (k in names(TS_aralik)) {
  kok <- if (k == "P0") "TS.inference" else paste0("TS.inference.", k)
  say(paste0(kok, ".critical_value"), TS_aralik[[k]]$kritik)
  if (k != "P0") for (y in c("benzetim", "blok")) {
    ad <- paste0(kok, c(benzetim = ".simcrit", blok = ".block")[[y]])
    say_aralik(paste0(ad, ".ci95"), TS_aralik[[k]][[y]]$alt, TS_aralik[[k]][[y]]$ust)
    say(paste0(ad, ".p"), TS_aralik[[k]][[y]]$p, metin = p_yaz(TS_aralik[[k]][[y]]$p))
  }
}
if (E_HAZIR) say_aralik("TS.inference.E2.uncorrected.ci95", E2_duz$alt, E2_duz$ust)

for (y in c("benzetim", "blok")) {
  k <- c(benzetim = "TS.inference.simcrit", blok = "TS.inference.block")[[y]]
  x <- TS_aralik$P0[[y]]
  duyarlilik <- rbind(duyarlilik, data.table(kod = k, olcek = "per1000", B = x$B, SE = x$SE, alt = x$alt, ust = x$ust, p = x$p, ay = x$n, on_ay = 63L, pandemi_ay = 13L, gecikme = x$L, sd = x$sd))
  say(paste0(k, ".B"), x$B)
  say_aralik(paste0(k, ".ci95"), x$alt, x$ust)
  say(paste0(k, ".p"), x$p, metin = p_yaz(x$p))
}
csv_yaz(duyarlilik, file.path(YOL$figur_verileri, "duyarlilik.csv"))

TS_stl <- rbindlist(lapply(names(TS_SERI), function(g) {
  x <- stats::stl(ts(TS_SERI[[g]], start = c(2016, 1), frequency = 12), s.window = "periodic", robust = TRUE)$time.series
  data.table(series = g, month = AYLAR, t = T_TAKVIM, observed = TS_SERI[[g]], trend = as.numeric(x[, "trend"]), seasonal = as.numeric(x[, "seasonal"]), remainder = as.numeric(x[, "remainder"]))
}))
csv_yaz(TS_stl, file.path(YOL$figur_verileri, "decomposition.csv"))
log_yaz("TS tamam: ay terimleri fark için p = ", p_yaz(TS_mevsim$gap$p), "; ADF ön dönem ", sayi_yaz(TS_adf$pre$ist), ", bütün aylar ", sayi_yaz(TS_adf$all$ist),
        "; benzetimli aralık ", aralik_yaz(TS_aralik$P0$benzetim$alt, TS_aralik$P0$benzetim$ust), ", blok bootstrap ", aralik_yaz(TS_aralik$P0$blok$alt, TS_aralik$P0$blok$ust))
