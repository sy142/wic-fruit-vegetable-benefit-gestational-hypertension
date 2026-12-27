AY_SAYISI <- 108L
T_TAKVIM <- 0:(AY_SAYISI - 1L)
ON <- 0:62
GECIS <- 63:78
GEC <- 79:107
MERKEZ_EGIM <- 49
PANDEMI <- 50L
ESAS_GECIKME <- 6L

AYLAR <- sprintf("%d-%02d", rep(2016:2024, each = 12), rep(1:12, 9))
ay_sirasi <- function(ay) (as.integer(substr(ay, 1, 4)) - 2016L) * 12L + as.integer(substr(ay, 6, 7)) - 1L

nw_takvim <- function(X, u, konum, uzunluk, L) {
  k <- ncol(X)
  n <- nrow(X)
  skor <- matrix(0, uzunluk, k)
  skor[konum + 1L, ] <- X * u
  S <- crossprod(skor)
  if (L > 0) for (j in seq_len(L)) {
    G <- crossprod(skor[(j + 1L):uzunluk, , drop = FALSE], skor[1L:(uzunluk - j), , drop = FALSE])
    S <- S + (1 - j / (L + 1)) * (G + t(G))
  }
  A <- solve(crossprod(X))
  A %*% S %*% A * n / (n - k)
}

kts <- function(y, on = ON, gec = GEC, egim = TRUE, pandemi = TRUE, gec_egim = TRUE, pandemi_egim = FALSE,
                ek = NULL, cikar = integer(), L = ESAS_GECIKME, ay_terimi = TRUE) {
  uzunluk <- length(y)
  takvim <- 0:(uzunluk - 1L)
  gir <- setdiff(sort(c(on, gec)), cikar)
  if (anyNA(y[gir + 1L])) stop("Modele giren ayda eksik değer var.")
  J <- as.numeric(takvim %in% gec)
  merkez <- mean(setdiff(gec, cikar))
  ay <- takvim %% 12L + 1L
  X <- cbind(sabit = 1)
  X <- X[rep(1, uzunluk), , drop = FALSE]
  if (egim) X <- cbind(X, egim = takvim - MERKEZ_EGIM)
  if (ay_terimi) {
    for (m in 2:12) X <- cbind(X, as.numeric(ay == m))
    colnames(X)[(ncol(X) - 10L):ncol(X)] <- paste0("ay", 2:12)
  }
  if (pandemi) X <- cbind(X, pandemi = as.numeric(takvim >= PANDEMI))
  if (pandemi_egim) X <- cbind(X, pandemi_egim = pmax(takvim - PANDEMI, 0))
  if (!is.null(ek)) for (ad in names(ek)) X <- cbind(X, ek[[ad]](takvim))
  if (!is.null(ek)) colnames(X)[(ncol(X) - length(ek) + 1L):ncol(X)] <- names(ek)
  if (gec_egim) X <- cbind(X, lambda = J * (takvim - merkez))
  X <- cbind(X, B = J)
  Xg <- X[gir + 1L, , drop = FALSE]
  yg <- y[gir + 1L]
  n <- nrow(Xg)
  k <- ncol(Xg)
  if (qr(Xg)$rank < k) stop("Tasarım matrisi tam ranklı değil.")
  b <- drop(solve(crossprod(Xg), crossprod(Xg, yg)))
  names(b) <- colnames(Xg)
  u <- drop(yg - Xg %*% b)
  V <- nw_takvim(Xg, u, gir, uzunluk, L)
  dimnames(V) <- list(colnames(Xg), colnames(Xg))
  sd <- n - k
  B <- b[["B"]]
  SE <- sqrt(V["B", "B"])
  SE_duz <- sqrt(sum(u^2) / sd * solve(crossprod(Xg))["B", "B"])
  q <- qt(0.975, sd)
  dis <- Xg[, colnames(Xg) != "B", drop = FALSE]
  ry <- lm.fit(dis, yg)$residuals
  rx <- lm.fit(dis, Xg[, "B"])$residuals
  artik <- rep(NA_real_, uzunluk)
  artik[gir + 1L] <- u
  uyum <- drop(X %*% b)
  karsi <- X
  karsi[, colnames(karsi) %in% c("B", "lambda")] <- 0
  list(B = B, SE = SE, SE_duz = SE_duz, alt = B - q * SE, ust = B + q * SE, p = 2 * pt(-abs(B / SE), sd), n = n, k = k, sd = sd,
       katsayi = b, V = V, artik = artik, uyum = uyum, uzanti = drop(karsi %*% b), Vuzanti_x = karsi,
       kismi_r = cor(ry, rx), merkez = merkez, L = L, on = setdiff(on, cikar), gec = setdiff(gec, cikar), rank = qr(Xg)$rank)
}

nokta_sapma <- function(m, t0) {
  h <- t0 - m$merkez
  b <- m$katsayi[["B"]] + h * m$katsayi[["lambda"]]
  se <- sqrt(m$V["B", "B"] + h^2 * m$V["lambda", "lambda"] + 2 * h * m$V["B", "lambda"])
  q <- qt(0.975, m$sd)
  list(B = b, SE = se, alt = b - q * se, ust = b + q * se, p = 2 * pt(-abs(b / se), m$sd))
}

duzeltmesiz <- function(m) {
  q <- qt(0.975, m$sd)
  m$SE <- m$SE_duz
  m$alt <- m$B - q * m$SE
  m$ust <- m$B + q * m$SE
  m$p <- 2 * pt(-abs(m$B / m$SE), m$sd)
  m$L <- NA_integer_
  m
}

donem_duzeyi <- function(s, on = ON, gec = GEC) {
  lapply(c(evet = "evet", hayir = "hayir", fark = "fark"), function(k) c(once = mean(s[[k]][on + 1L]), sonra = mean(s[[k]][gec + 1L])))
}

en_kucuk_sapma <- function(m, guc = 0.80) (qt(0.975, m$sd) + qt(guc, m$sd)) * m$SE

standart_agirlik <- function(h, tabaka, payda = "n") {
  w <- h[t < 48L, list(a = sum(get(payda))), by = tabaka]
  w[, a := a / sum(a)]
  w[]
}

seri_kur <- function(h, pay, payda, tabaka = NULL, agirlik = NULL) {
  if (is.null(tabaka)) {
    x <- h[, list(o = 1000 * sum(get(pay)) / sum(get(payda))), by = list(t, wic)]
  } else {
    if (is.null(agirlik)) agirlik <- standart_agirlik(h, tabaka)
    x <- h[, list(pay = sum(get(pay)), payda = sum(get(payda))), by = c("t", "wic", tabaka)]
    if (any(x$payda <= 0)) stop("Boş tabaka var.")
    x <- merge(x, agirlik, by = tabaka)
    x <- x[, list(o = 1000 * sum(a * pay / payda), w = sum(a)), by = list(t, wic)]
    if (any(abs(x$w - 1) > 1e-10)) stop("Ağırlık toplamı 1 değil.")
  }
  g <- dcast(x, t ~ wic, value.var = "o")
  setnames(g, c("0", "1"), c("hayir", "evet"))
  setorder(g, t)
  g[, fark := evet - hayir]
  g[]
}
