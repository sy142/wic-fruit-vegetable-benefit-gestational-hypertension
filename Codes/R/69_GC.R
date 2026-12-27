GC_GECIKMELER <- c(1L, 2L, 3L, 4L, 6L)
GC_EN_COK <- 6L
GC_EK <- 1L
GC_LB <- 12L
GC_YON <- list(share_to_gap = c(sonuc = 1L, once = 2L), gap_to_share = c(sonuc = 2L, once = 1L))

GC_pay <- 100 * akis$wic_y / (akis$wic_y + akis$wic_n)
GC_Z <- cbind(gap = seri18$fark, share = GC_pay)
GC_D <- terim_kumesi("all")

GC_fark_terim <- cbind(sabit = 1, ay_terimleri(T_TAKVIM[-1L]))
GC_derece <- list(
  adf = list(all = adf_sinama(GC_pay, "all"), nobreak = adf_sinama(GC_pay, "nobreak"), difference = adf_sinama(diff(GC_pay), X = GC_fark_terim)),
  kpss = list(all = kpss_sinama(GC_pay, "all"), nobreak = kpss_sinama(GC_pay, "nobreak"), difference = kpss_sinama(diff(GC_pay), X = GC_fark_terim)))

vektor_ar <- function(Z, D, gecikme, bas = gecikme) {
  i <- (bas + 1L):nrow(Z)
  X <- cbind(D[i, , drop = FALSE], do.call(cbind, lapply(seq_len(gecikme), function(j) Z[i - j, , drop = FALSE])))
  q <- qr(X)
  if (q$rank < ncol(X)) stop("VAR tasarımı tam ranklı değil.")
  U <- qr.resid(q, Z[i, , drop = FALSE])
  list(B = qr.coef(q, Z[i, , drop = FALSE]), U = U, A = chol2inv(qr.R(q)), n = length(i), k = ncol(X), kd = ncol(D), gecikme = gecikme, logdet = log(det(crossprod(U) / length(i))))
}
oncelik_wald <- function(m, p, yon) {
  j <- m$kd + 2L * (seq_len(p) - 1L) + yon[["once"]]
  b <- m$B[j, yon[["sonuc"]]]
  s2 <- sum(m$U[, yon[["sonuc"]]]^2) / (m$n - m$k)
  sum(b * solve(m$A[j, j, drop = FALSE] * s2, b))
}

oncelik_bootstrap <- function(Z, D, p, yon, m) {
  g <- p + GC_EK
  n <- nrow(Z)
  i <- (g + 1L):n
  X <- cbind(D[i, , drop = FALSE], do.call(cbind, lapply(seq_len(g), function(j) Z[i - j, , drop = FALSE])))
  B <- m$B
  U <- m$U
  kisit <- m$kd + 2L * (seq_len(p) - 1L) + yon[["once"]]
  q <- qr(X[, -kisit, drop = FALSE])
  B[, yon[["sonuc"]]] <- 0
  B[-kisit, yon[["sonuc"]]] <- qr.coef(q, Z[i, yon[["sonuc"]]])
  U[, yon[["sonuc"]]] <- qr.resid(q, Z[i, yon[["sonuc"]]])
  set.seed(TOHUM$blok)
  cek <- matrix(sample.int(length(i), length(i) * TEKRAR, replace = TRUE), length(i))
  sabit <- D %*% B[seq_len(m$kd), ]
  S <- list(matrix(Z[, 1L], n, TEKRAR), matrix(Z[, 2L], n, TEKRAR))
  for (t in i) {
    yeni_deger <- lapply(1:2, function(e) {
      x <- sabit[t, e] + U[cek[t - g, ], e]
      for (j in seq_len(g)) for (h in 1:2) x <- x + B[m$kd + 2L * (j - 1L) + h, e] * S[[h]][t - j, ]
      x
    })
    for (e in 1:2) S[[e]][t, ] <- yeni_deger[[e]]
  }
  qd <- qr(D[i, , drop = FALSE])
  y <- qr.resid(qd, S[[yon[["sonuc"]]]][i, ])
  L <- unlist(lapply(seq_len(g), function(j) lapply(1:2, function(h) qr.resid(qd, S[[h]][i - j, ]))), recursive = FALSE)
  K <- 2L * g
  capraz <- array(0, c(K, K, TEKRAR))
  for (a in seq_len(K)) for (b in a:K) capraz[a, b, ] <- capraz[b, a, ] <- colSums(L[[a]] * L[[b]])
  ly <- vapply(L, function(x) colSums(x * y), numeric(TEKRAR))
  yy <- colSums(y^2)
  j <- 2L * (seq_len(p) - 1L) + yon[["once"]]
  sifir <- vapply(seq_len(TEKRAR), function(r) {
    A <- solve(capraz[, , r])
    b <- drop(A %*% ly[r, ])
    s2 <- (yy[r] - sum(b * ly[r, ])) / (length(i) - ncol(D) - K)
    sum(b[j] * solve(A[j, j, drop = FALSE] * s2, b[j]))
  }, 0)
  benzetim_p(oncelik_wald(m, p, yon), sifir)
}

oncelik_sinamasi <- function(Z, D, p) {
  m <- vektor_ar(Z, D, p + GC_EK)
  yonler <- lapply(GC_YON, function(y) {
    w <- oncelik_wald(m, p, y)
    list(ist = w, p_asimptotik = pchisq(w, p, lower.tail = FALSE), p = oncelik_bootstrap(Z, D, p, y, m))
  })
  lb <- lapply(c(gap = 1L, share = 2L), function(e) stats::Box.test(m$U[, e], lag = GC_LB, type = "Ljung-Box"))
  c(yonler, list(lb = lapply(lb, function(x) list(ist = unname(x$statistic), p = x$p.value)), n = m$n, p = p, model = m))
}

GC_olcut <- rbindlist(lapply(seq_len(GC_EN_COK), function(p) {
  m <- vektor_ar(GC_Z, GC_D, p, GC_EN_COK)
  data.table(p = p, aic = m$logdet + 2 * 2 * m$k / m$n, bic = m$logdet + log(m$n) * 2 * m$k / m$n)
}))
GC_bic <- GC_olcut[which.min(bic), p]
GC_aic <- GC_olcut[which.min(aic), p]
GC_lb_uygun <- vapply(seq_len(GC_EN_COK), function(p) {
  m <- vektor_ar(GC_Z, GC_D, p + GC_EK)
  all(apply(m$U, 2L, function(u) stats::Box.test(u, lag = GC_LB, type = "Ljung-Box")$p.value) > 0.05)
}, TRUE)
GC_p <- which(seq_len(GC_EN_COK) >= GC_bic & GC_lb_uygun)[1L]
if (is.na(GC_p) || !(GC_p %in% GC_GECIKMELER)) stop("Kullanılacak gecikme tablodaki gecikmelerin dışında.")

GC_sonuc <- lapply(setNames(GC_GECIKMELER, paste0("p", GC_GECIKMELER)), function(p) oncelik_sinamasi(GC_Z, GC_D, p))
GC_fourier_terim <- lapply(1:3, function(k) {
  x <- 2 * pi * k * (T_TAKVIM + 1) / AY_SAYISI
  cbind(terim_kumesi("nobreak"), sinus = sin(x), kosinus = cos(x))
})
GC_k <- which.min(vapply(GC_fourier_terim, function(D) vektor_ar(GC_Z, D, GC_p + GC_EK)$logdet, 0))
GC_fourier <- oncelik_sinamasi(GC_Z, GC_fourier_terim[[GC_k]], GC_p)

for (t in names(GC_derece)) for (k in names(GC_derece[[t]])) say_sinama(paste0("GC.share.", t, ".", k), GC_derece[[t]][[k]], if (t == "kpss") 3L else 2L)
say("GC.share.january2016", GC_pay[1L])
say("GC.share.lowest", min(GC_pay))
say("GC.share.lowest_month", T_TAKVIM[which.min(GC_pay)], metin = ay_adi(T_TAKVIM[which.min(GC_pay)]))
say("GC.share.december2024", GC_pay[AY_SAYISI])
say("GC.lag.bic", GC_bic, metin = SOZCUK[GC_bic + 1L])
say("GC.lag.aic", GC_aic, metin = SOZCUK[GC_aic + 1L])
say("GC.lag.used", GC_p, metin = SOZCUK[GC_p + 1L])
say_oncelik <- function(kok, x) {
  for (y in names(GC_YON)) {
    say(paste0(kok, ".", y, ".wald"), x[[y]]$ist)
    say(paste0(kok, ".", y, ".p_asymptotic"), x[[y]]$p_asimptotik, metin = p_yaz(x[[y]]$p_asimptotik))
    say(paste0(kok, ".", y, ".p"), x[[y]]$p, metin = p_yaz(x[[y]]$p))
  }
  for (e in names(x$lb)) say(paste0(kok, ".residual_autocorrelation.", e, ".p"), x$lb[[e]]$p, metin = p_yaz(x$lb[[e]]$p))
  say(paste0(kok, ".months"), x$n, 0L)
}
for (k in names(GC_sonuc)) say_oncelik(paste0("GC.", k), GC_sonuc[[k]])
say_oncelik("GC.used", GC_sonuc[[paste0("p", GC_p)]])
say_oncelik("GC.fourier", GC_fourier)
say("GC.fourier.frequency", GC_k, 0L)
GC_ilk <- with(GC_sonuc$p1$model, c(B = B[kd + 2L, 1L], SE = sqrt(A[kd + 2L, kd + 2L] * sum(U[, 1L]^2) / (n - k))))
say("GC.p1.share_lag1.estimate", GC_ilk[["B"]])
say("GC.p1.share_lag1.SE", GC_ilk[["SE"]])
log_yaz("GC tamam: gecikme ", GC_p, " (BIC ", GC_bic, ", AIC ", GC_aic, "); katılım → fark p = ", p_yaz(GC_sonuc[[paste0("p", GC_p)]]$share_to_gap$p),
        ", fark → katılım p = ", p_yaz(GC_sonuc[[paste0("p", GC_p)]]$gap_to_share$p))
