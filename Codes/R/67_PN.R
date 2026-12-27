if (!E_HAZIR) {
  log_yaz("PN atlandı: eyalet tabloları yok")
} else {
  CIPS_TEKRAR <- 4999L
  CIPS_SINIR <- c(-6.42, 1.70)

  cd_sinama <- function(M) {
    r <- cor(M)
    N <- ncol(M)
    s <- sqrt(2 * nrow(M) / (N * (N - 1))) * sum(r[upper.tri(r)])
    list(ist = s, p = 2 * pnorm(-abs(s)), ortalama = mean(r[upper.tri(r)]), N = N, T = nrow(M))
  }
  genis_matris <- function(d, zaman, deger) {
    x <- dcast(d, as.formula(paste(zaman, "~ eyalet")), value.var = deger)
    as.matrix(x[, -1L])
  }

  cips <- function(G, X, p) {
    n <- nrow(G)
    N <- ncol(G)
    i <- (p + 1L):(n - 1L)
    D <- G[-1L, , drop = FALSE] - G[-n, , drop = FALSE]
    ort <- rowMeans(G)
    d_ort <- diff(ort)
    q <- qr(cbind(X[i + 1L, , drop = FALSE], ort[i], vapply(0:p, function(j) d_ort[i - j], numeric(length(i)))))
    y <- qr.resid(q, D[i, , drop = FALSE])
    Z <- c(list(qr.resid(q, G[i, , drop = FALSE])), lapply(seq_len(p), function(j) qr.resid(q, D[i - j, , drop = FALSE])))
    m <- p + 1L
    capraz <- array(0, c(m, m, N))
    for (a in seq_len(m)) for (b in a:m) capraz[a, b, ] <- capraz[b, a, ] <- colSums(Z[[a]] * Z[[b]])
    zy <- vapply(Z, function(z) colSums(z * y), numeric(N))
    yy <- colSums(y^2)
    sd <- length(i) - q$rank - m
    t_ist <- vapply(seq_len(N), function(k) {
      A <- solve(capraz[, , k])
      b <- A %*% zy[k, ]
      b[1L] / sqrt((yy[k] - sum(b * zy[k, ])) / sd * A[1L, 1L])
    }, 0)
    mean(pmin(pmax(t_ist, CIPS_SINIR[1L]), CIPS_SINIR[2L]))
  }
  cips_sinama <- function(G, X, p) {
    s <- cips(G, X, p)
    set.seed(TOHUM$benzetim)
    sifir <- vapply(seq_len(CIPS_TEKRAR), function(r) {
      E <- matrix(rnorm(length(G)), nrow(G)) + rnorm(nrow(G))
      cips(apply(E, 2L, cumsum), X, p)
    }, 0)
    list(ist = s, q = p, p = benzetim_p(s, sifir, "alt"), sinir1 = unname(quantile(sifir, 0.01)), sinir5 = unname(quantile(sifir, 0.05)))
  }

  PN_panel <- copy(panel)
  setorder(PN_panel, eyalet, yil)
  PN_model <- panel_uydur(PN_panel)
  PN_panel[, artik := as.numeric(resid(PN_model$model))]
  PN_cd <- list(
    annual.participants = cd_sinama(genis_matris(p0y[eyalet %in% tam_eyalet & wic == 1L], "yil", "oran")),
    annual.nonparticipants = cd_sinama(genis_matris(p0y[eyalet %in% tam_eyalet & wic == 0L], "yil", "oran")),
    annual.raw = cd_sinama(genis_matris(PN_panel, "yil", "D")),
    annual.resid = cd_sinama(genis_matris(PN_panel, "yil", "artik")))

  PN_yil <- PN_panel[, list(D = sum(w * D)), keyby = yil]
  PN_yil_m <- summary(lm(D ~ son + y21 + y22, PN_yil[, list(D, son = as.numeric(yil >= 2023), y21 = as.numeric(yil == 2021), y22 = as.numeric(yil == 2022))]))
  PN_yil_tek <- with(list(b = PN_yil_m$coefficients["son", ], sd = PN_yil_m$df[2L]),
                     list(B = b[["Estimate"]], SE = b[["Std. Error"]], alt = b[["Estimate"]] - qt(0.975, sd) * b[["Std. Error"]],
                          ust = b[["Estimate"]] + qt(0.975, sd) * b[["Std. Error"]], p = b[["Pr(>|t|)"]], sd = sd))
  stopifnot(abs(PN_yil_tek$B - E1$B) < 1e-8)

  PN_iki_yon <- local({
    d <- PN_panel
    g <- match(d$eyalet, unique(d$eyalet))
    X <- cbind(son = as.numeric(d$yil >= 2023), y21 = as.numeric(d$yil == 2021), y22 = as.numeric(d$yil == 2022))
    X <- (X - (rowsum(X * d$w, g) / as.vector(rowsum(d$w, g)))[g, ]) * sqrt(d$w)
    skor <- drop(X %*% solve(crossprod(X))[, "son"]) * d$artik * sqrt(d$w)
    v <- c(eyalet = sum(rowsum(skor, d$eyalet)^2), yil = sum(rowsum(skor, d$yil)^2), hucre = sum(skor^2))
    carpan <- (nrow(d) - 1) / (nrow(d) - ncol(X) - 1)
    stopifnot(abs(sqrt(v[["eyalet"]] * carpan * E1$G / (E1$G - 1)) - E1$SE) < 1e-8)
    K <- min(E1$G, uniqueN(d$yil))
    ham <- sqrt(v[["eyalet"]] + v[["yil"]] - v[["hucre"]])
    se <- ham * sqrt(carpan * K / (K - 1))
    q <- qt(0.975, K - 1)
    list(B = E1$B, SE = se, SE_ham = ham, alt = E1$B - q * se, ust = E1$B + q * se, p = 2 * pt(-abs(E1$B / se), K - 1), sd = K - 1)
  })

  PN_aylik <- dcast(p2a[eyalet %in% tam_ay], eyalet + t ~ wic, value.var = "oran")[, list(eyalet, t, fark = `1` - `0`)]
  PN_G <- genis_matris(PN_aylik, "t", "fark")
  PN_artik <- apply(PN_G, 2L, function(y) kts(y)$artik)
  PN_cd$monthly.raw <- cd_sinama(PN_G)
  PN_cd$monthly.resid <- cd_sinama(PN_artik[complete.cases(PN_artik), ])
  PN_cips <- lapply(c(lag1 = 1L, lag3 = 3L), function(p) cips_sinama(PN_G[ON + 1L, ], terim_kumesi("pre"), p))

  for (k in names(PN_cd)) {
    kok <- paste0("PN.cd.", k)
    say(paste0(kok, ".stat"), PN_cd[[k]]$ist)
    say(paste0(kok, ".p"), PN_cd[[k]]$p, metin = p_yaz(PN_cd[[k]]$p))
    say(paste0(kok, ".mean_correlation"), PN_cd[[k]]$ortalama)
  }
  say_model("PN.year_unit", PN_yil_tek)
  say("PN.year_unit.df", PN_yil_tek$sd, 0L)
  say_model("PN.two_way", PN_iki_yon)
  say("PN.two_way.SE_without_small_sample_factor", PN_iki_yon$SE_ham)
  say("PN.two_way.df", PN_iki_yon$sd, 0L)
  cips_p <- function(p) if (p < 0.01) "<0.01" else p_yaz(p)
  for (k in names(PN_cips)) {
    say(paste0("PN.cips.", k, ".stat"), PN_cips[[k]]$ist)
    say(paste0("PN.cips.", k, ".p"), PN_cips[[k]]$p, metin = cips_p(PN_cips[[k]]$p))
    say(paste0("PN.cips.", k, ".critical_1percent"), PN_cips[[k]]$sinir1)
  }
  PN_cips_p <- max(vapply(PN_cips, `[[`, 0, "p"))
  say("PN.cips.p", PN_cips_p, metin = cips_p(PN_cips_p))
  log_yaz("PN tamam: CD yıllık fark ", sayi_yaz(PN_cd$annual.raw$ist), ", artık ", sayi_yaz(PN_cd$annual.resid$ist), "; yıl tek gözlem ",
          tahmin_yaz(PN_yil_tek$B, PN_yil_tek$alt, PN_yil_tek$ust), "; CIPS ", paste(vapply(PN_cips, function(x) sayi_yaz(x$ist), ""), collapse = " ve "))
}
