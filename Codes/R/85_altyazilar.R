dogum_108 <- say_n(hucre[, sum(n)])
dogum_92 <- say_n(hucre[t %in% model_ay, sum(n)])
ANA_SEKIL <- c("design", "decomposition", "rates", "states")
EK_SEKIL <- c("sensitivity", "diagnostics")
SEKIL_NO <- c(numarala(ANA_SEKIL, "Figure "), numarala(EK_SEKIL, "Figure S"))
altyazi <- list(
  design = paste0("Design of the study. ",
         "(a) Monthly fruit and vegetable benefit for pregnant WIC participants and the periods of the analysis. ",
         "The preperiod and the late period enter the primary model, and the transition period does not. ",
         "The vertical line marks March 2020, from which the model allows a separate level. ",
         "The bar is a 40-week pregnancy that ended in August 2022 and began after the amount had reached $", sayi_yaz(SAYILAR$liste[["P0.benefit.from_october2021"]]$value, 0L), ". ",
         "The amount is shown until September 2025 and does not enter the model. ",
         "(b) Data, comparison, and analyses, with the hypothesis that each analysis tests. ",
         "BMI, body mass index; CDC WONDER, the online database of the Centers for Disease Control and Prevention; H, hypothesis; ", trimws(WIC_ACIK)),
  rates = paste0("Recorded gestational hypertension among WIC participants and nonparticipants with Medicaid-financed singleton births and the monthly fruit and vegetable benefit, United States, 2016", YARIM_CIZGI, "2024. ",
         "(a) Monthly rates of recorded gestational hypertension (including preeclampsia), standardized for age, live-birth order, and body mass index. ",
         "(b) Monthly gap (participants minus nonparticipants) with the primary model. The solid line is the model fit and the dashed line is the prior trend extended, both averaged over calendar months. ",
         "The light band is the 95% confidence interval of the extended trend, and the arrow marks the mean deviation from the prior trend at the center of the late period. ",
         "The model includes a level from March 2020. ",
         "(c) National monthly amount of the benefit for pregnant participants. No single national amount applied in April", YARIM_CIZGI, "May 2021. ",
         "The gray area is the transition period (April 2021", YARIM_CIZGI, "July 2022), which is not in the model. ",
         "The unit is the month: ", length(T_TAKVIM), " months with ", dogum_108, " births, of which ", P0$n, " months with ", dogum_92, " births are in the model. ", trimws(WIC_ACIK)),
  states = if (E_HAZIR) paste0(
    "Within-state gap in recorded gestational hypertension between WIC participants and nonparticipants with Medicaid-financed singleton births, United States, 2016", YARIM_CIZGI, if (V1_VAR) "2025. " else "2024. ",
    "Rates are crude, and the gap is participants minus nonparticipants. ",
    "(a) Annual within-state gap relative to 2019. Vertical lines are 95% confidence intervals from standard errors clustered by state, and the gray area marks 2021 and 2022, the calendar years that contain the transition period. ",
    if (V1_VAR) paste0("The open marker is 2025, estimated in the ", say_n(length(v1_eyalet)), " states ", V1_EYALET_TANIMI, ". In these states the value for 2024 is ", sayi_yaz(coef(o25m)[["yil_f2024"]]), ". ") else "",
    "(b) Change in the mean within-state gap from 2016", YARIM_CIZGI, "2020 to 2023", YARIM_CIZGI, "2024 in each state, in order of the change. The area of the marker increases with the number of births, and the dashed line is the weighted mean change (", sayi_yaz(E1$B), "). ",
    "The gap moved in the negative direction in ", eyalet_degisim[, sum(degisim < 0)], " states with ", sayi_yaz(eyalet_degisim[, 100 * sum(dogum[degisim < 0]) / sum(dogum)], 1L), "% of births. ",
    "The unit is the state-year: ", if (E1$G == 51L) "the 50 states and the District of Columbia" else paste(E1$G, "states"), " with ", say_n(p0y[eyalet %in% tam_eyalet, sum(payda)]), " births in 2016", YARIM_CIZGI, "2024. ", trimws(WIC_ACIK)),
  decomposition = paste0("Trend, seasonal, and remainder parts of the monthly series of recorded gestational hypertension, Medicaid-financed singleton births, United States, 2016", YARIM_CIZGI, "2024. ",
         "(a) WIC participants. (b) Nonparticipants. (c) Gap (participants minus nonparticipants). ",
         "In each panel the upper plot shows the observed series and its trend, and the plots below show the seasonal part and the remainder, on one scale that is the same in all three panels. All values are per 1000 births and are standardized for age, live-birth order, and body mass index. ",
         "The parts come from a seasonal-trend decomposition based on locally weighted regression, with one seasonal pattern for all years. The gray area is the transition period (April 2021", YARIM_CIZGI, "July 2022). ",
         "The unit is the month: ", length(T_TAKVIM), " months with ", dogum_108, " births. ", trimws(WIC_ACIK)),
  sensitivity = paste0("Sensitivity of the mean deviation of recorded gestational hypertension from the prior trend, Medicaid-financed singleton births. Points are deviations of the gap (WIC participants minus nonparticipants) per 1000 births and horizontal lines are 95% confidence intervals. ",
         "The dashed line and the light band are the estimate and the 95% confidence interval of the primary model, which uses ", P0$n, " months and ", dogum_92, " births. ",
         "The number of months in each model is in ", TABLO_NO$sensitivity, ". The ratio-scale model, which is not in the same unit, and the rows for chronic hypertension are shown only in ", TABLO_NO$sensitivity, ". CI, confidence interval; ", trimws(WIC_ACIK)),
  diagnostics = paste0("Residuals of the primary model. (a) Residual in each of the ", P0$n, " months of the model (", dogum_92, " births). The gray area is the transition period. ",
         "(b) Autocorrelation of the residuals by lag on the calendar scale. The light band is the approximate 95% range under no autocorrelation."))
stopifnot(setequal(names(altyazi), names(SEKIL_NO)))
altyazi <- Filter(Negate(is.null), altyazi[names(SEKIL_NO)])
altyazi_satir <- unlist(lapply(names(altyazi), function(k) c(paste0("**", SEKIL_NO[[k]], ".** ", altyazi[[k]]), "")))
writeLines(c("# Figure captions", "", altyazi_satir), file.path("Figures", "figur_altyazilari.md"))
log_yaz("Altyazılar yazıldı")
