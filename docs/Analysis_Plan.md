# Analysis plan

Date: 26 December 2026, 21:16 (UTC+3). Written after the verification of the pilot numbers and before any new cell file was produced and any model outside the verification table was fitted. No external registration exists.

**What was already known on this date.** The pilot had been completed for 2016–2024: the primary model, its two group series, the start-year, scale, pandemic and placebo checks, chronic hypertension, gestational diabetes, male births, obesity, the 54- and 72-stratum versions and the split by the detailed payment field. **What had not been examined.** The gap among first and later births (H4), education in the standardization, any state-level result, and the gap between the two WIC groups in 2025 (H5).

## 1. Question

After the monthly WIC fruit and vegetable benefit for pregnant women rose from $11 to $43 in 2021, did the gap in recorded gestational hypertension between WIC participants and nonparticipants among US Medicaid-financed singleton births deviate from its prior trend?

## 2. Data and population

- Source: public-use US natality files, 2016–2024. State tables: CDC WONDER, Natality expanded, 2016–2025.
- Population: births to US residents, singleton, delivery financed by Medicaid (payment recode, reported), WIC receipt reported as yes or no, gestational hypertension reported, and age, live-birth order and prepregnancy BMI known: 12,959,975 births, 1,017,520 with recorded gestational hypertension.
- Outcome: recorded gestational hypertension, including preeclampsia, per 1000 births.
- Groups: received WIC food during pregnancy (yes or no).

## 3. Hypotheses

- **H1 (primary).** The mean deviation of the gap from its prior trend in the late period is negative. Null hypothesis: B = 0. Two-sided test.
- **H2 (secondary).** The deviation is more negative among women with obesity. In the pilot this was not supported (+0.62; p = 0.68), and it is reported as such.
- **H3 (descriptive).** The composition of participants changes the reading of the crude gap.
- **H4 (mechanism; written on 26 December 2026 before its result was examined).** The deviation is more negative among later births than among first births. Null hypothesis: the two deviations are equal.
- **H5 (test in 2025; written on 26 December 2026 before its result was examined).** With New York excluded from all years, the gap in the months of 2025 also lies below the prior trend (B₂₀₂₅ < 0). The main criterion is the deviation from the extension of the prior trend. The difference from the preperiod mean is an additional row.

## 4. Primary model

t = 0 is January 2016 and t = 107 is December 2024.

$$
d_t=\alpha+\beta(t-49)+\sum_{m=2}^{12}\delta_m 1\{m(t)=m\}+\gamma\,1(t\ge50)+B\,J_t+\lambda J_t(t-93)+\varepsilon_t
$$

- d_t is the gap (participants minus nonparticipants) in directly standardized rates over 18 strata: age (<25, 25–34, ≥35 years), live-birth order (first, later) and prepregnancy BMI (<25, 25–<30, ≥30 kg/m²). The weights are the combined distribution of both groups in 2016–2019 (6,036,879 births) and are fixed in all months.
- Preperiod: January 2016–March 2021 (63 months). Transition: April 2021–July 2022 (16 months, not in the model, kept in the calendar). Late period: August 2022–December 2024 (29 months, J_t = 1).
- Ordinary least squares with equal weight for each month. Newey–West covariance, Bartlett kernel, 6 lags, true calendar distance, factor n/(n − k), t distribution with 76 degrees of freedom.
- The answer coefficient is **B**, the mean deviation over the 29 late months, centered on October 2023. In every output this model is called the "Primary model".

## 5. Roles of the analyses

| Code | Analysis | Role | Question |
|---|---|---|---|
| P0 | H1 model, 18 strata | Primary model | Did the gap deviate from its prior trend? |
| P1 | Same model for each group | Components of the primary result | Which group does the deviation come from? |
| P2 | Start and end of the late period (B ∓ 14λ) | Course of the primary result | Does the gap keep widening? |
| D1 | Standardization with race and ethnicity and education added | Composition check | How much of the deviation is carried by observed characteristics? |
| E0 | National crude gap with the states, period and denominator of E1 and E2 | Bridge | Which national number is the within-state result compared with? |
| E1 | Within-state gap, annual panel | Composition check | Did the gap also widen within the same state? |
| E2 | Within-state gap, monthly primary model | Monthly counterpart of E1 | Does the primary model give the same answer within states? |
| E3 | States one by one and leaving out one at a time | Spread | Does the result come from a few states? |
| V1 | 2025 | Test in a new year (H5) | Did the deviation continue in the next year? |
| M1 | First births and later births | Mechanism (H4) | Is the result consistent with cumulative benefit? |
| S1 | Chronic hypertension, gestational diabetes, male births; women without chronic hypertension | Specificity | Is the deviation specific to this outcome? |
| S2 | H2, obesity | Subgroup | Is it different in obesity? |
| R1 | No slope term; start in 2016, 2017, 2018, 2019 | Sensitivity | Does the start year change the result? |
| R2 | Ratio scale, log(participants/nonparticipants) | Sensitivity | Does the gap widen because both rates rise? |
| R3 | Pandemic slope, pandemic months excluded, 3 and 12 lags, level from April 2023 | Sensitivity | Do the pandemic and the Medicaid renewals change the result? |
| R4 | Placebo starts in 2018 and 2019 | Falsification | Is there a similar deviation before the increase? |
| K1 | Share and number of nonparticipants by year, characteristic and state | Basis for a recommendation | Who and where are the women to be reached? |

## 6. Specifications fixed before the results

- **D1.** For each month and group a separate logistic model is fitted to the cell counts with main effects of age, live-birth order, BMI, race and ethnicity, and education. Predictions are averaged over the fixed 2016–2019 distribution of both groups combined. Race and ethnicity has four groups (non-Hispanic White, non-Hispanic Black, Hispanic, all other or unknown). Education has three groups and a separate group for unknown, so that every step uses the same births. Steps: 18 strata; race and ethnicity added; education added. The regression with age, order and BMI only is compared with the direct 18-stratum series, and the regression with race and ethnicity added with the direct 72-stratum series.
- **M1.** Strata are age × BMI, and the weights are each birth-order group's own 2016–2019 distribution. The test is a single primary model for the series "later minus first". Two separate p values are not compared.
- **S1.** The primary model for each outcome with the 18 fixed weights. **S2.** The primary model for the series "obesity minus no obesity", with weights rescaled within each BMI group.
- **R3.** Pandemic slope: a term max(t − 50, 0) is added. Pandemic months excluded: March 2020–March 2021 leave the model together with the pandemic level (79 months). Medicaid renewals: a level from April 2023 (t ≥ 87) is added.
- **R4.** Data before March 2020 only (50 months), with starts in January 2018 (t ≥ 24) and January 2019 (t ≥ 36), without the pandemic level.
- **Smallest detectable deviation.** (t₀.₉₇₅ + t₀.₈₀) × SE with the degrees of freedom of the model (80% power, two-sided 0.05).

**E1 (annual panel).** For state s and year y, D_sy is the rate among participants minus the rate among nonparticipants.

$$
D_{sy}=\mu_s+\theta\,1(y\in\{2023,2024\})+\sum_{k\in\{2021,2022\}}\tau_k 1(y=k)+u_{sy}
$$

The reference is 2016–2020. The weight is the state's share of Medicaid singleton births in 2016–2019 and is fixed. Standard errors are clustered by state, with a wild cluster bootstrap p value (B = 9999). The answer coefficient is θ. It compares the annual gaps of two periods and does not measure a deviation from a trend. With the same states, years and denominator, the change in the national crude gap is divided into a within-state part (fixed state weights) and a remainder that comes from the distribution of the two groups across states. The same model and division are repeated with BMI fixed within states.

**E2.** The states with no suppressed month, fixed state weights and the primary model, next to the same model for the national crude gap of the same states and months.

**V1.** New York is excluded from all years. The set of states is the same in all years (no suppressed month in 2016–2025 and WIC reported), and its 2016–2024 part is determined without looking at the gap in 2025. The 12 months of 2025 replace the late period, April 2021–December 2024 leaves the model, and no separate slope is estimated for 2025. The expected standard error, calculated from the preperiod residuals of the national 18-stratum series without looking at 2025, is about 1.1 with the slope term and 0.7 without it, which corresponds to detectable deviations of about 3.2 and 1.8 per 1000. 2025 is never added to the primary model.

## 7. Reading rule for E1

If θ is negative and its interval excludes zero, "the gap also widened within states" is stated. If θ is negative but the interval includes zero, its size and interval are given. If θ is zero or positive, it is only stated that this comparison did not give a finding in the same direction. That the national deviation comes from the composition of states is stated only if the composition part carries most of the national crude change in the division and the same result is obtained in the BMI-specific table (W1). If θ is zero or positive, the work stops at this point, and the result and the division are passed to the authors, who decide on the main statement.

## 8. Data protection

No cell based on fewer than 10 births or 10 events enters a table, a figure or the number file. Values suppressed by CDC WONDER are not recalculated. Raw files and cell files are not shared.

## 9. Changes

| No | Date | Change | Reason |
|---|---|---|---|
| 1 | 26 December 2026 (pilot) | The payment field was changed from the detailed field (`PAY`) to the common recode (`PAY_REC`). The first reading used the detailed field and gave B = −1.998 (p = 0.055). | The detailed field is not reported in every state. With the common recode, the annual totals matched CDC WONDER in 54 of 54 comparisons. The change was made after the first result had been seen. |
| 2 | 26 December 2026 (before group results) | The analysis period was changed from 2016–2025 to 2016–2024. | WIC is not reported for New York State in 2025, and states cannot be identified in the public file. |
| 3 | 26 December 2026 (this plan) | H4, H5, D1 with education, E0–E3, V1, M1 and K1 were added. Granger, unit-root, break-search, purchasing-power and baseline-uptake analyses of the pilot were not carried forward. | The added analyses answer the questions in Section 5. The omitted ones do not serve the main question. |
| 4 | 27 December 2026 (after the main results) | Four blocks of tests were added: the properties of the monthly series (seasonality, stationarity, stability of the preperiod, autocorrelation and the interval of the primary estimate), dependence between states and a panel unit root test, the month of the change when it is not taken from the policy, and precedence between participation and the gap. | The tests examine the properties on which the models rest. They change no model, and the precedence tests are exploratory. This row replaces the part of change 3 on unit-root, break-search and precedence (Granger) analyses. |
| 5 | 27 December 2026 (after the main results) | Added as sensitivity analyses: chronic hypertension without the slope term and by state, the deviation from each state's own trend, standard errors without the correction for autocorrelation, models without the slope term and without the slope and level terms, two other starts of the late period, the 2016–2024 estimates in the states of the 2025 analysis, and a simulation of how often the stationarity tests miss a slow drift. For 2025, the difference from the preperiod mean is the row without the slope and level terms. | These rows show how far the estimates depend on the extended trend, on the treatment of autocorrelation, and on the start of the late period. |
