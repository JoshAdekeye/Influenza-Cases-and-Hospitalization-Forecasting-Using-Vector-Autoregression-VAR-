## Load libraries
library(vars)
library(tseries)
library(forecast)
library(ggplot2)
library(tidyverse)
library(flextable)

## LOAD DATA

data <- read_csv("C:/Users/ADMIN/Desktop/Time Series Session/Datasets/Influenza Data.csv")

## View data
h = head(data, 10)
flextable(h) %>% theme_booktabs()
glimpse(data)
summary(data)

## Influenza Cases
## Weekly influenza cases ranged from 1 to 274.
## The mean (140.2) is slightly lower than the median (148), suggesting a small tendency toward lower values in some weeks.
## There is substantial variability across the study period.

## Influenza Hospitalizations
## Weekly hospitalizations ranged from 14 to 70.
## Mean and median are fairly close, indicating a relatively symmetric distribution.
## Hospitalizations fluctuate less than cases.

## CONVERT TO TIME SERIES

ts_data <- data[, c("influenza_cases",
                    "influenza_hospitalizations")]

## VISUALIZE THE SERIES

plot(ts_data$influenza_cases,
     type = "l",
     col = "blue",
     main = "Influenza Cases",
     ylab = "Cases")

plot(ts_data$influenza_hospitalizations,
     type = "l",
     col = "red",
     main = "Influenza Hospitalizations",
     ylab = "Hospitalizations")

## CHECK STATIONARITY

adf.test(ts_data$influenza_cases)

## The Augmented Dickey-Fuller test indicated that influenza cases are stationary (ADF = −5.123, p < 0.01), leading to rejection of the null hypothesis of a unit root.

adf.test(ts_data$influenza_hospitalizations)

## The ADF test for influenza hospitalizations produced a test statistic of −3.339 (p = 0.065), indicating insufficient evidence to reject the null hypothesis of a unit root at the 5% significance level.

## Difference only the non-stationary variable
hospital_diff <- diff(ts_data$influenza_hospitalizations)

cases_adj <- ts_data$influenza_cases[-1]

var_data <- data.frame(
  cases = cases_adj,
  hospitalizations = hospital_diff
)

adf.test(var_data$cases)
adf.test(var_data$hospitalizations)

## SELECT OPTIMAL LAG LENGTH
lag_selection <- VARselect(var_data,
                           lag.max = 12,
                           type = "const")

lag_selection

## This output helps determine the optimal lag length for your VAR model.
## Understanding the Selection Criteria
## VARselect() computes several information criteria:
## AIC = Akaike Information Criterion
## HQ = Hannan-Quinn Criterion
## SC = Schwarz Criterion (also called BIC)
## FPE = Final Prediction Error
## The general rule is: Choose the lag length that minimizes the criterion.

## Choose lag suggested by AIC
optimal_lag <- lag_selection$selection["AIC(n)"]

optimal_lag

## The optimal lag length for the VAR model was determined using the Akaike Information Criterion (AIC), Hannan–Quinn Criterion (HQ), Schwarz Criterion (SC), and Final Prediction Error (FPE). The AIC and FPE selected a lag order of 11, whereas HQ and SC suggested lag orders of 3 and 2, respectively. Given the objective of capturing the full dynamic relationship between influenza cases and hospitalizations and the agreement between AIC and FPE, a VAR(11) specification was adopted for subsequent analysis.

## FIT VAR MODEL
var_model <- VAR(var_data,
                 p = optimal_lag,
                 type = "const")

summary(var_model)

## A stable VAR(9) model was estimated using first-differenced influenza cases and hospitalizations. Stability diagnostics indicated that all characteristic roots lay within the unit circle, confirming model stability. The influenza cases equation revealed significant positive autoregressive effects at lags 3, 5, 6, and 7, indicating persistence in case growth. In addition, hospitalization growth at lags 9–11 exerted significant negative effects on case growth. The hospitalization equation showed strong evidence that increases in influenza cases led to subsequent increases in hospitalizations, with significant positive effects observed across multiple lag periods. Several lagged hospitalization terms were negative and significant, suggesting mean-reverting dynamics. The model explained 30.1% of the variation in case growth and 39.1% of the variation in hospitalization growth, and both equations were jointly significant.

## MODEL DIAGNOSTICS
## Serial Correlation Test
serial.test(var_model,
            lags.pt = 16,
            type = "PT.asymptotic")

## The test checks whether the residuals (errors) from the VAR model are autocorrelated.
## A well-specified VAR should leave white-noise residuals, meaning that no systematic temporal pattern remains unexplained.

## Hypotheses
## H₀: No residual serial correlation (residuals are independent).
## H₁: Residual serial correlation exists.

## Residual serial correlation was assessed using the Portmanteau test. The test yielded a chi-square statistic of 28.176 with 20 degrees of freedom (p = 0.105). Since the p-value exceeded the 5% significance level, the null hypothesis of no residual autocorrelation could not be rejected. This indicates that the VAR(11) model adequately captured the dynamic structure of the data and that the residuals behaved as white noise.

# Heteroskedasticity Test
arch.test(var_model)

## The ARCH test examines whether there is conditional heteroskedasticity in the VAR residuals.
## Hypotheses
## H₀: No ARCH effects (homoskedastic residuals).
## H₁: ARCH effects are present (heteroskedastic residuals).

## The presence of heteroskedasticity was assessed using the multivariate ARCH test. The test yielded a chi-square statistic of 32.456 with 45 degrees of freedom (p = 0.919). Since the p-value exceeded the 5% significance level, the null hypothesis of no ARCH effects could not be rejected. This finding indicates that the residuals exhibit constant variance over time and that heteroskedasticity is not a concern in the estimated VAR model.

## Normality Test
normality.test(var_model)

## The normality test examines whether the residuals follow a multivariate normal distribution.
## Normal residuals are desirable because:
## hypothesis tests and confidence intervals are more reliable,
## impulse response confidence bands are better behaved,
## many VAR inference procedures assume approximate normality.

## Hypotheses
## H₀: Residuals are multivariate normal.
## H₁: Residuals are not multivariate normal.

## Residual normality was evaluated using the multivariate Jarque–Bera test and its skewness and kurtosis components. The Jarque–Bera statistic was 5.428 (p = 0.246), indicating that the null hypothesis of multivariate normality could not be rejected. The skewness test (χ² = 2.986, p = 0.225) and kurtosis test (χ² = 2.443, p = 0.295) were also non-significant, suggesting that the residuals did not exhibit abnormal asymmetry or tail behavior. These findings support the assumption of normally distributed residuals and indicate that the estimated VAR model is statistically well specified.

## STABILITY CHECK

stability_result <- roots(var_model)

stability_result

plot(stability(var_model))

## GRANGER CAUSALITY TESTS

causality(var_model,
          cause = "cases")

causality(var_model,
          cause = "hospitalizations")

## What Granger Causality Means
## Granger causality does not mean true biological or causal causation.
## Instead, it means: Past values of one variable contain useful information for predicting another variable beyond the information already contained in its own past values.

## Do Influenza Cases Granger-Cause Hospitalizations?
## Hypotheses
## H₀: Influenza cases do not Granger-cause hospitalizations.
## H₁: Influenza cases Granger-cause hospitalizations.

## Since the p-value is < 0.005 , we reject null hypothesis, There is very strong evidence that past influenza cases help predict future hospitalizations.
## In practical terms: Changes in influenza cases contain significant predictive information about subsequent changes in hospitalizations.

## Do Hospitalizations Granger-Cause Cases?
## Hypotheses
## H₀: Hospitalizations do not Granger-cause cases.
## H₁: Hospitalizations Granger-cause cases.

## Since the p-value is less than 0.05, we reject the null hypothesis
## There is statistically significant evidence that past hospitalizations help predict future influenza cases.
## Hospitalization trends provide information that improves forecasts of future influenza case dynamics.

## Instantaneous Causality
## Hypotheses
## H₀: No instantaneous causality.
## H₁: Instantaneous causality exists.

## Since the p-value is > 0.05, we fail to reject null hypothesis
## There is no evidence that the two variables move together contemporaneously after accounting for lagged effects.

## Granger causality tests revealed a bidirectional predictive relationship between influenza cases and influenza hospitalizations. The null hypothesis that influenza cases do not Granger-cause hospitalizations was strongly rejected (F = 10.693, p < 0.001), indicating that past changes in influenza cases significantly improve forecasts of future hospitalizations. Similarly, the null hypothesis that hospitalizations do not Granger-cause cases was rejected (F = 2.276, p = 0.010), suggesting that hospitalization dynamics also contain useful predictive information for future case trends. However, tests for instantaneous causality were not significant (χ² = 0.977, p = 0.323), indicating that the relationship between the variables operates through lagged effects rather than contemporaneous interactions.


## FORECAST NEXT 12 WEEKS

forecast_result <- predict(var_model,
                           n.ahead = 12,
                           ci = 0.95)

forecast_result

## EXTRACT FORECASTS

cases_forecast_diff <-
  forecast_result$fcst$cases[,1]

hosp_forecast_diff <-
  forecast_result$fcst$hospitalizations[,1]

## CONVERT DIFFERENCED FORECASTS BACK TO LEVELS

last_cases <-
  tail(data$influenza_cases, 1)

last_hosp <-
  tail(data$influenza_hospitalizations, 1)

cases_forecast_levels <-c(last_cases,
           cases_forecast_diff)

hosp_forecast_levels <-
  cumsum(c(last_hosp,
           hosp_forecast_diff))

cases_forecast_levels <-
  cases_forecast_levels[-1]

hosp_forecast_levels <-
  hosp_forecast_levels[-1]

## CREATE FORECAST TABLE

future_dates <- seq(
  from = max(as.Date(data$week)) + 7,
  by = "week",
  length.out = 12
)

forecast_table <- data.frame(
  Week = future_dates,
  Forecasted_Cases = round(cases_forecast_levels),
  Forecasted_Hospitalizations = round(hosp_forecast_levels)
)

forecast_table

## PLOT FORECASTS

plot(forecast_table$Week,
     forecast_table$Forecasted_Cases,
     type = "l",
     lwd = 2,
     main = "12-Week Forecast: Influenza Cases",
     xlab = "Week",
     ylab = "Forecasted Cases")

plot(forecast_table$Week,
     forecast_table$Forecasted_Hospitalizations,
     type = "l",
     lwd = 2,
     main = "12-Week Forecast: Hospitalizations",
     xlab = "Week",
     ylab = "Forecasted Hospitalizations")

