# Forecasting formal private employment in Peru: time series models and machine learning

Monthly forecast of the number of formal private-sector jobs in Peru, measured with SUNAT's electronic payroll (Planilla Electrónica) and published by the Central Reserve Bank of Peru (BCRP) as series PN31881GM. The study compares ARIMA, exponential smoothing (ETS), Random Forest, XGBoost and the simple average of the four, with a seasonal naive forecast as the benchmark. All models are evaluated out of sample with a rolling origin: at each of 33 months between December 2023 and August 2026 they are re-estimated with the data available up to that month and forecast the next 12 months.

The report (20 pages, in Spanish) is [`informe/Informe_Pronostico_empleo_formal_Dax_Mancilla.pdf`](informe/Informe_Pronostico_empleo_formal_Dax_Mancilla.pdf). Code comments and figure labels are also in Spanish.

## Main results

- ARIMA had the lowest average error. Over horizons of 1 to 12 months its root mean squared error (RMSE) was 106.1 thousand jobs, a mean absolute percentage error of 2.0%. The combination (112.2 thousand) and ETS (115.8 thousand) came next.
- One month ahead, ETS and ARIMA were the most accurate, with errors of 56.1 and 57.5 thousand jobs (0.79% and 0.95% of the observed value). The seasonal naive forecast missed by 229.3 thousand, four times as much.
- Random Forest and XGBoost did not beat the time series models: their average error was 15% and 16% higher than ARIMA's. With 33 test months, most of the differences between models are not statistically significant in the Diebold-Mariano test.
- Every model underestimated employment in 2024-2026. After the 2023 slowdown they projected less growth than what followed, and on average their forecasts fell 1.7% below the observed value. For the same reason the 80% intervals of ARIMA and ETS contained the observed value less often than they should.
- Treating the pandemic months as missing and interpolating them lowered the error of every model. Without that correction the average error of ARIMA rises from 106.1 to 134.9 thousand jobs.
- With data up to September 2026, the combination forecasts 4,919 thousand formal private jobs in December 2026 (5.4% more than a year earlier) and 5,042 thousand in September 2027, with an 80% interval between 4,846 and 5,247 thousand. The 2026 average would be 4,770 thousand, 5.6% above 2025.

![Forecast to September 2027](resultados/figuras/F7_pronostico.png)

![Out-of-sample error by forecast horizon](resultados/figuras/F4_error_por_horizonte.png)

## Data

BCRP series PN31881GM, *Puestos de trabajo en el sector formal privado (miles)*, monthly from January 2015 to September 2026 (141 months). The JSON file used in the report was downloaded from the [BCRP statistics API](https://estadisticas.bcrp.gob.pe/estadisticas/series/) on 9 December 2026 and is kept in `datos_originales/`. If the file is removed, `01_preparar_datos.R` downloads it again. The BCRP revises recent months, so a new download may give slightly different numbers.

## Method

- ARIMA: automatic order selection with `auto.arima()` on the log of the series, with the full search instead of the stepwise one. With all the data the selected model is the seasonal ARIMA(0,1,1)(0,1,1)[12].
- ETS: automatic selection with `ets()`. With all the data the selected model is ETS(M,Ad,M), with multiplicative errors and seasonality and a damped trend.
- Random Forest and XGBoost: direct strategy, with one model per horizon. The target is the log change between the origin and the month being forecast, so the trees never have to extrapolate the level of the series. The predictors are the last 12 monthly log changes, the annual change at the origin, the change over the same months a year earlier and the calendar month of the target. Hyperparameters were chosen on a validation period (origins from December 2021 to November 2023) that ends before the test period starts.
- Pandemic months: April 2020 to August 2021 are replaced at each origin by a seasonal interpolation estimated only with the data available at that origin, so no model uses future information.
- Evaluation: RMSE and MAPE by horizon, Diebold-Mariano tests with the Harvey, Leybourne and Newbold small-sample correction, coverage of the prediction intervals, and two robustness checks (estimation from 2018 only, and no pandemic correction).

## How to run

```r
install.packages(c("jsonlite", "data.table", "forecast", "ranger", "xgboost", "ggplot2"))
```

Then, from the `codigo/` folder:

```
Rscript ejecutar_todo.R
```

The whole pipeline takes about an hour with 4 cores, most of it in the hyperparameter search and the rolling-origin evaluation. Figures are saved in `resultados/figuras/` and the LaTeX tables in `informe/tablas/`. The report compiles with `pdflatex` from the `informe/` folder.

## Repository structure

```
formal-employment-forecast-peru/
├── codigo/
│   ├── ejecutar_todo.R               # runs the whole pipeline in order
│   ├── 00_config.R                   # paths, packages, evaluation scheme
│   ├── 01_preparar_datos.R           # reads the BCRP series, flags the pandemic months
│   ├── 02_descriptivos.R             # trend, annual change and seasonality
│   ├── 03_funciones_modelos.R        # predictors and forecast functions
│   ├── 04_ajuste_hiperparametros.R   # Random Forest and XGBoost tuning (2022-2023)
│   ├── 05_validacion_movil.R         # rolling-origin evaluation (one scenario per run)
│   ├── 06_robustez.R                 # robustness scenarios
│   ├── 07_pronostico_final.R         # forecast to September 2027
│   └── 08_tablas_latex.R             # tables and figures for the report
├── datos_originales/                 # BCRP series (JSON)
├── resultados/figuras/
└── informe/                          # report: LaTeX source, tables and PDF
```

## References

- Diebold, F. X. and Mariano, R. S. (1995). Comparing predictive accuracy. *Journal of Business & Economic Statistics*, 13(3), 253-263.
- Harvey, D., Leybourne, S. and Newbold, P. (1997). Testing the equality of prediction mean squared errors. *International Journal of Forecasting*, 13(2), 281-291.
- Hyndman, R. J. and Khandakar, Y. (2008). Automatic time series forecasting: The forecast package for R. *Journal of Statistical Software*, 27(3), 1-22.
- Makridakis, S., Spiliotis, E. and Assimakopoulos, V. (2020). The M4 Competition: 100,000 time series and 61 forecasting methods. *International Journal of Forecasting*, 36(1), 54-74.
- Tashman, L. J. (2000). Out-of-sample tests of forecasting accuracy: An analysis and review. *International Journal of Forecasting*, 16(4), 437-450.

The report cites the full list.

## Author

Dax Mancilla, economist. [github.com/daxmancilla](https://github.com/daxmancilla)
