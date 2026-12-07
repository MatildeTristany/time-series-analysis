# Time-Series Analysis

This project analyzes two data sets:

- Baltic Sea levels measured at seven locations.
- Daily NASDAQ closing values and log-returns.

## Methods

- Apply STL decomposition.
- Test stationarity with the augmented Dickey-Fuller test.
- Examine ACF and PACF graphs.
- Fit SARIMA models.
- Fit GARCH models.
- Test residual independence and variance dependence.

## Report results

The Baltic Sea data show strong annual seasonality. The trend component is less important. Models fitted to STL residuals give better AIC and BIC values than models fitted only to the original series.

The forecast section calculates four-period forecasts for the selected Baltic series models.

The NASDAQ log-returns do not show strong serial correlation in the mean. Their squared and absolute values show significant correlation in variance. This result supports the use of an ARCH or GARCH model.

## Files

- `Sarima.R` - Analyzes Baltic Sea levels.
- `Garch.R` - Analyzes NASDAQ log-returns.
- `R_code.R` - Contains combined analysis.
- `1979-2005 DataSet.xlsx` - Contains Baltic Sea data.
- `Nasdaq.csv` - Contains NASDAQ data.
- `report.pdf` - Contains the final report.

## Run requirements

The scripts contain old absolute Windows paths. Change these paths to valid local file paths before execution.
