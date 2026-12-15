# forecast-bus-passengers
Forecasting 2025 monthly bus passengers for Dublin Bus 

## Libraries used
* tidyverse
* scales
* forecast
* fpp2
* fpp3
* tseries

## Data
[TOA14 - Dublin Bus Passenger Numbers by Month](https://data.gov.ie/dataset/toa14-dublin-bus-passenger-numbers-by-month)

## Data Processing
### Create time series
- Remove `All months` rows
- Create time series from bus passenger count with frequency 12 (for each month of the year) beginning on month 1 of 2014

### Handling outliers
- Outliers are identified in April and May 2020. These outliers are retained due to their genuine cause (Covid-19 "stay-at-home" order)

### Split time series
- Full time series: original time series data
- Merged time series: time series windows are created pre Jan 2020 and post Jan 2022 and merged to create a time series that excludes the Covid-19 disruption period

## Forecasting
### SARIMA
- Full and Merged time series are differenced until stationary
- Constant variance suggests no transformation is required
- ACF/PACF plots are used to determine initial SARIMA model candidates
- Iterate initial models by adjusting AR and MA by +/-1 and compare fit using AICc to determine best fitting model
- Residual checks are performed on best fitting model to confirm that the residuals behave as white noise

### ETS
- Decompose Full and Merged time series to determine seasonality
- Fit ETS models and compare using AICc to determine best fit: ETA (A,A,A)
- Residual checks are performed to confirm that the residuals behave as white noise

### Combined forecasts
- Create a combined forecast using the average of the point forecasts from the SARIMA and ETS models

### Train/Test Method
- Split Full and Merged time series:
    - train: 2014-2023 (all months)
    - test: 2024 (all months)
- Train the models on the training data and check RMSE and MAPE for model fit
- Test the models on the testing data and check RMSE and MAPE for forecast error
 
| Model | RMSE<br>(model fit) | RMSE<br>(forecast error) | MAPE<br>(model fit) | MAPE<br>(forecast error) |
|:---|---:|---:|---:|---:|
| **Training set of original time series** | | | | |
| ARIMA(0,1,0)(0,1,1)<sub>12</sub> | 936,435 | 1,186,839 | 9.61% | 8.18% |
| ETS(A,A,A) | 945,350 | 1,183,524 | 9.69% | 8.05% |
| Combined | – | 1,184,873 | – | 8.11% |
| **Training set of merged time series** | | | | |
| ARIMA(0,1,1)(2,0,0)<sub>12</sub> | 742,935 | 1,387,072 | 4.93% | 9.64% |
| ETS(A,A,A) | 618,619 | **849,344** | **4.12%** | **5.85%** |
| Combined | – | 1,113,014 | – | 7.74% |

Table: Summary of RMSE and MAPE scores for fit and forecast accuracy of all models across both time series (Full and Merged). 

### Proposed Final Model
ETS (A,A,A) model trained from the **merged time series** training set
