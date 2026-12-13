theme.ts <- theme(
  axis.title.x=element_text(angle = 0, color='black', face='bold', size = 10),
  axis.title.y=element_text(color='black', face='bold', size = 10),
  axis.text.x = element_text(color = 'black', size = 10),
  axis.text.y = element_text(color = 'black'),
  title = element_text(angle = 0, color='black', face='bold', size = 10)
)

#data prep for bus -------------------------------------------------------------------------

library(scales)

bus <- read.csv("bus.csv", header = T)
View(bus)
str(bus)

bus2 <- bus %>%
  dplyr::select(Year, Month, VALUE) %>%
  filter(Month != "All months")
bus2

bus3 <- ts(bus2[,3], frequency = 12, start = c(2014,1))
bus3

bus4 <- window(bus3, start = c(2014,1), end = c(2019,12))
bus6 <- window(bus3, start = c(2020,1), end = c(2022,12))
bus5 <- window(bus3, start = c(2022,1))

# looking at yearly numbers

bus.all <- bus %>%
  filter(Month == "All months") %>%
  dplyr::select(Year, VALUE)
summary(bus.all)

bus.all2 <- ts(bus.all[,2], start = 2014)
bus.all2
autoplot(bus.all2) +
  scale_y_continuous(labels = label_comma())

# PLOTTING DATA ------------------------------------------------------------------------------

bus3.plot <- autoplot(bus3, main = "Monthly Bus Passengers 2014-2024", ylab = "Monthly Passengers", xlab = "Years") +
  scale_y_continuous(labels = label_comma()) +
  geom_vline(xintercept = 2020.25, linetype="dotted", color = "red", size=1) +
  geom_vline(xintercept = 2020.9, linetype="dotted", color = "orange", size=1) +
  geom_vline(xintercept = 2021.3, linetype="dotted", color = "blue", size=1)

autoplot(bus4, main = "Monthly Bus Passengers 2014-2024", ylab = "Monthly Passengers", xlab = "Years") +
  scale_y_continuous(labels = label_comma())
autoplot(bus6, main = "Monthly Bus Passengers 2014-2024", ylab = "Monthly Passengers", xlab = "Years") +
  scale_y_continuous(labels = label_comma())
autoplot(bus5, main = "Monthly Bus Passengers 2014-2024", ylab = "Monthly Passengers", xlab = "Years") +
  scale_y_continuous(labels = label_comma())

# tibble from ts data
bus3.tsibble <- as_tsibble(bus3, index = year)

#Sections for each time period
bus3.sections <- bus3.tsibble %>%
  mutate(Section = case_when(
    index < yearmonth("2020 Jan") ~ "Pre-COVID",
    index < yearmonth("2022 Jan") ~ "COVID",
    TRUE                          ~ "Post-COVID"
  ))

ggplot(bus3.sections, aes(x = index, y = value, color = Section, group = 1)) +
  geom_line(size = .5) + 
  scale_color_manual(values = c("Pre-COVID" = "blue", 
                                "COVID" = "red", 
                                "Post-COVID" = "forestgreen")) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Monthly Bus Passengers 2014-2024", 
       y = "Monthly Passengers", 
       x = "Years") +
  scale_x_yearmonth(
    date_breaks = "1 year", 
    date_labels = "%Y"
  ) +
  theme.ts

# MERGE TIME PERIODS ------------------------------------------------------------------------------

bus.merge <- ts(c(bus4, bus5), end = c(2024,12), frequency = 12)

bus.merge2 <- ts(c(bus4, bus5), start = 1, frequency = 12)
ggtsdisplay(bus.merge2)

acf(bus.merge2)

acf.bus.merge2 <- acf(as.numeric(bus.merge2), plot = FALSE)
plot(acf.bus.merge2, main = "Merged Time Series Correlogram")

ggseasonplot(bus.merge2)
ggsubseriesplot(bus.merge2) +
  scale_y_continuous(labels = label_comma())

autoplot(bus.merge, main = "Monthly Bus Passengers 2014-2024", ylab = "Monthly Passengers", xlab = "Years") +
  scale_y_continuous(labels = label_comma())

autoplot(bus.merge2, main = "Merged Time Series", ylab = "Monthly Passengers", xlab = "Time Periods") +
  scale_y_continuous(labels = label_comma())

#plot with sections
bus.merge.tsibble <- as_tsibble(bus.merge, index = year)

bus.merge.secions <- bus.merge.tsibble %>%
  mutate(Section = case_when(
    index < yearmonth("2022 Jan") ~ "Pre-COVID",
    TRUE                          ~ "Post-COVID"
  ))

ggplot(bus.merge.secions, aes(x = (as.numeric(index)-552), y = value, color = Section, group = 1)) +
  geom_line(size = .5) + 
  scale_color_manual(values = c("Pre-COVID" = "blue",
                                "Post-COVID" = "forestgreen")) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Merged Time Series", 
       y = "Monthly Passengers", 
       x = "Time Periods") +
  theme.ts

#Series decomposition
autoplot(stl(bus.merge, s.window = 101))
autoplot(stl(bus.merge, s.window = 15))

tsoutliers(bus.merge)
# bus.clean <- tsclean(bus.merge)
# autoplot(bus.clean)

ggtsdisplay(bus.merge)
ggseasonplot(bus.merge)
ggsubseriesplot(bus.merge)

# ----- ARIMA fitting ------------------------------------------------------------------------------

kpss.test(bus.merge) #non-stationary
adf.test(bus.merge) #non-stationary
ndiffs(bus.merge)
nsdiffs(bus.merge)

bus.merge.diff12 <- diff(bus.merge, lag = 12)
ggtsdisplay(bus.merge.diff12)
kpss.test(bus.merge.diff12) #stationary
adf.test(bus.merge.diff12) #non-stationary
ndiffs(bus.merge.diff12)
nsdiffs(bus.merge.diff12)

bus.merge.diff1 <- diff(bus.merge, lag = 1)
ggtsdisplay(bus.merge.diff1)
kpss.test(bus.merge.diff1) #stationary
adf.test(bus.merge.diff1) #stationary
ndiffs(bus.merge.diff1)
nsdiffs(bus.merge.diff1)

bus.merge2.diff1 <- diff(bus.merge2, lag = 1)
ggtsdisplay(bus.merge2.diff1)

# initial model suggestion: ARIMA(0,1,0)(0,0,3)[12]

fit1 <- Arima(bus.merge, order=c(0,1,0), seasonal=list(order=c(0,0,3), period=12)) #3227.07
fit2 <- Arima(bus.merge, order=c(1,1,0), seasonal=list(order=c(0,0,3), period=12)) #3222.84 - new model
fit3 <- Arima(bus.merge, order=c(2,1,0), seasonal=list(order=c(0,0,1), period=12)) #3234.55
fit4 <- Arima(bus.merge, order=c(1,1,1), seasonal=list(order=c(0,0,3), period=12)) #3218.64 - new model
fit4 <- Arima(bus.merge, order=c(1,1,2), seasonal=list(order=c(0,0,3), period=12)) #3220.93

fit5 <- Arima(bus.merge, order=c(1,1,1), seasonal=list(order=c(0,0,4), period=12)) #3215.58 - new model
fit5 <- Arima(bus.merge, order=c(1,1,1), seasonal=list(order=c(0,0,5), period=12)) #3216.26
fit6 <- Arima(bus.merge, order=c(1,1,1), seasonal=list(order=c(0,0,2), period=12)) #3221.1
fit7 <- Arima(bus.merge, order=c(1,1,1), seasonal=list(order=c(1,0,4), period=12)) #error

# selected model: ARIMA(1,1,1)(0,0,4)[12]

checkresiduals(fit5)

fit.arima.bus.merge <- Arima(bus.merge, order=c(1,1,1), seasonal=list(order=c(0,0,4), period=12)) #3215.58 - new model
forecast.fit.arima.bus.merge <- forecast(fit.arima.bus.merge, h=12)
autoplot(forecast.fit.arima.bus.merge)

auto.arima(bus.merge, stepwise = F, approximation = F, lambda = "auto") # AICc=5975.7
fit.auto.arima.bus.merge <- auto.arima(bus.merge, stepwise = F, approximation = F) #ARIMA(0,1,1)(2,0,0)[12] // AICc=3212.34 
forecast.fit.auto.arima.bus.merge <- forecast(fit.auto.arima.bus.merge, h=12)
autoplot(forecast.fit.auto.arima.bus.merge)

# ----- other model fitting ------------------------------------------------------------------------------

fit.ets.bus.merge <- ets(bus.merge)
fit.ets.bus.merge2 <- ets(bus.merge, model = "ZAA") #select this one due to trend behavior and lower AICc than Multiplicative seasonality
fit.ets.bus.merge3 <- ets(bus.merge, model = "ZAM")

forecast.fit.ets.bus.merge2 <- forecast(fit.ets.bus.merge2, h=12)
forecast.fit.ets.bus.merge <- forecast(fit.ets.bus.merge, h=12)

fit.hw.bus.merge <- hw(bus.merge, damped = FALSE, seasonal = "additive")
forecast.fit.hw.bus.merge <- forecast(fit.hw.bus.merge, h=12)

bus.merge.Combination <- (forecast.fit.ets.bus.merge2[["mean"]] + forecast.fit.auto.arima.bus.merge[["mean"]])/2

autoplot(bus3) +
  autolayer(forecast.fit.auto.arima.bus.merge, PI = F, series = "auto ARIMA") +
  autolayer(forecast.fit.ets.bus.merge2, PI = F, series = "ETS") +
  autolayer(bus.merge.Combination, series = "Combination") +
  autolayer(forecast.fit.ets.bus.merge, PI = F, series = "ETS.ANA")

summary(fit.ets.bus.merge2) #fits training data better
summary(fit.auto.arima.bus.merge)

checkresiduals(fit.ets.bus.merge2) #looks better
checkresiduals(fit.auto.arima.bus.merge)
checkresiduals(fit.hw.bus.merge)
checkresiduals(fit.ets.bus.merge)

fit.ets.bus.merge2.a <- ets(bus.merge2, model = "ZAA")
checkresiduals(fit.ets.bus.merge2.a)

# ------------- training and testing -------------

bus.merge.train <- window(bus.merge, end = c(2023,12))
bus.merge.test <- window(bus.merge, start = c(2024,1))
h = length(bus.merge.test)

forecast.ets.bus.merge.train <- forecast(ets(bus.merge.train, model = "ZAA"), h=h)
forecast.arima.bus.merge.train <- forecast(auto.arima(bus.merge.train, stepwise = F, approximation = F), h=h) #ARIMA(1,1,1)(2,0,0)[12] // 2500.29
# forecast.fit.auto.arima.bus.merge2 <- forecast(fit.auto.arima.bus.merge, h=h)
forecast.arima.bus.merge.train2 <- forecast(Arima(bus.merge.train, order=c(0,1,1), seasonal=list(order=c(2,0,0), period=12)), h=h)
forecast.combined.bus.merge.train <- (forecast.ets.bus.merge.train[["mean"]] + forecast.arima.bus.merge.train[["mean"]])/2
forecast.hw.bus.merge.train <- forecast(hw(bus.merge.train, damped = FALSE, seasonal = "additive"), h=h)

autoplot(bus.merge) +
  autolayer(forecast.arima.bus.merge.train, PI = F, series = "auto ARIMA") +
  # autolayer(forecast.fit.auto.arima.bus.merge2, PI = F, series = "auto ARIMA 2") +
  autolayer(forecast.ets.bus.merge.train, PI = F, series = "ETS") +
  autolayer(forecast.hw.bus.merge.train, PI = F, series = "hw") +
  autolayer(forecast.combined.bus.merge.train, series = "Combination")

autoplot(bus3) +
  autolayer(forecast.arima.bus.merge.train, PI = F, series = "auto ARIMA") +
  # autolayer(forecast.fit.auto.arima.bus.merge2, PI = F, series = "auto ARIMA 2") +
  autolayer(forecast.ets.bus.merge.train, PI = F, series = "ETS") +
  autolayer(forecast.arima.bus.merge.train2, PI = F, series = "ARIMA") +
  autolayer(forecast.combined.bus.merge.train, series = "Combination")

accuracy(forecast.ets.bus.merge.train, bus.merge.test)
accuracy(forecast.arima.bus.merge.train, bus.merge.test)
accuracy(forecast.combined.bus.merge.train, bus.merge.test)
accuracy(forecast.hw.bus.merge.train, bus.merge.test)

# --------------------------------------------------------------------------------------------------

tsoutliers(bus3)
# bus.clean <- tsclean(bus3)
# autoplot(bus.clean)
ggseasonplot(bus3, main = "Bus passengers per month", ylab = "Bus Passengers") +
  scale_y_continuous(labels = label_comma()) +
  theme.ts

ggsubseriesplot(bus3, main = "Bus passengers per month") +
  scale_y_continuous(labels = label_comma()) +
  ylab("Monthly Passengers")
ggtsdisplay(bus3)
ggseasonplot(bus3)

ggtsdisplay(bus4)
ggsubseriesplot(bus4)
ggseasonplot(bus4)

acf.bus4 <- acf(as.numeric(bus4), plot = FALSE)
acf.bus5 <- acf(as.numeric(bus5), plot = FALSE)
par(mfrow = c(1,2))
plot(acf.bus4, main = "Bus Passengers 2014-2020")
plot(acf.bus5, main = "Bus Passengers 2022-2024")

#Series decomposition
autoplot(stl(bus3, s.window = 7))
autoplot(stl(bus3, s.window = 101))

# bus 3 - ARIMA FITTING ------------------------------------------------------------

ggtsdisplay(bus3) #seasonality and cyclic patterns

#stationarity tests
kpss.test(bus3) #stationary
adf.test(bus3) #non-stationary
ndiffs(bus3)
nsdiffs(bus3)

bus3.diff.s <- diff(bus3, lag = 12)
ggtsdisplay(bus3.diff.s)

#stationarity tests
kpss.test(bus3.diff.s) #stationary
adf.test(bus3.diff.s) #non-stationary
ndiffs(bus3.diff.s)
nsdiffs(bus3.diff.s)

bus3.diff.s.l <- diff(bus3.diff.s, lag = 1)
ggtsdisplay(bus3.diff.s.l)

#stationarity tests
kpss.test(bus3.diff.s.l) #stationary
adf.test(bus3.diff.s.l) #stationary
ndiffs(bus3.diff.s.l)
nsdiffs(bus3.diff.s.l)

#ARIMA initial suggestion: ARIMA(0,1,0)(0,1,1)[12]

Arima(bus3, order=c(0,1,0), seasonal=list(order=c(0,1,1), period=12)) # 3647.13 - initial model
Arima(bus3, order=c(1,1,0), seasonal=list(order=c(0,1,1), period=12)) # 3648.12
Arima(bus3, order=c(0,1,1), seasonal=list(order=c(0,1,1), period=12)) # 3647.8

Arima(bus3, order=c(0,1,0), seasonal=list(order=c(0,1,0), period=12)) # 3707.53
Arima(bus3, order=c(0,1,0), seasonal=list(order=c(0,1,2), period=12)) # 3649.23
Arima(bus3, order=c(0,1,0), seasonal=list(order=c(1,1,0), period=12)) # 3681.47

#ARIMA selected model: ARIMA(0,1,0)(0,1,1)[12]

fit.bus3 <- Arima(bus3, order=c(0,1,0), seasonal=list(order=c(0,1,1), period=12))
forecast.fit.bus3 <- forecast(fit.bus3, h=12)

checkresiduals(fit.bus3)

# bus 3 - AUTO-ARIMA FORECAST ------------------------------------------------------------

auto.arima(bus3) # ARIMA(1,0,0)(1,0,0)[12] with non-zero mean // AICc = 4039.86
auto.arima(bus3, stepwise = F, approximation = F, lambda = "auto") # ARIMA(3,1,0)(2,0,0)[12] // lambda= 1.999927 // 8198.66
auto.arima(bus3, stepwise = F, approximation = F) # ARIMA(1,0,0)(1,0,0)[12] with non-zero mean // 4039.86
fit.bus3.auto <- auto.arima(bus3)
fit.bus3.auto.lambda <- auto.arima(bus3, stepwise = F, approximation = F, lambda = "auto")
forecast(fit.bus3.auto, h=12) %>% autoplot()
forecast(fit.bus3.auto.lambda, h=12) %>% autoplot()

checkresiduals(fit.bus3.auto)
checkresiduals(fit.bus3.auto.lambda)

auto.arima(bus3, stepwise = F, approximation = F, d = 1, D = 1) #3670.51
auto.arima(bus3, stepwise = F, approximation = F, D = 1) #3700.77
auto.arima(bus3, stepwise = F, approximation = F, d = 1) #4008.44

# bus 3 - other forecasts ------------------------------------------------------------

fit.ets.bus3 <- ets(bus3, model = "ZAZ")
forecast.ets.AAA.bus3 <- forecast(ets(bus3, model = "ZAZ"), h=12)
forecast.ets.bus3 <- forecast(fit.ets.bus3, h=12, PI=TRUE, level=c(90))
autoplot(forecast.ets.bus3)
autoplot(forecast.ets.AAA.bus3)

checkresiduals(fit.ets.bus3)

fit.hw.a.bus3 <- hw(bus3 , damped=FALSE, seasonal="additive")
forecast.hw.a.bus3 <- forecast(fit.hw.a.bus3, h=12, PI=TRUE)
autoplot(forecast.hw.a.bus3)

fit.hw.m.bus3 <- hw(bus3 , damped=FALSE, seasonal="multiplicative")
forecast.hw.m.bus3 <- forecast(fit.hw.m.bus3, h=12, PI=TRUE)
autoplot(forecast.hw.m.bus3)

checkresiduals(fit.hw.a.bus3)
checkresiduals(fit.hw.m.bus3) #residuals are not white noise

# FINAL GRAPHS/MODELS -------------------------------------------------------------------------

autoplot(bus3) +
  autolayer(forecast.fit.bus3, PI = F, series = "arima") +
  autolayer(forecast.ets.bus3, PI = F, series = "ETS") +
  # autolayer(forecast.fit.hw.bus.merge, PI = F, series = "hw.merge") +
  autolayer(forecast.fit.ets.bus.merge2, PI = F, series = "ETS.merge") +
  autolayer(forecast.fit.auto.arima.bus.merge, PI = F, series = "arima.merge")
  
autoplot(bus3, main = "2025 Forecast of Bus Passengers", ylab = "Number of Passengers", xlab = "Year") +
  autolayer(forecast.fit.ets.bus.merge2) +
  scale_y_continuous(labels = label_comma())

summary(forecast.fit.ets.bus.merge2)
summary(forecast.fit.auto.arima.bus.merge)
summary(forecast.ets.bus3)
summary(forecast.fit.bus3)

sum(forecast.fit.ets.bus.merge2[["mean"]])

# bus 3 - train/test -----------------------------------------------------------------

# Candidate models:
# - fit.bus3
# - fit.ets.bus3
# - fit.hw.a.bus3

bus3.train <- window(bus3, end = c(2023, 12))
bus.test <- window(bus3, start = c(2024,1))
h = length(bus.test)

fit.bus3.train <- Arima(bus3.train, order=c(0,1,0), seasonal=list(order=c(0,1,1), period=12))
forecast.fit.bus3.train <- forecast(fit.bus3.train, h = h)
accuracy(forecast.fit.bus3.train, bus.test)

fit.ets.bus3.train <- ets(bus3.train, model = "ZAA")
forecast.fit.ets.bus3.train <- forecast(fit.ets.bus3.train, h = h)
accuracy(forecast.fit.ets.bus3.train, bus.test)

fit.hw.a.bus3.train <- hw(bus3.train , damped=FALSE, seasonal="additive")
forecast.fit.hw.a.bus3.train <- forecast(fit.hw.a.bus3.train, h = h)
accuracy(forecast.fit.hw.a.bus3.train, bus.test)

forecast.combined.bus3.train <- (forecast.fit.ets.bus3.train[["mean"]] + forecast.fit.bus3.train[["mean"]])/2

autoplot(bus3) +
  autolayer(forecast.fit.bus3.train, PI = F, series = "arima") +
  autolayer(forecast.fit.ets.bus3.train, PI = F, series = "ets") +
  # autolayer(forecast.fit.hw.a.bus3.train, PI = F, series = "hw") +
  autolayer(forecast.combined.bus3.train, PI = F, series = "Combined") +
  autolayer(forecast.arima.bus.merge.train, PI = F, series = "auto ARIMA merge") +
  # autolayer(forecast.fit.auto.arima.bus.merge2, PI = F, series = "auto ARIMA 2") +
  autolayer(forecast.ets.bus.merge.train, PI = F, series = "ETS merge") +
  autolayer(forecast.hw.bus.merge.train, PI = F, series = "hw") +
  autolayer(forecast.combined.bus.merge.train, series = "Combination merge")

#accuracy(forecast.hw.bus.merge.train, bus.test)
accuracy(forecast.ets.bus.merge.train, bus.test)
accuracy(forecast.arima.bus.merge.train, bus.test)
accuracy(forecast.combined.bus.merge.train, bus.test)
accuracy(forecast.fit.bus3.train, bus.test)
accuracy(forecast.fit.ets.bus3.train, bus.test)
accuracy(forecast.combined.bus3.train, bus.test)

# FINAL MODEL CANDIDATES -----------------------------------------------------------------

forecast.fit.bus3
forecast.ets.bus3
forecast.fit.ets.bus.merge2
forecast.fit.auto.arima.bus.merge

summary(forecast.fit.ets.bus.merge2)
summary(forecast.fit.auto.arima.bus.merge)
summary(forecast.ets.bus3)
summary(forecast.fit.bus3)

autoplot(fit.ets.bus.merge2)
summary(fit.ets.bus.merge2)

sum(forecast.fit.ets.bus.merge2$lower[, "95%"])-159104579
sum(forecast.fit.ets.bus.merge2$upper[, "95%"])-159104579

# EXPLORATION -----------------------------------------------------------------

ggtsdisplay(bus5)
ggsubseriesplot(bus5)
ggseasonplot(bus5)
ggtsdisplay(bus6)
ggsubseriesplot(bus6)

bus4.drift <- rwf(bus4, drift = TRUE, h = 80)
bus4.snaive <- snaive(bus4, h = 80)
bus4.hw <- hw(bus4, damped = FALSE, h = 80, seasonal = "additive")
autoplot(bus3) +
  autolayer(bus4.drift, PI = F, series = "drift") +
  autolayer(bus4.snaive, PI = F, series = "snaive") +
  autolayer(bus4.hw, PI = F, series = "hw") +
  xlab("Years") +
  ylab("Passengers")