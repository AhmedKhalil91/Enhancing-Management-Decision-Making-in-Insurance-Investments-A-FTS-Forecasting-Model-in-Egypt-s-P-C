#the implementation of ARIMA model
library(forecast)
library(TTR)
library(tseries)


library(readxl)
the_data <- read_excel("E:/my work/كتب وابحاث/my publication/Paper 12 (2025)/الجزء العملي/paper data.xlsx")
View(the_data)

#Total ROI data

#Plot the time series and checking the stationary of time series data
set.seed(123)
ROI  <- ts(the_data$`Acual Values`, start = 1996, frequency = 1)
Train <- window(ROI, end = 2018)
Test <- window(ROI, start = 2019)
plot(ROI)
plot.ts(Train)
ROI
Train
acf(Train)
pacf(Train)
adf.test(Train)

#build the best ARIMA model for Market data

auto.arima(Train,ic= "bic", trace=TRUE)
ROI_model= auto.arima(Train) 
ROI_model
ROI_model$aic
accuracy(ROI_model)
plot(Train)

#CHECK THE RESIDUALS OF THE BEST MODEL FOR Market DATA

ROI_residuals<- residuals(ROI_model)
acf(ROI_residuals)
plot.ts(ROI_residuals)
gghistogram(ROI_residuals)
Box.test(ROI_residuals, lag=1, type = "Box-Pierce")
Box.test(ROI_residuals, lag=1, type = "Ljung-Box")

#USING THE MODEL FOR FORCASTING THE PERIOD FROM 2019-2023 

forecast_ROI <- forecast(ROI_model, h=10)

forecast_ROI$fitted
forecast_ROI$residuals
forecast_ROI$model
forecast_ROI
Test
accuracy(forecast_ROI)
plot(forecast_ROI)


#######################################################################################################
#######################################################################################################
install.packages("fpp2")
library("fpp2")

#the implementation of Exponential Smooth (ES) model


#build the best EXP model for ROI data

ROI_modelEXP= ets(Train)
ROI_modelEXP
accuracy(ROI_modelEXP)
plot(ROI_modelEXP)

#USING THE MODEL FOR FORCASTING THE PERIOD FROM 2018-2023 

forecast_ROIEXP <- forecast(ROI_modelEXP, h=10)
forecast_ROIEXP$fitted
forecast_ROIEXP$residuals
forecast_ROIEXP$model
forecast_ROIEXP
Test
accuracy(forecast_ROIEXP)
plot(forecast_ROIEXP)


#####################################################################################
# linear regression model
X= the_data$Year
X= X[1:23]
y= the_data$`Acual Values`
y= y[1:23]
# Create a data frame for the linear model
data <- data.frame(x = X, y = y)
data <- data[1:23,]
future_years <- data.frame(year = seq(2019, 2023, by = 1)) 

# Fit a linear regression model
linear_model <- lm(y ~ X, data = data)

# Summary of the model
summary(linear_model)

aic_lr <- AIC(linear_model)
bic_lr <- BIC(linear_model)

cat("Linear Regression Model:\n")
cat("AIC:", aic_lr, "\n")
cat("BIC:", bic_lr, "\n")

# Predict the values for the next 10 years using the model
predictions <- predict(linear_model)
print(predictions)


forecast_data <- data.frame(
  year = future_years$year, 
  predicted_value = predictions[1:length(future_years$year)]  # Take only first 5 predictions
)

print(forecast_data)


############################################################################################

# install package

install.packages("sweep")
install.packages("nnfor")
install.packages("forecast")
install.packages("MASS")
install.packages("neuralnet")

library(MASS) 
library("nnfor")
library("forecast")
library("neuralnet")


#build the best ANN model for ROI data and USING THE MODEL FOR FORCASTING THE PERIOD FROM 2019-2023 

set.seed(11)
ROI_modelANN= nnetar(actual_values, p=1,size= 7)
ROI_modelANN
ROI_modelANN$fitted
accuracy(ROI_modelANN)

forecast_ROIANN <- forecast(ROI_modelANN, h= 5)
forecast_ROIANN$model
forecast_ROIANN
forecast_values
plot(forecast_ROIANN)
plot(ROI_modelANN)
