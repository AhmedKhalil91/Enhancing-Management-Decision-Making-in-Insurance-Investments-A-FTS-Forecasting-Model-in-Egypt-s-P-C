library(readxl)
the_data <- read_excel("E:/my work/كتب وابحاث/my publication/Paper 12 (2025)/الجزء العملي/paper data.xlsx")
View(the_data)

ROI  <- ts(the_data$`Acual Values`, start = 1996, frequency = 1)

actual_values <- the_data$`Acual Values`[1:23]
forecast_values <- the_data$`Forecast ANN`[1:23]
n_params<- 12

# Calculate AIC and BIC for FTS
calculate_fts_criteria <- function(forecast_values, actual_values, n_params) {
  n <- length(actual_values)
  residuals <- actual_values - forecast_values
  rss <- sum(residuals^2, na.rm = TRUE)
  
  aic <- n * log(rss/n) + 2 * n_params
  bic <- n * log(rss/n) + n_params * log(n)
  
  return(list(AIC = aic, BIC = bic))
}

criteria <- calculate_fts_criteria(forecast_values, actual_values, n_params)

print(criteria)



