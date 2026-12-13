setwd("C:\\Users\\Krishna\\Desktop")
data<-read.csv("EVT.csv")
data<-data[-1,]
head(data)
ts.plot(data$returns)
acf(data$returns,ylim=c(-0.5,0.5))
install.packages("forecast")
library(forecast)
library(readxl)
library(FinTS)
library(tseries)
library(forecast)
library(FinTS)



data <- read_excel("NIFTY50_NIFTYBANK_Aligned.xlsx")




var_data<-read.csv("VAR F.csv")
var_data<-var_data[,-8]
library(tseries)

adf.test(data$NIFTY50_Return)
adf.test(data$NIFTYBank_Return)
adf.test(data$SP500_Return)
adf.test(data$VIX_Change)
adf.test(data$USDINR_LogChange)
kpss.test(data$NIFTY50_Return)
kpss.test(data$NIFTYBank_Return)
kpss.test(data$SP500_Return)
kpss.test(data$VIX_Change)
kpss.test(data$USDINR_LogChange)
install.packages("vars")  # Run only if not already installed
library(vars)

# Select the five variables for the VAR
var_data <- var_data[, c(
  "NIFTY50_Return",
  "NIFTYBank_Return",
  "SP500_Return",
  "VIX_Change",
  "USDINR_LogChange","Oil_Return"
)]

# Select the lag length
lag_selection <- VARselect(
  var_data,
  lag.max = 10,
  type = "const"
)

print(lag_selection$selection)
print(lag_selection$criteria)



# Install only if required
install.packages("rugarch")

library(rugarch)

# Extract NIFTY 50 returns
returns <- na.omit(data$returns)

# Convert to numeric
returns <- as.numeric(returns)

# Convert decimal returns into percentage returns
# Only do this if your returns are currently in decimal form
returns <- returns * 100

# Basic summary
summary(returns)

# Number of observations
length(returns)



library(forecast)



# Auto ARIMA selection
arima_model <- auto.arima(
  returns,
  d = 0,
  seasonal = FALSE,
  stationary = TRUE,
  ic = "bic",
  stepwise = FALSE,
  approximation = FALSE,
  trace = TRUE
)

# Display selected model
summary(arima_model)

# Extract AR and MA orders
arma_order <- arimaorder(arima_model)

p <- arma_order["p"]
q <- arma_order["q"]

cat("Selected AR order:", p, "\n")
cat("Selected MA order:", q, "\n")
auto.arima(returns)


library(forecast)



library(forecast)

# Default Auto ARIMA (AICc)
model_default <- auto.arima(returns)

# AIC-selected model
model_aic <- auto.arima(
  returns,
  d = 0,
  stationary = TRUE,
  seasonal = FALSE,
  ic = "aic",
  stepwise = FALSE,
  approximation = FALSE
)

# BIC-selected model
model_bic <- auto.arima(
  returns,
  d = 0,
  stationary = TRUE,
  seasonal = FALSE,
  ic = "bic",
  stepwise = FALSE,
  approximation = FALSE
)

# Verify selected orders
arimaorder(model_default)
arimaorder(model_aic)
arimaorder(model_bic)

# Default model
checkresiduals(model_default, lag = 20)

# AIC model
checkresiduals(model_aic, lag = 20)

# BIC model
checkresiduals(model_bic, lag = 20)


models_list <- list(
  Default = model_default,
  AIC = model_aic,
  BIC = model_bic
)

for (name in names(models_list)) {
  
  fit <- models_list[[name]]
  
  order <- arimaorder(fit)
  
  fitdf <- order["p"] + order["q"]
  
  cat("\nModel:", name, "\n")
  print(
    Box.test(
      residuals(fit),
      lag = 20,
      type = "Ljung-Box",
      fitdf = fitdf
    )
  )
}


library(FinTS)
for (name in names(models_list)) {
  
  fit <- models_list[[name]]
  
  e <- na.omit(as.numeric(residuals(fit)))
  
  cat("\nARCH-LM Test:", name, "\n")
  
  print(
    ArchTest(
      e,
      lags = 12
    )
  )
}

for (name in names(models_list)) {
  
  fit <- models_list[[name]]
  
  e <- na.omit(as.numeric(residuals(fit)))
  
  cat("\nSquared Residual Test:", name, "\n")
  
  print(
    Box.test(
      e^2,
      lag = 20,
      type = "Ljung-Box"
    )
  )
}


models <- list(
  
  GARCH_11 = list(
    model = "sGARCH",
    order = c(1, 1)
  ),
  
  EGARCH_11 = list(
    model = "eGARCH",
    order = c(1, 1)
  ),
  
  EGARCH_12 = list(
    model = "eGARCH",
    order = c(1, 2)
  ),
  
  EGARCH_21 = list(
    model = "eGARCH",
    order = c(2, 1)
  ),
  
  GJRGARCH_11 = list(
    model = "gjrGARCH",
    order = c(1, 1)
  )
  
)

distributions <- c("std", "sstd")

fits <- list()

for (m in names(models)) {
  
  for (d in distributions) {
    
    spec <- ugarchspec(
      
      variance.model = list(
        model = models[[m]]$model,
        garchOrder = models[[m]]$order
      ),
      
      mean.model = list(
        armaOrder = c(1, 1),
        include.mean = TRUE
      ),
      
      distribution.model = d
      
    )
    
    fit_name <- paste(m, d, sep = "_")
    
    fits[[fit_name]] <- tryCatch(
      
      ugarchfit(
        spec = spec,
        data = returns,
        solver = "hybrid"
      ),
      
      error = function(e) {
        message("Failed: ", fit_name, " - ", e$message)
        NULL
      }
      
    )
    
    cat("Completed:", fit_name, "\n")
    
  }
}



valid_fits <- Filter(Negate(is.null), fits)

model_results <- do.call(
  rbind,
  lapply(names(valid_fits), function(name) {
    
    fit <- valid_fits[[name]]
    ic <- infocriteria(fit)
    
    data.frame(
      Model = name,
      LogLikelihood = as.numeric(likelihood(fit)),
      AIC = as.numeric(ic[1]),
      BIC = as.numeric(ic[2]),
      Convergence = fit@fit$convergence
    )
    
  })
)

model_results <- model_results[
  model_results$Convergence == 0,
]

model_results <- model_results[
  order(model_results$BIC),
]

rownames(model_results) <- NULL

print(model_results)


best_name <- model_results$Model[1]

best_model <- valid_fits[[best_name]]

cat("Best model by BIC:", best_name, "\n")

show(best_model)


z <- as.numeric(
  residuals(best_model, standardize = TRUE)
)

# Residual autocorrelation
Box.test(
  z,
  lag = 30,
  type = "Ljung-Box"
)

# Squared residual autocorrelation
Box.test(
  z^2,
  lag = 20,
  type = "Ljung-Box"
)

# ARCH-LM
library(FinTS)

ArchTest(
  z,
  lags = 12
)


# ARMA(2,3) + EGARCH(1,1) + skewed Student-t

spec_arma23 <- ugarchspec(
  
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(2, 3),
    include.mean = TRUE
  ),
  
  distribution.model = "sstd"
)

fit_arma23 <- ugarchfit(
  spec = spec_arma23,
  data = returns,
  solver = "hybrid"
)

show(fit_arma23)


z23 <- as.numeric(
  residuals(fit_arma23, standardize = TRUE)
)

# Standardized residuals
Box.test(
  z23,
  lag = 20,
  type = "Ljung-Box",
  fitdf = 5
)

# Squared standardized residuals
Box.test(
  z23^2,
  lag = 20,
  type = "Ljung-Box"
)

# ARCH-LM
FinTS::ArchTest(
  z23,
  lags = 12
)



# ACF and PACF of standardized residuals
par(mfrow = c(2, 1))

acf(z, lag.max = 40,
    main = "ACF of Standardized Residuals")



par(mfrow = c(2, 1))

acf(z^2, lag.max = 40,
    main = "ACF of Squared Standardized Residuals")

pacf(z^2, lag.max = 40,
     main = "PACF of Squared Standardized Residuals")

par(mfrow = c(1, 1))



# ACF of standardized residuals, excluding lag zero
acf_values <- as.numeric(
  acf(z, lag.max = 40, plot = FALSE)$acf
)[-1]

n <- length(z)
bound <- 1.96 / sqrt(n)

plot(
  1:40, acf_values,
  type = "h",
  ylim = c(-0.05, 0.05),
  xlab = "Lag",
  ylab = "ACF",
  main = "Zoomed ACF of Standardized Residuals"
)

abline(h = c(-bound, bound), lty = 2)
abline(h = 0)

acf_squared <- as.numeric(
  acf(z^2, lag.max = 40, plot = FALSE)$acf
)[-1]

plot(
  1:40, acf_squared,
  type = "h",
  ylim = c(-0.05, 0.05),
  xlab = "Lag",
  ylab = "ACF",
  main = "Zoomed ACF of Squared Standardized Residuals"
)

abline(h = c(-bound, bound), lty = 2)
abline(h = 0)



library(rugarch)

mean_orders <- list(
  ARMA_1_1 = c(1,1),
  ARMA_2_1 = c(2,1),
  ARMA_1_2 = c(1,2),
  ARMA_2_2 = c(2,2),
  ARMA_3_2 = c(3,2),
  ARMA_2_3 = c(2,3)
)

mean_fits <- list()

for (m in names(mean_orders)) {
  
  spec <- ugarchspec(
    mean.model = list(
      armaOrder = mean_orders[[m]],
      include.mean = TRUE
    ),
    variance.model = list(
      model = "eGARCH",
      garchOrder = c(1,1)
    ),
    distribution.model = "sstd"
  )
  
  mean_fits[[m]] <- ugarchfit(
    spec = spec,
    data = returns,
    solver = "hybrid"
  )
}

mean_comparison <- data.frame(
  Model = names(mean_fits),
  AIC = sapply(mean_fits, function(x) infocriteria(x)[1]),
  BIC = sapply(mean_fits, function(x) infocriteria(x)[2]),
  Convergence = sapply(mean_fits, function(x) x@fit$convergence)
)

mean_comparison[order(mean_comparison$BIC), ]


# Remove incomplete observations
var_data <- na.omit(var_data)

# Check dimensions
dim(var_data)

# Check variable names
colnames(var_data)

library(tseries)

for (v in colnames(var_data)) {
  
  cat("\nADF Test:", v, "\n")
  
  
  
  library(vars)
  
  # Estimate VAR with 10 lags
  var10 <- VAR(
    var_data,
    p = 10,
    type = "const"
  )
  
  # Information criteria
  VARselect(
    var_data,
    lag.max = 10,
    type = "const"
  )
  
  # Granger causality: do other variables jointly
  # help predict NIFTY 50?
  causality(
    var10,
    cause = c(
      "NIFTYBank_Return",
      "SP500_Return",
      "VIX_Change",
      "USDINR_LogChange",
      "Oil_Return"
    )
  )  
  print(
    adf.test(var_data[[v]])
  )
}


library(vars)

# Estimate VAR with 10 lags
var10 <- VAR(
  var_data,
  p = 10,
  type = "const"
)

# Information criteria
VARselect(
  var_data,
  lag.max = 10,
  type = "const"
)

# Granger causality: do other variables jointly
# help predict NIFTY 50?
causality(
  var10,
  cause = c(
    "NIFTYBank_Return",
    "SP500_Return",
    "VIX_Change",
    "USDINR_LogChange",
    "Oil_Return"
  )
)  
print(
  adf.test(var_data[[v]])
)




library(vars)

# Estimate VAR with 10 lags
var10 <- VAR(
  var_data,
  p = 10,
  type = "const"
)

# Information criteria
VARselect(
  var_data,
  lag.max = 10,
  type = "const"
)

# Granger causality: do other variables jointly
# help predict NIFTY 50?
causality(
  var10,
  cause = c(
    "NIFTYBank_Return",
    "SP500_Return",
    "VIX_Change",
    "USDINR_LogChange",
    "Oil_Return"
  )
)


library(car)

external_variables <- c(
  "NIFTYBank_Return",
  "SP500_Return",
  "VIX_Change",
  "USDINR_LogChange",
  "Oil_Return"
)

joint_tests <- lapply(external_variables, function(v) {

  restrictions <- paste0(v, ".l", 1:10)

  test <- linearHypothesis(
    nifty_equation,
    restrictions
  )

  data.frame(
    Variable = v,
    F_Statistic = test[2, "F"],
    P_Value = test[2, "Pr(>F)"]
  )
})

joint_results <- do.call(rbind, joint_tests)

print(joint_results)
# Inspect the NIFTY 50 equation
nifty_equation<-summary(var10)$varresult$NIFTY50_Return

names(coef(nifty_equation))

nifty_lm <- var10$varresult$NIFTY50_Return

names(coef(nifty_lm))


library(car)

external_variables <- c(
  "NIFTYBank_Return",
  "SP500_Return",
  "VIX_Change",
  "USDINR_LogChange",
  "Oil_Return"
)

joint_tests <- lapply(external_variables, function(v) {
  
  b <- coef(nifty_lm)
  coef_names <- paste0(v, ".l", 1:10)
  
  L <- matrix(0, nrow = 10, ncol = length(b))
  colnames(L) <- names(b)
  
  for (i in 1:10) {
    L[i, coef_names[i]] <- 1
  }
  
  test <- linearHypothesis(
    nifty_lm,
    hypothesis.matrix = L,
    rhs = rep(0, 10)
  )
  
  data.frame(
    Variable = v,
    F_Statistic = test[2, "F"],
    P_Value = test[2, "Pr(>F)"]
  )
})

joint_results <- do.call(rbind, joint_tests)

print(joint_results)

roots(var10)

serial.test(
  var10,
  lags.pt = 20,
  type = "PT.asymptotic"
)


# Extract NIFTY 50 residuals from VAR(10)
var_residuals <- residuals(var10)

nifty_residuals <- as.numeric(
  var_residuals[, "NIFTY50_Return"]
)

nifty_residuals <- na.omit(nifty_residuals)

summary(nifty_residuals)


library(rugarch)

nifty_residuals_pct <- nifty_residuals * 100

garch_models <- list(
  sGARCH_11 = list(model = "sGARCH", order = c(1,1)),
  GJR_11    = list(model = "gjrGARCH", order = c(1,1)),
  EGARCH_11 = list(model = "eGARCH", order = c(1,1)),
  EGARCH_12 = list(model = "eGARCH", order = c(1,2)),
  EGARCH_21 = list(model = "eGARCH", order = c(2,1))
)

garch_fits <- list()

for (m in names(garch_models)) {
  
  spec <- ugarchspec(
    mean.model = list(
      armaOrder = c(0,0),
      include.mean = FALSE
    ),
    
    variance.model = list(
      model = garch_models[[m]]$model,
      garchOrder = garch_models[[m]]$order
    ),
    
    distribution.model = "std"
  )
  
  garch_fits[[m]] <- ugarchfit(
    spec = spec,
    data = nifty_residuals_pct,
    solver = "hybrid"
  )
  
  cat("Estimated:", m, "\n")
}



garch_comparison <- data.frame(
  Model = names(garch_fits),
  
  LogLikelihood = sapply(garch_fits, likelihood),
  
  AIC = sapply(
    garch_fits,
    function(x) infocriteria(x)[1]
  ),
  
  BIC = sapply(
    garch_fits,
    function(x) infocriteria(x)[2]
  ),
  
  Convergence = sapply(
    garch_fits,
    function(x) x@fit$convergence
  )
)

garch_comparison <- garch_comparison[
  order(garch_comparison$BIC), ]

print(garch_comparison)


egarch11_std_spec <- ugarchspec(
  mean.model = list(
    armaOrder = c(0,0),
    include.mean = FALSE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,1)
  ),
  distribution.model = "std"
)

egarch11_sstd_spec <- ugarchspec(
  mean.model = list(
    armaOrder = c(0,0),
    include.mean = FALSE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,1)
  ),
  distribution.model = "sstd"
)

egarch11_std <- ugarchfit(
  spec = egarch11_std_spec,
  data = nifty_residuals_pct,
  solver = "hybrid"
)

egarch11_sstd <- ugarchfit(
  spec = egarch11_sstd_spec,
  data = nifty_residuals_pct,
  solver = "hybrid"
)


# Compare EGARCH(1,1) innovation distributions

egarch_distribution_comparison <- data.frame(
  
  Distribution = c("Student-t", "Skewed Student-t"),
  
  LogLikelihood = c(
    likelihood(egarch11_std),
    likelihood(egarch11_sstd)
  ),
  
  AIC = c(
    infocriteria(egarch11_std)[1],
    infocriteria(egarch11_sstd)[1]
  ),
  
  BIC = c(
    infocriteria(egarch11_std)[2],
    infocriteria(egarch11_sstd)[2]
  ),
  
  Convergence = c(
    egarch11_std@fit$convergence,
    egarch11_sstd@fit$convergence
  )
)

egarch_distribution_comparison <- egarch_distribution_comparison[
  order(egarch_distribution_comparison$BIC),
]

print(egarch_distribution_comparison)


# Select EGARCH(1,1) Student-t
best_egarch <- egarch11_std

# Extract standardised residuals
z <- as.numeric(residuals(best_egarch, standardize = TRUE))
z <- na.omit(z)

# 1. Ljung-Box test on standardised residuals
Box.test(z, lag = 20, type = "Ljung-Box")

# 2. Ljung-Box test on squared standardised residuals
Box.test(z^2, lag = 20, type = "Ljung-Box")

# 3. ARCH-LM test
FinTS::ArchTest(z, lags = 12)

# 4. Residual plots
par(mfrow = c(2,2))
plot(z, main = "Standardised Residuals")

acf(z, main = "ACF of Standardised Residuals")
acf(z^2, main = "ACF of Squared Standardised Residuals")
qqnorm(z)
qqline(z, col = "red")
par(mfrow = c(1,1))



# Inspect the fitted EGARCH specification
show(best_egarch)

# Check the fitted mean equation
coef(best_egarch)

# Check ARCH effects using the standardised residuals
FinTS::ArchTest(z, lags = 12)
FinTS::ArchTest(z, lags = 20)


library(rugarch)

arma_orders <- list(
  ARMA_00 = c(0,0),
  ARMA_10 = c(1,0),
  ARMA_01 = c(0,1),
  ARMA_11 = c(1,1),
  ARMA_21 = c(2,1),
  ARMA_12 = c(1,2)
)

arma_fits <- list()

for (m in names(arma_orders)) {
  
  spec <- ugarchspec(
    mean.model = list(
      armaOrder = arma_orders[[m]],
      include.mean = TRUE
    ),
    variance.model = list(
      model = "eGARCH",
      garchOrder = c(1,1)
    ),
    distribution.model = "std"
  )
  
  arma_fits[[m]] <- ugarchfit(
    spec = spec,
    data = nifty_residuals,
    solver = "hybrid"
  )
}



arma_comparison <- data.frame(
  Model = names(arma_fits),
  
  LogLikelihood = sapply(
    arma_fits, likelihood
  ),
  
  AIC = sapply(
    arma_fits, function(x) infocriteria(x)[1]
  ),
  
  BIC = sapply(
    arma_fits, function(x) infocriteria(x)[2]
  ),
  
  Convergence = sapply(
    arma_fits, function(x) x@fit$convergence
  )
)

arma_comparison <- arma_comparison[
  order(arma_comparison$BIC), ]

print(arma_comparison)


# Extract the two candidate models
fit_10 <- arma_fits[["ARMA_10"]]
fit_11 <- arma_fits[["ARMA_11"]]

# Standardised residuals
z10 <- na.omit(as.numeric(
  residuals(fit_10, standardize = TRUE)
))

z11 <- na.omit(as.numeric(
  residuals(fit_11, standardize = TRUE)
))

# Ljung-Box tests
Box.test(z10, lag = 20, type = "Ljung-Box")
Box.test(z11, lag = 20, type = "Ljung-Box")

# Ljung-Box tests on squared residuals
Box.test(z10^2, lag = 20, type = "Ljung-Box")
Box.test(z11^2, lag = 20, type = "Ljung-Box")

# ARCH-LM tests
FinTS::ArchTest(z10, lags = 12)
FinTS::ArchTest(z11, lags = 12)


# ARMA(1,1) mean equation with EGARCH(1,1)
spec_egarch11 <- ugarchspec(
  mean.model = list(
    armaOrder = c(1, 1),
    include.mean = TRUE
  ),
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1, 1)
  ),
  distribution.model = "std"
)

fit_egarch11 <- ugarchfit(
  spec = spec_egarch11,
  data = nifty_residuals,
  solver = "hybrid"
)

show(fit_egarch11)




library(rugarch)

# Prepare NIFTY 50 residual series
# Use the same series used in your previous GARCH estimation
nifty_residuals <- na.omit(as.numeric(nifty_residuals))

# Candidate GARCH specifications
garch_models <- list(
  sGARCH_11 = list(model = "sGARCH", order = c(1, 1)),
  EGARCH_11 = list(model = "eGARCH", order = c(1, 1)),
  EGARCH_12 = list(model = "eGARCH", order = c(1, 2)),
  EGARCH_21 = list(model = "eGARCH", order = c(2, 1)),
  GJRGARCH_11 = list(model = "gjrGARCH", order = c(1, 1))
)

# Innovation distributions
distributions <- c("std", "sstd")

# Store fitted models
garch_fits <- list()

# Estimate all combinations
for (m in names(garch_models)) {
  
  for (d in distributions) {
    
    spec <- ugarchspec(
      mean.model = list(
        armaOrder = c(1, 1),
        include.mean = TRUE
      ),
      
      variance.model = list(
        model = garch_models[[m]]$model,
        garchOrder = garch_models[[m]]$order
      ),
      
      distribution.model = d
    )
    
    model_name <- paste(m, d, sep = "_")
    
    garch_fits[[model_name]] <- ugarchfit(
      spec = spec,
      data = nifty_residuals,
      solver = "hybrid"
    )
    
    cat("Estimated:", model_name, "\n")
  }
}




# Extract model comparison statistics

comparison <- data.frame(
  Model = names(garch_fits),
  
  LogLikelihood = sapply(
    garch_fits,
    likelihood
  ),
  
  AIC = sapply(
    garch_fits,
    function(x) infocriteria(x)[1]
  ),
  
  BIC = sapply(
    garch_fits,
    function(x) infocriteria(x)[2]
  ),
  
  Convergence = sapply(
    garch_fits,
    function(x) x@fit$convergence
  )
)

# Sort according to BIC
comparison <- comparison[
  order(comparison$BIC),
]

print(comparison)




# Keep only successfully converged models
valid_models <- comparison[
  comparison$Convergence == 0,
]

# Identify the best model
best_name <- valid_models$Model[1]

best_garch <- garch_fits[[best_name]]

cat("Best model according to BIC:", best_name, "\n")

show(best_garch)



# Standardised residuals
z_best <- as.numeric(
  residuals(best_garch, standardize = TRUE)
)

z_best <- na.omit(z_best)

# Ljung-Box test on standardised residuals
Box.test(
  z_best,
  lag = 20,
  type = "Ljung-Box"
)

# Ljung-Box test on squared standardised residuals
Box.test(
  z_best^2,
  lag = 20,
  type = "Ljung-Box"
)

# ARCH-LM test
FinTS::ArchTest(
  z_best,
  lags = 12
)

FinTS::ArchTest(
  z_best,
  lags = 20
)



# Extract standardised residuals
z <- as.numeric(
  residuals(fit_egarch11, standardize = TRUE)
)

# Remove missing observations
z <- na.omit(z)

# Extract conditional volatility
sigma_t <- as.numeric(
  sigma(fit_egarch11)
)

# Extract residuals before standardisation
epsilon_t <- as.numeric(
  residuals(fit_egarch11, standardize = FALSE)
)

# Basic summary
summary(z)

# Check observations
length(z)

# Check standardised residual distribution
sd(z)



par(mfrow = c(2, 2))

# Time series
plot(
  z,
  type = "l",
  main = "Standardised Residuals",
  xlab = "Time",
  ylab = "z"
)

# Histogram
hist(
  z,
  breaks = 50,
  probability = TRUE,
  main = "Distribution of Standardised Residuals",
  xlab = "Standardised Residuals"
)

# Q-Q plot
qqnorm(z)
qqline(z, col = "red")

# ACF
acf(
  z,
  main = "ACF of Standardised Residuals"
)

par(mfrow = c(1, 1))



# Convert negative shocks into positive losses
loss_z <- -z

# Keep positive losses only
loss_z <- loss_z[loss_z > 0]

# Summary of downside losses
summary(loss_z)

# Plot downside loss distribution
hist(
  loss_z,
  breaks = 50,
  probability = TRUE,
  main = "Downside Standardised Losses",
  xlab = "Loss magnitude"
)



# Candidate thresholds: 80th to 98th percentiles
thresholds <- as.numeric(
  quantile(
    loss_z,
    probs = seq(0.80, 0.98, by = 0.01)
  )
)

# Mean Residual Life
mrl <- sapply(thresholds, function(u) {
  excess <- loss_z[loss_z > u] - u
  mean(excess)
})

# Number of exceedances
n_exc <- sapply(thresholds, function(u) {
  sum(loss_z > u)
})

# Plot both diagnostics
par(mfrow = c(1, 2))

plot(
  thresholds, mrl,
  type = "b",
  pch = 19,
  main = "Mean Residual Life Plot",
  xlab = "Threshold",
  ylab = "Mean Excess"
)

plot(
  thresholds, n_exc,
  type = "b",
  pch = 19,
  main = "Exceedance Count",
  xlab = "Threshold",
  ylab = "Number of Exceedances"
)

par(mfrow = c(1, 1))

# Display threshold table
threshold_table <- data.frame(
  Threshold = thresholds,
  Mean_Excess = mrl,
  Exceedances = n_exc
)

print(threshold_table)

install.packages("evd")
library(evd)

# Selected threshold
u <- 1.760362

# Extract exceedances
excess <- loss_z[loss_z > u] - u

# Fit GPD
gpd_fit <- fpot(
  loss_z,
  threshold = u,
  model = "gpd",
  std.err = TRUE
)

# Display results
summary(gpd_fit)

# GPD diagnostic plots
par(mfrow=c(2,2))
gpd.diag(gpd_fit)


library(ismev)

# Candidate thresholds
thresholds <- seq(1.50, 2.00, by = 0.05)

# Create results table
sensitivity_results <- data.frame(
  Threshold = numeric(),
  Exceedances = integer(),
  Scale = numeric(),
  Shape = numeric()
)

# Fit GPD at each threshold
for (u in thresholds) {
  
  fit <- ismev::gpd.fit(
    loss_z,
    threshold = u
  )
  
  sensitivity_results <- rbind(
    sensitivity_results,
    data.frame(
      Threshold = u,
      Exceedances = sum(loss_z > u),
      Scale = fit$mle[1],
      Shape = fit$mle[2]
    )
  )
}

print(sensitivity_results)



plot(sensitivity_results$Threshold,
     sensitivity_results$Shape,
     type = "b", pch = 19,
     xlab = "Threshold",
     ylab = "Shape Parameter",
     main = "GPD Shape Stability")

abline(v = 1.7604, col = "red", lty = 2)



plot(sensitivity_results$Threshold,
     sensitivity_results$Scale,
     type = "b", pch = 19,
     xlab = "Threshold",
     ylab = "Scale Parameter",
     main = "GPD Scale Stability")

abline(v = 1.7604, col = "red", lty = 2)



plot(sensitivity_results$Threshold,
     sensitivity_results$Exceedances,
     type = "b", pch = 19,
     xlab = "Threshold",
     ylab = "Number of Exceedances",
     main = "Exceedance Count")

abline(v = 1.7604, col = "red", lty = 2)



# Calculate modified scale
sensitivity_results$Modified_Scale <-
  sensitivity_results$Scale -
  sensitivity_results$Shape * sensitivity_results$Threshold

print(sensitivity_results)

# Plot modified scale stability
plot(
  sensitivity_results$Threshold,
  sensitivity_results$Modified_Scale,
  type = "b",
  pch = 19,
  xlab = "Threshold",
  ylab = "Modified Scale",
  main = "Modified GPD Scale Stability"
)





abline(v = 1.7604, col = "red", lty = 2)




# ============================================================
# GPD THRESHOLD SENSITIVITY ANALYSIS
# EGARCH(1,1) STANDARDISED DOWNSIDE LOSSES
# ============================================================

# 1. Load package
if (!requireNamespace("ismev", quietly = TRUE)) {
  install.packages("ismev")
}

library(ismev)

# ============================================================
# 2. PREPARE DATA
# ============================================================

# loss_z should contain positive downside standardised losses
loss_z <- as.numeric(loss_z)

loss_z <- loss_z[
  is.finite(loss_z) & loss_z > 0
]

N <- length(loss_z)

cat("Total downside loss observations:", N, "\n")

# ============================================================
# 3. SELECT CANDIDATE THRESHOLDS
# ============================================================

candidate_thresholds <- c(1.65, 1.70, 1.75, 1.80)

# ============================================================
# 4. FIT GPD AT EACH THRESHOLD
# ============================================================

candidate_fits <- list()

for (u in candidate_thresholds) {
  
  fit <- ismev::gpd.fit(
    xdat = loss_z,
    threshold = u
  )
  
  candidate_fits[[as.character(u)]] <- fit
  
  cat("\n====================================\n")
  cat("THRESHOLD:", u, "\n")
  cat("====================================\n")
  
  print(fit)
}

# ============================================================
# 5. PARAMETER COMPARISON
# ============================================================

parameter_comparison <- data.frame()

for (u in candidate_thresholds) {
  
  fit <- candidate_fits[[as.character(u)]]
  
  # GPD parameter estimates
  beta <- fit$mle[1]
  xi <- fit$mle[2]
  
  # Standard errors
  se_beta <- fit$se[1]
  se_xi <- fit$se[2]
  
  # Number of exceedances
  Nu <- sum(loss_z > u)
  
  # Modified scale parameter
  modified_scale <- beta - xi * u
  
  parameter_comparison <- rbind(
    parameter_comparison,
    
    data.frame(
      Threshold = u,
      Exceedances = Nu,
      Exceedance_Probability = Nu / N,
      
      Scale = beta,
      Scale_SE = se_beta,
      Scale_Lower = beta - 1.96 * se_beta,
      Scale_Upper = beta + 1.96 * se_beta,
      
      Shape = xi,
      Shape_SE = se_xi,
      Shape_Lower = xi - 1.96 * se_xi,
      Shape_Upper = xi + 1.96 * se_xi,
      
      Modified_Scale = modified_scale
    )
  )
}

cat("\n====================================\n")
cat("GPD PARAMETER COMPARISON\n")
cat("====================================\n")

print(parameter_comparison, digits = 5)

# ============================================================
# 6. VAR AND EXPECTED SHORTFALL COMPARISON
# ============================================================

alpha_values <- c(0.05, 0.01, 0.005)

risk_comparison <- data.frame()

for (u in candidate_thresholds) {
  
  fit <- candidate_fits[[as.character(u)]]
  
  beta <- fit$mle[1]
  xi <- fit$mle[2]
  
  Nu <- sum(loss_z > u)
  
  # Unconditional probability of exceeding threshold
  pu <- Nu / N
  
  for (alpha in alpha_values) {
    
    if (alpha >= pu) next
    
    # VaR calculation
    if (abs(xi) < 1e-8) {
      
      VaR <- u + beta * log(pu / alpha)
      
    } else {
      
      VaR <- u + (beta / xi) *
        ((pu / alpha)^xi - 1)
    }
    
    # Expected Shortfall
    if (xi < 1) {
      
      ES <- (VaR + beta - xi * u) / (1 - xi)
      
    } else {
      
      ES <- Inf
    }
    
    risk_comparison <- rbind(
      risk_comparison,
      
      data.frame(
        Threshold = u,
        Tail_Probability = alpha,
        Exceedances = Nu,
        VaR = VaR,
        ES = ES
      )
    )
  }
}

cat("\n====================================\n")
cat("VAR AND ES COMPARISON\n")
cat("====================================\n")

print(risk_comparison, digits = 5)

# ============================================================
# 7. GPD DIAGNOSTIC PLOTS FOR EACH THRESHOLD
# ============================================================

for (u in candidate_thresholds) {
  
  cat("\nDiagnostic plots for threshold:", u, "\n")
  
  fit <- candidate_fits[[as.character(u)]]
  
  ismev::gpd.diag(fit)
}

# ============================================================
# 8. EXPORT RESULTS
# ============================================================

write.csv(
  parameter_comparison,
  "GPD_Parameter_Comparison.csv",
  row.names = FALSE
)

write.csv(
  risk_comparison,
  "GPD_VaR_ES_Comparison.csv",
  row.names = FALSE
)

cat("\n====================================\n")
cat("ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("====================================\n")







# =====================================================
# 1. CHRONOLOGICAL TRAIN-TEST SPLIT
# =====================================================


# Remove incomplete observations
var_data <- na.omit(var_data)

# Preserve chronological ordering
var_data <- as.data.frame(var_data)

# Total observations
N <- nrow(var_data)

# 80:20 split
train_size <- floor(0.80 * N)

# Training sample
train_data <- var_data[1:train_size, ]

# Testing sample
test_data <- var_data[(train_size + 1):N, ]

# Display sample sizes
cat("Total observations:", N, "\n")
cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")

cat("Training proportion:",
    round(nrow(train_data)/N * 100, 2), "%\n")

cat("Testing proportion:",
    round(nrow(test_data)/N * 100, 2), "%\n")

# Check chronological split
cat("Last training observation:", train_size, "\n")
cat("First testing observation:", train_size + 1, "\n")




# Plot NIFTY 50 returns
plot(
  var_data$NIFTY50_Return,
  type = "l",
  main = "Chronological Training and Testing Split",
  xlab = "Observation",
  ylab = "NIFTY 50 Returns"
)

abline(
  v = train_size,
  col = "red",
  lwd = 2,
  lty = 2
)

legend(
  "topright",
  legend = c("Training sample", "Testing sample boundary"),
  lty = c(1, 2),
  col = c("black", "red")
)



write.csv(
  train_data,
  "NIFTY_Training_Data.csv",
  row.names = FALSE
)

write.csv(
  test_data,
  "NIFTY_Testing_Data.csv",
  row.names = FALSE
)




# =====================================================
# 2. ESTIMATE VAR(10) ON TRAINING DATA
# =====================================================

library(vars)

# Estimate VAR(10)
var_train <- VAR(
  train_data,
  p = 10,
  type = "const"
)

# Model summary
summary(var_train)

# Check stability
roots_train <- roots(var_train)

print(roots_train)

if (all(Mod(roots_train) < 1)) {
  print("Training VAR is stable")
} else {
  print("Warning: Training VAR is not stable")
}

# Residual autocorrelation test
serial.test(
  var_train,
  lags.pt = 20,
  type = "PT.asymptotic"
)

# Normality test
normality.test(
  var_train,
  multivariate.only = TRUE
)

# ARCH effects test
arch.test(
  var_train,
  lags.multi = 5
)



# =====================================================
# 3. EXTRACT NIFTY 50 VAR RESIDUALS
# =====================================================

var_residuals_train <- residuals(var_train)

nifty_residuals_train <- as.numeric(
  var_residuals_train[, "NIFTY50_Return"]
)

nifty_residuals_train <- na.omit(
  nifty_residuals_train
)

# Summary statistics
summary(nifty_residuals_train)

sd(nifty_residuals_train)

length(nifty_residuals_train)





# =====================================================
# 4. ARMA(1,1)-EGARCH(1,1)-STUDENT-t
# =====================================================

library(rugarch)

spec_train <- ugarchspec(
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 1),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)

# Estimate model using training residuals
fit_egarch_train <- ugarchfit(
  spec = spec_train,
  data = nifty_residuals_train,
  solver = "hybrid"
)

# Display estimates
show(fit_egarch_train)

# Convergence status
fit_egarch_train@fit$convergence




# =====================================================
# 5. ARMA MODEL SELECTION - TRAINING SAMPLE
# =====================================================

library(rugarch)

# Candidate ARMA orders
arma_orders <- list(
  c(0, 0),
  c(1, 0),
  c(0, 1),
  c(1, 1),
  c(1, 2),
  c(2, 1)
)

arma_names <- c(
  "ARMA(0,0)",
  "ARMA(1,0)",
  "ARMA(0,1)",
  "ARMA(1,1)",
  "ARMA(1,2)",
  "ARMA(2,1)"
)

# Store fitted models and results
arma_fits <- list()
arma_results <- data.frame()

for (i in seq_along(arma_orders)) {
  
  spec <- ugarchspec(
    variance.model = list(
      model = "eGARCH",
      garchOrder = c(1, 1)
    ),
    
    mean.model = list(
      armaOrder = arma_orders[[i]],
      include.mean = TRUE
    ),
    
    distribution.model = "std"
  )
  
  fit <- tryCatch(
    ugarchfit(
      spec = spec,
      data = nifty_residuals_train,
      solver = "hybrid"
    ),
    error = function(e) NULL
  )
  
  arma_fits[[i]] <- fit
  
  if (!is.null(fit)) {
    
    convergence <- fit@fit$convergence
    
    if (convergence == 0) {
      
      ic <- infocriteria(fit)
      
      arma_results <- rbind(
        arma_results,
        data.frame(
          Model = arma_names[i],
          AIC = as.numeric(ic[1]),
          BIC = as.numeric(ic[2]),
          Convergence = convergence
        )
      )
    }
  }
}

# Sort by AIC
arma_results <- arma_results[
  order(arma_results$AIC),
]

print(arma_results)





# Best ARMA according to AIC
best_arma_aic <- arma_results[
  which.min(arma_results$AIC),
]

# Best ARMA according to BIC
best_arma_bic <- arma_results[
  which.min(arma_results$BIC),
]

print("Best ARMA according to AIC:")
print(best_arma_aic)

print("Best ARMA according to BIC:")
print(best_arma_bic)





# =====================================================
# 6. GARCH MODEL SELECTION - TRAINING SAMPLE
# ARMA(1,2) MEAN FIXED
# =====================================================

library(rugarch)

garch_candidates <- list(
  list(model = "sGARCH", order = c(1,1)),
  list(model = "gjrGARCH", order = c(1,1)),
  list(model = "eGARCH", order = c(1,1)),
  list(model = "eGARCH", order = c(1,2)),
  list(model = "eGARCH", order = c(2,1))
)

distributions <- c("std", "sstd")

garch_fits <- list()
garch_results <- data.frame()

counter <- 1

for (g in garch_candidates) {
  
  for (dist in distributions) {
    
    spec <- ugarchspec(
      variance.model = list(
        model = g$model,
        garchOrder = g$order
      ),
      
      mean.model = list(
        armaOrder = c(1,2),
        include.mean = TRUE
      ),
      
      distribution.model = dist
    )
    
    fit <- tryCatch(
      ugarchfit(
        spec = spec,
        data = nifty_residuals_train,
        solver = "hybrid"
      ),
      error = function(e) NULL
    )
    
    garch_fits[[counter]] <- fit
    
    if (!is.null(fit) && fit@fit$convergence == 0) {
      
      ic <- infocriteria(fit)
      
      garch_results <- rbind(
        garch_results,
        data.frame(
          Model = g$model,
          Order = paste(g$order, collapse = ","),
          Distribution = dist,
          AIC = as.numeric(ic[1]),
          BIC = as.numeric(ic[2]),
          Convergence = fit@fit$convergence
        )
      )
    }
    
    counter <- counter + 1
  }
}

# Sort by AIC
garch_results <- garch_results[
  order(garch_results$AIC),
]

print(garch_results)

# Best models
print("Best model according to AIC:")
print(garch_results[which.min(garch_results$AIC), ])

print("Best model according to BIC:")
print(garch_results[which.min(garch_results$BIC), ])




# =====================================================
# 7. ARMA ROBUSTNESS CHECK
# FIXED GJR-GARCH(1,1), STUDENT-t
# =====================================================

arma_orders <- list(
  c(0,0),
  c(1,0),
  c(0,1),
  c(1,1),
  c(1,2),
  c(2,1)
)

arma_names <- c(
  "ARMA(0,0)",
  "ARMA(1,0)",
  "ARMA(0,1)",
  "ARMA(1,1)",
  "ARMA(1,2)",
  "ARMA(2,1)"
)

robust_fits <- list()
robust_results <- data.frame()

for (i in seq_along(arma_orders)) {
  
  spec <- ugarchspec(
    variance.model = list(
      model = "gjrGARCH",
      garchOrder = c(1,1)
    ),
    
    mean.model = list(
      armaOrder = arma_orders[[i]],
      include.mean = TRUE
    ),
    
    distribution.model = "std"
  )
  
  fit <- tryCatch(
    ugarchfit(
      spec = spec,
      data = nifty_residuals_train,
      solver = "hybrid"
    ),
    error = function(e) NULL
  )
  
  robust_fits[[i]] <- fit
  
  if (!is.null(fit) && fit@fit$convergence == 0) {
    
    ic <- infocriteria(fit)
    
    robust_results <- rbind(
      robust_results,
      data.frame(
        Model = arma_names[i],
        AIC = as.numeric(ic[1]),
        BIC = as.numeric(ic[2]),
        Convergence = fit@fit$convergence
      )
    )
  }
}

robust_results <- robust_results[
  order(robust_results$AIC),
]

print(robust_results)


cat("Best ARMA by AIC:\n")
print(robust_results[which.min(robust_results$AIC), ])

cat("Best ARMA by BIC:\n")
print(robust_results[which.min(robust_results$BIC), ])
cat("Best ARMA by AIC:\n")
print(robust_results[which.min(robust_results$AIC), ])

cat("Best ARMA by BIC:\n")
print(robust_results[which.min(robust_results$BIC), ])




# =====================================================
# 8. FIT THE TWO LEADING CANDIDATES
# =====================================================

spec_arma11_gjr <- ugarchspec(
  variance.model = list(
    model = "gjrGARCH",
    garchOrder = c(1,1)
  ),
  mean.model = list(
    armaOrder = c(1,1),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

spec_arma10_gjr <- ugarchspec(
  variance.model = list(
    model = "gjrGARCH",
    garchOrder = c(1,1)
  ),
  mean.model = list(
    armaOrder = c(1,0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

fit_arma11_gjr <- ugarchfit(
  spec = spec_arma11_gjr,
  data = nifty_residuals_train,
  solver = "hybrid"
)

fit_arma10_gjr <- ugarchfit(
  spec = spec_arma10_gjr,
  data = nifty_residuals_train,
  solver = "hybrid"
)

# =====================================================
# 9. RESIDUAL DIAGNOSTICS
# =====================================================

# ARMA(1,1)
cat("ARMA(1,1) diagnostics\n")

show(fit_arma11_gjr)

z11 <- as.numeric(
  residuals(fit_arma11_gjr, standardize = TRUE)
)

z11 <- na.omit(z11)

Box.test(z11, lag = 10, type = "Ljung-Box")
Box.test(z11^2, lag = 10, type = "Ljung-Box")

# ARMA(1,0)
cat("ARMA(1,0) diagnostics\n")

show(fit_arma10_gjr)

z10 <- as.numeric(
  residuals(fit_arma10_gjr, standardize = TRUE)
)

z10 <- na.omit(z10)

Box.test(z10, lag = 10, type = "Ljung-Box")
Box.test(z10^2, lag = 10, type = "Ljung-Box")

# ARCH-LM tests
library(FinTS)

ArchTest(z11, lags = 10)
ArchTest(z10, lags = 10)




# =====================================================
# 10. FINAL TRAINING MODEL
# =====================================================

fit_train_final <- fit_arma10_gjr

# Extract standardised residuals
z_train <- as.numeric(
  residuals(fit_train_final, standardize = TRUE)
)

z_train <- na.omit(z_train)

# Convert downside shocks into positive losses
loss_train <- -z_train
loss_train <- loss_train[loss_train > 0]

# Summary statistics
summary(z_train)
summary(loss_train)

cat("Total standardised residuals:",
    length(z_train), "\n")

cat("Downside observations:",
    length(loss_train), "\n")




# =====================================================
# 11. THRESHOLD SELECTION - TRAINING SAMPLE
# =====================================================

library(evd)
library(ismev)

# Candidate thresholds: 80th to 98th percentiles
thresholds <- as.numeric(
  quantile(
    loss_train,
    probs = seq(0.80, 0.98, by = 0.01)
  )
)

# Mean residual life plot
mrlplot(loss_train)

# Exceedance counts
threshold_counts <- data.frame(
  Threshold = thresholds,
  Exceedances = sapply(
    thresholds,
    function(u) sum(loss_train > u)
  )
)

print(threshold_counts)

# Plot exceedance counts
plot(
  threshold_counts$Threshold,
  threshold_counts$Exceedances,
  type = "b",
  pch = 19,
  xlab = "Threshold",
  ylab = "Number of exceedances",
  main = "Training Sample: Exceedance Counts"
)

# =====================================================
# 12. GPD PARAMETER STABILITY
# =====================================================

stability_results <- data.frame()

for (u in thresholds) {
  
  fit <- tryCatch(
    ismev::gpd.fit(
      xdat = loss_train,
      threshold = u,
      show = FALSE
    ),
    error = function(e) NULL
  )
  
  if (!is.null(fit)) {
    
    stability_results <- rbind(
      stability_results,
      data.frame(
        Threshold = u,
        Exceedances = sum(loss_train > u),
        Scale = fit$mle[1],
        Shape = fit$mle[2],
        Shape_SE = fit$se[2]
      )
    )
  }
}

print(stability_results)

# Shape parameter stability plot
plot(
  stability_results$Threshold,
  stability_results$Shape,
  type = "b",
  pch = 19,
  xlab = "Threshold",
  ylab = "GPD Shape Parameter",
  main = "GPD Shape Stability - Training Sample"
)

# Approximate 95% confidence intervals
lines(
  stability_results$Threshold,
  stability_results$Shape +
    1.96 * stability_results$Shape_SE,
  lty = 2
)

lines(
  stability_results$Threshold,
  stability_results$Shape -
    1.96 * stability_results$Shape_SE,
  lty = 2
)




# 1. Generate candidate thresholds
thresholds <- as.numeric(
  quantile(
    loss_train,
    probs = seq(0.80, 0.98, by = 0.01),
    na.rm = TRUE
  )
)

# 2. Calculate exceedances and MRL at each threshold
threshold_results <- data.frame(
  Threshold = thresholds,
  Exceedances = sapply(
    thresholds,
    function(u) sum(loss_train > u)
  ),
  Exceedance_Probability = sapply(
    thresholds,
    function(u) mean(loss_train > u)
  ),
  MRL = sapply(
    thresholds,
    function(u) {
      excess <- loss_train[loss_train > u] - u
      mean(excess)
    }
  )
)

# 3. Display results
threshold_results$Exceedance_Probability <-
  round(threshold_results$Exceedance_Probability, 4)

threshold_results$MRL <- round(threshold_results$MRL, 4)

threshold_results$Threshold <-
  round(threshold_results$Threshold, 4)

print(threshold_results)



library(ismev)

candidate_thresholds <- c(
  1.6505, 1.7077, 1.7892, 1.8571
)

stability_results <- data.frame()

for (u in candidate_thresholds) {
  
  fit <- ismev::gpd.fit(
    xdat = loss_train,
    threshold = u,
    show = FALSE
  )
  
  stability_results <- rbind(
    stability_results,
    data.frame(
      Threshold = u,
      Exceedances = sum(loss_train > u),
      Scale = fit$mle[1],
      Shape = fit$mle[2],
      Shape_SE = fit$se[2]
    )
  )
}

print(stability_results, digits = 5)



library(ismev)

u_train <- 1.7077

gpd_train_fit <- ismev::gpd.fit(
  xdat = loss_train,
  threshold = u_train,
  show = FALSE
)

# Parameter estimates
gpd_train_fit$mle

# Standard errors
gpd_train_fit$se

# GPD diagnostic plots
ismev::gpd.diag(gpd_train_fit)



# 1. Extract fitted GPD parameters
u <- 1.7077

beta <- gpd_train_fit$mle[1]
xi <- gpd_train_fit$mle[2]

# 2. Calculate unconditional exceedance probability
T_train <- length(z_train)

N_exceed <- sum(loss_train > u)

p_u <- N_exceed / T_train

cat("Training observations:", T_train, "\n")
cat("GPD exceedances:", N_exceed, "\n")
cat("Unconditional exceedance probability:", p_u, "\n")

# 3. Define empirical daily losses
daily_loss_train <- pmax(-z_train, 0)

# 4. Calculate empirical 95% VaR and ES
VaR_95 <- as.numeric(
  quantile(daily_loss_train, 0.95, type = 1)
)

ES_95 <- mean(
  daily_loss_train[daily_loss_train >= VaR_95]
)

# 5. Calculate GPD-based VaR and ES
calculate_gpd_risk <- function(alpha, u, beta, xi, p_u) {
  
  if (alpha >= p_u) {
    return(c(VaR = NA, ES = NA))
  }
  
  VaR <- u + (beta / xi) *
    ((p_u / alpha)^xi - 1)
  
  ES <- (VaR + beta - xi * u) / (1 - xi)
  
  return(c(VaR = VaR, ES = ES))
}

risk_99 <- calculate_gpd_risk(
  0.01, u, beta, xi, p_u
)

risk_995 <- calculate_gpd_risk(
  0.005, u, beta, xi, p_u
)

# 6. Combine results
training_risk_results <- data.frame(
  Confidence_Level = c("95%", "99%", "99.5%"),
  VaR = c(VaR_95, risk_99["VaR"], risk_995["VaR"]),
  ES = c(ES_95, risk_99["ES"], risk_995["ES"]),
  Method = c("Empirical", "GPD-POT", "GPD-POT")
)

print(training_risk_results, digits = 5)








# VAR forecasts for test sample
var_forecast_test <- predict(
  var_train,
  n.ahead = nrow(test_data)
)

# Extract NIFTY 50 predicted returns
var_mean_test <- var_forecast_test$fcst$NIFTY50_Return[, "fcst"]

# Calculate test residuals
var_residuals_test <-
  test_data$NIFTY50_Return - var_mean_test

summary(var_residuals_test)







# Combine training and testing data
all_data <- rbind(train_data, test_data)

n_train <- nrow(train_data)
n_test <- nrow(test_data)

# Store forecasts
var_mean_test <- numeric(n_test)

# Rolling one-step-ahead forecasts
for (i in 1:n_test) {
  
  history <- all_data[1:(n_train + i - 1), ]
  
  # Last 10 observations
  recent <- tail(history, 10)
  
  # Construct lagged regressors in VAR coefficient order
  b <- coef(var_train$varresult[["NIFTY50_Return"]])
  
  x <- c(
    const = 1,
    unlist(lapply(1:10, function(L) {
      as.numeric(recent[nrow(recent) - L + 1, ])
    }))
  )
  
  names(x) <- names(b)
  
  var_mean_test[i] <- sum(b * x)
}

# Test residuals
var_residuals_test <-
  test_data$NIFTY50_Return - var_mean_test

summary(var_residuals_test)
length(var_residuals_test)

nrow(test_data)

# ==========================================
# OUT-OF-SAMPLE ROLLING GJR-GARCH FORECASTS
# ==========================================

# 1. Combine training and test VAR residuals
all_var_residuals <- c(
  as.numeric(nifty_residuals_train),
  as.numeric(var_residuals_test)
)

n_test <- length(var_residuals_test)

# 2. Fit model using training observations only
# Test observations are reserved using out.sample

fit_test <- ugarchfit(
  spec = spec_arma10_gjr,
  data = all_var_residuals,
  out.sample = n_test,
  solver = "hybrid"
)

# 3. Compare estimated parameters
cat("Original training model parameters:\n")
print(round(coef(fit_arma10_gjr), 6))

cat("Reserved-sample model parameters:\n")
print(round(coef(fit_test), 6))

# 4. Generate rolling one-step-ahead forecasts
fc_test <- ugarchforecast(
  fit_test,
  n.ahead = 1,
  n.roll = n_test - 1
)

# 5. Extract conditional mean and volatility
mu_test <- as.numeric(fitted(fc_test))
sigma_test <- as.numeric(sigma(fc_test))

# 6. Calculate standardised test residuals
z_test <- (
  as.numeric(var_residuals_test) - mu_test
) / sigma_test

# 7. Display results
cat("\nConditional mean forecasts:\n")
print(summary(mu_test))

cat("\nConditional volatility forecasts:\n")
print(summary(sigma_test))

cat("\nStandardised test residuals:\n")
print(summary(z_test))

cat("\nNumber of test observations:\n")
print(length(z_test))

# 8. Check for missing or invalid values
cat("\nMissing values in standardised residuals:\n")
print(sum(!is.finite(z_test)))

# 9. Plot conditional volatility
plot(
  sigma_test,
  type = "l",
  main = "Rolling One-Step-Ahead Conditional Volatility",
  xlab = "Test Observation",
  ylab = "Conditional Standard Deviation"
)

# 10. Plot standardised residuals
plot(
  z_test,
  type = "l",
  main = "Out-of-Sample Standardised Residuals",
  xlab = "Test Observation",
  ylab = "Standardised Residual"
)
abline(h = 0, lty = 2)




# Compare training and test residual distributions

cat("Training VAR residuals:\n")
print(summary(nifty_residuals_train))

cat("\nTest VAR residuals:\n")
print(summary(var_residuals_test))

cat("\nTraining standardised residuals:\n")
print(summary(z_train))

cat("\nTest conditional means:\n")
print(summary(mu_test))

cat("\nTest conditional volatility:\n")
print(summary(sigma_test))

cat("\nFirst 10 observations:\n")
print(data.frame(
  VAR_Residual = head(var_residuals_test, 10),
  GARCH_Mean = head(mu_test, 10),
  GARCH_Sigma = head(sigma_test, 10),
  Standardised_Residual = head(z_test, 10)
))

print(var_train$varresult[["NIFTY50_Return"]])




# Correct rolling one-step-ahead VAR forecasts

all_data <- rbind(train_data, test_data)

b <- coef(var_train$varresult[["NIFTY50_Return"]])

n_train <- nrow(train_data)
n_test <- nrow(test_data)

var_mean_test_corrected <- numeric(n_test)

for (i in 1:n_test) {
  
  t <- n_train + i - 1
  
  x <- setNames(rep(0, length(b)), names(b))
  
  x["const"] <- 1
  
  for (term in names(b)) {
    
    if (grepl("\\.l[0-9]+$", term)) {
      
      variable <- sub("\\.l[0-9]+$", "", term)
      
      lag <- as.integer(sub("^.*\\.l", "", term))
      
      x[term] <- all_data[t - lag + 1, variable]
    }
  }
  
  var_mean_test_corrected[i] <- sum(b * x)
}

# Corrected test residuals

var_residuals_test_corrected <-
  test_data$NIFTY50_Return - var_mean_test_corrected

summary(var_residuals_test_corrected)




# 1. Combine corrected VAR residuals
all_var_residuals_corrected <- c(
  as.numeric(nifty_residuals_train),
  as.numeric(var_residuals_test_corrected)
)

n_test <- length(var_residuals_test_corrected)

# 2. Fit GJR-GARCH using training sample only
fit_test_corrected <- ugarchfit(
  spec = spec_arma10_gjr,
  data = all_var_residuals_corrected,
  out.sample = n_test,
  solver = "hybrid"
)

# 3. Check parameter consistency
print(round(coef(fit_arma10_gjr), 6))
print(round(coef(fit_test_corrected), 6))

# 4. Rolling one-step-ahead forecasts
fc_test_corrected <- ugarchforecast(
  fit_test_corrected,
  n.ahead = 1,
  n.roll = n_test - 1
)

# 5. Extract conditional mean and volatility
mu_test_corrected <- as.numeric(
  fitted(fc_test_corrected)
)


sigma_test_corrected <- as.numeric(
  sigma(fc_test_corrected)
)

# 6. Calculate standardised test residuals
z_test_corrected <- (
  as.numeric(var_residuals_test_corrected) -
    mu_test_corrected
) / sigma_test_corrected

# 7. Display results
cat("\nStandardised test residuals:\n")
print(summary(z_test_corrected))

cat("\nNumber of observations:\n")
print(length(z_test_corrected))

cat("\nInvalid values:\n")
print(sum(!is.finite(z_test_corrected)))

# 8. Plot
plot(sigma_test_corrected 
  ,
  type = "l",
  main = "Corrected Out-of-Sample Volatility",
  xlab = "Test Observation",
  ylab = "volatility"
)
abline(h = 0, lty = 2)




# ==========================================
# OUT-OF-SAMPLE EVT RISK EVALUATION
# ==========================================

# 1. Convert standardised residuals into downside losses
loss_test <- -z_test_corrected

# 2. Retain training GPD threshold
u_train <- 1.7077

# 3. Calculate test threshold exceedances
test_exceedances <- loss_test[loss_test > u_train]

cat("Test observations:", length(loss_test), "\n")

cat("Test threshold exceedances:",
    length(test_exceedances), "\n")

cat("Test exceedance proportion:",
    mean(loss_test > u_train), "\n")

# 4. Apply previously calculated training VaR estimates
VaR_95 <- 1.6513
VaR_99 <- 2.6081
VaR_995 <- 3.0189

# 5. Count VaR violations
violations <- c(
  sum(loss_test > VaR_95),
  sum(loss_test > VaR_99),
  sum(loss_test > VaR_995)
)

# 6. Calculate violation rates
violation_rates <- violations / length(loss_test)

# 7. Compare with expected violation rates
backtest_results <- data.frame(
  Confidence = c("95%", "99%", "99.5%"),
  VaR = c(VaR_95, VaR_99, VaR_995),
  Violations = violations,
  Expected_Rate = c(0.05, 0.01, 0.005),
  Actual_Rate = violation_rates
)

print(backtest_results)



# Export backtesting results
write.csv(
  backtest_results,
  "NIFTY50_Out_of_Sample_VaR_Backtesting.csv",
  row.names = FALSE
)

# Save the backtesting plot
png(
  "NIFTY50_VaR_Backtesting_Plot.png",
  width = 1200,
  height = 800,
  res = 150
)

barplot(
  t(as.matrix(backtest_results[, c("Expected_Rate", "Actual_Rate")] *
                717)),
  beside = TRUE,
  names.arg = backtest_results$Confidence,
  col = c("steelblue", "orange"),
  main = "Expected vs Actual VaR Violations",
  xlab = "Confidence Level",
  ylab = "Number of Violations",
  legend.text = c("Expected", "Actual")
)

dev.off()

save.image("NIFTY50_EVT_GARCH_Final_Workspace.RData")



capture.output(
  sessionInfo(),
  file = "NIFTY50_Project_Session_Info.txt"
)



# Create out-of-sample results dataset

oos_results <- data.frame(
  Actual_Return =  test_data$NIFTY50_Return ,
  Forecast_Return = var_mean_test_corrected,
  Forecast_Volatility = sigma_test_corrected,
  Standardized_Residual = z_test_corrected
)

# Calculate forecast error
oos_results$Forecast_Error <-
  oos_results$Actual_Return -
  oos_results$Forecast_Return

# Export CSV
write.csv(
  oos_results,
  "Out_of_Sample_Forecasts_and_Residuals.csv",
  row.names = FALSE
)