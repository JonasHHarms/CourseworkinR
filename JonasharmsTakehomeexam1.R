# Data Preparation
set.seed(1337) # Not really doing random but just to be sure
library(readxl)  
library(zoo)
library(glue)
exel_path <- "~/Documents/Risk/THE1.xlsx" 
# Stock Data
stock_data <- read_excel(exel_path, sheet = "stock data")
stock_data$Date <- as.yearmon(stock_data$Date)
stock_mat <- as.matrix(stock_data[, -1])
rownames(stock_mat) <- as.character(stock_data$Date)
colnames(stock_mat) <- make.names(colnames(stock_mat)) # remove spaces  
# ffM Data
ff_data <- read_excel(exel_path, sheet = "fama_french")
ff_data[-1] <- ff_data[-1]/100 # scaling ff to be in line with stock data
ff_data$Date <- as.character(ff_data$Date)
ff_data$Date <- paste0(ff_data$Date, "01")
ff_data$Date <- as.yearmon(ff_data$Date, format = "%Y%m%d")
colnames(ff_data) <- make.names(colnames(ff_data))
ff_mat <- as.matrix(ff_data[, -1])
rownames(ff_mat) <- as.character(ff_data$Date)
rf_monthly <- mean(ff_data$RF)
rf_annualized <- ((1+rf_monthly)^12)-1

#combined data
comb_data <- merge(stock_data, ff_data, by =  "Date", all = TRUE)
ERPs <- comb_data$Mkt.RF
var_erp <- var(ERPs)
colnames(comb_data) <- make.names(colnames(comb_data))
NAs <- sum(colSums(is.na(comb_data)),colSums(is.na(stock_data)), colSums(is.na(ff_data)))
print(glue("

0. Preperation of Datasets
Before the exercises, I prepare the data by standardizing the Fama-French dataset
from nominal percentages to their decimal values and change its date columnn to
Year-Month format, so they are consistent with the stock returns. I then replace
spaces, hyphens and apostrophes in column names with dots for R string handling.
Finally, I construct matrices and a combined dataset for the stock and FF data.
I also compute the annualized risk-free rate at {round(100*rf_annualized,4)}% to verify the values
are within expected limits.
As there are no missing or invalid values (NAs = {NAs}) that would break calculations,
further cleaning is not required. For the texts I round values to 4 decimals, the 
unrounded values are available in the R environment upon sourcing this script.

"))

# 1.Weights, variance and expected return of the minimum variance portfolio
cov_mat <- cov(stock_mat)
cov_mat_inverse <- solve(cov_mat) 
ones <- rep(1, ncol(stock_mat)) 
denom <- as.numeric(t(ones) %*% cov_mat_inverse %*% ones)

mvp_weights <- (
  cov_mat_inverse 
  %*% ones
  / denom
)

comb_data$mvp_returns <- (
 stock_mat 
 %*% mvp_weights
)

mvp_var_monthly <- (
  1 / 
  as.vector(rep(1,  ncol(cov_mat)) 
    %*% cov_mat_inverse 
    %*% rep(1, ncol(cov_mat)))
)
alternative_mvp_var <- var(comb_data$mvp_returns)
mvp_stdev_monthly <- sqrt(mvp_var_monthly)
mvp_var_annualized <- mvp_var_monthly * 12
mvp_stdev_annualized <- sqrt(mvp_var_annualized)
mvp_ExpRet_monthly <- mean(comb_data$mvp_returns)
mvp_ExpRet_annualized <- ((1 + mvp_ExpRet_monthly)^12)-1 
mvp_table <- round(100*mvp_weights, 4)
rownames(mvp_table) <- colnames(stock_mat)

print(glue("

1. & 2. Expected Return, Variance and Weights of the MVP
I begin with estimating the weights of the minimum variance portfolios constituents
via Σ⁻¹1 / (1' Σ⁻¹1), by computing the inverse covariance matrix of the 
stock returns and normalizing them to sum to one.
This yields the following allocation in percent, where positive weights are long
positions and negative weights are short positions:
"))
print(mvp_table)
print(glue("

As expected for pure optimisation without then applying Black-Litterman, the MVO
overweights a select few stocks and creates miniscule positions in most of the 
other constituents. 
To calculate the expected return, I apply the weights to the return series of 
each of the MVPs constituents, and sum to create the return series for the MVP. 
The mean of this new series, is the monthly expected return of the MVP, which I 
estimate at {round(100*mvp_ExpRet_monthly,4)}% monthly, or {round(100*mvp_ExpRet_annualized,4)}% annualized. 
The variance can either be taken directly from the return series or by using its
closed form solution 1 / (1' Σ⁻¹1). Both methods arrive at a monthly variance of {round(100*mvp_var_monthly,4)}%², 
which annualizes to {round(100*mvp_var_annualized,4)}%². This puts the risk of the MVP as measured by 
the standard deviation to {round(mvp_stdev_monthly*100,4)}% monthly, or {round(mvp_stdev_annualized*100,4)}% annualized.
           
"))

# Beta of minimum variance portfolio against Fama-French factors.
capm_formula <- as.formula(mvp_returns ~ Mkt.RF)
capm_model <- lm(capm_formula, data = comb_data)
ffm_formula <- as.formula(mvp_returns ~ Mkt.RF + SMB + HML)
ffm_model <- lm(ffm_formula, data = comb_data)

mkt_beta_ffm <- ffm_model$coefficients[2]
smb_beta_ffm <- ffm_model$coefficients[3]
hml_beta_ffm <- ffm_model$coefficients[4]
mkt_beta_formula <- cov(comb_data$mvp_returns, ERPs) / var_erp
mkt_beta_capm <- capm_model$coefficients[2]
smb_significance <- summary(ffm_model)$coefficients[3,4]
hml_significance <- summary(ffm_model)$coefficients[4,4]
print(glue("

3. Fama-French Market β of the Minimum Variance portfolio 
To captures how sensitive MVP returns are to changes in the market equity risk premium
above the risk-free rate, I apply a multivariate linear regression on the combined
dataset, with the MVP return series as the dependent and the Fama-French factor returns 
as the independent variables. This yields a β_ffm to the market factor of {round(mkt_beta_ffm,4)}
For comparison I also estimated the β_capm at {round(mkt_beta_capm,4)}, it is higher
than market β_ffm, because the β of the size factor (SMB) of {round(smb_beta_ffm,4)}
and value (HML) factor of {round(hml_beta_ffm,4)} absorb parts of systematic 
risk in FFM. The difference is rather small though and rounds out at two decimals,
as the regression indicates the latter two factors to not be statistically 
significant at 90% confidence in this case, with p values of {round(smb_significance,4)} and {round(hml_significance,4)} respectively.

")) 

# Hedging MVP to market neutral
ffm_betas <- numeric(ncol(stock_mat))
for(i in 1:ncol(stock_mat)) {
stock_ret <- stock_mat[, i]
ffm <- as.formula(paste(colnames(stock_mat)[i], "~ Mkt.RF + SMB + HML"))
ffm_stock <- lm(ffm, data = comb_data)
ffm_betas[i] <- ffm_stock$coefficients[2]
}

constraints <- cbind(rep(1, ncol(stock_mat)), ffm_betas)
beta_neutralizer <- c(0, -mkt_beta_ffm)
lagrange_multis <- t(constraints) %*% solve(cov_mat) %*% constraints
lambda <- solve(lagrange_multis) %*% beta_neutralizer
hedge_weights <- solve(cov_mat) %*% constraints %*% lambda
hedged_mvp_weights <- mvp_weights + hedge_weights
comb_data$hedged_mvp_returns <- stock_mat %*% hedged_mvp_weights

hedged_beta <- lm(hedged_mvp_returns ~ ERPs + SMB + HML, data=comb_data)$coefficients[2]
hedged_var_monthly <- t(hedged_mvp_weights) %*% cov_mat %*% hedged_mvp_weights
hedged_var_annualized <- hedged_var_monthly * 12
hedged_stdev_monthly <- sqrt(hedged_var_monthly)
hedged_ExpRet_monthly <- mean(comb_data$hedged_mvp_returns)
hedged_stdev_annualized <- hedged_stdev_monthly  * sqrt(12)
hedged_ExpRet_annualized <- ((1+hedged_ExpRet_monthly)^12)-1 
hedged_table <- round(100*hedge_weights, 4)
rownames(hedged_table) <- colnames(stock_mat)

print(glue("

4. Creating a market neutral portfolio that is long the MVP
To create 0 exposure to the FFMs market factor, I combine the long MVP with a hedging
portfolio. First, I estimate the Fama-French factor sensitivities for each of 
the MVP constituents with a for loop. This requires the column names to be the 
processable strings I formatted in the data preperation section.   
I use these stock betas and a vector of ones for the constraints matrix, and 
define ofsetting the MVPs beta as the target vector. The optimal hedge  weights 
are then derived analytically using Lagrange multipliers under constant covariance.
In the following table positive weights indicate long positions, while negative 
weights indicate short positions in the hedging portfolio in percent. 

"))
print(hedged_table)
print(glue("

Combining the hedge portfolio with the minimum variance portfolio yields a 
combined portfolio with annualized expected return of {round(100*hedged_ExpRet_annualized,4)}%,
variance of {round(100*hedged_var_annualized,4)}%², standard deviation of {round(100 * hedged_stdev_annualized,4)}%
and β of {round(hedged_beta,15)} with numerical precision to the 15th decimal.

Alternatively, futures contracts on the MVP or a proxy  could be utilized where
a number of contracts equal to the hedge ratio of {round(mkt_beta_ffm,4)} could 
be sold against the MVP to neutralize its beta exposure. If single stock futures 
on all constituents are available they could also be traded at units equal to each 
stocks market betas additive inverse to hedge out the MVPs market exposure."))
