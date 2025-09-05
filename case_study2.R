# Case Study 2: Energy Production and Consumption
library(energy)
library(HSIC)
library(dplyr)
library(Hmisc)
library(IndependenceTests)

# Example dataframe 'energy_data' with Production and Consumption
X <- energy_data$Production
Y <- energy_data$Consumption

# Kendall's tau
kendall_tau <- cor(X, Y, method = "kendall")

# Spearman's rho
spearman_rho <- cor(X, Y, method = "spearman")

# Hoeffding's D
hoeff_d <- hoeffd(X, Y)

# Bergsma-Dassios tau*
tau_star <- tauStar(X, Y, B = 1000)$statistic

# Distance correlation
dcor_val <- dcor(X, Y)

# HSIC
hsic_val <- HSIC.test(as.matrix(X), as.matrix(Y), nboot = 1000)$statistic

# Print results
list(Kendall = kendall_tau, Spearman = spearman_rho, 
     HoeffdingD = hoeff_d, TauStar = tau_star,
     dCor = dcor_val, HSIC = hsic_val)
