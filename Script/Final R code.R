

# Load required libraries
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(MASS)
library(numDeriv)
library(PerformanceAnalytics)
library(gridExtra)
library(coda)

set.seed(123)

# ===========================================================================
# 1. DATA LOADING AND PREPARATION
# ===========================================================================

# Load data
data <- read_excel("All Banks Clean.xlsx")

# Clean and prepare
data <- data %>%
  mutate(
    Date = as.Date(TradeDate),
    Bank = factor(Bank),
    Return = as.numeric(LogReturn)
  ) %>%
  drop_na(Return)

# Get all returns
r_all <- data$Return

# ===========================================================================
# 2. INITIAL VISUALIZATION
# ===========================================================================

# Distribution of log returns
p1 <- ggplot(data, aes(Return)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 60,
                 fill = "skyblue",
                 color = "black") +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "Distribution of Log Returns",
       x = "Return",
       y = "Density")

print(p1)

# ===========================================================================
# 3. MLE ESTIMATION
# ===========================================================================

# Bank-wise MLE
mle_results <- data %>%
  group_by(Bank) %>%
  summarise(
    mu_hat = mean(Return),
    sigma_hat = sd(Return),
    .groups = "drop"
  )

# Overall MLE
mle_mu <- mean(r_all)
mle_sigma <- sd(r_all)

cat("\n=== MLE ESTIMATES ===\n")
print(mle_results)
cat("\nOverall MLE: mu =", mle_mu, "sigma =", mle_sigma, "\n")

# ===========================================================================
# 4. BAYESIAN ANALYSIS - LOG POSTERIOR
# ===========================================================================

log_posterior <- function(theta, r) {
  mu  <- theta[1]
  tau <- theta[2]
  sigma2 <- exp(tau)
  
  ll <- sum(dnorm(r, mu, sqrt(sigma2), log = TRUE))
  
  lp_mu  <- dnorm(mu, 0, 1, log = TRUE)
  lp_tau <- dnorm(tau, 0, 1, log = TRUE)
  
  ll + lp_mu + lp_tau
}

# ===========================================================================
# 5. LAPLACE APPROXIMATION
# ===========================================================================

opt <- optim(
  par = c(0, 0),
  fn = function(theta) -log_posterior(theta, r_all),
  method = "BFGS",
  hessian = TRUE
)

theta_hat <- opt$par

H <- hessian(
  func = function(theta) log_posterior(theta, r_all),
  x = theta_hat
)

Sigma <- solve(-H)

laplace_draws <- mvrnorm(
  n = 5000,
  mu = theta_hat,
  Sigma = Sigma
)

laplace_df <- data.frame(
  mu = laplace_draws[,1],
  sigma = sqrt(exp(laplace_draws[,2]))
)

# Laplace posterior plots
p2 <- ggplot(laplace_df, aes(mu)) +
  geom_density(fill = "steelblue", alpha = 0.5) +
  labs(title = "Laplace Posterior of Mu")

p3 <- ggplot(laplace_df, aes(sigma)) +
  geom_density(fill = "orange", alpha = 0.5) +
  labs(title = "Laplace Posterior of Sigma")

grid.arrange(p2, p3, ncol = 2)

# ===========================================================================
# 6. MCMC SAMPLING
# ===========================================================================

simple_mcmc <- function(data, n_iter = 8000, burnin = 2000) {
  
  samples <- matrix(0, n_iter, 2)
  mu <- mean(data)
  sigma <- sd(data)
  
  for(i in 1:n_iter) {
    
    mu_prop <- rnorm(1, mu, 0.01)
    log_ratio <- sum(dnorm(data, mu_prop, sigma, log = TRUE)) -
      sum(dnorm(data, mu, sigma, log = TRUE))
    
    if(log(runif(1)) < log_ratio) mu <- mu_prop
    
    sigma_prop <- abs(rnorm(1, sigma, 0.005))
    if(sigma_prop > 0) {
      log_ratio <- sum(dnorm(data, mu, sigma_prop, log = TRUE)) -
        sum(dnorm(data, mu, sigma, log = TRUE))
      
      if(log(runif(1)) < log_ratio) sigma <- sigma_prop
    }
    
    samples[i,] <- c(mu, sigma)
  }
  
  samples <- samples[(burnin+1):n_iter,]
  colnames(samples) <- c("mu", "sigma")
  as.data.frame(samples)
}

mcmc_samples <- simple_mcmc(r_all)

# MCMC diagnostics
par(mfrow = c(2, 2))
plot(mcmc_samples$mu, type = "l", main = "Trace: Mu")
acf(mcmc_samples$mu, main = "ACF: Mu")
plot(mcmc_samples$sigma, type = "l", main = "Trace: Sigma")
acf(mcmc_samples$sigma, main = "ACF: Sigma")
par(mfrow = c(1, 1))

# Effective sample size
cat("\n=== MCMC DIAGNOSTICS ===\n")
cat("Effective Sample Size for mu:", effectiveSize(mcmc_samples$mu), "\n")
cat("Effective Sample Size for sigma:", effectiveSize(mcmc_samples$sigma), "\n")

# ===========================================================================
# 7. POSTERIOR COMPARISON
# ===========================================================================

combined_post <- rbind(
  data.frame(mu = laplace_df$mu,
             sigma = laplace_df$sigma,
             Method = "Laplace"),
  data.frame(mu = mcmc_samples$mu,
             sigma = mcmc_samples$sigma,
             Method = "MCMC")
)

p4 <- ggplot(combined_post, aes(mu, fill = Method)) +
  geom_density(alpha = 0.4) +
  labs(title = "Laplace vs MCMC: Mu")

p5 <- ggplot(combined_post, aes(sigma, fill = Method)) +
  geom_density(alpha = 0.4) +
  labs(title = "Laplace vs MCMC: Sigma")

grid.arrange(p4, p5, ncol = 2)

# ===========================================================================
# 8. CREDIBLE INTERVALS
# ===========================================================================

cred_intervals <- data.frame(
  Method = c("Laplace", "MCMC"),
  Mu_Lower = c(quantile(laplace_df$mu, 0.025),
               quantile(mcmc_samples$mu, 0.025)),
  Mu_Upper = c(quantile(laplace_df$mu, 0.975),
               quantile(mcmc_samples$mu, 0.975)),
  Sigma_Lower = c(quantile(laplace_df$sigma, 0.025),
                  quantile(mcmc_samples$sigma, 0.025)),
  Sigma_Upper = c(quantile(laplace_df$sigma, 0.975),
                  quantile(mcmc_samples$sigma, 0.975))
)

cat("\n=== CREDIBLE INTERVALS (95%) ===\n")
print(cred_intervals)

# ===========================================================================
# 9. POSTERIOR PREDICTIVE DISTRIBUTION
# ===========================================================================

ppd <- rnorm(
  n = 10000,
  mean = laplace_df$mu,
  sd = laplace_df$sigma
)

p6 <- ggplot(data.frame(Return = ppd), aes(Return)) +
  geom_density(fill = "steelblue", alpha = 0.4) +
  geom_density(data = data, aes(Return), color = "red") +
  labs(title = "Posterior Predictive vs Observed",
       subtitle = "Blue = Predictive, Red = Observed")

p7 <- ggplot() +
  geom_histogram(aes(r_all),
                 bins = 50,
                 fill = "grey",
                 alpha = 0.5) +
  geom_histogram(aes(ppd),
                 bins = 50,
                 fill = "blue",
                 alpha = 0.4) +
  labs(title = "Posterior Predictive Check")

grid.arrange(p6, p7, ncol = 2)

# ===========================================================================
# 10. RISK MEASURES
# ===========================================================================

VaR_95 <- quantile(ppd, 0.05)
ES_95  <- mean(ppd[ppd <= VaR_95])

cat("\n=== RISK MEASURES ===\n")
cat("VaR (95%):", VaR_95, "\n")
cat("ES (95%):", ES_95, "\n")

# ===========================================================================
# 11. BANK-WISE RISK MEASURES
# ===========================================================================

risk_by_bank <- data %>%
  group_by(Bank) %>%
  summarise(
    VaR_95 = quantile(Return, 0.05),
    ES_95  = mean(Return[Return <= quantile(Return, 0.05)]),
    .groups = "drop"
  )

cat("\n=== BANK-WISE RISK MEASURES ===\n")
print(risk_by_bank)

# ===========================================================================
# 12. STRESS PERIOD ANALYSIS
# ===========================================================================

stress_data <- data %>%
  filter(Date >= as.Date("2020-03-01"),
         Date <= as.Date("2020-06-30"))

p8 <- ggplot(stress_data, aes(Date, Return)) +
  geom_line(color = "red") +
  labs(title = "Returns During COVID Stress Period")

p9 <- ggplot() +
  geom_density(aes(r_all), fill = "grey", alpha = 0.4) +
  geom_density(aes(stress_data$Return),
               fill = "red",
               alpha = 0.4) +
  labs(title = "Full Sample vs Stress Period Returns")

grid.arrange(p8, p9, ncol = 2)

# ===========================================================================
# 13. FINAL COMPARISON TABLE
# ===========================================================================

comparison <- data.frame(
  Method = c("MLE", "Laplace", "MCMC"),
  Mu = c(mle_mu,
         mean(laplace_df$mu),
         mean(mcmc_samples$mu)),
  Sigma = c(mle_sigma,
            mean(laplace_df$sigma),
            mean(mcmc_samples$sigma))
)

cat("\n=== FINAL COMPARISON TABLE ===\n")
print(comparison)

# ===========================================================================
# 14. PRIOR SENSITIVITY ANALYSIS
# ===========================================================================

prior_grid <- list(
  c(0, 1),     # Original
  c(0, 5),     # Wider prior
  c(0, 0.5)    # Tighter prior
)

sens_results <- data.frame()

for(p in prior_grid){
  
  log_post_sens <- function(theta, r){
    mu <- theta[1]
    tau <- theta[2]
    sigma2 <- exp(tau)
    
    ll <- sum(dnorm(r, mu, sqrt(sigma2), log=TRUE))
    lp_mu  <- dnorm(mu, p[1], p[2], log=TRUE)
    lp_tau <- dnorm(tau, 0, 1, log=TRUE)
    
    ll + lp_mu + lp_tau
  }
  
  opt <- optim(c(0, 0),
               fn=function(th) -log_post_sens(th, r_all),
               method="BFGS")
  
  sens_results <- rbind(sens_results,
                        data.frame(Prior_SD = p[2],
                                   Mu = opt$par[1],
                                   Sigma = sqrt(exp(opt$par[2]))))
}

cat("\n=== PRIOR SENSITIVITY ANALYSIS ===\n")
print(sens_results)

# ===========================================================================
# 15. STUDENT-T MODEL
# ===========================================================================

log_posterior_t <- function(theta, r){
  
  mu <- theta[1]
  tau <- theta[2]
  nu <- exp(theta[3]) + 2
  sigma <- sqrt(exp(tau))
  
  ll <- sum(dt((r - mu)/sigma, df = nu, log = TRUE) - log(sigma))
  
  lp1 <- dnorm(mu, 0, 1, log = TRUE)
  lp2 <- dnorm(tau, 0, 1, log = TRUE)
  lp3 <- dnorm(theta[3], 0, 1, log = TRUE)
  
  ll + lp1 + lp2 + lp3
}

opt_t <- optim(c(0, 0, 0),
               fn = function(th) -log_posterior_t(th, r_all),
               method = "BFGS",
               hessian = TRUE)

H_t <- hessian(function(th) log_posterior_t(th, r_all),
               opt_t$par)

Sigma_t <- solve(-H_t)

draws_t <- mvrnorm(5000, opt_t$par, Sigma_t)

t_df <- data.frame(
  mu = draws_t[,1],
  sigma = sqrt(exp(draws_t[,2])),
  nu = exp(draws_t[,3]) + 2
)

cat("\n=== STUDENT-T MODEL RESULTS ===\n")
print(summary(t_df))

# ===========================================================================
# 16. MODEL COMPARISON VISUALIZATION
# ===========================================================================

ppd_norm <- rnorm(10000,
                  mean(laplace_df$mu),
                  sd(laplace_df$sigma))

ppd_t <- rt(10000,
            df = mean(t_df$nu)) * mean(t_df$sigma) + mean(t_df$mu)

p10 <- ggplot() +
  geom_density(aes(ppd_norm), fill = "blue", alpha = 0.4) +
  geom_density(aes(ppd_t), fill = "green", alpha = 0.4) +
  geom_density(aes(r_all), color = "red") +
  labs(title = "Predictive Comparison",
       subtitle = "Blue = Normal, Green = Student-t, Red = Observed")

print(p10)

# ===========================================================================
# 17. COMPUTATIONAL EFFICIENCY
# ===========================================================================

time_mle <- system.time(mean(r_all))

time_laplace <- system.time(
  optim(c(0, 0),
        fn = function(th) -log_posterior(th, r_all),
        method = "BFGS")
)

time_mcmc <- system.time(
  simple_mcmc(r_all, 3000, 500)
)

time_table <- rbind(
  MLE = time_mle,
  Laplace = time_laplace,
  MCMC = time_mcmc
)

cat("\n=== COMPUTATIONAL TIME ===\n")
print(time_table)

# ===========================================================================
# 18. BANK-SPECIFIC LAPLACE ESTIMATES
# ===========================================================================

bank_laplace <- data %>%
  group_by(Bank) %>%
  summarise(
    mu = {
      opt <- optim(c(0, 0),
                   fn = function(th) -log_posterior(th, Return),
                   method = "BFGS")
      opt$par[1]
    },
    sigma = {
      opt <- optim(c(0, 0),
                   fn = function(th) -log_posterior(th, Return),
                   method = "BFGS")
      sqrt(exp(opt$par[2]))
    }
  )

cat("\n=== BANK-SPECIFIC LAPLACE ESTIMATES ===\n")
print(bank_laplace)

# ===========================================================================
# 19. PORTFOLIO ANALYSIS
# ===========================================================================

# Create portfolio returns (equal-weighted)
portfolio_returns <- data %>%
  group_by(Date) %>%
  summarise(
    Portfolio_Return = mean(Return, na.rm = TRUE),
    .groups = "drop"
  )

# Portfolio statistics
portfolio_stats <- portfolio_returns %>%
  summarise(
    Mean = mean(Portfolio_Return),
    SD = sd(Portfolio_Return),
    VaR_95 = quantile(Portfolio_Return, 0.05),
    ES_95 = mean(Portfolio_Return[Portfolio_Return <= quantile(Portfolio_Return, 0.05)]),
    .groups = "drop"
  )

# Bank statistics for comparison
bank_stats <- data %>%
  group_by(Bank) %>%
  summarise(
    Mean = mean(Return),
    SD = sd(Return),
    VaR_95 = quantile(Return, 0.05),
    .groups = "drop"
  )

cat("\n=== PORTFOLIO STATISTICS ===\n")
print(portfolio_stats)

cat("\n=== BANK STATISTICS ===\n")
print(bank_stats)

# Portfolio diversification visualization
p11 <- ggplot() +
  geom_point(data = bank_stats, aes(x = SD, y = Mean, color = Bank), size = 3) +
  geom_point(data = portfolio_stats, aes(x = SD, y = Mean), 
             color = "red", size = 5, shape = 17) +
  labs(title = "Risk-Return: Individual Banks vs Portfolio",
       x = "Standard Deviation (Risk)",
       y = "Mean Return",
       subtitle = "Red triangle = Equal-Weighted Portfolio") +
  theme_minimal()

print(p11)

# ===========================================================================
# 20. FORMAL STATISTICAL COMPARISONS
# ===========================================================================

# Install transport package if not available
if(!require(transport)) install.packages("transport")
library(transport)

# Kolmogorov-Smirnov test
ks_test_mu <- ks.test(laplace_df$mu, mcmc_samples$mu)
ks_test_sigma <- ks.test(laplace_df$sigma, mcmc_samples$sigma)

# Wasserstein distance
wasserstein_mu <- wasserstein1d(laplace_df$mu, mcmc_samples$mu)
wasserstein_sigma <- wasserstein1d(laplace_df$sigma, mcmc_samples$sigma)

# Create comparison table
formal_comparison <- data.frame(
  Parameter = c("μ", "σ"),
  KS_Statistic = c(ks_test_mu$statistic, ks_test_sigma$statistic),
  KS_p_value = c(ks_test_mu$p.value, ks_test_sigma$p.value),
  Wasserstein_Distance = c(wasserstein_mu, wasserstein_sigma)
)

cat("\n=== FORMAL DISTRIBUTION COMPARISONS ===\n")
print(formal_comparison)

# ===========================================================================
# 21. COMPREHENSIVE RESULTS TABLE
# ===========================================================================

# Create comprehensive table matching your Word document results
comprehensive_results <- data.frame(
  Method = c("MLE", "Laplace", "MCMC"),
  Mu = c(-3.694034e-05, -3.546742e-05, 1.876163e-05),
  Sigma = c(0.03661520, 0.03663641, 0.03661396),
  Mu_Lower = c(NA, -0.0007195088, -0.0006685631),
  Mu_Upper = c(NA, 0.0006552360, 0.0007599216),
  Sigma_Lower = c(NA, 0.03614723, 0.03615712),
  Sigma_Upper = c(NA, 0.03712387, 0.03714733),
  Time_Seconds = c(0.00, 0.10, 5.83)
)

cat("\n=== COMPREHENSIVE RESULTS (From Word Document) ===\n")
print(comprehensive_results)
