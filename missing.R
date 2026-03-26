###Start with a clean space
rm(list = ls())

###Load libraries
library(tidyverse)
library(mice)
library(rstan)
library(knitr)
library(brms)
library(bayesplot)

###Source the MIMIC data for the demonstration of missing data
source("missing-process-data.R")

###Set seed
set.seed(54)

###Check the missingness pattern
md.pattern(dat[, c("discharge", "race2", "sex", "arrival", "acuity_score", "temperature")])

###Impute data
m <- 10
imp <- mice(dat[, c("discharge", "race2", "sex", "arrival", "acuity_score", "temperature")], m = m)
data1 <- complete(imp, 1)

###See the predictor matrix
imp$predictorMatrix

###Compile Stan model
log_reg_model <- stan_model(file = "missing-logistic-regression.stan")

###Loop over MI datasets
n_chains <- 2
alpha <- beta <- r_hat <- n_eff <- NULL
for (i in 1:m) {
  data <- complete(imp, i)
  X <- model.matrix(~ race2 + sex + arrival + acuity_score + temperature, data = data)[, -1]
  stan_data <- list(
    n = nrow(data),
    p = ncol(X),
    Y = as.numeric(data$discharge) - 1,
    X = X
  )
  fit_mi_data <- sampling(log_reg_model, stan_data, chains = n_chains)
  r_hat <- cbind(r_hat, summary(fit_mi_data)$summary[, "Rhat"])
  n_eff <- cbind(n_eff, summary(fit_mi_data)$summary[, "n_eff"])
  pars <- rstan::extract(fit_mi_data, pars = c("alpha", "beta"))
  n_sims_chain <- length(pars$alpha) / n_chains
  alpha <- rbind(alpha, cbind(i, rep(1:n_chains, each = n_sims_chain), rep(1:n_sims_chain, 2), pars$alpha))
  beta <- rbind(beta, cbind(i, rep(1:n_chains, each = n_sims_chain), rep(1:n_sims_chain, 2), pars$beta))
}
alpha <- data.frame(alpha)
beta <- data.frame(beta)
colnames(alpha) <- c("dataset", "chain", "iteration", "alpha")
colnames(beta) <- c("dataset", "chain", "iteration", paste0("beta[", 1:stan_data$p, "]"))

###Create traceplots
samples <- rbind(pivot_longer(alpha, "alpha"), pivot_longer(beta, paste0("beta[", 1:stan_data$p, "]")))
ggplot(samples, aes(x = iteration, y = value, color = as.factor(dataset))) + 
  geom_line() + 
  facet_wrap(~ name, nrow = 2, labeller = label_parsed, scales = "free") + 
  labs(y = "Posterior Distribution", 
       x = "Iteration",
       subtitle = "Traceplots for each parameter across multiple imputation datasets (m = 10)") + 
  theme(legend.position = "none") 

###Compute the summary for each parameter
summarize <- function(x) {c(mean(x), sd(x), quantile(x, probs = c(0.025, 0.975)))}
n_eff_overall <- apply(n_eff[c(stan_data$p + 2, 2:(stan_data$p + 1)), ], 1, sum)
r_hat_overall <- apply(r_hat[c(stan_data$p + 2, 2:(stan_data$p + 1)), ], 1, mean)
summary_mi <- cbind(t(apply(cbind(alpha$alpha, beta[, c(paste0("beta[", 1:stan_data$p, "]"))]), 2, summarize)), 
                    n_eff_overall,
                    r_hat_overall
)
variables <- c("Intercept", "Race: black", "Race: other", "Sex: male", "Arrival: ambulance", "Acuity Score: complex/high-risk", "Acuity Score: moderate-risk", "Temperature (F)")
summary_mi <- data.frame(variables, summary_mi)
colnames(summary_mi) <- c("Variable", "Mean", "SD", "2.5%", "97.5%", "n_eff", "Rhat")
rownames(summary_mi) <- c("alpha", paste0("beta[", 1:stan_data$p, "]"))
summary_mi |> 
  kable(digits = 2)

###Compare the OLS complete case analysis
summary(glm(as.numeric(discharge) ~ race2 + sex + arrival + acuity_score + temperature, data = dat))

###Demonstrate brms
fit_brms <- brm_multiple(discharge ~ race2 + sex + arrival + acuity_score + temperature, data = imp, family = "bernoulli")
mcmc_trace(fit_brms)

