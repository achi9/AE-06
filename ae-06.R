###Load libraries
library(tidyverse)    # data wrangling and visualization
library(knitr)        # format output
library(rstan)        # Stan
library(bayesplot)    # figures for post Stan inference
library(loo)          # model comparison

###Load and process data for AE 05
edstays <- read_csv("mimic_ed/edstays.csv")
edstays <- edstays %>%
  mutate(
    race2 = case_when(
      race == "BLACK/AFRICAN AMERICAN" ~ "black",
      race == "WHITE - BRAZILIAN" ~ "white",
      race == "WHITE - OTHER EUROPEAN" ~ "white",
      race == "WHITE" ~ "white",
      race == "UNKNOWN" ~ "other",
      race == "UNABLE TO OBTAIN" ~ "other",
      race == "PATIENT DECLINED TO ANSWER" ~ "other",
      race == "OTHER" ~ "other",
      race == "PORTUGUESE" ~ "other",
      race == "MULTIPLE RACE/ETHNICITY" ~ "other",
      race == "HISPANIC/LATINO - SALVADORAN" ~ "other",
      race == "HISPANIC/LATINO - CUBAN" ~ "other",
      TRUE ~ NA_character_),  # handles any other cases that don't match
    los = as.numeric(difftime(as.POSIXct(outtime), as.POSIXct(intime), units = "hours")),
    binary = 1 * (los > 6),
    nominal = case_when(
      los < 6 ~ "short",
      (los < 12 & los >= 6) ~ "medium",
      los >= 12 ~ "long",
      TRUE ~ NA_character_)
  ) %>%
  mutate(race2 = relevel(factor(race2), ref = "white"),
         nominal = factor(nominal, levels = c("short", "medium", "long")),
         ordinal = factor(nominal, ordered = TRUE))
dat_ae6 <- edstays[, c("binary", "nominal", "ordinal", "race2")]
glimpse(dat_ae6)

###Exercise 1
log_reg <- stan_model("logistic_regression.stan")
Y <- dat_ae6$binary
X <- model.matrix(~ race2, data = dat_ae6)[, -1]
stan_data <- list(
  n = length(Y),
  p = ncol(X),
  Y = Y,
  X = X
)
fit_log_reg <- sampling(log_reg, stan_data)
print(fit_log_reg, pars = c("alpha_star", "beta"))
traceplot(fit_log_reg, pars = c("alpha_star", "beta"))
mcmc_acf(fit_log_reg, regex_pars = c("alpha_star", "beta"))
summary(glm(binary ~ race2, data = dat_ae6, family = "binomial"))
Y_pred <- rstan::extract(fit_log_reg, pars = "Y_pred")$Y_pred
ppc_dens_overlay(Y, Y_pred[1:100, ]) # bad
ppc_bars(Y, Y_pred)
ppc_bars_grouped(Y, Y_pred, group = dat_ae6$race2)

print(fit_log_reg, pars = "ors")
mcmc_intervals(fit_log_reg, regex_pars = "ors") + geom_vline(aes(xintercept = 1), color = "gray")
mcmc_areas_ridges(fit_log_reg, regex_pars = c("pi_white", "pi_black", "pi_other"))
pis <- rstan::extract(fit_log_reg, pars = c("pi_white", "pi_black", "pi_other"))
n_sims <- length(pis$pi_white)
dat_fig <- data.frame(
  pi = unlist(pis),
  Race = rep(c("White", "Black", "Other"), each = n_sims)
)
ggplot(dat_fig, aes(x = Race, y = pi)) + 
  geom_boxplot() + 
  labs(y = expression(pi), 
       subtitle = "Posterior distribution for the probability of having an ED length of stay greater than 6 hours")
###Exercise 2
multi_reg <- stan_model("multinomial_regression.stan")
Y <- as.numeric(dat_ae6$nominal)
X <- model.matrix(~ race2, data = dat_ae6) # we do include an intercept!!!
stan_data <- list(
  n = length(Y),
  p = ncol(X),
  K = length(unique(Y)),
  Y = Y,
  X = X
)
fit_multi_reg <- sampling(multi_reg, stan_data)
traceplot(fit_multi_reg, pars = "beta_raw")
mcmc_acf(fit_multi_reg,regex_pars = "beta_raw")
library(nnet)
summary(multinom(relevel(factor(dat_ae6$nominal), ref = "long") ~ race2, data = dat_ae6))
Y_pred <- rstan::extract(fit_multi_reg, pars = "Y_pred")$Y_pred
ppc_dens_overlay(Y, Y_pred[1:100, ]) # bad

ppc_bars(Y, Y_pred)
ppc_bars_grouped(Y, Y_pred, group = dat_ae6$race2)


mcmc_intervals(fit_multi_reg, regex_pars = "ors") + geom_vline(aes(xintercept = 1), color = "gray")

print(fit_multi_reg, pars = "ors")
###Exercise 3
ord_reg <- stan_model("ordinal_regression.stan")
Y <- as.numeric(dat_ae6$ordinal)
X <- model.matrix(~ race2, data = dat_ae6)[, -1]
stan_data <- list(
  n = length(Y),
  p = ncol(X),
  K = length(unique(Y)),
  Y = Y,
  X = X
)
fit_ord_reg <- sampling(ord_reg, stan_data)
traceplot(fit_ord_reg, pars = c("alpha", "beta"))
print(fit_ord_reg,pars=c("alpha","beta"))
library(MASS) 
summary(polr(ordinal ~ race2, data = dat_ae6))
Y_pred <- rstan::extract(fit_ord_reg, pars = "Y_pred")$Y_pred
ppc_dens_overlay(Y, Y_pred[1:100, ]) # bad

ppc_bars(Y, Y_pred)


ppc_bars_grouped(Y, Y_pred, group = dat_ae6$race2)

mcmc_intervals(fit_ord_reg, regex_pars = "ors") + geom_vline(aes(xintercept = 1), color = "gray")


print(fit_ord_reg, pars = "ors")
