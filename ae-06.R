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

###Exercise 2

###Exercise 3
