###Load datasets
edstays <- read.csv(file = "mimic_ed/edstays.csv")
triage <- read.csv(file = "mimic_ed/triage.csv")
dat <- left_join(edstays, triage[, -1], by = "stay_id")

###Process data (Outcome)
dat$discharge <- ""
dat$discharge[dat$disposition == "ADMITTED"] <- "admitted"
dat$discharge[dat$disposition == "LEFT AGAINST MEDICAL ADVICE"] <- "left"
dat$discharge[dat$disposition == "ELOPED"] <- "left"
dat$discharge[dat$disposition == "LEFT WITHOUT BEING SEEN"] <- "left"
dat$discharge[dat$disposition == "HOME"] <- "home"
dat$discharge[dat$disposition == "OTHER"] <- "other"
dat$discharge[dat$disposition == "TRANSFER"] <- "other"
dat <- dat[dat$discharge %in% c("admitted", "home"), ]
dat$discharge <- relevel(as.factor(dat$discharge), ref = "home")

###Create race variable
dat$race2 <- ""
dat$race2[dat$race == "BLACK/AFRICAN AMERICAN"] <- "black"
dat$race2[dat$race == "WHITE - BRAZILIAN"] <- "white"
dat$race2[dat$race == "WHITE - OTHER EUROPEAN"] <- "white"
dat$race2[dat$race == "WHITE"] <- "white"
dat$race2[dat$race == "UNKNOWN"] <- NA
dat$race2[dat$race == "UNABLE TO OBTAIN"] <- NA
dat$race2[dat$race == "PATIENT DECLINED TO ANSWER"] <- NA
dat$race2[dat$race == "OTHER"] <- "other"
dat$race2[dat$race == "PORTUGUESE"] <- "other"
dat$race2[dat$race == "MULTIPLE RACE/ETHNICITY"] <- "other"
dat$race2[dat$race == "HISPANIC/LATINO - SALVADORAN"] <- "other"
dat$race2[dat$race == "HISPANIC/LATINO - CUBAN"] <- "other"
dat$race2 <- relevel(as.factor(dat$race2), ref = "white")

###Create sex variable
dat$sex <- "female"
dat$sex[dat$gender == "M"] <- "male"
dat$sex <- relevel(as.factor(dat$sex), ref = "female")

###Create arrival variable
dat$arrival <- ""
dat$arrival[dat$arrival_transport == "AMBULANCE"] <- "ambulance"
dat$arrival[dat$arrival_transport == "WALK IN"] <- "walk-in"
dat$arrival[dat$arrival_transport == "UNKNOWN"] <- NA
dat$arrival[dat$arrival_transport == "OTHER"] <- NA
dat$arrival <- relevel(as.factor(dat$arrival), ref = "walk-in")

###Create acuity score
dat$acuity_score <- NA
dat$acuity_score[dat$acuity == 1] <- "stable"
dat$acuity_score[dat$acuity == 2] <- "moderate-risk"
dat$acuity_score[dat$acuity == 3] <- "complex/high-risk"
dat$acuity_score[dat$acuity == 4] <- "complex/high-risk"
dat$acuity_score <- relevel(as.factor(dat$acuity_score), ref = "stable")

###Fix a temp that is clearly Celcius
dat$temperature[dat$temperature == 36.5 & !is.na(dat$temperature)] <- dat$temperature[dat$temperature == 36.5 & !is.na(dat$temperature)] * (9/5) + 32
