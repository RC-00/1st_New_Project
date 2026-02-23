# ------------------------------ COMPUTER LAB L4 ------------------------------

# -------------------------------- HAD DEPRESSION --------------------------------

# Libraries

library(readxl)
library(dplyr)
library(ggplot2)
library(psych)
library(BlandAltmanLeh)
library(vcd)
library(svenssonm)

# Set working directory

setwd("C:/Users/chath/Desktop/UGot/UGot-Sem2/19 January 2026 - 25 March 2026/STA220 - Health data and questionnaires/AEG/Computer Sessions/Computer Lab L4 - 260126")

## ---------------------------------- TASK 1 ----------------------------------

# Load data sets

FullData <- read_excel("Rehabdata_VarRens_Vers8_260121.xlsx")

#View(FullData)

#VariableDes <- read_excel("Rehabdata_VarRens_Vers7_VariableList_260120.xlsx")

#View(VariableDes)

# Items of the HAD Depression score

DepressionData <- FullData |>
  select(
    ID,
    Time_0,
    ini_had2,
    ini_HAD_2,
    ini_HAD_4,
    ini_HAD_6,
    ini_HAD_8,
    ini_HAD_10,
    ini_HAD_12,
    ini_HAD_14,
    Time_2,
    con_had2,
    con_HAD_2,
    con_HAD_4,
    con_HAD_6,
    con_HAD_8,
    con_HAD_10,
    con_HAD_12,
    con_HAD_14
  )

#View(DepressionData)

#str(DepressionData)

vars3 <- paste0("ini_HAD_", c(2, 4, 6, 8, 10, 12, 14))
new_names3 <- paste0("newini_HAD_", c(2, 4, 6, 8, 10, 12, 14))

DepressionData <- DepressionData |>
  mutate(across(all_of(vars3), ~na_if(., 9))) |>
  rename(setNames(vars3,new_names3))

DepressionData$ini_had2_NEW <- (DepressionData$newini_HAD_2 + 
                               DepressionData$newini_HAD_4 +
                               DepressionData$newini_HAD_6 +
                               DepressionData$newini_HAD_8 +
                               DepressionData$newini_HAD_10 +
                               DepressionData$newini_HAD_12 +
                               DepressionData$newini_HAD_14)

had_d_df_imp <- DepressionData |>
  select(newini_HAD_2, newini_HAD_4, newini_HAD_6,
         newini_HAD_8, newini_HAD_10, newini_HAD_12,
         newini_HAD_14) |>
  rowwise() |>
  mutate(
    row_mean = mean(c_across(everything()), na.rm = TRUE),
    across(
      everything(),
      ~ ifelse(is.na(.x), row_mean, .x),
      .names = "{.col}_imp"
    )
  ) |>
  ungroup() |>
  select(-row_mean)

DepressionData$ini_had2_NEW_imp <- (had_d_df_imp$newini_HAD_2_imp + 
                                   had_d_df_imp$newini_HAD_4_imp +
                                   had_d_df_imp$newini_HAD_6_imp +
                                   had_d_df_imp$newini_HAD_8_imp +
                                   had_d_df_imp$newini_HAD_10_imp +
                                   had_d_df_imp$newini_HAD_12_imp +
                                   had_d_df_imp$newini_HAD_14_imp)

withna <- ggplot(DepressionData, aes(x = ini_had2, y = ini_had2_NEW)) +
  geom_point(size = 2) +
  xlab("Original Depression score") +
  ylab("New Depression score") +
  scale_y_continuous(limits = c(0,40))

withna

withoutna <- ggplot(DepressionData, aes(x = ini_had2, y = ini_had2_NEW_imp)) +
  geom_point(size = 2) +
  xlab("Original Depression score") +
  ylab("New Depression score") 

withoutna

## ---------------------------------- TASK 2 ----------------------------------

cronbach <- had_d_df_imp |>
  select(
    newini_HAD_2_imp, newini_HAD_4_imp, newini_HAD_6_imp,
    newini_HAD_8_imp, newini_HAD_10_imp, newini_HAD_12_imp,
    newini_HAD_14_imp
  )

cronbach_alpha <- alpha(cronbach)
cronbach_alpha

## ---------------------------------- TASK 3 ----------------------------------

vars4 <- paste0("con_HAD_", c(2, 4, 6, 8, 10, 12, 14))
new_names4 <- paste0("newcon_HAD_", c(2, 4, 6, 8, 10, 12, 14))
DepressionData <- DepressionData |>
  mutate(across(all_of(vars4), ~na_if(., 9))) |>
  rename(setNames(vars4,new_names4))

DepressionData$con_had2_NEW <- (DepressionData$newcon_HAD_2 + 
                               DepressionData$newcon_HAD_4 +
                               DepressionData$newcon_HAD_6 +
                               DepressionData$newcon_HAD_8 +
                               DepressionData$newcon_HAD_10 +
                               DepressionData$newcon_HAD_12 +
                               DepressionData$newcon_HAD_14)

had_d_df_imp2 <- DepressionData |>
  select(newcon_HAD_2, newcon_HAD_4, newcon_HAD_6,
         newcon_HAD_8, newcon_HAD_10, newcon_HAD_12,
         newcon_HAD_14) |>
  rowwise() |>
  mutate(
    row_mean = mean(c_across(everything()), na.rm = TRUE),
    across(
      everything(),
      ~ ifelse(is.na(.x), row_mean, .x),
      .names = "{.col}_imp"
    )
  ) |>
  ungroup() |>
  select(-row_mean)

DepressionData$con_had2_NEW_imp <- (had_d_df_imp2$newcon_HAD_2_imp + 
                                   had_d_df_imp2$newcon_HAD_4_imp +
                                   had_d_df_imp2$newcon_HAD_6_imp +
                                   had_d_df_imp2$newcon_HAD_8_imp +
                                   had_d_df_imp2$newcon_HAD_10_imp +
                                   had_d_df_imp2$newcon_HAD_12_imp +
                                   had_d_df_imp2$newcon_HAD_14_imp)

withna1 <- ggplot(DepressionData, aes(x = con_had2, y = con_had2_NEW)) +
  geom_point(size = 2) +
  xlab("Original Depression score") +
  ylab("New Depression score") +
  scale_y_continuous(limits = c(0,40))

withna1

withoutna1 <- ggplot(DepressionData, aes(x = con_had2, y = con_had2_NEW_imp)) +
  geom_point(size = 2) +
  xlab("Original Depression score") +
  ylab("New Depression score") 

withoutna1

## ---------------------------------- TASK 4 ----------------------------------

sd_ini_had2 <- sd(DepressionData$ini_had2_NEW_imp, na.rm = TRUE)
sd_ini_had2

alpha <- cronbach_alpha$total$raw_alpha
alpha

SEM <- sd_ini_had2 * sqrt(1 - alpha)
SEM

SEM_diff <- SEM * sqrt(2)
SEM_diff

MDC <- 1.96 * SEM_diff
MDC

data.frame(
  SD_baseline = sd_ini_had2,
  Reliability = alpha,
  SEM = SEM,
  SEM_diff = SEM_diff,
  MDC = MDC
)

## ---------------------------------- TASK 5 ----------------------------------

alpha_retest <- cor(DepressionData$ini_had2_NEW_imp, DepressionData$con_had2_NEW_imp, use="complete.obs")
alpha_retest

SEM_retest <- sd_ini_had2 * sqrt(1 - alpha_retest)
SEM_retest

SEM_diff_retest <- SEM_retest * sqrt(2)
SEM_diff_retest

MDC_retest <- 1.96 * SEM_diff_retest
MDC_retest

data.frame(
  SD_baseline = sd_ini_had2,
  Reliability = alpha_retest,
  SEM = SEM_retest,
  SEM_diff = SEM_diff_retest,
  MDC = MDC_retest
)

## ---------------------------------- TASK 6 ----------------------------------



## ---------------------------------- TASK 7 ----------------------------------

ba_stats <- bland.altman.stats(DepressionData$ini_had2_NEW_imp, DepressionData$con_had2_NEW_imp)
print(ba_stats$lines)

bland.altman.plot(DepressionData$ini_had2_NEW_imp, DepressionData$con_had2_NEW_imp, 
                  graph.it = TRUE, 
                  main = "Bland-Altman: HAD-A Stability",
                  xlab = "Mean Score", ylab = "Difference (T1 - T2)")

## ---------------------------------- TASK 8 ----------------------------------






# ------------------------------ COMPUTER LAB L5 ------------------------------

DepressionData$FOL_N108 <- FullData$FOL_N108
DepressionData$SM1_GMSN_NY1 <- FullData$SM1_GMSN_NY1
DepressionData$SM2_GMSN <- FullData$SM2_GMSN
DepressionData$ini_sf36_mcs <- FullData$ini_sf36_mcs
DepressionData$con_sf36_mcs <- FullData$con_sf36_mcs

## ---------------------------------- TASK 1 ----------------------------------

diff_scores <- DepressionData$ini_had2_NEW_imp - DepressionData$con_had2_NEW_imp

diff_scores_clean <- na.omit(diff_scores)

qqnorm(diff_scores_clean)
qqline(diff_scores_clean, col = "steelblue", lwd = 2)

# If p > 0.05, use t-test; else use Wilcoxon

t_test_a <- t.test(DepressionData$ini_had2_NEW_imp, DepressionData$con_had2_NEW_imp, paired = TRUE)
t_test_a

wilcox_a <- wilcox.test(DepressionData$ini_had2_NEW_imp, DepressionData$con_had2_NEW_imp, paired = TRUE)
wilcox_a

## ---------------------------------- TASK 2 ----------------------------------

DepressionData <- DepressionData |>
  mutate(change_a = con_had2_NEW_imp - ini_had2_NEW_imp)

# MCID - Average Change
mcid_ac_0 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 0], na.rm = TRUE) 
mcid_ac_1 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 1], na.rm = TRUE) 
mcid_ac_2 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 2], na.rm = TRUE) 
mcid_ac_3 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 3], na.rm = TRUE) 
mcid_ac_4 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 4], na.rm = TRUE) 

data.frame(
  improved_to_a_great_degree = mcid_ac_0,
  improved_somewhat = mcid_ac_1,
  no_change = mcid_ac_2,
  worsened_somewhat = mcid_ac_3,
  woersened_to_a_great_degree = mcid_ac_4
)

# MCID - Change Difference
mean_1 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 1], na.rm = TRUE)
mean_2 <- mean(DepressionData$change_a[DepressionData$FOL_N108 == 2], na.rm = TRUE)
mcid_cd <- mean_1 - mean_2
mcid_cd

# OR
mcid_cd_a <- mcid_ac_1 - mcid_ac_2
mcid_cd_a

## ---------------------------------- TASK 3 ----------------------------------

levels_nrs <- 0:10

DepressionData$SM1_GMSN_NY1 <- factor(DepressionData$SM1_GMSN_NY1, levels = levels_nrs)

DepressionData$SM2_GMSN <- factor(DepressionData$SM2_GMSN, levels = levels_nrs)

kappa_result <- Kappa(table(DepressionData$SM1_GMSN_NY1, DepressionData$SM2_GMSN))
kappa_result

## ---------------------------------- TASK 4 ----------------------------------



## ---------------------------------- TASK 5 ----------------------------------

sv_results <- svenssonm::sresult(table(DepressionData$SM1_GMSN_NY1, DepressionData$SM2_GMSN))
sv_results

## ---------------------------------- TASK 6 ----------------------------------

val_corr <- cor.test(DepressionData$ini_had2_NEW_imp, DepressionData$ini_sf36_mcs, method="spearman")
val_corr
