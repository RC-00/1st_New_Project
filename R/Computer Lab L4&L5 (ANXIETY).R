# -------------------------------- HAD ANXIETY --------------------------------

# ------------------------------ COMPUTER LAB L4 ------------------------------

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

# Items of the HAD anxiety score

AnxietyData <- FullData |>
  select(
    ID,
    Time_0,
    ini_had1,
    ini_HAD_1,
    ini_HAD_3,
    ini_HAD_5,
    ini_HAD_7,
    ini_HAD_9,
    ini_HAD_11,
    ini_HAD_13,
    Time_2,
    con_had1,
    con_HAD_1,
    con_HAD_3,
    con_HAD_5,
    con_HAD_7,
    con_HAD_9,
    con_HAD_11,
    con_HAD_13
  )

#View(AnxietyData)

#str(AnxietyData)

vars1 <- paste0("ini_HAD_", c(1, 3, 5, 7, 9, 11, 13))
new_names1 <- paste0("newini_HAD_", c(1, 3, 5, 7, 9, 11, 13))

AnxietyData <- AnxietyData |>
  mutate(across(all_of(vars1), ~na_if(., 9))) |>
  rename(setNames(vars1,new_names1))

AnxietyData$ini_had1_NEW <- (AnxietyData$newini_HAD_1 + 
                               AnxietyData$newini_HAD_3 +
                               AnxietyData$newini_HAD_5 +
                               AnxietyData$newini_HAD_7 +
                               AnxietyData$newini_HAD_9 +
                               AnxietyData$newini_HAD_11 +
                               AnxietyData$newini_HAD_13)

had_a_df_imp <- AnxietyData |>
  select(newini_HAD_1, newini_HAD_3, newini_HAD_5,
         newini_HAD_7, newini_HAD_9, newini_HAD_11,
         newini_HAD_13) |>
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

AnxietyData$ini_had1_NEW_imp <- (had_a_df_imp$newini_HAD_1_imp + 
                               had_a_df_imp$newini_HAD_3_imp +
                               had_a_df_imp$newini_HAD_5_imp +
                               had_a_df_imp$newini_HAD_7_imp +
                               had_a_df_imp$newini_HAD_9_imp +
                               had_a_df_imp$newini_HAD_11_imp +
                               had_a_df_imp$newini_HAD_13_imp)

withna <- ggplot(AnxietyData, aes(x = ini_had1, y = ini_had1_NEW)) +
  geom_point(size = 2) +
  xlab("Original anxiety score") +
  ylab("New anxiety score") +
  scale_y_continuous(limits = c(0,40))

withna

withoutna <- ggplot(AnxietyData, aes(x = ini_had1, y = ini_had1_NEW_imp)) +
  geom_point(size = 2) +
  xlab("Original anxiety score") +
  ylab("New anxiety score") 

withoutna

## ---------------------------------- TASK 2 ----------------------------------

cronbach <- had_a_df_imp |>
  select(
    newini_HAD_1_imp, newini_HAD_3_imp, newini_HAD_5_imp,
    newini_HAD_7_imp, newini_HAD_9_imp, newini_HAD_11_imp,
    newini_HAD_13_imp
  )

cronbach_alpha <- alpha(cronbach)
cronbach_alpha

## ---------------------------------- TASK 3 ----------------------------------

vars2 <- paste0("con_HAD_", c(1, 3, 5, 7, 9, 11, 13))
new_names2 <- paste0("newcon_HAD_", c(1, 3, 5, 7, 9, 11, 13))
AnxietyData <- AnxietyData |>
  mutate(across(all_of(vars2), ~na_if(., 9))) |>
  rename(setNames(vars2,new_names2))

AnxietyData$con_had1_NEW <- (AnxietyData$newcon_HAD_1 + 
                               AnxietyData$newcon_HAD_3 +
                               AnxietyData$newcon_HAD_5 +
                               AnxietyData$newcon_HAD_7 +
                               AnxietyData$newcon_HAD_9 +
                               AnxietyData$newcon_HAD_11 +
                               AnxietyData$newcon_HAD_13)

had_a_df_imp2 <- AnxietyData |>
  select(newcon_HAD_1, newcon_HAD_3, newcon_HAD_5,
         newcon_HAD_7, newcon_HAD_9, newcon_HAD_11,
         newcon_HAD_13) |>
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

AnxietyData$con_had1_NEW_imp <- (had_a_df_imp2$newcon_HAD_1_imp + 
                                    had_a_df_imp2$newcon_HAD_3_imp +
                                    had_a_df_imp2$newcon_HAD_5_imp +
                                    had_a_df_imp2$newcon_HAD_7_imp +
                                    had_a_df_imp2$newcon_HAD_9_imp +
                                    had_a_df_imp2$newcon_HAD_11_imp +
                                    had_a_df_imp2$newcon_HAD_13_imp)

withna1 <- ggplot(AnxietyData, aes(x = con_had1, y = con_had1_NEW)) +
  geom_point(size = 2) +
  xlab("Original anxiety score") +
  ylab("New anxiety score") +
  scale_y_continuous(limits = c(0,40))

withna1

withoutna1 <- ggplot(AnxietyData, aes(x = con_had1, y = con_had1_NEW_imp)) +
  geom_point(size = 2) +
  xlab("Original anxiety score") +
  ylab("New anxiety score") 

withoutna1

## ---------------------------------- TASK 4 ----------------------------------

sd_ini_had1 <- sd(AnxietyData$ini_had1_NEW_imp, na.rm = TRUE)
sd_ini_had1

alpha <- cronbach_alpha$total$raw_alpha
alpha

SEM <- sd_ini_had1 * sqrt(1 - alpha)
SEM

SEM_diff <- SEM * sqrt(2)
SEM_diff

MDC <- 1.96 * SEM_diff
MDC

data.frame(
  SD_baseline = sd_ini_had1,
  Reliability = alpha,
  SEM = SEM,
  SEM_diff = SEM_diff,
  MDC = MDC
)

## ---------------------------------- TASK 5 ----------------------------------

alpha_retest <- cor(AnxietyData$ini_had1_NEW_imp, AnxietyData$con_had1_NEW_imp, use="complete.obs")
alpha_retest

SEM_retest <- sd_ini_had1 * sqrt(1 - alpha_retest)
SEM_retest

SEM_diff_retest <- SEM_retest * sqrt(2)
SEM_diff_retest

MDC_retest <- 1.96 * SEM_diff_retest
MDC_retest

data.frame(
  SD_baseline = sd_ini_had1,
  Reliability = alpha_retest,
  SEM = SEM_retest,
  SEM_diff = SEM_diff_retest,
  MDC = MDC_retest
)

## ---------------------------------- TASK 6 ----------------------------------



## ---------------------------------- TASK 7 ----------------------------------

ba_stats <- bland.altman.stats(AnxietyData$ini_had1_NEW_imp, AnxietyData$con_had1_NEW_imp)
print(ba_stats$lines)

bland.altman.plot(AnxietyData$ini_had1_NEW_imp, AnxietyData$con_had1_NEW_imp, 
                  graph.it = TRUE, 
                  main = "Bland-Altman: HAD-A Stability",
                  xlab = "Mean Score", ylab = "Difference (T1 - T2)")

## ---------------------------------- TASK 8 ----------------------------------






# ------------------------------ COMPUTER LAB L5 ------------------------------

AnxietyData$FOL_N108 <- FullData$FOL_N108
AnxietyData$SM1_GMSN_NY1 <- FullData$SM1_GMSN_NY1
AnxietyData$SM2_GMSN <- FullData$SM2_GMSN
AnxietyData$ini_sf36_mcs <- FullData$ini_sf36_mcs
AnxietyData$con_sf36_mcs <- FullData$con_sf36_mcs

## ---------------------------------- TASK 1 ----------------------------------

diff_scores <- AnxietyData$ini_had1_NEW_imp - AnxietyData$con_had1_NEW_imp

diff_scores_clean <- na.omit(diff_scores)

qqnorm(diff_scores_clean)
qqline(diff_scores_clean, col = "steelblue", lwd = 2)

# If p > 0.05, use t-test; else use Wilcoxon

t_test_a <- t.test(AnxietyData$ini_had1_NEW_imp, AnxietyData$con_had1_NEW_imp, paired = TRUE)
t_test_a

wilcox_a <- wilcox.test(AnxietyData$ini_had1_NEW_imp, AnxietyData$con_had1_NEW_imp, paired = TRUE)
wilcox_a

## ---------------------------------- TASK 2 ----------------------------------

AnxietyData <- AnxietyData |>
  mutate(change_a = con_had1_NEW_imp - ini_had1_NEW_imp)

# MCID - Average Change
mcid_ac_0 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 0], na.rm = TRUE) 
mcid_ac_1 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 1], na.rm = TRUE) 
mcid_ac_2 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 2], na.rm = TRUE) 
mcid_ac_3 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 3], na.rm = TRUE) 
mcid_ac_4 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 4], na.rm = TRUE) 

data.frame(
  improved_to_a_great_degree = mcid_ac_0,
  improved_somewhat = mcid_ac_1,
  no_change = mcid_ac_2,
  worsened_somewhat = mcid_ac_3,
  woersened_to_a_great_degree = mcid_ac_4
)

# MCID - Change Difference
mean_1 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 1], na.rm = TRUE)
mean_2 <- mean(AnxietyData$change_a[AnxietyData$FOL_N108 == 2], na.rm = TRUE)
mcid_cd <- mean_1 - mean_2
mcid_cd

# OR
mcid_cd_a <- mcid_ac_1 - mcid_ac_2
mcid_cd_a

## ---------------------------------- TASK 3 ----------------------------------

levels_nrs <- 0:10

AnxietyData$SM1_GMSN_NY1 <- factor(AnxietyData$SM1_GMSN_NY1, levels = levels_nrs)

AnxietyData$SM2_GMSN <- factor(AnxietyData$SM2_GMSN, levels = levels_nrs)

kappa_result <- Kappa(table(AnxietyData$SM1_GMSN_NY1, AnxietyData$SM2_GMSN))
kappa_result

## ---------------------------------- TASK 4 ----------------------------------



## ---------------------------------- TASK 5 ----------------------------------

sv_results <- svenssonm::sresult(table(AnxietyData$SM1_GMSN_NY1, AnxietyData$SM2_GMSN))
sv_results

## ---------------------------------- TASK 6 ----------------------------------

val_corr <- cor.test(AnxietyData$ini_had1_NEW_imp, AnxietyData$ini_sf36_mcs, method="spearman")
val_corr
