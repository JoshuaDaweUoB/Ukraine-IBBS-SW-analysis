## load packages
pacman::p_load(dplyr, tidyr, tibble, haven, officer, flextable)

## set wd
setwd("C:/Users/vl22683/OneDrive - University of Bristol/Documents/PhD Chapter Writing/Chapter 6 - Ukraine FSWs IDU violence and HIV/data/SW data")

# load data
sw_combined_clean <- readRDS("sw_combined_clean.rds")
clients_combined_clean <- readRDS("clients_combined_clean.rds")
pwid <- read_dta("C:/Users/vl22683/OneDrive - University of Bristol/Documents/PhD Chapter Writing/Chapter 6 - Ukraine FSWs IDU violence and HIV/data/PWID data/PWID_combined_clean.dta") %>%
  mutate(across(c(sex, hiv_test_rslt), as_factor),
         age  = as.numeric(age),
         wave = as.numeric(wave))

## model strata

# strata order used in the model
strata <- c("nonIDU_nonSB", "nonIDU_SB", "IDU_nonSB", "IDU_SB")

# assign each FSW to a model stratum
strata_df <- sw_combined_clean %>%
  filter(!is.na(idu_12m_bin), !is.na(street_sw_bin)) %>%
  mutate(
    stratum = factor(case_when(
      idu_12m_bin == "No"  & street_sw_bin == "No"  ~ "nonIDU_nonSB",
      idu_12m_bin == "No"  & street_sw_bin == "Yes" ~ "nonIDU_SB",
      idu_12m_bin == "Yes" & street_sw_bin == "No"  ~ "IDU_nonSB",
      idu_12m_bin == "Yes" & street_sw_bin == "Yes" ~ "IDU_SB"
    ), levels = strata)
  )

table(strata_df$stratum, strata_df$years_in_sw_3cat, useNA = "ifany")

### parameters

## population and entry parameters

# population size of FSWs
N_F <- tibble(N = 67425,
              lower = 50024,
              upper = 84826)
N_F

# observed proportion of FSWs in each stratum, by time in SW
omega_by_year <- bind_rows(
  strata_df %>% filter(years_in_sw <= 1)             %>% mutate(group = "0-1"),
  strata_df %>% filter(years_in_sw_3cat == "0-2")    %>% mutate(group = "0-2"),
  strata_df                                          %>% mutate(group = "All")
) %>%
  count(year, group, stratum, .drop = FALSE) %>%
  group_by(year, group) %>%
  mutate(N     = sum(n),
         omega = n / N,
         # exact (Clopper-Pearson) 95% CI, same as binom.test
         lower = qbeta(0.025, n, N - n + 1),
         upper = qbeta(0.975, n + 1, N - n)) %>%
  ungroup()

print(omega_by_year, n = Inf)

# new FSWs (<= 1 year in SW)
new1_strata_df <- strata_df %>% filter(years_in_sw <= 1)

# proportion entering as IDU (phi_F_I)
fit_idu_1y    <- glm(I(idu_12m_bin == "Yes") ~ year, ## model idu by year
                     data = new1_strata_df, family = binomial)
summary(fit_idu_1y)

fit_idu_const <- glm(I(idu_12m_bin == "Yes") ~ 1, ## proportion of new FSWs who inject (intercept only)
                     data = new1_strata_df, family = binomial)

summary(fit_idu_const) ## 4.5%

anova(fit_idu_const, fit_idu_1y, test = "Chisq") ## no change in idu over time, keep idu constant at 4.5%

# constant phi_F_I
phi_F_coef <- coef(summary(fit_idu_const))[1, ] ## first row of fit_idu_const matrix
phi_F_coef

phi_F_I <- tibble(phi   = plogis(phi_F_coef[["Estimate"]]), # first column is proportion
                  lower = plogis(phi_F_coef[["Estimate"]] - 1.96 * phi_F_coef[["Std. Error"]]), # second column is LB
                  upper = plogis(phi_F_coef[["Estimate"]] + 1.96 * phi_F_coef[["Std. Error"]])) # third column is UB

phi_F_I

# proportion entering as former injector (phi_F_X)
new1_status_df <- new1_strata_df %>% filter(!is.na(idu_status_3cat))
table(new1_status_df$year, new1_status_df$idu_status_3cat)

fit_former_const <- glm(I(idu_status_3cat == "Former") ~ 1, ## proportion of new FSWs who formerly injected (intercept only)
                        data = new1_status_df, family = binomial)

summary(fit_former_const)

# constant phi_F_X
phi_F_X_coef <- coef(summary(fit_former_const))[1, ]

phi_F_X <- tibble(phi    = plogis(phi_F_X_coef[["Estimate"]]),
                  lower  = plogis(phi_F_X_coef[["Estimate"]] - 1.96 * phi_F_X_coef[["Std. Error"]]),
                  upper  = plogis(phi_F_X_coef[["Estimate"]] + 1.96 * phi_F_X_coef[["Std. Error"]]))

phi_F_X

# proportion entering as never injector (phi_F_N)
phi_F_N <- tibble(phi   = 1 - phi_F_I[["phi"]]   - phi_F_X[["phi"]],
                  lower = 1 - phi_F_I[["upper"]] - phi_F_X[["upper"]],
                  upper = 1 - phi_F_I[["lower"]] - phi_F_X[["lower"]])

phi_F_N

# tibble of entry into injecting strata (phi_F)
phi_F <- bind_rows(phi_F_I %>% mutate(status = "Current"),
                  phi_F_X %>% mutate(status = "Former"),
                  phi_F_N %>% mutate(status = "Never"))
phi_F

# proportion of new FSWs entering as SB (phi_F_SB_2009 and phi_F_SB_2021)
fit_sb_1y <- glm(I(street_sw_bin == "Yes") ~ year + idu_12m_bin, ## include idu so entry as SB differs by idu
                 data = new1_strata_df, family = binomial)

summary(fit_sb_1y) ## .84 reduction in odds of SB per year, 3-fold higher odds of SB among IDU vs. non-IDU 

# non-IDU SB in 2009 and 2021 
phi_F_SB <- tibble(year = c(2009, 2021), idu_12m_bin = "No") ## create phi_F_SB df
phi_F_SB

# predictions in 2009 and 2021 on logit scale
sb_pred <- predict(fit_sb_1y, newdata = phi_F_SB, type = "link", se.fit = TRUE) ## newdata inputs values to predict from sb_ends
as.data.frame(sb_pred[c("fit", "se.fit")]) ## row 1 is 2009 row 2 is 2021

# add predicted proportions to phi_F_SB
phi_F_SB <- phi_F_SB %>%
  mutate(s     = plogis(sb_pred$fit),
         lower = plogis(sb_pred$fit - 1.96 * sb_pred$se.fit),
         upper = plogis(sb_pred$fit + 1.96 * sb_pred$se.fit))

phi_F_SB # proportion street-based non-IDU for 2009 & 2021

# IDU vs non-IDU difference in SB on the log scale
beta_F_SB_I <- coef(fit_sb_1y)[["idu_12m_binYes"]] ## coefficient for increase in odds of SB among current IDU
beta_F_SB_I ## log odds ratio 0.94

# odds ratio with 95% CI
or_F_SB_I <- tibble(or    = exp(beta_F_SB_I),
                    lower = exp(confint.default(fit_sb_1y)["idu_12m_binYes", 1]),
                    upper = exp(confint.default(fit_sb_1y)["idu_12m_binYes", 2]))

or_F_SB_I ## OR 2.56

# check whether 0-2 years is a reasonable approximation of % of new sex workers who injected before sex work
sw_2021 <- sw_combined_clean %>%
  filter(year == 2021) %>%
  mutate(age_inject_num = suppressWarnings(as.numeric(age_inject)),
         inject_before_sw = case_when(
           age_inject_num <= age_first_sw_numeric ~ "Before or same age",
           age_inject_num >  age_first_sw_numeric ~ "After SW"))


# % of all 2021 FSWs who started injecting before sex work
sw_2021 %>%
  filter(!is.na(inject_before_sw)) %>%
  count(inject_before_sw) %>%
  mutate(prop = n / sum(n))

# % of new FSWs (0-2 years) injecting in the past 12 months, 2021
tibble(
  age_based = sw_2021 %>%
    filter(idu_ever_bin == "No" | !is.na(inject_before_sw)) %>%
    summarise(p = mean(inject_before_sw %in% "Before or same age")) %>%
    pull(p),
  years_0_2 = mean(sw_2021$idu_12m_bin[sw_2021$years_in_sw <= 2] == "Yes", na.rm = TRUE)
)

# former vs never injector difference in SB
fit_sb_status <- glm(I(street_sw_bin == "Yes") ~ year + idu_status_3cat, ## sb sw as outcome and year and idu as predictors
                     data = new1_status_df, family = binomial)

beta_F_SB_X <- coef(fit_sb_status)[["idu_status_3catFormer"]] ## log odds ratio, former vs never
beta_F_SB_X

# odds ratio with 95% CI
beta_F_SB_X <- tibble(or    = exp(beta_F_SB_X),
                    lower = exp(confint.default(fit_sb_status)["idu_status_3catFormer", 1]),
                    upper = exp(confint.default(fit_sb_status)["idu_status_3catFormer", 2]))

beta_F_SB_X ## OR 1.14 (0.139-9.35)

# HIV prevalence at entry among FSWs (pi_F_I)

# age groups, same breaks for PWID and FSWs
age_breaks <- c(0, 20, 25, 30, 35, 100)

# HIV among female PWID by wave and age group
pwid_age <- pwid %>%
  filter(sex == "female", hiv_test_rslt %in% c("Negative", "Positive")) %>%
  mutate(agegrp = as.character(cut(age, breaks = age_breaks, right = FALSE))) %>%
  group_by(wave, agegrp) %>%
  summarise(pos  = sum(hiv_test_rslt == "Positive"),
            n    = n(),
            prev = pos / n,
            .groups = "drop")

pwid_age

# new FSWs (<= 1 year in SW) with a valid HIV test result, who currently inject
new1_idu_df <- strata_df %>%
  filter(years_in_sw <= 1,
         hiv_test_rslt_bin %in% c("Positive", "Negative"),
         idu_12m_bin == "Yes")

# age distribution of new FSWs who currently inject
fsw_age_weights <- new1_idu_df %>%
  mutate(age_num = suppressWarnings(as.numeric(age)),
         agegrp  = as.character(cut(age_num, breaks = age_breaks, right = FALSE))) %>%
  filter(!is.na(agegrp)) %>%
  count(agegrp) %>%
  mutate(weight = n / sum(n)) %>%
  select(agegrp, weight)

fsw_age_weights

# standardised prevalence by wave
pwid_std <- pwid_age %>%
  left_join(fsw_age_weights, by = "agegrp") %>%
  group_by(wave) %>%
  summarise(prev_std = sum(weight * prev),
            se       = sqrt(sum(weight^2 * prev * (1 - prev) / n)),
            .groups  = "drop") %>%
  mutate(lower = prev_std - 1.96 * se,
         upper = prev_std + 1.96 * se)

pwid_std

# female PWID HIV prevalence standardised to the age distribution of new IDU FSWs
pi_F_I <- pwid_age %>%
  group_by(agegrp) %>%
  summarise(pos = sum(pos), n = sum(n), .groups = "drop") %>%
  mutate(prev = pos / n) %>%
  left_join(fsw_age_weights, by = "agegrp") %>%
  summarise(pi = sum(weight * prev),
            se = sqrt(sum(weight^2 * prev * (1 - prev) / n))) %>%
  mutate(lower = pi - 1.96 * se,
         upper = pi + 1.96 * se) %>%
  select(pi, lower, upper)

pi_F_I

# hiv prevalence at entry by injecting status
pi_F_D <- bind_rows(pi_F_I %>% mutate(status = "Current"),
                    pi_F_I %>% mutate(status = "Former"),
                    tibble(status = "Never", pi = 0, lower = 0, upper = 0)) %>%
  select(status, pi, lower, upper)

pi_F_D

# ART coverage among FSWs living with HIV: new (0-2 years in SW) vs all (r_F_zeta)
art_ratio_df <- strata_df %>%
  filter(hiv_test_rslt_bin == "Positive", art_current_bin %in% c("Yes", "No")) %>%
  mutate(new_fsw = years_in_sw_3cat == "0-2")

# pooled ratio across survey years
art_ratio <- art_ratio_df %>%
  summarise(cov_all = mean(art_current_bin == "Yes"),
            cov_new = mean(art_current_bin[new_fsw %in% TRUE] == "Yes"),
            ratio   = cov_new / cov_all)

art_ratio

# 95% CI for the ratio
set.seed(1)
boot_ratio <- replicate(2000, {
  d <- art_ratio_df[sample(nrow(art_ratio_df), replace = TRUE), ]
  mean(d$art_current_bin[d$new_fsw %in% TRUE] == "Yes") / mean(d$art_current_bin == "Yes")
})

r_F_zeta <- art_ratio %>%
  mutate(lower = quantile(boot_ratio, 0.025),
         upper = quantile(boot_ratio, 0.975))

r_F_zeta

# proportion of clients who inject (phi_C_I)
table(clients_combined_clean$year, clients_combined_clean$idu_12m_bin, useNA = "ifany")

fit_client_idu_const <- glm(I(idu_12m_bin == "Yes") ~ 1,
                            data = clients_combined_clean %>% filter(!is.na(idu_12m_bin)),
                            family = binomial)

summary(fit_client_idu_const)

# constant proportion of clients who inject
phi_client_coef <- coef(summary(fit_client_idu_const))[1, ]

phi_C_I <- tibble(phi = plogis(phi_client_coef[["Estimate"]]),
                     lower      = plogis(phi_client_coef[["Estimate"]] - 1.96 * phi_client_coef[["Std. Error"]]),
                     upper      = plogis(phi_client_coef[["Estimate"]] + 1.96 * phi_client_coef[["Std. Error"]]))

phi_C_I

# proportion of clients who formerly injected drugs (phi_C_X)
fsw_former_ratio <- phi_F_X[["phi"]] / phi_F_I[["phi"]]
fsw_former_ratio

sd_logit <- function(x) (qlogis(x$upper) - qlogis(x$lower)) / (2 * 1.96)

set.seed(1)
sims <- plogis(rnorm(1e5, qlogis(phi_C_I$phi), sd_logit(phi_C_I))) *
        plogis(rnorm(1e5, qlogis(phi_F_X$phi), sd_logit(phi_F_X))) /
        plogis(rnorm(1e5, qlogis(phi_F_I$phi), sd_logit(phi_F_I)))

phi_C_X <- tibble(phi   = phi_C_I$phi * fsw_former_ratio,
                  lower = quantile(sims, 0.025),
                  upper = quantile(sims, 0.975))

phi_C_X

# proportion entering as never injector (phi_F_N)
phi_C_N <- tibble(phi   = 1 - phi_C_I[["phi"]]   - phi_C_X[["phi"]],
                  lower = 1 - phi_C_I[["upper"]] - phi_C_X[["upper"]],
                  upper = 1 - phi_C_I[["lower"]] - phi_C_X[["lower"]])

phi_C_N

# tibble of entry into injecting strata (phi_C)
phi_C <- bind_rows(phi_C_I %>% mutate(status = "Current"),
                  phi_C_X %>% mutate(status = "Former"),
                  phi_C_N %>% mutate(status = "Never"))
phi_C

# HIV prevalence among new clients (pi_C_I)

# age distribution of clients who inject
client_age_weights <- clients_combined_clean %>%
  filter(idu_12m_bin == "Yes") %>%
  mutate(agegrp = as.character(cut(age_numeric, breaks = age_breaks, right = FALSE))) %>%
  filter(!is.na(agegrp)) %>%
  count(agegrp) %>%
  mutate(weight = n / sum(n)) %>%
  select(agegrp, weight)

client_age_weights

# HIV among male PWID by age group
pwid_male_age <- pwid %>%
  filter(sex == "male", hiv_test_rslt %in% c("Negative", "Positive")) %>%
  mutate(agegrp = as.character(cut(age, breaks = age_breaks, right = FALSE))) %>%
  group_by(agegrp) %>%
  summarise(pos = sum(hiv_test_rslt == "Positive"), n = n(), .groups = "drop") %>%
  mutate(prev = pos / n)

# standardised prevalence
pi_C_I <- pwid_male_age %>%
  left_join(client_age_weights, by = "agegrp") %>%
  mutate(weight = coalesce(weight, 0)) %>%
  summarise(pi = sum(weight * prev),
            se = sqrt(sum(weight^2 * prev * (1 - prev) / n))) %>%
  mutate(lower = pi - 1.96 * se,
         upper = pi + 1.96 * se) %>%
  select(pi, lower, upper)

pi_C_I

# ART coverage among clients living with HIV: new (0-2 years in SW) vs all (r_C_zeta)
r_C_zeta <- r_F_zeta
r_C_zeta

# entry proportions at the point estimates to compare with observed
omega_entry <- tibble(year = c(2009, 2011, 2013, 2015, 2017, 2021)) %>% ## one row per survey year
  mutate(s_never   = plogis(qlogis(phi_F_SB$s[1]) + (qlogis(phi_F_SB$s[2]) - qlogis(phi_F_SB$s[1])) * (year - 2009) / 12),
         s_current = plogis(qlogis(s_never) + beta_F_SB_I),   
         s_former  = s_never,                                
         never_nonSB   = phi_F_N$phi * (1 - s_never),
         never_SB      = phi_F_N$phi * s_never,
         current_nonSB = phi_F_I$phi * (1 - s_current),
         current_SB    = phi_F_I$phi * s_current,
         former_nonSB  = phi_F_X$phi * (1 - s_former),
         former_SB     = phi_F_X$phi * s_former)

print(omega_entry, width = Inf)

## injecting risk parameters

# per-inection HIV transmission probability with shared syringe (beta_inj)
beta_inj <- tibble(P     = 0.0063,
                   lower = 0.0041,
                   upper = 0.0092)
beta_inj

# proportion of injections with sterile syringe (q_F, q_C), uniform prior, calibrated
prop_upper <- function(x) {
  x   <- as.numeric(x[!is.na(x)])
  fit <- glm(x ~ 1, family = binomial)
  plogis(confint.default(fit))[2]
}

q_prior <- function(data) {
  sterile <- data$used_syringe_lastinject[data$used_syringe_lastinject %in% c(1, 2)] == 1
  tibble(lower = 1 - prop_upper(data$used_syringe_30d_bin),
         upper = prop_upper(sterile))
}

q_F <- q_prior(pwid %>% filter(sex == "female", sw_sell_90d_bin == 1))
q_C <- q_prior(pwid %>% filter(sex == "male",   sw_buy_90d_bin  == 1))

q <- bind_rows(q_F %>% mutate(status = "FSWs"),
               q_C %>% mutate(status = "Clients"))
q

# median times injected past month among FSWs (J_F)
J_F <- pwid %>%
  filter(sex == "female", sw_sell_90d_bin == 1) %>%
  summarise(n      = sum(!is.na(inject_times_30d)),
            mean   = mean(inject_times_30d, na.rm = TRUE),
            se     = sd(inject_times_30d, na.rm = TRUE) / sqrt(n),
            median = median(inject_times_30d, na.rm = TRUE),
            q1     = quantile(inject_times_30d, 0.25, na.rm = TRUE),
            q3     = quantile(inject_times_30d, 0.75, na.rm = TRUE)) %>%
  mutate(lower = mean - 1.96 * se,
         upper = mean + 1.96 * se)

J_F

# median times injected past month among clients (J_C)
J_C <- pwid %>%
  filter(sex == "male", sw_buy_90d_bin == 1) %>%
  summarise(n      = sum(!is.na(inject_times_30d)),
            mean   = mean(inject_times_30d, na.rm = TRUE),
            se     = sd(inject_times_30d, na.rm = TRUE) / sqrt(n),
            median = median(inject_times_30d, na.rm = TRUE),
            q1     = quantile(inject_times_30d, 0.25, na.rm = TRUE),
            q3     = quantile(inject_times_30d, 0.75, na.rm = TRUE)) %>%
  mutate(lower = mean - 1.96 * se,
         upper = mean + 1.96 * se)

J_C

# median times injected past month among FSWs and clients (J_C)
J <- bind_rows(J_F %>% mutate(status = "FSWs"),
               J_C %>% mutate(status = "Clients"))
J

# HIV prevalence among PWID (z_PWID), by wave and pooled
z_PWID_wave <- pwid %>%
  filter(hiv_test_rslt %in% c("Negative", "Positive")) %>%
  group_by(wave) %>%
  summarise(n_hiv = sum(hiv_test_rslt == "Positive"),
            n     = n(),
            z     = n_hiv / n,
            lower = binom.test(n_hiv, n)$conf.int[1],
            upper = binom.test(n_hiv, n)$conf.int[2])

z_PWID_wave

z_PWID <- pwid %>%
  filter(hiv_test_rslt %in% c("Negative", "Positive")) %>%
  summarise(n_hiv = sum(hiv_test_rslt == "Positive"),
            n     = n(),
            z     = n_hiv / n,
            lower = binom.test(n_hiv, n)$conf.int[1],
            upper = binom.test(n_hiv, n)$conf.int[2])

z_PWID

# ART coverage among PWID living with HIV (w_PWID)

# HIV-positive PWID: on ART, with those unaware of status or not registered at an AIDS centre counted as not on ART
pwid_art_df <- pwid %>%
  filter(hiv_test_rslt == "Positive") %>%
  mutate(art_on = case_when(
    art_use_bin %in% c(0, 1) ~ art_use_bin,   # answered ART question
    hiv_disclose == 97       ~ 0,             # never tested: undiagnosed
    hiv_status == 0          ~ 0,             # self-reported negative: unaware
    aids_center == 0         ~ 0,             # not registered at AIDS centre: not on ART
    TRUE                     ~ NA_real_)) %>% # refused to disclose / no answer: unknown
  filter(!is.na(art_on))

fit_art_pwid <- glm(art_on ~ wave, data = pwid_art_df, family = binomial)

w_PWID <- tibble(wave = c(2011, 2020)) %>%
  bind_cols(as_tibble(predict(fit_art_pwid, newdata = ., type = "link", se.fit = TRUE)[1:2])) %>%
  mutate(w     = plogis(fit),
         lower = plogis(fit - 1.96 * se.fit),
         upper = plogis(fit + 1.96 * se.fit))

w_PWID

# proportion of FSWs who inject with high NSP coverage (n_F)
n_F <- pwid %>%
  filter(sex == "female", sw_sell_90d_bin == 1, !is.na(syringe_coverage_4cat)) %>%
  summarise(n_high = sum(syringe_coverage_4cat == 3),
            n      = n(),
            p      = n_high / n,
            lower  = binom.test(n_high, n)$conf.int[1],
            upper  = binom.test(n_high, n)$conf.int[2])

n_F

# proportion of FSWs who inject with high NSP coverage (n_F)
n_C <- pwid %>%
  filter(sex == "male", sw_buy_90d_bin == 1, !is.na(syringe_coverage_4cat)) %>%
  summarise(n_high = sum(syringe_coverage_4cat == 3),
            n      = n(),
            p      = n_high / n,
            lower  = binom.test(n_high, n)$conf.int[1],
            upper  = binom.test(n_high, n)$conf.int[2])

n_C

# proportion of FSWs and clients who inject with high NSP coverage (n)
n <- bind_rows(n_F %>% mutate(status = "FSWs"),
               n_C %>% mutate(status = "Clients"))
n

# relative risk of HIV acquisition with high NSP coverage
RR_NSP <- tibble(rr = 0.42,
                 lower = 0.22,
                 upper = 0.81)
RR_NSP

# reduction in per-injection transmission when the PWID partner is on ART: proportion of PWID on ART who are virally suppressed (<1000 copies/mL)
e_ART <- pwid_art_df %>%
  filter(art_on == 1, vs_art %in% c(0, 1)) %>%
  summarise(n_vs  = sum(vs_art == 1),
            n     = n(),
            e     = n_vs / n,
            lower = binom.test(n_vs, n)$conf.int[1],
            upper = binom.test(n_vs, n)$conf.int[2])

e_ART

## sexual risk parameters

# per-act probability of HIV transmission from male to female without a condom (beta_F_sex)
beta_F_sex <- tibble(P = 0.0008,
                     lower = 0.0006,
                     upper = 0.0011)
beta_F_sex

# RR of HIV transmission when condom is used, both directions (RR_cond), Giannou 2016
RR_cond <- tibble(RR    = 0.29,
                  lower = 0.20,
                  upper = 0.43)
RR_cond

# per-act probability of HIV transmission from female to male without a condom (beta_C_sex)
beta_C_sex <- tibble(P = 0.0004,
                     lower = 0.0001,
                     upper = 0.0014)
beta_C_sex

# mean number of clients in past 30 days (k_F_ip)

# keep FSWs with typology, IDU and client numbers
k_data <- sw_combined_clean %>%
  filter(street_sw_bin %in% c("Yes", "No"),
         idu_12m_bin %in% c("Yes", "No"),
         !is.na(sw_partners_clients_30d))

# clients in past 30 days by typology and period only
k_model_df <- k_data %>%
  mutate(period = factor(if_else(year < 2017, "2009-2015", "2017-2021")))

fit_k_sb <- glm(sw_partners_clients_30d ~ street_sw_bin * period,
                data = k_model_df, family = quasipoisson)

k_F_ip <- tibble(term  = names(coef(fit_k_sb)),
               est   = exp(coef(fit_k_sb)),
               lower = exp(confint.default(fit_k_sb)[, 1]),
               upper = exp(confint.default(fit_k_sb)[, 2]))

k_F_ip


# sex acts per client (s)

# keep FSWs with typology, IDU and acts per client
acts_data <- sw_combined_clean %>%
  filter(street_sw_bin %in% c("Yes", "No"),
         idu_12m_bin %in% c("Yes", "No"),
         !is.na(sw_acts_per_client))

# pooled across all groups
s <- acts_data %>%
  summarise(n    = n(),
            mean = mean(sw_acts_per_client),
            se   = sd(sw_acts_per_client) / sqrt(n)) %>%
  mutate(lower = mean - 1.96 * se,
         upper = mean + 1.96 * se)

s

# condom use at last sex with a client

# keep FSWs with typology, IDU and condom use
condom_data <- sw_combined_clean %>%
  filter(street_sw_bin %in% c("Yes", "No"),
         idu_12m_bin %in% c("Yes", "No"),
         client_condom_lastsex_bin %in% c("Yes", "No"))

# condom use at last sex with a client among FSWs who currently inject (u_F_I)
u_F_I <- condom_data %>%
  filter(idu_12m_bin == "Yes") %>%
  summarise(n_yes = sum(client_condom_lastsex_bin == "Yes"),
            n     = n(),
            prop  = n_yes / n,
            lower = binom.test(n_yes, n)$conf.int[1],
            upper = binom.test(n_yes, n)$conf.int[2])

u_F_I

# condom use at last sex with a client among former injectors (u_F_X)
u_F_X <- sw_combined_clean %>%
  filter(idu_status_3cat == "Former",
         client_condom_lastsex_bin %in% c("Yes", "No")) %>%
  summarise(n_yes = sum(client_condom_lastsex_bin == "Yes"),
            n     = n(),
            prop  = n_yes / n,
            lower = binom.test(n_yes, n)$conf.int[1],
            upper = binom.test(n_yes, n)$conf.int[2])

u_F_X

# condom use at last sex with a client among FSWs who never injected (u_F_N)
u_F_N <- sw_combined_clean %>%
  filter(idu_status_3cat == "Never",
         client_condom_lastsex_bin %in% c("Yes", "No")) %>%
  summarise(n_yes = sum(client_condom_lastsex_bin == "Yes"),
            n     = n(),
            prop  = n_yes / n,
            lower = binom.test(n_yes, n)$conf.int[1],
            upper = binom.test(n_yes, n)$conf.int[2])

u_F_N

u_F <- bind_rows(u_F_I %>% mutate(status = "Current"),
                 u_F_X %>% mutate(status = "Former"),
                 u_F_N %>% mutate(status = "Never"))
u_F

# increased hazard of hiv among FSWs who have experienced rape (HR_rape)
HR_rape <- tibble(HR = 2.99,
                  lower = 1.08,
                  upper = 8.30)

# rate of rape among indoor-based FSWs (V_F_indoor)
v_F_indoor <- tibble(rate = 2.3,
                     lower = 1.2,
                     upper = 3.9)

# increased risk of rape among street-based FSWs (RR_rapeSB)
RR_rapeSB <- tibble(RR = 2.79,
                  lower = 1.43,
                  upper = 5.43)

# viral suppression (<1000 copies/mL) among FSWs on ART
vs_fsw_df <- sw_combined_clean %>%
  filter(hiv_test_rslt_bin == "Positive", art_current_bin == "Yes") %>%
  mutate(vl_num = suppressWarnings(as.numeric(hiv_vl)),
         vs = case_when(hiv_vl %in% c("not detected", "<839", "<1000 copies/ml") ~ 1,
                        hiv_vl == "1000> copies/ml"                            ~ 0,
                        !is.na(vl_num) & vl_num <  1000                         ~ 1,
                        !is.na(vl_num) & vl_num >= 1000                         ~ 0,
                        TRUE                                                    ~ NA_real_)) %>%
  filter(!is.na(vs))

e_ART_S <- vs_fsw_df %>%
  summarise(n_vs  = sum(vs),
            n     = n(),
            e     = n_vs / n,
            lower = binom.test(n_vs, n)$conf.int[1],
            upper = binom.test(n_vs, n)$conf.int[2])

e_ART_S

# assortative mixing by IDU status (a_I, a_N)

# step 1
# restrict to FSWs with at least one client in past month and a yes/no answer on IDU clients
mixing <- sw_combined_clean %>%
  filter(idu_12m_bin %in% c("Yes", "No"),
         client_inject_30d_3cat %in% c("Yes", "No"),
         sw_partners_clients_30d > 0) %>%

# step 2
# by IDU status: P = proportion of FSWs with any IDU client, k = median clients in past month
group_by(idu_12m_bin) %>%
summarise(n = n(),
          P = mean(client_inject_30d_3cat == "Yes"),
          k = median(sw_partners_clients_30d)) %>%

# step 3
# proportion of clients who inject, from P = 1 - (1 - p)^k
mutate(p = 1 - (1 - P)^(1 / k),

# step 4
# scale to proportion of clients who inject in client IBBS
p_adj = p * phi_C_I$phi / weighted.mean(p, n))

mixing

# step 5
# proportion of clients who inject, among clients of IDU FSWs (a_I)
a_I <- mixing$p_adj[mixing$idu_12m_bin == "Yes"]
a_I

# proportion of clients who inject, among clients of non-IDU FSWs (a_N)
a_N <- mixing$p_adj[mixing$idu_12m_bin == "No"]
a_N

# check of mixing: FSWs who inject, injecting clients and drug use before sex with clients (2013-2021)
idu_client_drugs <- sw_combined_clean %>%
  filter(year %in% c(2013, 2015, 2017, 2021),
         idu_12m_bin %in% c("Yes", "No"),
         client_inject_30d_3cat %in% c("Yes", "No"),
         !is.na(sex_with_drugs_30d_bin)) %>%
  droplevels()

# proportion with an injecting client and proportion using drugs before sex, by FSW injecting status
idu_client_drugs %>%
  group_by(idu_12m_bin) %>%
  summarise(n             = n(),
            inject_client = mean(client_inject_30d_3cat == "Yes"),
            drugs_pre_sex = mean(sex_with_drugs_30d_bin == "Yes"),
            both          = mean(client_inject_30d_3cat == "Yes" & sex_with_drugs_30d_bin == "Yes"))

# among FSWs who inject: drug use before sex by whether they had an injecting client
idu_client_drugs %>%
  filter(idu_12m_bin == "Yes") %>%
  count(client_inject_30d_3cat, sex_with_drugs_30d_bin) %>%
  group_by(client_inject_30d_3cat) %>%
  mutate(prop = n / sum(n))

fit_idu_client_drugs <- glm(sex_with_drugs_30d_bin ~ client_inject_30d_3cat + factor(year),
                            data   = filter(idu_client_drugs, idu_12m_bin == "Yes"),
                            family = binomial)

exp(cbind(OR = coef(fit_idu_client_drugs), confint.default(fit_idu_client_drugs)))

# proportion of shared injections among FSWs who inject that are with clients (m_F_C), uniform prior, calibrated
# upper bound: proportion of FSWs who inject with an injecting client and drug use before sex with clients
m_F_C <- tibble(lower = 0,
                upper = idu_client_drugs %>%
                  filter(idu_12m_bin == "Yes") %>%
                  summarise(p = mean(client_inject_30d_3cat == "Yes" & sex_with_drugs_30d_bin == "Yes")) %>%
                  pull(p))
m_F_C

# mixing by typology
sb_client_inject <- sw_combined_clean %>%
  filter(year %in% c(2013, 2015, 2017, 2021),
         street_sw_bin %in% c("Yes", "No"),
         idu_12m_bin %in% c("Yes", "No"),
         client_inject_30d_3cat %in% c("Yes", "No"),
         sw_partners_clients_30d > 0) %>%
  droplevels()

# proportion with an injecting client, by typology and FSW injecting status
sb_client_inject %>%
  group_by(street_sw_bin, idu_12m_bin) %>%
  summarise(n             = n(),
            inject_client = mean(client_inject_30d_3cat == "Yes"),
            k_median      = median(sw_partners_clients_30d),
            .groups       = "drop")

# number of clients and year
fit_sb_client_inject <- glm(client_inject_30d_3cat ~ street_sw_bin + idu_12m_bin +
                              log(sw_partners_clients_30d) + factor(year),
                            data = sb_client_inject, family = binomial)

exp(cbind(OR = coef(fit_sb_client_inject), confint.default(fit_sb_client_inject)))

## FSW parameters

# total exit rate
exit_rate <- strata_df %>%
  filter(idu_12m_bin %in% c("Yes", "No"), !is.na(years_in_sw)) %>%
  mutate(status = if_else(idu_12m_bin == "Yes", "Current", "Never")) %>%
  group_by(status) %>%
  summarise(n    = n(),
            mean = mean(years_in_sw)) %>%
  mutate(lower      = 0.5 * mean,
         upper      = 2 * mean,
         exit_total = 1 / mean,
         exit_lower = 1 / upper,      
         exit_upper = 1 / lower)

# former FSWs who injected take the same exit rate as current
exit_rate <- bind_rows(exit_rate,
                       exit_rate %>% filter(status == "Current") %>% mutate(status = "Former"))

exit_rate

# non-HIV death rate (mu_F)
age_starting_sw <- mean(sw_combined_clean$age_first_sw_numeric, na.rm = TRUE)
life_expectancy <- 75.2 # from Ukraine statistics website
e_x <- life_expectancy - age_starting_sw # remaining life exptectancy
cmr_pwid <- c(0.91, 0.68, 1.14) / 100   # non-AIDS CMR per PY, female PWID

mu_F_N <- 1 / e_x
mu_F_N

mu_F_X <- 1 / e_x + cmr_pwid[1]
mu_F_X

mu_F_I <- 1 / e_x + cmr_pwid[1]
mu_F_I

mu_F <- c(Never = mu_F_N, Former = mu_F_X, Current = mu_F_I)
mu_F

# cessation of sex work (gamma_F)
gamma_F <- exit_rate %>%
  mutate(mu = mu_F[status]) %>%
  transmute(status,
            gamma = exit_total - mu,
            lower = exit_lower - mu,
            upper = exit_upper - mu)

gamma_F

gamma_F_N <- gamma_F %>% filter(status == "Never")
gamma_F_N

gamma_F_X <- gamma_F %>% filter(status == "Former")
gamma_F_X

gamma_F_I <- gamma_F %>% filter(status == "Current")
gamma_F_I

# rate of transition between typology and injecting states

# load long data
sw_data_long <- readRDS("sw_data_long.rds")

# intervals starting in start_state; covariate taken at the start of the interval (as in calc_transition_rate, script 2)
make_cohort <- function(state_var, start, end, covar) {
  sw_data_long %>%
    arrange(id, interview_dte) %>%
    group_by(id) %>%
    mutate(state_start = lag(.data[[state_var]]),
           state_end   = .data[[state_var]],
           covar_start = lag(.data[[covar]]),
           t_start     = lag(interview_dte),
           t_end       = interview_dte) %>%
    ungroup() %>%
    filter(state_start == start, !is.na(state_end)) %>%
    mutate(event = as.numeric(state_end == end),
           py    = as.numeric(t_end - t_start) / if_else(event == 1, 2, 1) / 365.25)
}

sw_sb_cohort    <- make_cohort("street_sw_bin", "No",  "Yes", "idu_12m_bin")     # indoor -> street-based (psi), by IDU
sw_nosb_cohort  <- make_cohort("street_sw_bin", "Yes", "No",  "idu_12m_bin")     # street-based -> indoor (rho), by IDU
sw_idu_cohort   <- make_cohort("idu_12m_bin",   "No",  "Yes", "street_sw_bin")   # non-IDU -> IDU (tau), by typology
sw_noidu_cohort <- make_cohort("idu_12m_bin",   "Yes", "No",  "street_sw_bin")   # IDU -> non-IDU (eps), by typology

# rate per 100 PY; adds a rate ratio for the other stratum
transition_rate <- function(data) {
  df <- data %>%
    filter(covar_start %in% c("Yes", "No"), py > 0) %>%
    mutate(x = factor(covar_start, levels = c("No", "Yes")))

  fit_0 <- glm(event ~ 1 + offset(log(py)), family = poisson, data = df)
  fit_1 <- glm(event ~ x + offset(log(py)), family = poisson, data = df)
  p     <- anova(fit_0, fit_1, test = "Chisq")$`Pr(>Chi)`[2]

  fit <- if (p < 0.05) fit_1 else fit_0
  ci  <- confint.default(fit)
  m   <- exp(matrix(c(coef(fit), ci[, 1], ci[, 2]), ncol = 3))
  m[1, ] <- m[1, ] * 100

  tibble(term  = c("rate per 100 PY", "rate ratio")[seq_len(nrow(m))],
         rate  = m[, 1],
         lower = m[, 2],
         upper = m[, 3])
}

psi_F <- transition_rate(sw_sb_cohort)      # indoor -> street-based, by IDU
rho_F <- transition_rate(sw_nosb_cohort)    # street-based -> indoor, by IDU
tau_F <- transition_rate(sw_idu_cohort)     # non-IDU -> IDU, by typology
eps_F <- transition_rate(sw_noidu_cohort)   # IDU -> non-IDU, by typology

psi_F; rho_F; tau_F; eps_F

transition_params <- bind_rows(psi_F %>% mutate(Rate = "SB", Symbol = "Psi"),
                               rho_F %>% mutate(Rate = "Indoor", Symbol = "Rho"),
                               tau_F %>% mutate(Rate = "IDU", Symbol = "Tau"),
                               eps_F %>% mutate(Rate = "No IDU", Symbol = "Epsilon"))
transition_params

# per capita idu between 1998 and 2015
P_1998 <- 397000/47440000 # Aceijas 2004
P_1999 <- 397000/47440000 # Aceijas 2004
P_2000 <- 397000/47440000 # Aceijas 2004
P_2001 <- 397000/47440000 # Aceijas 2004
P_2002 <- 397000/47440000 # Aceijas 2004
P_2003 <- 397000/47440000 # Aceijas 2004
P_2007 <- 400000/46120000 # APH 2007
P_2011 <- 358000/45450000 # APH 2011
P_2015 <- 346900/42590000 # APH 2015
P_2017 <- 350300/42220000 # APH 2017

# rise in drug use rate per 100,000 between 1991 and 2001 from (Poznyak 2002)
drug_use_rate <- c(`1991` = 8.7,  `1992` = 9.4,  `1993` = 17.2, `1994` = 17.8, `1995` = 23.9, `1996` = 25.0,
              `1997` = 21.0, `1998` = 21.2, `1999` = 20.9, `2000` = 22.5, `2001` = 23.3) 

# per capita idu 1991-1997, scaled from the 1998-2003 estimate by new drug dependence per 100,000
rate_ref <- mean(drug_use_rate[c("1998", "1999", "2000", "2001")])

# calculate 1991 to 1998
P_1991 <- P_1998 * drug_use_rate[["1991"]] / rate_ref
P_1992 <- P_1998 * drug_use_rate[["1992"]] / rate_ref
P_1993 <- P_1998 * drug_use_rate[["1993"]] / rate_ref
P_1994 <- P_1998 * drug_use_rate[["1994"]] / rate_ref
P_1995 <- P_1998 * drug_use_rate[["1995"]] / rate_ref
P_1996 <- P_1998 * drug_use_rate[["1996"]] / rate_ref
P_1997 <- P_1998 * drug_use_rate[["1997"]] / rate_ref

# table of proportion of population who injects by year
P_all <- tibble(year = c(1991:2003, 2007, 2011, 2015, 2017),
                P    = c(P_1991, P_1992, P_1993, P_1994, P_1995, P_1996, P_1997,
                         P_1998, P_1999, P_2000, P_2001, P_2002, P_2003,
                         P_2007, P_2011, P_2015, P_2017))
P_all

# plot by year
plot(P_all$year, 100 * P_all$P, type = "b", xlab = "Year", ylab = "PWID per capita (%)") ## levels out in 1998

# transition multiplier from 1991 to 199

# cessation of injecting per year
eps_pwid <- eps_F$rate[1] / 100 # per year cessation
eps_pwid # rate of stopping injecting per year

# tau at the midpoint of data from 2013, 2015, 2017, 2021 surveys
P_ref   <- mean(c(P_2015, P_2017))
tau_ref <- (eps_pwid * P_ref) / (1 - P_ref)
P_ref # mean population prevalence in 2015 and 2017
tau_ref # rate of injecting needed to keep injecting prevalence stable

# constant tau that takes the proportion who inject from its 1991 to its 1996 level
P_bar <- mean(c(P_1991, P_1992, P_1993, P_1994, P_1995, P_1996))
tau_early <- ((P_1996 - P_1991) / 5 + eps_pwid * P_bar) / (1 - P_bar)
tau_early # rate of injecting needed to raise 1991 level to 1996 level

tau_mult_early <- tau_early / tau_ref
tau_mult_early

# proportion of FSWs who inject drugs in 1991

# step 1: ratio of FSW to GP injecting, IBBS rounds with a matching P_ year only
fsw_idu_gp_ratio_p <- strata_df %>%
  filter(!is.na(idu_12m_bin)) %>%
  group_by(year, street_sw_bin) %>%
  summarise(fsw_idu = mean(idu_12m_bin == "Yes"), .groups = "drop") %>%
  inner_join(P_all, by = "year") %>%
  mutate(ratio = fsw_idu / P)
fsw_idu_gp_ratio_p

# step 2: average ratio across rounds
ratio_mean <- mean(fsw_idu_gp_ratio_p$ratio)
ratio_mean

# step 3: scale to 1991
idu_fsw_1991 <- P_1991 * ratio_mean
P_1991
idu_fsw_1991

# step 4: add uncertainty 
kappa_F_I_1991_p <- fsw_idu_gp_ratio_p %>%
  group_by(street_sw_bin) %>%
  summarise(ratio = mean(ratio)) %>%
  mutate(prop  = P_1991 * ratio,
         lower = prop / 2,
         upper = prop * 2)
kappa_F_I_1991_p

# ART uptake (alpha_F), prior
alpha_F <- tibble(lower = 0, upper = 0.3)

# loss to care from ART (l_F), per year
l_F <- tibble(lower = 0.109, upper = 0.158)

# HIV prevalence among FSWs in 1991 (z_0_F), prior
z_0_F <- tibble(lower = 0, upper = 0.001)

## client parameters

# total exit rate (clients)
exit_rate_C <- clients_combined_clean %>%
  filter(idu_12m_bin %in% c("Yes", "No"), !is.na(years_buying)) %>%
  mutate(status = if_else(idu_12m_bin == "Yes", "Current", "Never")) %>%
  group_by(status) %>%
  summarise(n = n(), mean = mean(years_buying)) %>%
  mutate(lower = 0.5 * mean, upper = 2 * mean,
         exit_total = 1 / mean, exit_lower = 1 / upper, exit_upper = 1 / lower)

exit_rate_C
exit_rate_C$mean
# non-HIV death rate (mu_C)
life_expectancy_C <- 66.3   # male life expectancy at birth, Ukraine
age_starting_buying <- mean(clients_combined_clean$age_first_paid_numeric, na.rm = TRUE)
age_starting_buying
e_x_C <- life_expectancy_C - age_starting_buying # remaining life expectancy

cmr_pwid_m <- c(1.35, 1.19, 1.52) / 100   # non-AIDS CMR per PY, male PWID (Mathers & Degenhardt 2014, Table 3)

mu_C_N <- 1 / e_x_C
mu_C_N

mu_C_I <- 1 / e_x_C + cmr_pwid_m[1]
mu_C_I

mu_C <- c(Never = mu_C_N, Current = mu_C_I)
mu_C

# cessation of buying sex (gamma_C)
gamma_C <- exit_rate_C %>%
  mutate(mu = mu_C[status]) %>%
  transmute(status,
            gamma = exit_total - mu,
            lower = exit_lower - mu,
            upper = exit_upper - mu)
gamma_C

gamma_C_N <- gamma_C %>% filter(status == "Never")
gamma_C_I <- gamma_C %>% filter(status == "Current")

# check whether FSW proportions are similar to client proportions

# all
fsw_all <- na.omit(strata_df$idu_12m_bin)
cl_all  <- na.omit(clients_combined_clean$idu_12m_bin)
prop.test(c(sum(fsw_all == "Yes"), sum(cl_all == "Yes")),
          c(length(fsw_all), length(cl_all)))

# new (0-2 years)
fsw_new <- na.omit(strata_df$idu_12m_bin[strata_df$years_in_sw <= 2])
cl_new  <- na.omit(clients_combined_clean$idu_12m_bin[clients_combined_clean$years_buying <= 2])
prop.test(c(sum(fsw_new == "Yes"), sum(cl_new == "Yes")),
          c(length(fsw_new), length(cl_new)))

# proportion of clients injecting in 1991 (kappa_C_I_1991)
client_idu_gp_ratio <- clients_combined_clean %>%
  filter(!is.na(idu_12m_bin)) %>%
  group_by(year) %>%
  summarise(client_idu = mean(idu_12m_bin == "Yes")) %>%
  mutate(P = approx(P_all$year, P_all$P, xout = year)$y,
         ratio = client_idu / P)
client_idu_gp_ratio

kappa_C_I_1991 <- P_1991 * mean(client_idu_gp_ratio$ratio)
kappa_C_I_1991

# multiplier on starting injecting, clients vs FSWs (theta_C_tau), prior
theta_C_tau <- tibble(lower = 0, upper = 1)

# stopping injecting among clients (eps_C), same as FSWs
eps_C <- eps_F

# ART uptake (alpha_C), prior
alpha_C <- tibble(lower = 0, upper = 0.3)

# loss to care from ART (l_C), per year
l_C <- tibble(lower = 0.109, upper = 0.158)

# HIV prevalence among clients in 1991 (z_0_C), prior
z_0_C <- tibble(lower = 0, upper = 0.001)

## population size estimates

# fsws seen by clients
client_fsw_partners_12m <- clients_combined_clean %>%
  group_by(year) %>%
  summarise(n = sum(!is.na(fsw_partners_12m_numeric)),
            missing = sum(is.na(fsw_partners_12m_numeric)),
            mean = mean(fsw_partners_12m_numeric, na.rm = TRUE),
            median = median(fsw_partners_12m_numeric, na.rm = TRUE),
            min = min(fsw_partners_12m_numeric, na.rm = TRUE),
            max = max(fsw_partners_12m_numeric, na.rm = TRUE))

client_fsw_partners_12m

# restrict to rounds with regular and irregular clients
c_year_data <- strata_df %>%
  filter(year %in% c(2015, 2017, 2021),
         !is.na(sw_partners_reg_clients_30d),
         !is.na(sw_partners_irreg_clients_30d))

# client population size implied by FSW and client reports, across the plausible range of m
c_C <- weighted.mean(client_fsw_partners_12m$mean, client_fsw_partners_12m$n)

reg_30d   <- mean(as.numeric(c_year_data$sw_partners_reg_clients_30d))
irreg_30d <- mean(as.numeric(c_year_data$sw_partners_irreg_clients_30d))

N_C_by_m <- tibble(m = c(3, 6)) %>%
  mutate(c_F     = reg_30d + m * irreg_30d,
         N_C     = N_F$N     * c_F / c_C,
         N_C_low = N_F$lower * c_F / c_C,
         N_C_upp = N_F$upper * c_F / c_C)

N_C_by_m

## FSW calibration targets

# observed shares among all FSWs
obs_shares <- omega_by_year %>%
  filter(group == "All") %>%
  select(year, stratum, N, observed = omega, lower, upper)
obs_shares

# keep FSWs with typology and IDU
strata_data <- sw_combined_clean %>%
  filter(street_sw_bin %in% c("Yes", "No"),
         idu_12m_bin %in% c("Yes", "No"))

# proportion in each group with exact 95% CI
strata_data %>%
  count(year, street_sw_bin, idu_12m_bin) %>%
  group_by(year) %>%
  mutate(N = sum(n),
         prop = n / N,
         lci = qbeta(0.025, n, N - n + 1),
         uci = qbeta(0.975, n + 1, N - n)) %>%
  print(n = Inf)

# HIV prevalence among FSWs, by group and year

# keep FSWs with typology, IDU and an HIV test result
hiv_data <- strata_data %>%
  filter(hiv_test_rslt_bin %in% c("Positive", "Negative", "1", "0")) %>%
  mutate(hiv_pos = hiv_test_rslt_bin %in% c("Positive", "1"))

# prevalence with exact 95% CI
fsw_hiv_prev <- hiv_data %>%
  group_by(year, street_sw_bin, idu_12m_bin) %>%
  summarise(n_hiv = sum(hiv_pos),
            N = n()) %>%
  mutate(prev = n_hiv / N,
         lci = qbeta(0.025, n_hiv, N - n_hiv + 1),
         uci = qbeta(0.975, n_hiv + 1, N - n_hiv))

print(fsw_hiv_prev, n = Inf)

# ART coverage among FSWs living with HIV, by year (ART not recorded 2009, 2011)

# check missing ART answers among HIV+ by year (a change in skip patterns could inflate 2021)
hiv_data %>%
  filter(hiv_pos) %>%
  group_by(year) %>%
  summarise(N_hiv = n(),
            art_yes = sum(art_current_bin == "Yes", na.rm = TRUE),
            art_no  = sum(art_current_bin == "No",  na.rm = TRUE),
            art_missing = sum(!art_current_bin %in% c("Yes", "No")))

# keep FSWs living with HIV with ART status
art_data <- hiv_data %>%
  filter(hiv_pos, art_current_bin %in% c("Yes", "No"))

# check whether coverage changes by year and strata
fit_art <- glm(I(art_current_bin == "Yes") ~ factor(year) + street_sw_bin + idu_12m_bin,
               data = art_data, family = binomial)
summary(fit_art)

# changes by idu and year so presenting these
fsw_art_cov_idu <- art_data %>%
  group_by(year, idu_12m_bin) %>%
  summarise(n_art = sum(art_current_bin == "Yes"),
            N = n(), .groups = "drop") %>%
  mutate(cov = n_art / N,
         lci = qbeta(0.025, n_art, N - n_art + 1),
         uci = qbeta(0.975, n_art + 1, N - n_art))
fsw_art_cov_idu

## clients calibration targets

# HIV prevalence among clients, by year
client_hiv_prev <- clients_combined_clean %>%
  filter(hiv_test_rslt_bin %in% c("Positive", "Negative")) %>%
  group_by(year) %>%
  summarise(n_hiv = sum(hiv_test_rslt_bin == "Positive"),
            N = n()) %>%
  mutate(prev = n_hiv / N,
         lci = qbeta(0.025, n_hiv, N - n_hiv + 1),
         uci = qbeta(0.975, n_hiv + 1, N - n_hiv))

client_hiv_prev

# all HIV+ in 2014 by raw ART answer
clients_combined_clean %>%
  filter(hiv_test_rslt_bin == "Positive", year == 2014) %>%
  count(art_current, art_current_bin)

# ART coverage among clients living with HIV (2014 only)
client_art_cov <- clients_combined_clean %>%
  filter(hiv_test_rslt_bin == "Positive", art_current_bin %in% c("Yes", "No")) %>%
  group_by(year) %>%
  summarise(n_art = sum(art_current_bin == "Yes"),
            N = n()) %>%
  mutate(cov = n_art / N,
         lci = qbeta(0.025, n_art, N - n_art + 1),
         uci = qbeta(0.975, n_art + 1, N - n_art))

client_art_cov

# proportion of clients injecting, and HIV prevalence by injecting status, by year
client_hiv_idu <- clients_combined_clean %>%
  filter(!is.na(idu_12m_bin), !is.na(hiv_test_rslt_bin)) %>%
  group_by(year, idu_12m_bin) %>%
  summarise(n = n(), prev = mean(hiv_test_rslt_bin == "Positive"), .groups = "drop") ## non-IDU clients ~3-4% HIV+ both years; IDU clients 59% (17/29) in 2009, 18% (23/125) in 2014

client_hiv_idu

## save model parameters
saveRDS(list(
  # strata and population
  strata                  = strata,
  N_F                     = N_F,
  omega_by_year           = omega_by_year,
  omega_entry             = omega_entry,

  # FSW entry
  phi_F_I                 = phi_F_I,
  phi_F_X                 = phi_F_X,
  phi_F_N                 = phi_F_N,
  phi_F                   = phi_F,
  phi_F_SB                = phi_F_SB,
  or_F_SB_I               = or_F_SB_I,
  beta_F_SB_X             = beta_F_SB_X,
  pi_F_I                  = pi_F_I,
  pi_F_D                  = pi_F_D,
  r_F_zeta                = r_F_zeta,

  # client entry
  phi_C_I                 = phi_C_I,
  phi_C_X                 = phi_C_X,
  phi_C_N                 = phi_C_N,
  phi_C                   = phi_C,
  pi_C_I                  = pi_C_I,
  r_C_zeta                = r_C_zeta,

  # injecting transmission
  beta_inj                = beta_inj,
  q_F                     = q_F,
  q_C                     = q_C,
  q                       = q,
  J_F                     = J_F,
  J_C                     = J_C,
  J                       = J,
  z_PWID                  = z_PWID,
  w_PWID                  = w_PWID,
  n_F                     = n_F,
  n_C                     = n_C,
  n                       = n,
  RR_NSP                  = RR_NSP,
  e_ART                   = e_ART,
  m_F_C                   = m_F_C,

  # sexual transmission
  beta_F_sex              = beta_F_sex,
  RR_cond                 = RR_cond,
  beta_C_sex              = beta_C_sex,
  k_F_ip                  = k_F_ip,
  s                       = s,
  u_F_I                   = u_F_I,
  u_F_X                   = u_F_X,
  u_F_N                   = u_F_N,
  u_F                     = u_F,
  HR_rape                 = HR_rape,
  v_F_indoor              = v_F_indoor,
  RR_rapeSB               = RR_rapeSB,
  e_ART_S                 = e_ART_S,
  a_I                     = a_I,
  a_N                     = a_N,

  # FSW exit
  exit_rate               = exit_rate,
  mu_F_N                  = mu_F_N,
  mu_F_X                  = mu_F_X,
  mu_F_I                  = mu_F_I,
  mu_F                    = mu_F,
  gamma_F                 = gamma_F,
  gamma_F_N               = gamma_F_N,
  gamma_F_X               = gamma_F_X,
  gamma_F_I               = gamma_F_I,

  # FSW transitions between strata
  psi_F                   = psi_F,
  rho_F                   = rho_F,
  tau_F                   = tau_F,
  eps_F                   = eps_F,
  transition_params       = transition_params,

  # injecting history and starting conditions
  P_all                   = P_all,
  tau_ref                 = tau_ref,
  tau_mult_early          = tau_mult_early,
  kappa_F_I_1991_p        = kappa_F_I_1991_p,
  alpha_F                 = alpha_F,
  l_F                     = l_F,
  z_0_F                   = z_0_F,

  # clients
  exit_rate_C             = exit_rate_C,
  mu_C_N                  = mu_C_N,
  mu_C_I                  = mu_C_I,
  mu_C                    = mu_C,
  gamma_C                 = gamma_C,
  gamma_C_N               = gamma_C_N,
  gamma_C_I               = gamma_C_I,
  kappa_C_I_1991          = kappa_C_I_1991,
  theta_C_tau             = theta_C_tau,
  eps_C                   = eps_C,
  alpha_C                 = alpha_C,
  l_C                     = l_C,
  z_0_C                   = z_0_C,
  client_fsw_partners_12m = client_fsw_partners_12m,
  c_C                     = c_C,
  reg_30d                 = reg_30d,
  irreg_30d               = irreg_30d,
  N_C_by_m                = N_C_by_m),
  "model_parameters.rds")

## print parameters
estimates <- readRDS("model_parameters.rds")

for (nm in names(estimates)) {
  cat("\n", nm, "\n")
  if (is.data.frame(estimates[[nm]])) print(estimates[[nm]], n = Inf, width = Inf) else print(estimates[[nm]])
}

## save calibration targets
saveRDS(list(obs_shares      = obs_shares,
             fsw_hiv_prev    = fsw_hiv_prev,
             fsw_art_cov_idu = fsw_art_cov_idu,
             client_hiv_prev = client_hiv_prev,
             client_hiv_idu  = client_hiv_idu,
             client_art_cov  = client_art_cov),
        "calibration_targets.rds")

calibration <- readRDS("calibration_targets.rds")

# make a word document of parameters
add_section <- function(doc, title, objs) {
  doc <- body_add_par(doc, title, style = "heading 1")
  for (nm in names(objs)) {
    x <- objs[[nm]]
    if (!is.data.frame(x)) { # vectors and single values become a small table
      x <- tibble(name  = if (is.null(names(x))) "" else names(x),
                  value = unname(x))
    }
    x <- x %>%
      ungroup() %>%
      mutate(across(where(is.numeric), ~ signif(.x, 3)))
    doc <- doc %>%
      body_add_par(nm, style = "heading 2") %>%
      body_add_flextable(autofit(flextable(x)))
  }
  doc
}

read_docx() %>%
  add_section("Model parameters", estimates) %>%
  add_section("Calibration targets", calibration) %>%
  print(target = "model_parameters_and_targets.docx")
       
