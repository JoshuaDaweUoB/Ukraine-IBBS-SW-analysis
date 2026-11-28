## load packages
pacman::p_load(dplyr, tidyr, stringr, tibble, writexl, readxl, forcats, labelled, lubridate, janitor)

## set wd
setwd("C:/Users/vl22683/OneDrive - University of Bristol/Documents/PhD Chapter Writing/Chapter 6 - Ukraine FSWs IDU violence and HIV/data/SW data")

# month multiplier
days_in_month <- 30/7

# load 2008 data
sw_data_2008_raw <- read_excel("2008_IBBS_FSW_TLS AND RDS_Data.xlsx")

# derive volume variables
sw_data_2008_raw <- sw_data_2008_raw %>%
  mutate(
    sw_partners_clients_7d_raw = `B3.1. During the last (working) week, how many of your sexual partners [clients] were partners [clients] from whom you received compensation?`,
    sw_partners_nonclients_7d_raw = `B3.2. During the last (working) week, how many of your sexual partners [clients] were partners from whom you did not receive compensation?`,
    sw_partners_total_7d_raw = `B3.3. How many total sexual partners did you have during the last (working) week (including spouse and others)?`
  )

sw_data_2008_raw <- sw_data_2008_raw %>%
  mutate(
  sw_partners_clients_7d = as.numeric(ifelse(sw_partners_clients_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_clients_7d_raw)),
  sw_partners_clients_30d = sw_partners_clients_7d*days_in_month,

  sw_partners_nonclients_7d = as.numeric(ifelse(sw_partners_nonclients_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_nonclients_7d_raw)),
  sw_partners_nonclients_30d = sw_partners_nonclients_7d*days_in_month,

  sw_partners_total_7d = as.numeric(ifelse(sw_partners_total_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_total_7d_raw)),
  sw_partners_total_30d = sw_partners_total_7d*days_in_month,
  )

# variables to rename
rename_map_2008 <- c(
  education = "A3. What is your education?",
  marital_status = "A2. Which of the following best describes your current marital status?",
  age = "A1. What is your age?",
  age_first_sex = "B1. At what age did you first engage in sexual activity?",
  age_first_sw = "B2. How old were you when you first provided sexual services for compensation (money or other)?",
  city = "City",
  city_travel_12m = "A6.1. Over the past 12 months, have you left this city for more than one month [30 days] to provide sexual services in other cities or regions of Ukraine?",
  country_travel_12m = "A6.2. Over the past 12 months, have you left this city for more than one month [30 days] to provide sexual services in other countries?",
  sw_partners_clients_7d_raw = "sw_partners_clients_7d_raw",
  sw_partners_nonclients_7d_raw = "sw_partners_nonclients_7d_raw",
  sw_partners_total_7d_raw = "sw_partners_total_7d_raw",
  sw_partners_clients_7d = "sw_partners_clients_7d",
  sw_partners_clients_30d = "sw_partners_clients_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",
  sw_partners_total_24h = "B4. How many different clients did you provide sexual services to for compensation on your last working day (24 hours)?",
  client_condom_lastsex = "B5. During your last sex with a client, did you use a condom?",
  client_condom_freq_30d = "B8. Recall all your sex with clients in the LAST MONTH (30 days). How often did you use a condom?",
  perm_partner_condom_lastsex = "B11. During your last sexual contact with a PERMANENT partner from whom you DID NOT RECEIVE PAYMENT, did you use a condom?",
  cas_partner_condom_lastsex = "B13. During your last sexual contact with a CASUAL partner from whom you DID NOT RECEIVE PAYMENT, did you use a condom?",
  condom_access_12m = "В15.1.  In the last 12 months, have you received free condoms (from a representative of a public organization, medical worker, volunteer, at needle exchange points, or through the \"peer-to-peer\" program)?",
  alcohol_30d_bin = "C1. Have you consumed any alcoholic beverages in the past 30 days?",
  alcohol_30d_num = "C1.1. How often?",
  drugs_30d_bin = "C2. Some people try using various drugs. Do you use drugs?",
  idu_12m_bin = "C3. Have you used drugs through injection in the past 12 months?",
  idu_30d_num = "C4. How often have you used drugs through injection in the past 30 days?",
  used_syringe_last = "C5. During your most recent injection, did you use shared injecting equipment (syringe or needle) that someone else had already used?",
  used_syringe_30d_bin = "C6. In the past 30 days, how often did you use shared injecting equipment?",
  ngo_client_lifetime = "D2.1. Over your lifetime, have you ever sought assistance from NGOs that work with women engaged in commercial sex?",
  ngo_access_12m = "D2.2. In the past 12 months, have you sought assistance from NGOs that work with women engaged in commercial sex?",
  ngo_access_30d = "D2.3. In the past 30 days, have you sought assistance from NGOs that work with women engaged in commercial sex?",
  hiv_tested_lifetime = "G5. I don’t ask you about the result but I want to ask if you underwent HIV testing?",
  hiv_tested_12m = "G7. Let’s specify if that was during the RECENT 12 MONTHS?",
  hiv_tested_result = "G8. I don’t ask you about the result, but did you receive your last test result?",
  hiv_status_selfreport = "G10.1 HIV status",
  blood_screen_bin = "N1. Was blood screening conducted or not?",
  hiv_test_rslt = "N3. HIV testing result:",
  syphilis_test_rslt = "S3. Syphilis testing result",
  hiv_tested_ngo = "G3. Tell me, please, whether you approached any institution/organization to undergo HIV testing?"
)

# map to vars
sw_data_2008_clean <- sw_data_2008_raw %>%
  rename(!!!setNames(rename_map_2008, names(rename_map_2008))) %>%
  select(all_of(names(rename_map_2008)))

# check variables are all present
renamed_vars <- names(rename_map_2008)
missing_renamed <- setdiff(renamed_vars, names(sw_data_2008_clean))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2008_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

sw_data_2008_clean <- sw_data_2008_clean %>%
  mutate(
    hiv_tested_lifetime = case_when(
      hiv_tested_ngo == "No" ~ "No",
      TRUE ~ hiv_tested_lifetime
    ),
    hiv_tested_12m = case_when(
      hiv_tested_ngo == "No" ~ "No",
      TRUE ~ hiv_tested_12m
    )    
  )


table(sw_data_2008_clean$hiv_tested_12m)
table(sw_data_2008_clean$idu_12m_bin)

# load 2009 data
sw_data_2009_raw <- read_excel("2009_IBBS_FSW_TLS AND RDS_Data.xlsx")

# work out what is happening with idu variable
names(sw_data_2009_raw)
table(sw_data_2009_raw$`С2. Some people try to use various drugs. Do you use any drugs?`)
table(sw_data_2009_raw$`С3.1.2 Drugs taken in the past 30 days? Heroin`,
      !is.na(sw_data_2009_raw$`С3.2.2 Drugs taken via injection in the past 30 days? Heroin`),
      useNA = "ifany")
table(sw_data_2009_raw$`С3.2.2 Drugs taken via injection in the past 30 days? Heroin`)
table(sw_data_2009_raw$`С3.3.2 Drugs taken in the past 12 months? Heroin`)

# per-drug columns
inj_30d_cols <- grep("3\\.2\\.\\d+ Drugs taken via injection in the past 30 days", names(sw_data_2009_raw), value = TRUE)
use_30d_cols <- grep("3\\.1\\.\\d+ Drugs taken in the past 30 days", names(sw_data_2009_raw), value = TRUE)
drug_use_col <- grep("2\\. Some people try to use various drugs", names(sw_data_2009_raw), value = TRUE)

# injected any drug in the past 30 days
sw_data_2009_raw <- sw_data_2009_raw %>%
  mutate(
    inj_30d_yes = rowSums(across(all_of(inj_30d_cols), ~ .x %in% "Yes")) > 0,
    inj_30d_dk  = rowSums(across(all_of(c(inj_30d_cols, use_30d_cols)), ~ .x %in% "Difficult to answer")) > 0,
    idu_30d_2009 = case_when(
      inj_30d_yes                                         ~ "Yes",   # injected at least one drug
      .data[[drug_use_col]] %in% "Difficult to answer"    ~ NA_character_,
      inj_30d_dk                                          ~ NA_character_,   # unsure about use or injection of a drug, none injected
      TRUE                                                ~ "No"     # no drug use, or used but did not inject
    )
  ) %>%
  select(-inj_30d_yes, -inj_30d_dk)

# checks
table(sw_data_2009_raw$idu_30d_2009, useNA = "ifany")

# derive volume variables
sw_data_2009_raw <- sw_data_2009_raw %>%
  mutate(
    sw_partners_clients_7d_raw = `В4.1 During THE RECENT (WORKING) WEEK, how many persons listed below were among your sexual partners [clients]? Partners [clients] who you RECEIVED A FEE [money or other] from`,
    sw_partners_perm_7d_raw = `В4.2 During THE RECENT (WORKING) WEEK, how many persons listed below were among your sexual partners [clients]? Permanent partners who you RECEIVED NO FEE [money or other] from`,
    sw_partners_nonperm_7d_raw = `В4.3 During THE RECENT (WORKING) WEEK, how many persons listed below were among your sexual partners [clients]? Casual partners who you RECEIVED NO FEE [money or other] from`,
    sw_partners_total_7d_raw = `В4.4 How MANY DIFFERENT sexual partners in total did you have during the recent (working) week, including your husband or your permanent sexual partner with whom you live?`
  )

sw_data_2009_raw <- sw_data_2009_raw %>%
  mutate(
  sw_partners_clients_7d = as.numeric(ifelse(sw_partners_clients_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_clients_7d_raw)),
  sw_partners_clients_30d = sw_partners_clients_7d*days_in_month,

  sw_partners_perm_7d = as.numeric(ifelse(sw_partners_perm_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_perm_7d_raw)),
  sw_partners_perm_30d = sw_partners_perm_7d*days_in_month,

  sw_partners_nonperm_7d = as.numeric(ifelse(sw_partners_nonperm_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_nonperm_7d_raw)),
  sw_partners_nonperm_30d = sw_partners_nonperm_7d*days_in_month,

  sw_partners_nonclients_7d = sw_partners_perm_7d+sw_partners_nonperm_7d,
  sw_partners_nonclients_30d = sw_partners_nonclients_7d*days_in_month,

  sw_partners_total_7d = as.numeric(ifelse(sw_partners_total_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_total_7d_raw)),
  sw_partners_total_30d = sw_partners_total_7d*days_in_month,
  )

# variables to rename
rename_map_2009 <- c(
  sw_freq_6m = "А11. How often have your provided sexual services for a fee in THE LAST 6 MONTHS?",
  sw_days_total_7d = "А12. How many days DURING THE LAST WEEK [7 days] have you provided sexual services for a fee?",
  education = "А1. Your education",
  residence = "А3. Where do you live in this city?",
  marital_status = "А8. Choose from the suggested options one corresponding to your marital status at the moment:",
  age = "S2. Your age",
  age_first_sex = "В1. At what age did you have sexual relations for the first time",
  age_first_sw = "В2. How old were you when you provided sexual services for a fee (money or other) for the first time?",
  city = "І7.1 City",
  city_travel_12m = "А5. Have you ever left this city [CITY OF SURVEY] for more than 1 month [30 days] in THE LAST 12 MONTHS to provide sexual services?",
  sw_partners_clients_7d_raw = "sw_partners_clients_7d_raw",
  sw_partners_perm_7d_raw = "sw_partners_perm_7d_raw",
  sw_partners_nonperm_7d_raw = "sw_partners_nonperm_7d_raw",
  sw_partners_total_7d_raw = "sw_partners_total_7d_raw",
  sw_partners_clients_7d = "sw_partners_clients_7d",
  sw_partners_clients_30d = "sw_partners_clients_30d",
  sw_partners_perm_7d = "sw_partners_perm_7d",
  sw_partners_perm_30d = "sw_partners_perm_30d",
  sw_partners_nonperm_7d = "sw_partners_nonperm_7d",
  sw_partners_nonperm_30d = "sw_partners_nonperm_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",
  partners_sw_24h = "В5. How many different CLIENTS whom you provided sexual services for a fee did you have FOR THE LAST WORKING DAY (24 HOURS)?",
  client_condom_lastsex = "В6. Remember your sexual contact with your MOST RECENT CLIENT. Did you use a condom?",
  client_condom_bin_30d = "В16.2.2 Think again about events of the LAST 30 DAYS. Did you have a case of NOT using a condom with a  CLIENT during vaginal sex?",
  client_condom_freq_30d = "В16.2.1 How often did you use a condom during vaginal sex?",
  perm_partner_condom_lastsex = "В11. Remember your last sexual contact with a PERMANENT partner from whom you RECEIVED NO FEE. Did you use a condom?",
  cas_partner_condom_lastsex = "В13. Remember your last sexual contact with a CASUAL partner from whom you RECEIVED NO FEE. Did you use a condom?",
  perm_partner_condom_30d = "В18.2 Think again about events of the LAST 30 DAYS. Did you have a case of NOT using a condom with a PERMANENT PARTNER?",
  cas_partner_condom_30d = "В20.2 Think again about events of the LAST 30 DAYS. Did you have a case of NOT using a condom with CASUAL PARTNERS?",
  client_inject_12m = "В10.2 DID you happen to provide sexual services IN THE LAST 12 MONTHS to:... Injecting Drugs Users",
  ngo_client_lifetime = "D3.1 Are you a client of any public organization (have a card or an individual code) that works with female sex workers or injecting drug users?",
  typology_primary_6m = "А14.2 Please, tell me, which of the ways to find clients you indicated is the primary one for you?",
  aids_center_bin = "F14. Please tell if you are registered with an AIDS center?",
  ngo_syringe_12m = "D5. What help or services did you receive from NGOs in the LAST 12 MONTHS? Syringe exchange",
  ngo_condom_12m = "D5. What help or services did you receive from NGOs in the LAST 12 MONTHS? Obtaining condoms",
  alcohol_30d_num = "С1. How often did you use alcohol in the LAST MONTH [30 days]?",
  drugs_30d_bin = "С2. Some people try to use various drugs. Do you use any drugs?",
  idu_12m_bin = "idu_30d_2009",   # 2009: injected any drug in past 30 days (no 12-month question)
  used_syringe_last = "С4. Did you use common injection equipment (syringe or needle already used by someone) during your MOST RECENT INJECTION?",
  hiv_tested_lifetime = "F6. I don’t ask you about the result but I want to ask if you underwent HIV testing?",
  hiv_tested_12m = "F8. Let’s specify if that was during the RECENT 12 MONTHS?",
  hiv_tested_result = "F11. I don’t ask you about the result, but did you receive your last test result?",
  hiv_report_result = "F13. Do you want to report your HIV status?",
  hiv_status_selfreport = "F13.1 HIV status",
  blood_screen_bin = "І1. Was blood screening conducted or not?",
  hiv_test_rslt = "І3. HIV testing result",
  syphilis_test_rslt = "S3. Syphilis testing result",
  hiv_tested_ngo = "F5. Tell me, please, whether you approached any institution/organization to undergo HIV testing?"
)

# map to vars
sw_data_2009_clean <- sw_data_2009_raw %>%
  rename(!!!setNames(rename_map_2009, names(rename_map_2009)))
  
# check variables are all present
renamed_vars <- names(rename_map_2009)
missing_renamed <- setdiff(renamed_vars, names(sw_data_2009_clean))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2009_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

sw_data_2009_clean <- sw_data_2009_clean %>%
  mutate(
    hiv_tested_lifetime = case_when(
      hiv_tested_ngo == "No" ~ "No",
      TRUE ~ hiv_tested_lifetime    
    ),
    hiv_tested_12m = case_when(
      hiv_tested_ngo == "No" ~ "No",
      TRUE ~ hiv_tested_12m
    )    
  )

table(sw_data_2009_clean$used_syringe_last)
table(sw_data_2009_clean$hiv_tested_lifetime, useNA = "ifany")
table(sw_data_2009_clean$hiv_tested_12m, useNA = "ifany")

table(sw_data_2009_clean$hiv_status_selfreport, useNA = "ifany")
sw_data_2009_clean <- sw_data_2009_clean %>%
  mutate(
    hiv_status_selfreport = case_when(
      hiv_report_result == "No" ~ "Don't know",
      TRUE ~ hiv_status_selfreport
    )
  )
table(sw_data_2009_clean$hiv_status_selfreport, useNA = "ifany")
table(sw_data_2009_clean$drugs_30d_bin, useNA = "ifany")
table(sw_data_2009_clean$used_syringe_last, useNA = "ifany")

# load 2011 data
sw_data_2011_raw <- read_excel("2011_IBBS_FSW_TLS AND RDS_Data.xlsx", guess_max = Inf)

# work out what is happening with idu variable
d <- sw_data_2011_raw
table(d[["C3.2.2 Have you used drugs by injection in the last 12 months?"]],
      !is.na(d[["С4.1 Did you use common injection equipment (syringe or needle already used by someone) during your MOST RECENT INJECTION?"]]),
      useNA = "ifany")
grep("inject|syringe|needle", names(d), value = TRUE, ignore.case = TRUE)

# derive volume variables
sw_data_2011_raw <- sw_data_2011_raw %>%
  mutate(
    sw_partners_clients_7d_raw = `В4.1 During THE RECENT (WORKING) WEEK, how many persons listed below were among your sexual partners [clients]? Partners [clients] who you RECEIVED A FEE [money or other] from`,
    sw_partners_perm_7d_raw = `В4.2 During THE RECENT (WORKING) WEEK, how many persons listed below were among your sexual partners [clients]? Permanent partners who you RECEIVED NO FEE [money or other] from`,
    sw_partners_nonperm_7d_raw = `В4.3 During THE RECENT (WORKING) WEEK, how many persons listed below were among your sexual partners [clients]? Casual partners who you RECEIVED NO FEE [money or other] fromе]`,
    sw_partners_total_7d_raw = `В4.4 How MANY DIFFERENT sexual partners in total did you have during the recent (working) week, including your husband or your permanent sexual partner with whom you live?`
  )

sw_data_2011_raw <- sw_data_2011_raw %>%
  mutate(
  sw_partners_clients_7d = as.numeric(ifelse(sw_partners_clients_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_clients_7d_raw)),
  sw_partners_clients_30d = sw_partners_clients_7d*days_in_month,

  sw_partners_perm_7d = as.numeric(ifelse(sw_partners_perm_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_perm_7d_raw)),
  sw_partners_perm_30d = sw_partners_perm_7d*days_in_month,

  sw_partners_nonperm_7d = as.numeric(ifelse(sw_partners_nonperm_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_nonperm_7d_raw)),
  sw_partners_nonperm_30d = sw_partners_nonperm_7d*days_in_month,

  sw_partners_nonclients_7d = sw_partners_perm_7d+sw_partners_nonperm_7d,
  sw_partners_nonclients_30d = sw_partners_nonclients_7d*days_in_month,

  sw_partners_total_7d = as.numeric(ifelse(sw_partners_total_7d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_total_7d_raw)),
  sw_partners_total_30d = sw_partners_total_7d*days_in_month,
  )

# variables to rename
rename_map_2011 <- c(
  sw_freq_6m = "А11. How often have your provided sexual services for a fee in THE LAST 6 MONTHS?",
  sw_days_total_7d = "А12. How many days DURING THE LAST WEEK [7 days] have you provided sexual services for a fee?",
  education = "А1. Your education",
  residence = "А3. Where do you live in this city?",
  marital_status = "А8. Choose from the suggested options one corresponding to your marital status at the moment",
  age = "S2. Your age:",
  age_first_sex = "В1. At what age did you have sexual relations for the first time?",
  age_first_sw = "В2. How old were you when you provided sexual services for a fee (money or other) for the first time?",
  city = "City",
  city_travel_12m = "А5. Have you ever left this city [CITY OF SURVEY] for more than 1 month [30 days] in THE LAST 12 MONTHS to provide sexual services?",
  sw_partners_clients_7d_raw = "sw_partners_clients_7d_raw",
  sw_partners_perm_7d_raw = "sw_partners_perm_7d_raw",
  sw_partners_nonperm_7d_raw = "sw_partners_nonperm_7d_raw",
  sw_partners_total_7d_raw = "sw_partners_total_7d_raw",  
  sw_partners_clients_7d = "sw_partners_clients_7d",
  sw_partners_clients_30d = "sw_partners_clients_30d",
  sw_partners_perm_7d = "sw_partners_perm_7d",
  sw_partners_perm_30d = "sw_partners_perm_30d",
  sw_partners_nonperm_7d = "sw_partners_nonperm_7d",
  sw_partners_nonperm_30d = "sw_partners_nonperm_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",
  partners_sw_24h = "В5. How many different CLIENTS whom you provided sexual services for a fee did you have FOR THE LAST WORKING DAY (24 HOURS)?",
  partners_age_6m = "В3.Б2. Among the age groups you indicated, representatives of which one have you met most often?",
  client_inject_12m = "В10.2 DID you happen to provide sexual services IN THE LAST 12 MONTHS to: Injecting Drugs Users",
  client_condom_lastsex = "В6.1 Remember your sexual contact with your MOST RECENT CLIENT. Did you use a condom?",
  perm_partner_condom_lastsex = "В13. Remember your last sexual contact with a PERMANENT partner from whom you RECEIVED NO FEE. Did you use a condom?",
  cas_partner_condom_lastsex = "В17. Remember your last sexual contact with CASUAL partner from whom you RECEIVED NO FEE. Did you use a condom?",
  condom_access_12m = "D2. Did you receive condoms free of charge in the LAST 12 MONTHS (e.g. via educational and awareness-raising programs or projects, syringe exchange sites, counseling centers, centers of social services for family, children and youth, during actions, etc.)",
  ngo_client_lifetime = "D3.1 Are you a client of any non-governmental organization (have a card or an individual code) that works with female sex workers or injecting drug users?",
  ngo_syringe_12m = "D5. What help or services did you receive from non-governmental organizations in the LAST 12 MONTHS? Syringe exchange",
  ngo_condom_12m = "D5. What help or services did you receive from non-governmental organizations in the LAST 12 MONTHS? Obtaining condoms",
  typology_primary_6m = "А14.2 Please, tell me, which of the ways to find clients you indicated is the primary one for you?",
  aids_center_bin = "F14. Please tell if you are registered with an AIDS center?",
  alcohol_30d_num = "С1. How often did you use alcohol in the LAST MONTH [30 days]?",
  idu_12m_bin = "C3.2.2 Have you used drugs by injection in the last 12 months?",
  drugs_30d_bin = "С2. Some people try to use various drugs. Do you use any drugs?",
  used_syringe_last = "С4.1 Did you use common injection equipment (syringe or needle already used by someone) during your MOST RECENT INJECTION?",
  oat_current = "С4.3 Are you participating in substitution therapy program?",
  primary_drug_3m = "С3.4 What drug listed in the previous question do you consider the primary one for you?",
  violence_any_ever = "V1. Have you ever been subjected to violence while providing sexual services? For example, you were verbally or physically humiliated / beaten / forced to provide sexual services for free?",
  hiv_tested_lifetime = "F6. I am not asking you about the result but I want to ask if you underwent HIV testing",
  hiv_tested_12m = "F8. Let’s specify if that was during the RECENT 12 MONTHS",
  hiv_report_result = "F13. Do you want to report your HIV status?",
  hiv_tested_result = "F11. I am not asking you about the result, but did you receive your last test result?",
  hiv_status_selfreport = "F13.1 HIV status",
  art_current = "F15. Are you participating in ART program?",
  blood_screen_bin = "І1. Was blood screening conducted or not?",
  hiv_test_rslt = "І3. HIV testing result",
  syphilis_test_rslt = "S3. Syphilis testing result",
  hcv_test_rslt = "HС3. Hepatitis С testing result"
)

# map to vars
sw_data_2011_clean <- sw_data_2011_raw %>%
  rename(!!!setNames(rename_map_2011, names(rename_map_2011)))

# check variables are all present
renamed_vars <- names(rename_map_2011)
missing_renamed <- setdiff(renamed_vars, names(sw_data_2011_clean))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2011_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

table(sw_data_2011_clean$art_current)
grep("ART|antiretro|F15", names(sw_data_2011_raw), value = TRUE, ignore.case = TRUE)

sw_data_2011_clean$hiv_tested_12m[
  sw_data_2011_clean$hiv_tested_lifetime == "No"
] <- "No"

sw_data_2011_clean$violence_any_ever <- recode(
  sw_data_2011_clean$violence_any_ever,
  "Так" = "Yes",
  "Ні" = "No",
  "ВАЖКО ВІДПОВІСТИ/ВІДМОВА ВІДПОВІДАТИ" = "Missing/Don't know",
  "НЕМАЄ ВІДПОВІДІ" = "Missing/Don't know"
)


table(sw_data_2011_clean$violence_any_ever, useNA = "ifany")
table(sw_data_2011_clean$hiv_tested_lifetime, useNA = "ifany")
table(sw_data_2011_clean$hiv_tested_12m, useNA = "ifany")
table(sw_data_2011_clean$hiv_tested_lifetime, sw_data_2011_clean$hiv_tested_12m, useNA = "ifany")

odesa_2011 <- sw_data_2011_clean %>%
  mutate(
    # 6-month typology
    typology_primary_6m_3cat = factor(
      case_when(
        grepl("On a highway|In the street|At stations|At bus stops",
              typology_primary_6m, ignore.case = TRUE) ~ 0,

        grepl("In a sauna|In a casino|club|bar|discotheque|At a hotel|Provide escort services|Phone calls|Internet|Through friends|acquaintances|pimps|other clients|I have regular clients",
              typology_primary_6m, ignore.case = TRUE) ~ 1,

        grepl("No answer|Difficult to answer",
              typology_primary_6m, ignore.case = TRUE) ~ 2,

        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("Street/Outdoor", "Indoor/Clients", "Missing / Unknown")
    ))

odesa_2011 <- odesa_2011 %>% filter(city == "Odesa")

table(odesa_2011$typology_primary_6m)

table(sw_data_2011_clean$hiv_status_selfreport, useNA = "ifany")
sw_data_2011_clean <- sw_data_2011_clean %>%
  mutate(
    hiv_status_selfreport = case_when(
      hiv_report_result == "No" ~ "Don't know",
      TRUE ~ hiv_status_selfreport
    )
  )
table(sw_data_2011_clean$hiv_status_selfreport, useNA = "ifany")

# load 2013 data
sw_data_2013_raw <- read_excel("2013_IBBS_FSW_TLS AND RDS_Data.xlsx", guess_max = Inf)

# work out idu variables
d <- sw_data_2013_raw

table(d[["С3. Have you injected drugs (withthesyringe) in the last 12 months?"]],
      d[["С4.2. Did you inject a drug with the injecting equipment (syringe, needle) previously used by another person or drugs that were prepared in the common pot or you don’t know how the syringe has been filled?"]],
      useNA = "ifany")


grep("inject|syringe|needle", names(d), value = TRUE, ignore.case = TRUE)

# derive volume variables
sw_data_2013_raw <- sw_data_2013_raw %>%
  mutate(
    sw_partners_clients_30d_raw = `B.4.1_2 Number of sexual partners in the PAST MONTH (30 days) Clients from which you RECEIVED A FEE [money or other] for sexual services`,
    sw_partners_perm_30d_raw = `B.4.2_2 Number of sexual partners in the PAST MONTH (30 days) Permanent from which you RECEIVED NO FEE [money or other]`,
    sw_partners_nonperm_30d_raw = `B.4.3_2 Number of sexual partners in the PAST MONTH (30 days) Casual partners from which you RECEIVED NO FEE [money or other])`,
    sw_partners_total_30d_raw = `В4.4 How MANY DIFFERENT sexual partners in total did you have during the past month  (30 days), including your husband or your permanent sexual partner with whom you live?`
  )

sw_data_2013_raw <- sw_data_2013_raw %>%
  mutate(
    sw_partners_clients_30d = as.numeric(case_when(
      sw_partners_clients_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 998, 999) ~ NA_real_,
      sw_partners_clients_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_clients_30d_raw)
    )),
    sw_partners_clients_7d = sw_partners_clients_30d / days_in_month,

    sw_partners_perm_30d = as.numeric(case_when(
      sw_partners_perm_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 997, 998, 999) ~ NA_real_,
      sw_partners_perm_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_perm_30d_raw)
    )),
    sw_partners_perm_7d = sw_partners_perm_30d / days_in_month,

    sw_partners_nonperm_30d = as.numeric(case_when(
      sw_partners_nonperm_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 997, 998, 999) ~ NA_real_,
      sw_partners_nonperm_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_nonperm_30d_raw)
    )),
    sw_partners_nonperm_7d = sw_partners_nonperm_30d / days_in_month,

    sw_partners_nonclients_30d = sw_partners_perm_30d + sw_partners_nonperm_30d,
    sw_partners_nonclients_7d = sw_partners_nonclients_30d / days_in_month,

    sw_partners_total_30d = as.numeric(case_when(
      sw_partners_total_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 998, 999) ~ NA_real_,
      sw_partners_total_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_total_30d_raw)
    )),
    sw_partners_total_7d = sw_partners_total_30d / days_in_month
  )

# derive date variable
sw_data_2013_raw <- sw_data_2013_raw %>%
  mutate(
    interview_dte = as.Date(
      paste(`Interview Date - Day`,
            `Interview Date - Month`,
            2013,
            sep = "/"),
      format = "%d/%m/%Y"
    )
  )

# variables to rename
rename_map_2013 <- c(
  id = "ID",
  interview_dte = "interview_dte",
  sw_days_total_7d = "А19. How many days in the LAST WEEK [7 days] did you provide sexual services?",
  education = "А6. What is your educational level?",
  residence_30d = "А8. What has been your permanent place of residence in the last month (30 days)?",
  marital_status = "А12. Choose from the suggested alternatives the one corresponding to your marital status at the moment",
  income_30d_cat = "А17. Tell me please, what has been your PERSONAL income in the last 30 days?",
  age = "I2. Your age",
  age_first_sex = "В1.At what age did you start sexual relations for the first time?",
  age_first_sw = "В2. How old were you when you provided sexual services for a fee (money or other) for the first time?",
  city = "City",
  city_travel_12m = "А11. Have you ever left this city for more than 1 month [30 days] during THE LAST 12 MONTHS to provide sexual services?",
  sw_partners_clients_30d_raw = "sw_partners_clients_30d_raw",
  sw_partners_perm_30d_raw = "sw_partners_perm_30d_raw",
  sw_partners_nonperm_30d_raw = "sw_partners_nonperm_30d_raw",
  sw_partners_total_30d_raw = "sw_partners_total_30d_raw",
  sw_partners_clients_7d = "sw_partners_clients_7d",
  sw_partners_clients_30d = "sw_partners_clients_30d",
  sw_partners_perm_7d = "sw_partners_perm_7d",
  sw_partners_perm_30d = "sw_partners_perm_30d",
  sw_partners_nonperm_7d = "sw_partners_nonperm_7d",
  sw_partners_nonperm_30d = "sw_partners_nonperm_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",
  partners_sw_24h = "В5. How many different CLIENTS whom you provided sexual services for a fee you had FOR THE LAST WORKING DAY (24 HOURS)?",
  partners_age_30d = "В3.4. Among the age groups you indicated, representatives of which one have you met most often in the LAST month (30 days)?",
  client_condom_lastsex = "В6.1 Remember your sexual contact with your LAST CLIENT. Did you use a condom?",
  client_condom_bin_30d = "В8.1.Please think of the last 30 DAYS once again. Was there a case when you DID NOT use a condom with your client during oral sex?",
  client_condom_freq_30d = "B8. Remember all your sexual contacts with CLIENTS from whom you have RECEIVED REMUNERATION for the LAST [30 days]. How often have you used a condom during oral sex?",
  perm_partner_condom_lastsex = "В15. Remember your last sexual contact with a PERMANENT partner from whom you received no remuneration. Did you used a condom?",
  perm_client_condom_lastsex = "В12. Remember your last sexual contact with a PERMANENT CLIENT. Did you or your partner use a condom?",
  cas_partner_condom_lastsex = "В21.Remember your last sexual contact with a CASUAL partner from whom you received no remuneration. Did you used a condom?",
  client_inject_30d = "В28_2 Did you happen to provide sexual services during the last month (30 days) to....Injecting Drugs Users",
  group_sex_30d = "В30. Have you practiced GROUP SEX in the last 30 days?",
  condom_access_12m = "D2. Did you receive condoms free of charge in the LAST 12 MONTHS (e.g. in NGOs, counseling centers, centers of social services for family, children and youth, during actions, etc.)?",
  typology_primary_30d = "B3.7 . Please tell me, among the following ways to find your clients what is the PRIMARY for you?",
  aids_center_bin = "G14. Please say if you are registered in the AIDS centre?",
  alcohol_30d_num = "С1. How often did you use alcohol or Alco pops in the LAST MONTH [30 days]?",
  drugs_30d_bin = "С2. Some people try to use various drugs. Do you use / Did you use any drugs?",
  idu_12m_bin = "С3. Have you injected drugs (withthesyringe) in the last 12 months?",
  idu_30d_bin = "С4. Have you injected drugs in the last 30 days (last month)?",
  used_syringe_last = "С4.2. Did you inject a drug with the injecting equipment (syringe, needle) previously used by another person or drugs that were prepared in the common pot or you don’t know how the syringe has been filled?",
  sex_with_drugs_30d = "С6_2 How often did you use the following during the LAST MONTH [30 days] before a sexual contact(s) with your client(s) from whom you received the remuneration Narcotic substances",
  sex_with_alcohol_30d = "С6_1. How often did you use the following during the LAST MONTH [30 days] before a sexual contact(s) with your client(s) from whom you received the remuneration Alcohol, alco pops",
  sex_with_drugs_and_alcohol_30d = "С6_3 How often did you use the following during the LAST MONTH [30 days] before a sexual contact(s) with your client(s) from whom you received the remuneration Alcohol + drugs",
  primary_drug_inj_30d = "С4.1. Which of the injecting drugs do you consider a primary one for you?",
  ngo_client_lifetime = "D3.Are you a client of any non-governmental organization (have a card or an individual code) that works with female sex workers?",
  ngo_condom_12m = "D6_16 What help or services did you receive from NGO in the LAST 12 MONTHS?  Obtaining condoms",
  ngo_syringe_12m = "D6_12 What help or services did you receive from NGO in the LAST 12 MONTHS?  Syringe exchange",
  violence_any_ever = "F1. Did you suffer violence at time of sexual services?",
  violence_rape_ever = "F1_2_1 If “yes”, how? Raped",
  violence_beaten_ever = "F1_2_3 If “yes”, how? Beaten",
  violence_humiliated_ever = "F1_2_2 If “yes”, how? Humiliated morally ( verbally )",
  violence_physical_abuse_ever = "F1_2_4 If “yes”, how? Physically abused",
  violence_forced_free_ever = "F1_2_5 If “yes”, how? Forced to provide sexual services free of charge",
  violence_forced_perv_ever = "F1_2_6 If “yes”, how? Forced to provide sexual services in the form of perversion",
  violence_forced_inject = "F1_2_7 If “yes”, how? Injected drugs against your will",
  violence_client = "F2_1 Who inflicted violence? Clients",
  violence_perm_partner = "F2_2 Who inflicted violence? Permanent sexual partner",
  violence_casual_partner = "F2_3 Who inflicted violence? Casual sexual partner",
  violence_police = "F2_4 Who inflicted violence? Law enforcement officer",
  violence_pimp = "F2_5 Who inflicted violence? Pimp/manager of apartment",
  violence_fsw = "F2_8 Who inflicted violence? Girls from among FSW",
  violence_support_ngo = "F3_1. Have you addressed anywhere or to anyone for help? To NGO/ crisis centre",
  hiv_tested_lifetime = "G5. I am not asking now about the test result, but have you ever had an HIV- test?",
  hiv_tested_12m = "G8. Let's be more precise. Was it within the last 12 months?",
  hiv_tested_result = "G11. I am not asking you about the result, but did you get your result of the last test?",
  hiv_status_selfreport = "G13.1.If «yes», it was:",
  art_current = "С5. Are you participating in the antiretroviral therapy program (ART)?",
  hiv_test_rslt = "Т2. Indicate the result of respondent's HIV-test.",
  hcv_test_rslt = "Т3. Indicate the result of respondent's Hepatitis C test."
)

# map to vars
sw_data_2013_clean <- sw_data_2013_raw %>%
  rename(!!!setNames(rename_map_2013, names(rename_map_2013)))

# check variables are all present
renamed_vars <- names(rename_map_2013)
missing_renamed <- setdiff(renamed_vars, names(rename_map_2013))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2013_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

table(sw_data_2013_clean$art_current, sw_data_2013_clean$hiv_test_rslt, useNA = "ifany")

table(sw_data_2013_clean$violence_any_ever)
table(sw_data_2013_clean$used_syringe_last)
table(sw_data_2013_clean$ngo_syringe_12m)
table(sw_data_2013_clean$idu_12m_bin)

# load 2015 data
sw_data_2015_raw <- read_excel("2015_IBBS_SW_TLS AND RDS_Data.xlsx")

# work out idu variables
d <- sw_data_2015_raw

table(d[["С3. Have you injected drugs (with the syringe) in the last 12 months?"]],
      d[["С4.2. Did you used sterile syringe and needle when you last injected drug?"]],
      useNA = "ifany")

grep("inject|syringe|needle", names(d), value = TRUE, ignore.case = TRUE)

grep("^.2", names(d), value = TRUE)

# derive volume variables
sw_data_2015_raw <- sw_data_2015_raw %>%
  mutate(
    sw_partners_reg_clients_30d_raw = `Number of regular clients from whom you RECEIVED COMPENSATION [money or other] for providing sexual services in the LAST 30 DAYS.`,
    sw_partners_irreg_clients_30d_raw = `Number of irregular clients from whom you RECEIVED COMPENSATION [money or other] for providing sexual services in the LAST 30 DAYS.`,    
    sw_partners_perm_30d_raw = `Number of regular sexual partners from whom you did NOT RECEIVE COMPENSATION [money or other] in the LAST 30 DAYS.`,
    sw_partners_nonperm_30d_raw = `Number of casual sexual partners from whom you did NOT RECEIVE COMPENSATION [money or other] in the LAST 30 DAYS.`,
    sw_partners_total_30d_raw = `Total number of different sexual partners in the LAST 30 DAYS.`
  )

sw_data_2015_raw <- sw_data_2015_raw %>%
  mutate(
    sw_partners_reg_clients_30d = as.numeric(case_when(
      sw_partners_reg_clients_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 998, 999) ~ NA_real_,
      sw_partners_reg_clients_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_reg_clients_30d_raw)
    )),
    sw_partners_reg_clients_7d = sw_partners_reg_clients_30d / days_in_month,

    sw_partners_irreg_clients_30d = as.numeric(case_when(
      sw_partners_irreg_clients_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 998, 999) ~ NA_real_,
      sw_partners_irreg_clients_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_irreg_clients_30d_raw)
    )),
    sw_partners_irreg_clients_7d = sw_partners_irreg_clients_30d / days_in_month,

    sw_partners_clients_30d = sw_partners_irreg_clients_30d + sw_partners_reg_clients_30d,
    sw_partners_clients_7d = sw_partners_clients_30d / days_in_month,

    sw_partners_perm_30d = as.numeric(case_when(
      sw_partners_perm_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 997, 998, 999) ~ NA_real_,
      sw_partners_perm_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_perm_30d_raw)
    )),
    sw_partners_perm_7d = sw_partners_perm_30d / days_in_month,

    sw_partners_nonperm_30d = as.numeric(case_when(
      sw_partners_nonperm_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 997, 998, 999) ~ NA_real_,
      sw_partners_nonperm_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_nonperm_30d_raw)
    )),
    sw_partners_nonperm_7d = sw_partners_nonperm_30d / days_in_month,

    sw_partners_nonclients_30d = sw_partners_perm_30d + sw_partners_nonperm_30d,
    sw_partners_nonclients_7d = sw_partners_nonclients_30d / days_in_month,

    sw_partners_total_30d = as.numeric(case_when(
      sw_partners_total_30d_raw %in% c("No answer", "Do not remember", "Refusal to answer", 998, 999) ~ NA_real_,
      sw_partners_total_30d_raw == "No question asked" ~ 0,
      TRUE ~ as.numeric(sw_partners_total_30d_raw)
    )),
    sw_partners_total_7d = sw_partners_total_30d / days_in_month
  )

sw_data_2015_raw <- sw_data_2015_raw %>%
  mutate(
    interview_dte = as.Date(`Date of interview`, format = "%d.%m.%Y")
  )

# variables to rename
rename_map_2015 <- c(
  id = "Respondent’s ID",
  interview_dte = "interview_dte",
  gender = "Gender",
  education = "А7. What is your educational level?",
  marital_status = "А13. Choose from the suggested alternatives the one corresponding to your marital status at the moment:",
  income_30d_cat = "А18. Tell me please, what has been your PERSONAL income in the last 30 days?",
  age = "F5.1. Specify your age",
  age_first_sex = "В1.At what age did you start sexual relations for the first time?",
  age_first_sw = "В2. How old were you when you provided sexual services for a fee (money or other) for the first time?",
  city = "City",
  city_travel_12m = "А12. Have you ever left this city for more than 1 month [30 days] during THE LAST 12 MONTHS to provide sexual services?",
  country_travel_12m = "A12_2 Where have you been? In another country",
  sw_days_total_7d = "А20. How many days in the LAST WEEK [7 days] did you provide sexual services?",
  sw_num_30d = "Please remember sexual intercourses with all clients during last month (30 days)/ How many sexual intercourses did you have during last month (including vaginal, anal and oral intercourses)?",
  sw_partners_reg_clients_30d_raw = "sw_partners_reg_clients_30d_raw",
  sw_partners_irreg_clients_30d_raw = "sw_partners_irreg_clients_30d_raw",
  sw_partners_perm_30d_raw = "sw_partners_perm_30d_raw",
  sw_partners_nonperm_30d_raw = "sw_partners_nonperm_30d_raw",
  sw_partners_total_30d_raw = "sw_partners_total_30d_raw",
  sw_partners_reg_clients_7d = "sw_partners_reg_clients_7d",
  sw_partners_reg_clients_30d = "sw_partners_reg_clients_30d",
  sw_partners_irreg_clients_7d = "sw_partners_irreg_clients_7d",
  sw_partners_irreg_clients_30d = "sw_partners_irreg_clients_30d",
  sw_partners_perm_7d = "sw_partners_perm_7d",
  sw_partners_perm_30d = "sw_partners_perm_30d",
  sw_partners_nonperm_7d = "sw_partners_nonperm_7d",
  sw_partners_nonperm_30d = "sw_partners_nonperm_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",
  partners_sw_24h = "В5. How many different CLIENTS whom you provided sexual services for a fee you had FOR THE LAST WORKING DAY (24 HOURS)?",
  partners_age_30d = "В3.4. Among the age groups you indicated, representatives of which one have you met most often in the LAST month (30 days)",
  client_condom_lastsex = "В6.1. Remember your sexual contact with your LAST CLIENT. Did you use a condom?",
  perm_partner_condom_lastsex = "В15. Remember your last sexual contact with a PERMANENT partner from whom you received no remuneration. Did you used a condom?",
  cas_partner_condom_lastsex = "В21. Remember your last sexual contact with a CASUAL partner from whom you received no remuneration. Did you used a condom?",
  client_inject_30d = "В28_2 Did you happen to provide sexual services during the last month (30 days) to...Injection drug users",
  group_sex_30d = "В30.Have you practiced GROUP SEX in the last 30 days?",
  condom_access_12m = "D2. Did you receive condoms free of charge in the LAST 12 MONTHS (e.g. in NGOs, counseling centers, centers of social services for family, children and youth, during actions, etc.)?",
  typology_primary_30d = "B3.7 . Please tell me , among the following ways to find your clients what is the PRIMARY for you?",
  aids_center_bin = "G14. Please say if you are registered in the AIDS center?",
  alcohol_30d_num = "С1. How often did you use alcohol or Alco pops in the LAST MONTH [30 days]?",
  sex_with_drugs_30d = "С5_2 How often did you use the following during the LAST MONTH [30 days] before a sexual contact(s) with your client(s) from whom you received the remuneration? Narcotic substances",
  idu_12m_bin = "С3. Have you injected drugs (with the syringe) in the last 12 months?",
  idu_30d_bin = "С4. Have you injected drugs in the last 30 days (last month)?",
  idu_30d_num = "С4_1. Have you injected drugs in the last 30 days (last month)? - If “yes”, how often?",
  used_syringe_last = "С4.2. Did you used sterile syringe and needle when you last injected drug?",
  ngo_client_lifetime = "D3. Are you a client of any non-governmental organization (have a card or an individual code) that works with sex workers",
  ngo_access_6m = "D4_2 Have you received female condoms from a representative of this NGO in the past 6 months?",
  harm_reduction_12m = "F7. Your access to prevention materials (e.g. syringes, condoms) and counseling in the past 12 months:",
  ngo_condom_6m = "D4_1 Have you received male condoms from a representative of this NGO in the past 6 months?",
  ngo_condom_female_6m = "D4_2 Have you received female condoms from a representative of this NGO in the past 6 months?",
  violence_any_ever = "F1. Did you suffer violence at time of sexual services?",
  violence_beaten_ever = "F2.1_4 If “yes”, how? - Beaten",
  violence_rape_ever = "F2.1_7 If “yes”, how? - Raped",
  violence_humiliated_ever = "F2.1_1 If “yes”, how? - Humiliated morally (verbally)",
  violence_physical_abuse_ever = "F2.1_5 If “yes”, how? - Physically abused",
  violence_forced_free_ever = "F2.1_6 If “yes”, how? - Forced to provide sexual services free of charge",
  violence_forced_perv_ever = "F2.1_8 If “yes”, how? - Forced to provide sexual services in the form of perversion",
  violence_forced_inject_ever ="F2.1_9 If “yes”, how? - Injected drugs against your will",
  violence_client = "F2_1 Who inflicted violence? - Clients",
  violence_perm_partner = "F2_2 Who inflicted violence? - Permanent sexual partner",
  violence_casual_partner = "F2_3 Who inflicted violence? - Casual sexual partner",
  violence_police = "F2_4 Who inflicted violence? - Law enforcement officer",
  violence_pimp = "F2_5 Who inflicted violence? - Pimp/manager of apartment",
  violence_fsw = "F2_8 Who inflicted violence? - Girls from among FSW",
  violence_forced_any_12m = "F4. In the last 12 months have you ever been forced to provide sexual services for clients without any remuneration?",
  violence_support_ngo = "F3_1 Have you addressed any where or to anyone for help? - To NGO/ crisis center",
  hiv_tested_lifetime = "G5. I am not asking now about the test result, but have you ever had an HIV- test?",
  hiv_tested_12m = "G8. Let's be more precise. Was it within the last 12 months?",
  hiv_tested_result = "G11. I am not asking you about the result, but did you get your result of the last test?",
  hiv_status_selfreport = "G13.1.If «yes», it was",
  art_current = "G15. Are you participating in the antiretroviral therapy program (ART)?",
  blood_screen_bin = "Т1. Did a respondent have pre-test counseling?",
  hiv_test_rslt = "Т2_1. Indicate the results of respondent's tests: HIV",
  hiv_vl = "VL_result",
  syphilis_test_rslt = "Т2_4. Indicate the results of respondent's tests: yphilis",
  hcv_test_rslt = "Т2_3. Indicate the results of respondent's tests: Hepatitis C"
)

# map to vars
sw_data_2015_clean <- sw_data_2015_raw %>%
  rename(!!!setNames(rename_map_2015, names(rename_map_2015)))

# check variables are all present
renamed_vars <- names(rename_map_2015)
missing_renamed <- setdiff(renamed_vars, names(rename_map_2015))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2015_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

table(sw_data_2015_clean$violence_any_ever, useNA = "ifany")
table(sw_data_2015_clean$used_syringe_last)
table(sw_data_2015_clean$ngo_condom_6m)
table(sw_data_2015_clean$idu_12m_bin)
table(sw_data_2015_clean$violence_any_ever)

sw_data_2015_clean %>%
  summarise(median_acts = median(sw_num_30d, na.rm = TRUE),
            median_clients = median(sw_partners_clients_30d, na.rm = TRUE),
            median_total_partners = median(sw_partners_total_30d, na.rm = TRUE))
summary(as.numeric(sw_data_2015_clean$sw_num_30d))

# load 2017 data
sw_data_2017_raw <- read_excel("2017-2018_IBBS_SW_TLS AND RDS_Data.xlsx")

# derive volume variables
sw_data_2017_raw <- sw_data_2017_raw %>%
  mutate(
    sw_partners_reg_clients_30d_raw = `B4_1_1 Number in the PAST MONTH (30 days) Permanent clients from which you RECEIVED A FEE [money or other] for sexual services`,
    sw_partners_irreg_clients_30d_raw = `B4_2_1 Number in the PAST MONTH (30 days) Casual clients from which you RECEIVED FEE [money or other]`,    
    sw_partners_perm_30d_raw = `B4_3_1 Number in the PAST MONTH (30 days) Permanent partners from which you RECEIVED NO FEE [money or other])`,
    sw_partners_nonperm_30d_raw = `B4_4_1 Number in the PAST MONTH (30 days) Casual partners from which you RECEIVED NO FEE [money or other]`,
    sw_partners_total_30d_raw = `В4.6 How MANY DIFFERENT sexual partners in total did you have during the past 30 days, including your permanent sexual partner with whom you live?`
  )

sw_data_2017_raw <- sw_data_2017_raw %>%
  mutate(
  sw_partners_reg_clients_30d = as.numeric(ifelse(sw_partners_reg_clients_30d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_reg_clients_30d_raw)),
  sw_partners_reg_clients_7d = sw_partners_reg_clients_30d/days_in_month,

  sw_partners_irreg_clients_30d = as.numeric(ifelse(sw_partners_irreg_clients_30d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_irreg_clients_30d_raw)),
  sw_partners_irreg_clients_7d = sw_partners_irreg_clients_30d/days_in_month,

  sw_partners_clients_30d = sw_partners_irreg_clients_30d+sw_partners_reg_clients_30d,
  sw_partners_clients_7d = sw_partners_irreg_clients_7d+sw_partners_reg_clients_7d,

  sw_partners_perm_30d = as.numeric(ifelse(sw_partners_perm_30d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_perm_30d_raw)),
  sw_partners_perm_7d = sw_partners_perm_30d/days_in_month,

  sw_partners_nonperm_30d = as.numeric(ifelse(sw_partners_nonperm_30d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_nonperm_30d_raw)),
  sw_partners_nonperm_7d = sw_partners_nonperm_30d/days_in_month,

  sw_partners_nonclients_30d = sw_partners_perm_30d+sw_partners_nonperm_30d,
  sw_partners_nonclients_7d = sw_partners_nonclients_30d/days_in_month,

  sw_partners_total_30d = as.numeric(ifelse(sw_partners_total_30d_raw %in% c("No answer","Do not remember","Refusal to answer",998,999), NA, sw_partners_total_30d_raw)),
  sw_partners_total_7d = sw_partners_total_30d/days_in_month,
  )

# derive age variable
sw_data_2017_raw <- sw_data_2017_raw %>%
  mutate(
    age = year(`Interview date`) - as.numeric(`А6. Specify your year of birth`)
  )

# interview date
sw_data_2017_raw <- sw_data_2017_raw %>%
  mutate(
    interview_dte = as.Date(`Interview date`, format = "%d.%m.%Y")
  )

# variables to rename
rename_map_2017 <- c(
  id = "Respondent’s ID",
  interview_dte = "interview_dte",
  gender = "A1. Respondent’ gender",
  sw_days_total_7d = "А17. How many days in the LAST WEEK [7 days] did you provide sexual services?",
  sw_num_30d = "B6. Please remember sexual intercourses with all clients during last month (30 days)/ How many sexual intercourses did you have during last month (including vaginal, anal and oral intercourses)?",
  education = "А9. What is your educational level?",
  marital_status = "А13. Choose from the suggested alternatives the one corresponding to your marital status at the moment:",
  income_30d = "А15. Tell me please, what has been your PERSONAL income in the last 30 days? UAN",
  age = "age",
  age_first_sex = "В1.At what age did you start sexual relations for the first time?",
  age_first_sw = "В2. How old were you when you provided sexual services for a fee (money or other) for the first time?",
  city = "City",
  city_travel_12m = "А12. Have you ever left this city for more than 1 month [30 days] during THE LAST 12 MONTHS to provide sexual services?",
  partners_sw_24h = "В5. How many different CLIENTS whom you provided sexual services for a fee you had FOR THE LAST WORKING DAY (24 HOURS)?",
  sw_partners_reg_clients_7d = "sw_partners_reg_clients_7d",
  sw_partners_reg_clients_30d_raw = "sw_partners_reg_clients_30d_raw",
  sw_partners_irreg_clients_30d_raw = "sw_partners_irreg_clients_30d_raw",
  sw_partners_perm_30d_raw = "sw_partners_perm_30d_raw",
  sw_partners_nonperm_30d_raw = "sw_partners_nonperm_30d_raw",
  sw_partners_total_30d_raw = "sw_partners_total_30d_raw",
  sw_partners_reg_clients_30d = "sw_partners_reg_clients_30d",
  sw_partners_irreg_clients_7d = "sw_partners_irreg_clients_7d",
  sw_partners_irreg_clients_30d = "sw_partners_irreg_clients_30d",
  sw_partners_perm_7d = "sw_partners_perm_7d",
  sw_partners_perm_30d = "sw_partners_perm_30d",
  sw_partners_nonperm_7d = "sw_partners_nonperm_7d",
  sw_partners_nonperm_30d = "sw_partners_nonperm_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",
  partners_age_30d = "В3.4. Among the age groups you indicated, representatives of which one have you met most often in the LAST month (30 days)?",
  client_inject_30d = "В3.5_2 Have your clients during the LAST month (30 month) were… Injection drug users",
  client_condom_lastsex = "В8. Remember your sexual contact with your LAST CLIENT. Did you use a condom?",
  client_condom_bin_7d = "B14. Think about your LAST WORKING WEEK (7 days), when you provided sexual services for remuneration. Were there cases of not using a condom?",
  perm_partner_condom_lastsex = "В19. Remember your last sexual contact with a PERMANENT partner from whom you received no remuneration. Did you used a condom?",
  cas_partner_condom_lastsex = "B22 Remember your last sexual contact with a CASUAL partner from whom you received no remuneration. Did you used a condom?",
  group_sex_30d = "В25. Have you practiced GROUP SEX in the last 30 days?",
  condom_access_12m = "F1. Did you receive condoms for free during last 12 months? (from NGO, medical staff, at the parties etc.)",
  typology_primary_30d = "B3.7 . Please tell me, among the following ways to find your clients what is the PRIMARY for you?",
  aids_center_bin = "G12. Please say if you are registered in the AIDS center?",
  alcohol_30d_num = "С1. How many times in the last 30 days have you used alcohol drinks?",
  sex_with_drugs_30d = "С7_2 How often did you use the Narcotic substances during the LAST MONTH [30 days] before a sexual contact(s) with your client(s) from whom you received the remuneration?",
  drugs_12m_bin = "С2. Some people try to use various drugs. Do you use / Did you use any non-injection drugs?",
  idu_12m_bin = "C4. Have you injected drugs (with the syringe)?",
  used_syringe_last = "С6. Did you used sterile syringe and needle when you last injected drug?",
  ngo_client_lifetime = "F2. Are you a client of any non-governmental organization (have a card or individual code), that provides prevention services for SW",
  prep_12m = "F10. Have you used PrEP in the last 12 months?",
  harm_reduction_12m = "F6. Your access to prevention materials (e.g. syringes, condoms) and counseling in the past 12 months:",
  ngo_condom_6m = "F5_1 Have you received condoms from representatives of this NGO during the last 6 months? - Male condoms",
  ngo_condom_female_6m = "F5_2 Have you received condoms from representatives of this NGO during the last 6 months? - Female condoms",
  violence_any_ever = "H1. Did you suffer violence at time of sexual services?",
  violence_beaten_ever = "H1_3 If “yes”, how?  - Beaten",
  violence_humiliated_ever = "H1_1 If “yes”, how? - Humiliated morally (verbally)",
  violence_physical_abuse_ever = "H1_4 If “yes”, how?  - Physically abused",
  violence_rape_ever = "H1_6 If “yes”, how?  - Raped",
  violence_forced_free_ever = "H1_5 If “yes”, how?  - Forced to provide sexual services free of charge",
  violence_forced_perv_ever = "H1_7 If “yes”, how?  - Forced to provide sexual services in the form of perversion",
  violence_forced_inject_ever = "H1_8 If “yes”, how?  - Injected drugs against your will",
  violence_client = "H2_1 Who inflicted violence? - Clients",
  violence_perm_partner = "H2_2 Who inflicted violence? - Permanent sexual partner",
  violence_casual_partner = "H2_3 Who inflicted violence? - Casual sexual partner",
  violence_police = "H2_4 Who inflicted violence? - Law enforcement officer",
  violence_pimp = "H2_5 Who inflicted violence? - Pimp/manager of apartment",
  violence_fsw = "H2_8 Who inflicted violence? - Girls from among FSW",
  violence_support_ngo = "H3_1 Have you addressed anywhere or to anyone for help?  - To NGO/ crisis center",
  violence_forced_any_12m = "H4.Were any situations when you was forced to provide sexual services without remuneration during the last 12 months?",
  hiv_tested_lifetime = "G3.  I don’t ask about the result, but have ever been tested for HIV?",
  hiv_tested_12m = "G7. Let's be more precise. Was it within the last 12 months?",
  hiv_tested_result = "G9. Did you get your result of the last test?",
  hiv_status_selfreport = "G11.1. If «yes», it was",
  art_current = "G14. Are you using the antiretroviral therapy (ART)?",
  blood_screen_bin = "Т1. Did a respondent have pre-test counselling?",
  hiv_test_rslt = "T5_1 Yes, the result was",
  hiv_vl = "VL result",
  hiv_recent_infection = "Recent infection test in lab",
  hcv_test_rslt = "Т2_2 Hepatitis C"
)

# map to vars
sw_data_2017_clean <- sw_data_2017_raw %>%
  rename(!!!setNames(rename_map_2017, names(rename_map_2017)))

# check variables are all present
renamed_vars <- names(rename_map_2017)
missing_renamed <- setdiff(renamed_vars, names(rename_map_2017))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2017_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

table(sw_data_2017_clean$violence_any_ever, useNA = "ifany")
table(sw_data_2017_clean$violence_forced_free_ever, useNA = "ifany")
table(sw_data_2017_clean$violence_forced_perv_ever, useNA = "ifany")

table(sw_data_2017_clean$used_syringe_last)
table(sw_data_2017_clean$idu_12m_bin)

prop.table(table(sw_data_2017_clean$idu_12m_bin, sw_data_2017_clean$city), margin = 2)

sw_data_2017_clean %>%
  summarise(median_acts = median(sw_num_30d, na.rm = TRUE),
            median_clients = median(sw_partners_clients_30d, na.rm = TRUE),
            median_total_partners = median(sw_partners_total_30d, na.rm = TRUE))

# load 2021 data
sw_data_2021_raw <- read_excel("2021_IBBS_SW_TLS_Data.xlsx")

sw_data_2021_raw <- sw_data_2021_raw %>%
  mutate(
    sw_partners_reg_clients_30d_bin = `b2_1 Having sexual partners within the last 30 day Regular client`,
    sw_partners_reg_clients_30d_raw = `b2_1_1 How many partners with whom you had sexual contact within the last 30 days belonged to Regular client`,
    sw_partners_irreg_clients_30d_bin = `b2_2 Having sexual partners within the last 30 day Non-regular client`,
    sw_partners_irreg_clients_30d_raw = `b2_2_1 How many partners with whom you had sexual contact within the last 30 days belonged to Non-regular client`,
    sw_partners_perm_30d_bin = `b2_3 Having sexual partners within the last 30 day Permanent sexual partner`,
    sw_partners_perm_30d_raw = `b2_3_1 How many partners with whom you had sexual contact within the last 30 days belonged to Permanent sexual partner`,
    sw_partners_nonperm_30d_bin = `b2_4 Having sexual partners within the last 30 day Casual sexual partner`,
    sw_partners_nonperm_30d_raw = `b2_4_1 How many partners with whom you had sexual contact within the last 30 days belonged to Casual sexual partner`,
    sw_partners_total_30d_raw = `b2_5 Total number of partners within the last month (30 days)`
  )

sw_data_2021_raw <- sw_data_2021_raw %>%
  mutate(
  sw_partners_reg_clients_30d = as.numeric(ifelse(sw_partners_reg_clients_30d_raw %in% c("No question asked",998,999), NA, sw_partners_reg_clients_30d_raw)),
  sw_partners_reg_clients_30d = ifelse(sw_partners_reg_clients_30d_bin == "No", 0, sw_partners_reg_clients_30d),
  sw_partners_reg_clients_7d = sw_partners_reg_clients_30d/days_in_month,

  sw_partners_irreg_clients_30d = as.numeric(ifelse(sw_partners_irreg_clients_30d_raw %in% c("No question asked",998,999), NA, sw_partners_irreg_clients_30d_raw)),
  sw_partners_irreg_clients_30d = ifelse(sw_partners_irreg_clients_30d_bin == "No", 0, sw_partners_irreg_clients_30d),
  sw_partners_irreg_clients_7d = sw_partners_irreg_clients_30d/days_in_month,

  sw_partners_clients_30d =
    ifelse(
      is.na(sw_partners_irreg_clients_30d) &
      is.na(sw_partners_reg_clients_30d),
      NA,
      rowSums(
        cbind(sw_partners_irreg_clients_30d,
              sw_partners_reg_clients_30d),
        na.rm = TRUE)),

  sw_partners_clients_7d = sw_partners_clients_30d / days_in_month,

  sw_partners_perm_30d = as.numeric(ifelse(sw_partners_perm_30d_raw %in% c("No question asked",998,999), NA, sw_partners_perm_30d_raw)),
  sw_partners_perm_30d = ifelse(sw_partners_perm_30d_bin == "No", 0, sw_partners_perm_30d),
  sw_partners_perm_7d = sw_partners_perm_30d/days_in_month,

  sw_partners_nonperm_30d = as.numeric(ifelse(sw_partners_nonperm_30d_raw %in% c("No question asked",998,999), NA, sw_partners_nonperm_30d_raw)),
  sw_partners_nonperm_30d = ifelse(sw_partners_nonperm_30d_bin == "No", 0, sw_partners_nonperm_30d),
  sw_partners_nonperm_7d = sw_partners_nonperm_30d/days_in_month,

  sw_partners_nonclients_30d =
    ifelse(
      is.na(sw_partners_perm_30d) &
      is.na(sw_partners_nonperm_30d),
      NA,
      rowSums(
        cbind(sw_partners_perm_30d,
              sw_partners_nonperm_30d),
        na.rm = TRUE
      )
    ),
  sw_partners_nonclients_7d = sw_partners_nonclients_30d / days_in_month,

  sw_partners_total_30d = as.numeric(ifelse(sw_partners_total_30d_raw %in% c("No question asked",998,999), NA, sw_partners_total_30d_raw)),
  sw_partners_total_30d = ifelse(sw_partners_total_30d_raw == "No question asked", 0, sw_partners_total_30d),
  sw_partners_total_7d = sw_partners_total_30d/days_in_month
  )

# interview date
sw_data_2021_raw <- sw_data_2021_raw %>%
  mutate(
    interview_dte = as.Date(`Interview date`, format = "%d.%m.%Y")
  )

# variables to rename
rename_map_2021 <- c(
  id = "Respondent’s ID",
  interview_dte = "interview_dte",
  gender = "a7 Respondent’s gender",
  sw_days_total_7d = "b18_1 How many days during the last week (days) you Provided commercial sex services",
  sw_clients_7d_b19 = "b19 To how many different clients you provided commercial sex services in the last 7 days?",
  sw_num_7d = "b20 How many sexual contacts with clients you had during these days?",
  education = "a9 What is your education level",
  residence_12m = "a11 What place of residence have you had for the last 12 months",
  marital_status = "a12 From the proposed options, choose the one that reflects your marital status at the moment",
  income_30d = "a14 What was your personal income within the last 30 days UAN",
  age = "a6 Specify your age (full years)",
  age_first_sex = "b1_1 How old were you, when you for the first time Had sexual relations",
  age_first_sw = "b1_2 How old were you, when you for the first time Provided commercial sex services",
  city = "City",
  city_travel_12m = "a16 Have you left this city for more than one month (30 days) in the last 12 months to provide commercial sex services or not",
  travel_soldiers_2014 = "b45 Have you traveled since 2014 to the territory of hostilities in eastern Ukraine (to checkpoints, uncontrolled cities) to provide commercial sex services for Ukrainian soldiers?",
  sw_partners_reg_clients_30d_raw = "sw_partners_reg_clients_30d_raw",
  sw_partners_irreg_clients_30d_raw = "sw_partners_irreg_clients_30d_raw",
  sw_partners_perm_30d_raw = "sw_partners_perm_30d_raw",
  sw_partners_nonperm_30d_raw = "sw_partners_nonperm_30d_raw",
  sw_partners_total_30d_raw = "sw_partners_total_30d_raw",
  sw_partners_reg_clients_7d = "sw_partners_reg_clients_7d",
  sw_partners_reg_clients_30d = "sw_partners_reg_clients_30d",
  sw_partners_irreg_clients_7d = "sw_partners_irreg_clients_7d",
  sw_partners_irreg_clients_30d = "sw_partners_irreg_clients_30d",
  sw_partners_perm_7d = "sw_partners_perm_7d",
  sw_partners_perm_30d = "sw_partners_perm_30d",
  sw_partners_nonperm_7d = "sw_partners_nonperm_7d",
  sw_partners_nonperm_30d = "sw_partners_nonperm_30d",
  sw_partners_nonclients_7d = "sw_partners_nonclients_7d",
  sw_partners_nonclients_30d = "sw_partners_nonclients_30d",
  sw_partners_total_7d = "sw_partners_total_7d",
  sw_partners_total_30d = "sw_partners_total_30d",  
  partners_sw_24h = "b22 How many different clients have you had for the past working day (24 hours)?",
  partners_age_30d = "b7 Among the representatives of age groups indicated by you, whom you come across most often in the last month (30 days)?",
  client_inject_30d = "b8_2 Did you happen to provide services in the last 30 days to - Injecting drug users",
  client_condom_lastsex = "b24 Did you use condom during the last sex or not?",
  group_sex_30d = "b42 Have you had sex with several partners at once (group sex) in the last month (30 days)?",
  condom_access_12m = "f1_1 Have you received condoms for free (from a representative of NGO, a medical worker, in nightclubs, at parties, etc.) In 12 months",
  condom_access_30d = "f1_2 Have you received condoms for free (from a representative of NGO, a medical worker, in nightclubs, at parties, etc.) In 30 days",
  typology_primary_30d = "b10 What method of search do you consider the main one for yourself",
  aids_center_bin = "k2 Were you registered as person living with HIV in a medical facility (e.g.  AIDS Center?)",
  alcohol_30d_num = "c4 How many times during the last month (30 days) did you use alcohol drinks?",
  sex_with_drugs_30d = "c12_2 How often in the last month (30 days) before sexual intercourse with the client, you used DRUGS",
  idu_ever_bin = "c6 Have you used any injectable drugs (with a syringe) or not?",
  used_syringe_last = "c9 Did you use a sterile needle and syringe during your last injecting drug use or not?",
  ngo_condom_12m = "f6_1 Have you received following free items, from NGO or social worker within the last 12 months? - Male condoms",
  ngo_condom_female_12m = "f7_2 Have you received following free items, from NGO or social worker within the last 30 days? - Female condoms",
  ngo_syringe_12m = "f6_10 Have you received following free items, from NGO or social worker within the last 12 months? - Sterile needles/syringes",
  syringe_need_30d ="e2_2 In the past 30 days, did you need  …. Clean syringes/needles",
  age_inject = "c10_2 At what age did you try injectable drugs  for the first time",
  mental_health = "g0 PHQ9 level",
  anxiety = "g1 GAD7 level",
  ngo_client_lifetime = "f2 Are you a client of a non-governmental organization that works on HIV prevention among sex workers, or not?",
  prep_12m = "f15 Have you taken pre-exposure prophylaxis (PrEP) drugs within the last 12 months?",
  violence_any_ever = "h1 Have you ever experienced violence (for example, beatings, rapes, verbal humiliation, extortion, etc.) during your involvement in commercial sexual services?",
  violence_rape_ever = "h2_6 If yes, in what way? Raped",
  violence_beaten_ever = "h2_2 If yes, in what way? Beaten",
  violence_humiliated_ever = "h2_1 If yes, in what way? Verbally humiliated",
  violence_physical_abuse_ever = "h2_4 If yes, in what way? Harassed physically",
  violence_forced_free_ever = "h2_5 If yes, in what way? Forced to provide free sexual services",
  violence_forced_perv_ever = "h2_7 If yes, in what way? Forced to have sex in a form unacceptable to you",
  violence_forced_inject_ever = "h2_8 If yes, in what way? Injected drugs against your will",
  violence_perm_partner = "h3_3 Who was the perpetrator? Permanent sexual partner",
  violence_casual_partner = "h3_4 Who was the perpetrator? Casual sexual partner",
  violence_police = "h3_5 Who was the perpetrator? Law enforcement officer",
  violence_pimp = "h3_6 Who was the perpetrator? Pimp/apartment administrator",
  violence_fsw = "h3_9 Who was the perpetrator? Other sex workers",
  violence_support_ngo = "h4_1 Have you contacted any person or facility after the violence incident? - To NGO/crisis center",
  avoided_healthcare_12m_stigma = "i11_1 Have you ever avoided seeking HEALTH-CARE in the last 12 months due to - Fear of or concern about stigma (insult, rejection, gossip, and condemnation of behavior)",
  avoided_healthcare_12m_disclosure = "i11_2 Have you ever avoided seeking HEALTH-CARE in the last 12 months due to - Fear or concern someone may learn you provide sexual services for a fee",
  avoided_healthcare_12m_violence = "i11_3 Have you ever avoided seeking HEALTH-CARE in the last 12 months due to - Fear of or concern about or experienced violence?",
  avoided_healthcare_12m_police = "i11_4 Have you ever avoided seeking HEALTH-CARE in the last 12 months due to - Fear of or concern about or experienced police harassment or arrest",
  avoided_hiv_test_12m_stigma = "i12_1 Have you ever avoided seeking HIV TESTING in the last 12 months due to - Fear of or concern about stigma (insult, rejection, gossip, and condemnation of behavior)",
  avoided_hiv_test_12m_disclosure = "i12_2 Have you ever avoided seeking HIV TESTING in the last 12 months due to - Fear or concern someone may learn you provide sexual services for a fee",
  avoided_hiv_test_12m_violence = "i12_3 Have you ever avoided seeking HIV TESTING in the last 12 months due to - Fear of or concern about or experienced violence",
  avoided_hiv_test_12m_police = "i12_4 Have you ever avoided seeking HIV TESTING in the last 12 months due to - Fear of or concern about or experienced police harassment or arrest",
  avoided_hiv_care_12m_stigma = "k10_1 Have you ever avoided seeking HIV MEDICAL CARE in the last 12 months due to Fear of or concern about stigma (insult, rejection, gossip, and condemnation of behavior)",
  avoided_hiv_care_12m_disclosure = "k10_2 Have you ever avoided seeking HIV MEDICAL CARE in the last 12 months due to Fear or concern someone may learn you provide sexual services for a fee",
  avoided_hiv_care_12_violence = "k10_3 Have you ever avoided seeking HIV MEDICAL CARE in the last 12 months due to Fear of or concern about or experienced violence",
  avoided_hiv_care_12m_police = "k10_4 Have you ever avoided seeking HIV MEDICAL CARE in the last 12 months due to Fear of or concern about or experienced police harassment or arrest",
  avoided_hiv_treat_12m_stigma = "k11_1 Have you ever avoided seeking HIV TREATMENT  in the last 12 months due to Fear of or concern about stigma (insult, rejection, gossip, and condemnation of behavior)",
  avoided_hiv_treat_12m_disclosure = "k11_2 Have you ever avoided seeking HIV TREATMENT  in the last 12 months due to Fear or concern someone may learn you provide sexual services for a fee",
  avoided_hiv_treat_12m_violence = "k11_3 Have you ever avoided seeking HIV TREATMENT  in the last 12 months due to Fear of or concern about or experienced violence",
  avoided_hiv_treat_12m_police = "k11_4 Have you ever avoided seeking HIV TREATMENT  in the last 12 months due to Fear of or concern about or experienced police harassment or arrest",
  hiv_tested_lifetime = "i3 I am not asking you about the test result, but have you ever been tested for HIV?",
  hiv_tested_12m = "i8 Please, try to recall when was the last time you were tested?",
  hiv_tested_result = "i9 I am not asking you about the test result, but did you receive it or not?",
  hiv_status_selfreport = "k1 Could you tell me your HIV status?",
  art_current = "k4 Are you receiving antiretroviral therapy (ART)?",
  hiv_test_rslt = "Rapid test: HIV test result",
  hiv_vl = "FINAL LAB Viral Load Result (copies/ml)",
  hiv_recent_infection = "LAB: RECENTLY INFECTION TEST",
  syphilis_test_rslt = "Rapid test: SYPHILIS test result",
  prep_start = "PREP Start of PREP",
  hcv_test_rslt = "Rapid test: HEPATITIS C test result"
)

# map to vars
sw_data_2021_clean <- sw_data_2021_raw %>%
  rename(!!!setNames(rename_map_2021, names(rename_map_2021)))

# check variables are all present
renamed_vars <- names(rename_map_2021)
missing_renamed <- setdiff(renamed_vars, names(rename_map_2021))
if (length(missing_renamed) == 0) {
  cat("All renamed variables are present in sw_data_2021_clean.\n")
} else {
  cat("Missing renamed variables:\n")
  print(missing_renamed)
}

table(sw_data_2021_clean$art_current, sw_data_2021_clean$hiv_test_rslt, useNA = "ifany")

table(sw_data_2021_clean$violence_any_ever)
table(sw_data_2021_clean$violence_rape_ever)
table(sw_data_2021_clean$hiv_tested_12m)
table(sw_data_2021_clean$violence_forced_free_ever)
table(sw_data_2021_clean$violence_forced_perv_ever)

sw_data_2021_clean %>%
  summarise(median_acts_7d = median(as.numeric(sw_num_7d), na.rm = TRUE),
            median_clients_7d = median(as.numeric(sw_clients_7d_b19), na.rm = TRUE))

sw_data_2021_clean <- sw_data_2021_clean %>%
  mutate(idu_12m_bin = idu_ever_bin)

## append data

# list of all datasets
datasets <- list(
  sw_data_2008_clean,
  sw_data_2009_clean,
  sw_data_2011_clean,
  sw_data_2013_clean,
  sw_data_2015_clean,
  sw_data_2017_clean,
  sw_data_2021_clean
)

# keep columns from rename maps
all_vars <- unique(c(
  names(rename_map_2008), names(rename_map_2009), names(rename_map_2011),
  names(rename_map_2013), names(rename_map_2015), names(rename_map_2017),
  names(rename_map_2021)
))

# add missing columns and reorder
datasets_aligned <- lapply(datasets, function(df) {
  missing_cols <- setdiff(all_vars, names(df))
  if(length(missing_cols) > 0) df[missing_cols] <- NA
  df <- df[, all_vars, drop = FALSE]
  # Convert all columns to character to avoid type conflicts
  df[] <- lapply(df, as.character)
  df
})

# combine datasets
sw_combined_raw <- bind_rows(datasets_aligned, .id = "source_year")

# check and save
dim(sw_combined_raw)
names(sw_combined_raw)
saveRDS(sw_combined_raw, "sw_combined_raw.rds")
write_xlsx(sw_combined_raw, "sw_combined_raw.xlsx")

## relevel variables to be consistent

# load appended raw data
sw_combined_raw <- readRDS("sw_combined_raw.rds")

# year variable
year_map <- c("1"=2008,"2"=2009,"3"=2011,"4"=2013,"5"=2015,"6"=2017,"7"=2021)
sw_combined_raw$year <- year_map[sw_combined_raw$source_year]

# overall levels
levels_list <- lapply(sw_combined_raw, unique)
max_length <- max(sapply(levels_list, length))
levels_df <- as.data.frame(
  lapply(levels_list, function(x) {
    length(x) <- max_length
    x
  }),
  stringsAsFactors = FALSE
)

# levels by year
levels_by_year <- lapply(split(sw_combined_raw, sw_combined_raw$year), function(df) {
  lapply(df, unique)
})

levels_by_year_df <- lapply(levels_by_year, function(levels_list) {
  max_length <- max(sapply(levels_list, length))
  as.data.frame(
    lapply(levels_list, function(x) {
      length(x) <- max_length
      x
    }),
    stringsAsFactors = FALSE
  )
})

# save
write_xlsx(
  c(list(Overall = levels_df), levels_by_year_df),
  "sw_combined_raw_levels_by_year.xlsx"
)

# load raw data 
sw_combined_raw <- readRDS("sw_combined_raw.rds")

# year variable
year_map <- c("1"=2008,"2"=2009,"3"=2011,"4"=2013,"5"=2015,"6"=2017,"7"=2021)
sw_combined_raw$year <- year_map[sw_combined_raw$source_year]

# FSW services to clients who inject, levels by year
table(sw_combined_raw$year, sw_combined_raw$client_inject_12m, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$client_inject_30d, useNA = "ifany")

## injecting drug use

# idu
if (!"idu_12m_raw" %in% names(sw_combined_raw)) {
  sw_combined_raw <- sw_combined_raw %>%
    mutate(idu_12m_raw  = idu_12m_bin, # make raw var
           idu_ever_raw = idu_ever_bin) # make raw var
}

# answers to injecting question (idu_12m_raw)
table(sw_combined_raw$idu_12m_raw, sw_combined_raw$year, useNA = "ifany")

idu_current <- c(
  "Yes",
  "Yes, I have used during last 12 months (not last 30 days)",
  "Yes, I have used during last 30 days",
  "Yes, I have been using them for the last 30 days",
  "Так, я вживав/ла протягом останніх 12 місяців (але не протягом 30 днів)"
)

idu_past <- c(
  "Used in the past, but not in the last 12 months",
  "Yes, I have used more than 12 months ago",
  "Yes, I used it, but more than 12 months ago"
)

idu_never   <- c("Never used", "Never used or never even tried")

idu_not_12m <- "No"   # 2008, 2011-2015: not in past 12 months, assumed never injected

idu_missing <- c(
  "Difficult to answer", "Difficult to answer/don’t remember", "Difficult to say",
  "Don't know/don't remember", "No answer", "Refusal to answer", "Refuse to answer"
)

# answers to drug use question (drugs_30d_bin)
drugs_no      <- c("No", "Never used", "I used before, now I don’t")
drugs_missing <- c("No answer", "Difficult to answer")

# answers to last injection question (used_syringe_last) that mean the respondent has injected
syringe_injector <- c("Yes", "Yes, I did", "No", "No, I did not",
                      "I don't know how the syringe was filled", "Don’t remember")

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    # current use of any drugs
    drugs_30d_bin_3cat = factor(case_when(
      drugs_30d_bin == "Yes"           ~ 1,
      drugs_30d_bin %in% drugs_no      ~ 0,
      drugs_30d_bin %in% drugs_missing ~ 2,
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("No", "Yes", "Missing / Unknown")),

    # injected in past 12 months
    idu_12m_3cat = factor(case_when(
      idu_12m_raw %in% idu_current                         ~ 1,
      ngo_syringe_12m == "Yes"                             ~ 1,   # received syringes from NGO in past 12 months
      idu_12m_raw %in% c(idu_past, idu_never, idu_not_12m) ~ 0,
      idu_12m_raw %in% idu_missing                         ~ 2,
      drugs_30d_bin == "Difficult to answer"               ~ 2,
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("No", "Yes", "Missing / Unknown")),

    # ever injected
    idu_ever_3cat = factor(case_when(
      idu_12m_3cat == "Yes"                    ~ 1,
      idu_12m_raw %in% idu_past                ~ 1,
      used_syringe_last %in% syringe_injector  ~ 1,   # answered question about last injection
      idu_12m_raw %in% c(idu_never, idu_not_12m) ~ 0,
      drugs_30d_bin %in% c("No", "Never used", "No question asked") ~ 0,
      used_syringe_last == "No question asked" ~ 0,
      idu_12m_raw %in% idu_missing             ~ 2,
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("No", "Yes", "Missing / Unknown"))
  )

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    idu_ever_bin = factor(case_when(
      idu_ever_3cat == "No"  ~ 0,
      idu_ever_3cat == "Yes" ~ 1,
      TRUE ~ NA_real_
    ), levels = 0:1, labels = c("No", "Yes")),

    idu_12m_bin = factor(case_when(
      idu_12m_3cat == "No"  ~ 0,
      idu_12m_3cat == "Yes" ~ 1,
      idu_ever_bin == "No"  ~ 0,
      TRUE ~ NA_real_
    ), levels = 0:1, labels = c("No", "Yes"))
  )

# idu three levels for modelling
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    idu_status_3cat = factor(case_when(
      year %in% c(2009, 2011, 2013, 2015)                   ~ NA_character_,   # never and former not distinguishable
      idu_12m_bin == "Yes"                                  ~ "Current",
      idu_ever_bin == "Yes" & idu_12m_bin == "No"           ~ "Former",
      idu_ever_bin == "No"                                  ~ "Never",
      TRUE                                                  ~ NA_character_
    ), levels = c("Never", "Current", "Former"))
  )

table(sw_combined_raw$year, sw_combined_raw$idu_status_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$idu_12m_bin, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$idu_ever_bin, useNA = "ifany")

# shared injecting equipment at last injection
syringe_yes     <- c("Yes", "Yes, I did")
syringe_no      <- c("No", "No, I did not", "Never")
syringe_missing <- c("No answer", "I don't know how the syringe was filled", "Don’t remember",
                     "Refusal to answer", "Don't know/don't remember")

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    used_syringe_last_3cat = factor(case_when(
      year %in% c(2015, 2017, 2021)            ~ NA_real_,
      used_syringe_last == "No question asked" ~ 0,   # not asked (did not inject)
      used_syringe_last %in% syringe_missing   ~ 2,
      used_syringe_last %in% syringe_yes       ~ 1,   # used shared
      used_syringe_last %in% syringe_no        ~ 0,   # did not use shared
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("No", "Yes", "Missing / Unknown")),

    used_syringe_last_bin = factor(case_when(
      used_syringe_last_3cat == "No"  ~ 0,
      used_syringe_last_3cat == "Yes" ~ 1,
      TRUE ~ NA_real_
    ), levels = 0:1, labels = c("No", "Yes"))
  )

## QA checks

# answers not assigned to any group (should all be character(0))
setdiff(unique(na.omit(sw_combined_raw$idu_12m_raw)),
        c(idu_current, idu_past, idu_never, idu_not_12m, idu_missing))
setdiff(unique(na.omit(sw_combined_raw$drugs_30d_bin)),
        c("Yes", drugs_no, drugs_missing, "No question asked"))
setdiff(unique(na.omit(sw_combined_raw$used_syringe_last)),
        c(syringe_injector, "No question asked"))

# cleaned variables by year
table(sw_combined_raw$year, sw_combined_raw$idu_12m_bin, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$idu_ever_bin, useNA = "ifany")

# injected in past 12 months must also have ever injected (should be 0)
sum(sw_combined_raw$idu_12m_bin == "Yes" & sw_combined_raw$idu_ever_bin == "No", na.rm = TRUE)
table(sw_combined_raw$idu_12m_bin, sw_combined_raw$idu_ever_bin, useNA = "ifany")

# past injectors (ever but not past 12 months) by year - only identifiable in some rounds
table(sw_combined_raw$year,
      sw_combined_raw$idu_ever_bin == "Yes" & sw_combined_raw$idu_12m_bin == "No",
      useNA = "ifany")

# past 12 months injecting coded only from NGO syringe receipt, by year
table(sw_combined_raw$year,
      !(sw_combined_raw$idu_12m_raw %in% idu_current) & sw_combined_raw$ngo_syringe_12m %in% "Yes")

# prevalence by year
sw_combined_raw %>%
  group_by(year) %>%
  summarise(
    idu_12m  = mean(idu_12m_bin == "Yes", na.rm = TRUE),
    idu_ever = mean(idu_ever_bin == "Yes", na.rm = TRUE),
    .groups = "drop"
  )

## injecting frequency, past 30 days (2008, 2015)
idu_30d_freq <- c(
  "Never"                     = 0,
  "No question asked"         = 0,
  "Only once a month"         = 1,
  "2-3 times a month"         = 2.5,
  "On average once a week"    = 4,
  "2-3 times a week"          = 10,
  "4-6 times a week"          = 20,
  "On average once a day"     = 30,
  "2-3 times a day"           = 60,
  "At least four times a day" = 120
)

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    idu_30d_num_numeric = case_when(
      idu_30d_num %in% names(idu_30d_freq) ~ unname(idu_30d_freq[idu_30d_num]),
      TRUE ~ suppressWarnings(as.numeric(idu_30d_num))   # numeric answers; "No answer" -> NA
    ),
    idu_30d_use_3cat = factor(case_when(
      idu_30d_num_numeric == 0  ~ 0,
      idu_30d_num_numeric < 5   ~ 1,
      idu_30d_num_numeric < 15  ~ 2,
      idu_30d_num_numeric >= 15 ~ 3,
      is.na(idu_30d_num_numeric) ~ 4
    ), levels = 0:4,
    labels = c("None [0]", "Low use [1–4]", "Moderate use [5–14]", "High use [15+]", "Missing / Unknown [NA]"))
  )

## shared injecting equipment at last injection
syringe_yes     <- c("Yes", "Yes, I did")
syringe_no      <- c("No", "No, I did not", "Never")
syringe_missing <- c("No answer", "I don't know how the syringe was filled", "Don’t remember",
                     "Refusal to answer", "Don't know/don't remember")

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    used_syringe_last_3cat = factor(case_when(
      year %in% c(2015, 2017, 2021)          ~ NA_real_,
      used_syringe_last == "No question asked" ~ 0,   # not asked (did not inject)
      used_syringe_last %in% syringe_missing ~ 2,
      used_syringe_last %in% syringe_yes     ~ 1,   # used shared
      used_syringe_last %in% syringe_no      ~ 0,   # did not use shared
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("No", "Yes", "Missing / Unknown")),

    used_syringe_last_bin = factor(case_when(
      used_syringe_last_3cat == "No"  ~ 0,
      used_syringe_last_3cat == "Yes" ~ 1,
      TRUE ~ NA_real_
    ), levels = 0:1, labels = c("No", "Yes"))
  )

# relevel education
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    education_3cat = factor(case_when(
      grepl("Primary", education, ignore.case = TRUE) ~ 0,
      grepl("Secondary|basic.*secondary|Vocational|complete general secondary", education, ignore.case = TRUE) ~ 1,
      grepl("Higher|Incomplete higher|бакалавр|магістр|technical school", education, ignore.case = TRUE) ~ 2,
      grepl("Other|Refusal|No answer|Difficult to answer|Don't know", education, ignore.case = TRUE) ~ NA_real_,
      TRUE ~ NA_real_
    ), 
    levels = c(0, 1, 2), 
    labels = c("Primary", "Secondary", "Higher"))
  )

table(sw_combined_raw$education_3cat, useNA = "ifany")
table(sw_combined_raw$education, useNA = "ifany")

# relevel marital status
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    marital_status_3cat = factor(case_when(
      grepl("unmarried|single|don't have a sexual partner", marital_status, ignore.case = TRUE) & !grepl("permanent sexual partner", marital_status, ignore.case = TRUE) ~ 0,
      grepl("Officially unmarried|Single but have regular sexual partner", marital_status, ignore.case = TRUE) & grepl("permanent|regular", marital_status, ignore.case = TRUE) ~ 1,
      grepl("married|common-law|living with husband|living with permanent sexual partner|have other sexual partner", marital_status, ignore.case = TRUE) ~ 2,
      grepl("No answer", marital_status, ignore.case = TRUE) ~ NA_real_,
      TRUE ~ NA_real_
    ),
    levels = c(0, 1, 2),
    labels = c("Never married", "Partnered", "Married"))
  )

table(sw_combined_raw$marital_status_3cat, useNA = "ifany")
table(sw_combined_raw$marital_status, useNA = "ifany")

# age variables
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    age_numeric = suppressWarnings(as.numeric(age)),
    age_first_sex_numeric = suppressWarnings(as.numeric(age_first_sex)),
    age_first_sw_numeric = suppressWarnings(as.numeric(age_first_sw)),
    years_in_sw = ifelse(age_first_sw_numeric <= 60, age_numeric - age_first_sw_numeric, NA),
    age_cat = factor(case_when(
      age_numeric < 18 ~ 0,
      age_numeric >= 18 & age_numeric <= 24 ~ 1,
      age_numeric >= 25 & age_numeric <= 34 ~ 2,
      age_numeric >= 35 ~ 3,
      TRUE ~ NA_real_
    ), levels = c(0, 1, 2, 3), labels = c("Underage", "18-24", "25-34", "35+")),
    age_bin = factor(case_when(
      age_numeric < 25 ~ 0,
      age_numeric >= 25 & age_numeric < 96 ~ 1,
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes")),
    years_in_sw_3cat = factor(case_when(
      years_in_sw <= 2 ~ 0,
      years_in_sw > 2 & years_in_sw <= 9 ~ 1,
      years_in_sw >= 10 ~ 2,
      TRUE ~ NA_real_
    ), levels = c(0, 1, 2), labels = c("0-2", "3-9", "10+")),
    age_first_sex_cat = factor(case_when(
      age_first_sex_numeric < 18 ~ 0,
      age_first_sex_numeric >= 18 & age_first_sex_numeric <= 24 ~ 1,
      age_first_sex_numeric >= 25 ~ 2,
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("Underage", "18-24", "25+")),
    age_first_sw_cat = factor(case_when(
      age_first_sw_numeric < 18 ~ 0,
      age_first_sw_numeric >= 18 & age_first_sw_numeric <= 24 ~ 1,
      age_first_sw_numeric >= 25 ~ 2,
      TRUE ~ NA_real_
    ), levels = 0:2, labels = c("Underage", "18-24", "25+")),
    underage_first_sw_bin = factor(case_when(
      age_first_sw_numeric < 18 ~ 1,
      age_first_sw_numeric >= 18 ~ 0,
      TRUE ~ NA_real_
    ), levels = 0:1, labels = c("No", "Yes"))
  )

summary(sw_combined_raw$years_in_sw)
summary(sw_combined_raw$age_numeric)
summary(sw_combined_raw$age_first_sw_numeric)

table(sw_combined_raw$years_in_sw_3cat, useNA = "ifany")
table(sw_combined_raw$age_cat, useNA = "ifany")
table(sw_combined_raw$age_first_sex_cat, useNA = "ifany")
table(sw_combined_raw$age_bin, useNA = "ifany")
table(sw_combined_raw$age_first_sw_cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$underage_first_sw_bin, useNA = "ifany")

# clean city variable
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    city = case_when(
      city %in% c("Kyiv", "Kyiv City") ~ "Kyiv",
      TRUE ~ city
    )
  )
city_year_binary <- sw_combined_raw %>%
  group_by(city, year) %>%
  summarise(present = ifelse(any(!is.na(city)), 1, 0), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = present, values_fill = 0) %>%
  arrange(city)

city_year_binary <- as.data.frame(city_year_binary)
city_year_binary

# travelled for sex work
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    city_travel_12m_cat = factor(case_when(
      city_travel_12m %in% c("No", "No, I haven't") ~ 0,
      grepl("^Yes", city_travel_12m) ~ 1,
      city_travel_12m %in% c(
        "Do not know / Do not remember",
        "Do not remember",
        "Difficult to answer / Don’t remember"
      ) ~ 2,
      city_travel_12m == "Refusal to answer" ~ NA_real_,
      TRUE ~ NA_real_
    ),
    levels = c(0, 1, 2),
    labels = c("No", "Yes", "Don't know / Do not remember"))
  )
table(sw_combined_raw$city_travel_12m_cat, useNA = "ifany")

# volumne of clients variables past 7 days
sw_combined_raw <- sw_combined_raw %>%
  mutate(across(c(
    sw_partners_clients_30d, sw_partners_perm_30d, sw_partners_nonperm_30d, sw_partners_total_30d, partners_sw_24h,
    sw_partners_clients_7d, sw_partners_perm_7d, sw_partners_nonperm_7d, sw_partners_nonclients_7d, sw_partners_total_7d
  ), as.numeric))

# sex acts per client (2015, 2017: past 30 days; 2021: past 7 days)
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    across(c(sw_num_30d, sw_num_7d, sw_clients_7d_b19),
           ~ as.numeric(ifelse(.x %in% c("No answer", "Do not remember", "Refusal to answer", "No question asked", 998, 999), NA, .x))),
    sw_num_30d = ifelse(sw_num_30d < sw_partners_clients_30d, NA, sw_num_30d),
    sw_num_7d = ifelse(sw_num_7d < sw_clients_7d_b19, NA, sw_num_7d),
    sw_acts_per_client = case_when(
      year %in% c(2015, 2017) & sw_partners_clients_30d > 0 ~ sw_num_30d / sw_partners_clients_30d,
      year == 2021 & sw_clients_7d_b19 > 0 ~ sw_num_7d / sw_clients_7d_b19,
      TRUE ~ NA_real_
    )
  )
summary(sw_combined_raw$sw_acts_per_client)

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    sw_partners_clients_7d_5cat = factor(
      case_when(
        sw_partners_clients_7d == 0 ~ 0,
        sw_partners_clients_7d %in% 1:3 ~ 1,
        sw_partners_clients_7d %in% 4:9 ~ 2,
        sw_partners_clients_7d %in% 10:19 ~ 3,
        sw_partners_clients_7d >= 20 ~ 4,
        TRUE ~ NA_real_
      ),
      levels = 0:4,
      labels = c("No client partners", "1-3", "4-9", "10-19", "20+")
    ),
    sw_partners_clients_30d_3cat = factor(
      case_when(
        sw_partners_clients_30d >= 0  & sw_partners_clients_30d <= 19  ~ 0,
        sw_partners_clients_30d >= 20 & sw_partners_clients_30d <= 49  ~ 1,
        sw_partners_clients_30d >= 50 ~ 2,
        TRUE ~ NA_real_
      ),
      levels = 0:2, 
      labels = c("0-19","20-49","50+")
    ),     
    sw_partners_nonclients_7d_5cat = factor(case_when(
      sw_partners_nonclients_7d == 0 ~ 0,
      sw_partners_nonclients_7d %in% 1:3 ~ 1,
      sw_partners_nonclients_7d %in% 4:9 ~ 2,
      sw_partners_nonclients_7d %in% 10:19 ~ 3,
      sw_partners_nonclients_7d >= 20 ~ 4,
      TRUE ~ NA_real_
      ), levels = 0:4, labels = c("No non-client partners","1-3","4-9","10-19","20+")),
    sw_partners_nonclients_30d_5cat = factor(case_when(
        sw_partners_nonclients_30d >= 0 & sw_partners_nonclients_30d < 5 ~ 0,
        sw_partners_nonclients_30d >= 5 & sw_partners_nonclients_30d < 10 ~ 1,
        sw_partners_nonclients_30d >= 10 & sw_partners_nonclients_30d < 20 ~ 2,
        sw_partners_nonclients_30d >= 20 & sw_partners_nonclients_30d < 30 ~ 3,
        sw_partners_nonclients_30d >= 30 ~ 4,
        TRUE ~ NA_real_
      ), levels = 0:4, labels = c("0-4","5-9","10-19","20-29","30+")),
    sw_partners_total_7d_4cat = factor(case_when(
        sw_partners_total_7d %in% 0:3 ~ 1,
        sw_partners_total_7d %in% 4:9 ~ 2,
        sw_partners_total_7d %in% 10:19 ~ 3,
        sw_partners_total_7d >= 20 ~ 4,
        TRUE ~ NA_real_
      ), levels = 1:4, labels = c("0-3","4-9","10-19","20+")),
    sw_partners_total_30d_5cat = factor(case_when(
      sw_partners_total_30d >= 0  & sw_partners_total_30d <= 19  ~ 0,
      sw_partners_total_30d >= 20 & sw_partners_total_30d <= 49  ~ 1,
      sw_partners_total_30d >= 50 & sw_partners_total_30d <= 74  ~ 2,
      sw_partners_total_30d >= 75 & sw_partners_total_30d <= 99  ~ 3,
      sw_partners_total_30d >= 100 ~ 4,
      TRUE ~ NA_real_
      ), levels = 0:4, labels = c("0-19","20-49","50-74","74-99","100+")), 
    sw_partners_total_30d_4cat = factor(case_when(
      sw_partners_total_30d >= 0  & sw_partners_total_30d <= 19  ~ 0,
      sw_partners_total_30d >= 20 & sw_partners_total_30d <= 49  ~ 1,
      sw_partners_total_30d >= 50 & sw_partners_total_30d <= 74  ~ 2,
      sw_partners_total_30d >= 75 ~ 3,
      TRUE ~ NA_real_
      ), levels = 0:3, labels = c("0-19","20-49","50-74","75+")),     
    sw_partners_total_24h_5cat = factor(case_when(
      partners_sw_24h == 0 ~ 0,
      partners_sw_24h >= 1 & partners_sw_24h <3 ~ 1,
      partners_sw_24h >= 3 & partners_sw_24h <6 ~ 2,
      partners_sw_24h >= 6 & partners_sw_24h <11 ~ 3,
      partners_sw_24h >= 11 & partners_sw_24h <98 ~ 4,
      TRUE ~ NA_real_
      ), levels = 0:4, labels = c("0","1-2","3-5","6-10","11+"))
    )

# tab categorical variables
table(sw_combined_raw$year, sw_combined_raw$sw_partners_clients_30d_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$sw_partners_clients_7d_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$sw_partners_nonclients_7d_5cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$sw_partners_total_7d_4cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$partners_sw_24h, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$sw_partners_total_24h_5cat, useNA = "ifany")

# Condom use and access variables
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    # client condom at last sex
    client_condom_lastsex_3cat = factor(
      case_when(
        grepl("^No$", client_condom_lastsex, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", client_condom_lastsex, ignore.case = TRUE) ~ 1,
        grepl("No question asked|Difficult to answer|No answer|Don’t know|Don't know/don't remember|Refusal to answer", client_condom_lastsex, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),

    client_condom_lastsex_bin = factor(
      case_when(
        client_condom_lastsex_3cat == "No" ~ 0,
        client_condom_lastsex_3cat == "Yes" ~ 1,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),    

    # client condom frequency past 30 days
    client_condom_freq_30d_5cat = factor(
      case_when(
        grepl("^Never$", client_condom_freq_30d, ignore.case = TRUE) ~ 0,
        grepl("Less than in a half of cases|Less often than half of the cases|Rarely|Sometimes", client_condom_freq_30d, ignore.case = TRUE) ~ 1,
        grepl("In a half of cases|Half of the cases|In half of cases", client_condom_freq_30d, ignore.case = TRUE) ~ 2,
        grepl("Not always, but more than in a half of cases|More often than half of the cases|In the majority of cases", client_condom_freq_30d, ignore.case = TRUE) ~ 3,
        grepl("Always", client_condom_freq_30d, ignore.case = TRUE) ~ 4,
        grepl("Do not know|No answer|Did not provide|I didn’t have such sex|No question asked", client_condom_freq_30d, ignore.case = TRUE) ~ 5,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2, 3, 4, 5),
      labels = c("Never", "Less than half", "Half", "More than half", "Always", "Missing / Unknown")
    ),

    # condom with permanent partner last sex
    perm_partner_condom_lastsex_3cat = factor(
      case_when(
        grepl("^No$", perm_partner_condom_lastsex, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", perm_partner_condom_lastsex, ignore.case = TRUE) ~ 1,
        grepl("No such partner|No such partners|No permanent partners in the last 30 days|No answer|No question asked|Don’t know|Difficult to answer", perm_partner_condom_lastsex, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / No partner")
    ),

    # condom with casual partner last sex
    cas_partner_condom_lastsex_3cat = factor(
      case_when(
        grepl("^No$", cas_partner_condom_lastsex, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", cas_partner_condom_lastsex, ignore.case = TRUE) ~ 1,
        grepl("No such partner|No such partners|No such partners in the last 30 days|No answer|No question asked|Difficult to answer|Don’t know", cas_partner_condom_lastsex, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / No partner")
    ),

    # condom access past 12 months
    condom_access_12m_3cat = factor(
      case_when(
        grepl("^No$", condom_access_12m, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", condom_access_12m, ignore.case = TRUE) ~ 1,
        grepl("Difficult to answer|Do not remember|No answer|Don't know|Refusal to answer", condom_access_12m, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    
    # condom access past 12 mths binary
    condom_access_12m_bin = factor(
      case_when(
          condom_access_12m_3cat == "No" ~ 0,
          condom_access_12m_3cat == "Yes" ~ 1,
          TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),

    # client condom binary past 30 days
    client_condom_bin_30d_3cat = factor(
      case_when(
        grepl("^I used a condom every time$|^Always used$|^Yes, there was such a case$", client_condom_bin_30d, ignore.case = TRUE) ~ 1,
        grepl("^There was a case of not using$|^No question asked$", client_condom_bin_30d, ignore.case = TRUE) ~ 0,
        grepl("^No answer$|Difficult to answer|Don't know|Refusal to answer", client_condom_bin_30d, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),

    # permanent partner condom binary past 30 days
    perm_partner_condom_30d_3cat = factor(
      case_when(
        grepl("^I used a condom every time$|^Always used$|^Yes, there was such a case$", perm_partner_condom_30d, ignore.case = TRUE) ~ 1,
        grepl("^There was a case of not using$|^No question asked$", perm_partner_condom_30d, ignore.case = TRUE) ~ 0,
        grepl("^No answer$|Difficult to answer|Don't know|Refusal to answer", perm_partner_condom_30d, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),

    # casual partner condom binary past 30 days
    cas_partner_condom_30d_3cat = factor(
      case_when(
        grepl("^I used a condom every time$|^Always used$|^Yes, there was such a case$", cas_partner_condom_30d, ignore.case = TRUE) ~ 1,
        grepl("^There was a case of not using$|^No question asked$", cas_partner_condom_30d, ignore.case = TRUE) ~ 0,
        grepl("^No answer$|Difficult to answer|Don't know|Refusal to answer", cas_partner_condom_30d, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    )
  )

condom_vars <- c(
  "client_condom_lastsex_3cat",
  "client_condom_freq_30d_5cat",
  "client_condom_bin_30d_3cat",
  "perm_partner_condom_lastsex_3cat",
  "perm_partner_condom_30d_3cat",
  "cas_partner_condom_lastsex_3cat",
  "cas_partner_condom_30d_3cat",
  "condom_access_12m_3cat"
)

# tab each variable by year
for (var in condom_vars) {
  cat(var)
  print(table(sw_combined_raw$year, sw_combined_raw[[var]], useNA = "ifany"))
}

# alcohol 30d
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    alcohol_30d_bin = factor(
      case_when(
        grepl("^Never$|^0$|Not used in the last 30 days", alcohol_30d_num, ignore.case = TRUE) ~ 0,  # No use
        grepl("Every day|Almost every day|1-2 times a month|1-2 times a week|Less than once a week|No less than once a week|\\d+", alcohol_30d_num, ignore.case = TRUE) ~ 1,  # Any use
        grepl("No answer|Don’t remember|Used, don't remember the amount|Refusal to answer|Don't know/don't remember", alcohol_30d_num, ignore.case = TRUE) ~ 2, # Missing / Unknown
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$alcohol_30d_bin, useNA = "ifany")

# approximate number of times weekly
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    alcohol_30d_num_numeric = case_when(
      grepl("^0$|Never|Not used in the last 30 days", alcohol_30d_num, ignore.case = TRUE) ~ 0,
      grepl("1-2 times a month", alcohol_30d_num, ignore.case = TRUE) ~ 1,
      grepl("Less than once a week", alcohol_30d_num, ignore.case = TRUE) ~ 1,
      grepl("1-2 times a week", alcohol_30d_num, ignore.case = TRUE) ~ 6,
      grepl("No less than once a week", alcohol_30d_num, ignore.case = TRUE) ~ 6,
      grepl("Every day|Almost every day|Always", alcohol_30d_num, ignore.case = TRUE) ~ 30,
      grepl("\\d+", alcohol_30d_num) ~ as.numeric(alcohol_30d_num),
      TRUE ~ NA_real_
    )
  )

# create alcohol use categorical variable
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    alcohol_30d_use_5cat = factor(
      case_when(
        alcohol_30d_num_numeric == 0 ~ 0,
        alcohol_30d_num_numeric >= 1 & alcohol_30d_num_numeric <= 4 ~ 1,
        alcohol_30d_num_numeric >= 5 & alcohol_30d_num_numeric <= 14 ~ 2,
        alcohol_30d_num_numeric >= 15 ~ 3,
        is.na(alcohol_30d_num_numeric) ~ 4
      ),
      levels = c(0, 1, 2, 3, 4),
      labels = c("None [0]", "Low use [1–4 days]", "Moderate use [5–14 days]", "High use [15+ days]", "Missing / Unknown [NA]")
    )
  )

table(sw_combined_raw$alcohol_30d_bin, useNA = "ifany")
table(sw_combined_raw$alcohol_30d_use_5cat, useNA = "ifany")

# drug use before sex with clients in past 30 days (2013, 2015, 2017, 2021)
# check answer categories first and adjust the patterns below if any are missed
table(sw_combined_raw$year, sw_combined_raw$sex_with_drugs_30d, useNA = "ifany")

# proportion of sex acts with clients preceded by drug use (answer categories are % of cases)
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    sex_with_drugs_30d_numeric = case_when(
      grepl("Never|Did not use|Didn.t use|Has not used", sex_with_drugs_30d, ignore.case = TRUE) ~ 0,
      grepl("Rarely", sex_with_drugs_30d, ignore.case = TRUE) ~ 0.10,
      grepl("Sometimes", sex_with_drugs_30d, ignore.case = TRUE) ~ 0.25,
      grepl("half", sex_with_drugs_30d, ignore.case = TRUE) ~ 0.50,
      grepl("most", sex_with_drugs_30d, ignore.case = TRUE) ~ 0.75,
      grepl("Always", sex_with_drugs_30d, ignore.case = TRUE) ~ 1,
      TRUE ~ NA_real_  # don't know, refusal, not asked
    ),

    # any drug use before sex with clients
    sex_with_drugs_30d_bin = factor(
      case_when(
        sex_with_drugs_30d_numeric == 0 ~ 0,
        sex_with_drugs_30d_numeric > 0 ~ 1,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )

table(sw_combined_raw$sex_with_drugs_30d, sw_combined_raw$sex_with_drugs_30d_numeric, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$sex_with_drugs_30d_bin, useNA = "ifany")

# checks: how the variables are stored
class(sw_combined_raw$sex_with_drugs_30d)
class(sw_combined_raw$sex_with_drugs_30d_numeric)
class(sw_combined_raw$sex_with_drugs_30d_bin)
levels(sw_combined_raw$sex_with_drugs_30d_bin)

# checks: raw answers by year
sw_combined_raw %>%
  count(year, sex_with_drugs_30d) %>%
  print(n = Inf)

# checks: raw answers that were not assigned a score (should only be don't know / refusal / not asked)
sw_combined_raw %>%
  filter(!is.na(sex_with_drugs_30d), is.na(sex_with_drugs_30d_numeric)) %>%
  count(year, sex_with_drugs_30d) %>%
  print(n = Inf)

# checks: raw answer -> score -> binary
sw_combined_raw %>%
  count(sex_with_drugs_30d, sex_with_drugs_30d_numeric, sex_with_drugs_30d_bin) %>%
  print(n = Inf)

# checks: binary is No when proportion is 0 and Yes when proportion is above 0 (both should return 0 rows)
sw_combined_raw %>%
  filter(sex_with_drugs_30d_numeric == 0, sex_with_drugs_30d_bin != "No")

sw_combined_raw %>%
  filter(sex_with_drugs_30d_numeric > 0, sex_with_drugs_30d_bin != "Yes")

# checks: binary is NA only when the score is NA (counts should only be on the diagonal)
table(score_na = is.na(sw_combined_raw$sex_with_drugs_30d_numeric),
      bin_na   = is.na(sw_combined_raw$sex_with_drugs_30d_bin))

unique(sw_combined_raw$used_syringe_last[sw_combined_raw$year == 2009])
table(sw_combined_raw$year, sw_combined_raw$used_syringe_last, useNA = "ifany")

## ngo variables
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    ngo_client_lifetime_3cat = factor(
      case_when(
        grepl("^No$", ngo_client_lifetime, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", ngo_client_lifetime, ignore.case = TRUE) ~ 1,
        grepl("No answer|Don’t remember|Don't know/don't remember|Refusal to answer",
              ngo_client_lifetime, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    ngo_client_lifetime_bin = factor(
      case_when(
        ngo_client_lifetime_3cat == "No" ~ 0,
        ngo_client_lifetime_3cat == "Yes" ~ 1,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),    
    ngo_access_12m_3cat = factor(
      case_when(
        grepl("^No$", ngo_access_12m, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", ngo_access_12m, ignore.case = TRUE) ~ 1,
        grepl("No answer|Don’t remember|Don't know/don't remember|Refusal to answer",
              ngo_access_12m, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    ngo_access_30d_3cat = factor(
      case_when(
        grepl("^No$", ngo_access_30d, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", ngo_access_30d, ignore.case = TRUE) ~ 1,
        grepl("No answer|Don’t remember|Don't know/don't remember|Refusal to answer",
              ngo_access_30d, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    aids_center_bin_3cat = factor(
      case_when(
        grepl("^No$", aids_center_bin, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", aids_center_bin, ignore.case = TRUE) ~ 1,
        grepl("No answer|No question asked|Refusal to answer|Don't know|don't remember",
              aids_center_bin, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$aids_center_bin_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$ngo_client_lifetime_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$ngo_access_12m_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$ngo_access_30d_3cat, useNA = "ifany")

table(sw_combined_raw$year, sw_combined_raw$ngo_condom_12m, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$ngo_syringe_12m, useNA = "ifany")

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    ngo_condom_rec_bin = case_when(
      grepl("^Yes$", ngo_condom_12m, ignore.case = TRUE) ~ "Yes",
      grepl("^Yes$", ngo_condom_female_12m, ignore.case = TRUE) ~ "Yes",
      grepl("^Yes$", ngo_condom_6m, ignore.case = TRUE) ~ "Yes",
      grepl("^Yes$", ngo_condom_female_6m, ignore.case = TRUE) ~ "Yes",
      grepl("^No$", ngo_condom_12m, ignore.case = TRUE) ~ "No",
      grepl("^No$", ngo_condom_female_12m, ignore.case = TRUE) ~ "No",
      grepl("^No$", ngo_condom_6m, ignore.case = TRUE) ~ "No",
      grepl("^No$", ngo_condom_female_6m, ignore.case = TRUE) ~ "No",
      grepl("^No question asked$", ngo_condom_6m, ignore.case = TRUE) ~ "No",
      grepl("^No question asked$", ngo_condom_female_6m, ignore.case = TRUE) ~ "No",
      TRUE ~ NA_character_
    ),

    ngo_syringe_12m_bin = case_when(
      grepl("^Yes$", ngo_syringe_12m, ignore.case = TRUE) ~ "Yes",
      grepl("^No$", ngo_syringe_12m, ignore.case = TRUE) ~ "No",
      TRUE ~ NA_character_
    )
  )
  
table(sw_combined_raw$year, sw_combined_raw$ngo_condom_rec_bin, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$ngo_syringe_12m_bin, useNA = "ifany")

table(sw_combined_raw$ngo_condom_rec_bin, sw_combined_raw$year, useNA = "ifany")
table(sw_combined_raw$ngo_condom_6m, sw_combined_raw$year, useNA = "ifany")
table(sw_combined_raw$ngo_syringe_12m_bin, useNA = "ifany")

# hiv hcv and syphilis test results
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    hcv_test_rslt_bin = case_when(
      year == 2017 & (grepl("No answer|No question asked", hcv_test_rslt, ignore.case = TRUE) | is.na(hcv_test_rslt)) ~ "Negative",
      grepl("^Negative$", hcv_test_rslt, ignore.case = TRUE) ~ "Negative",
      grepl("^Positive$", hcv_test_rslt, ignore.case = TRUE) ~ "Positive",
      grepl("No answer|No question asked", hcv_test_rslt, ignore.case = TRUE) | is.na(hcv_test_rslt) ~ NA_character_,
      TRUE ~ NA_character_
    ),
    hcv_test_rslt_bin = factor(
      hcv_test_rslt_bin,
      levels = c("Negative", "Positive")
    ),
      hiv_test_rslt_bin = case_when(
      year == 2017 & (grepl("No answer|No question asked", hiv_test_rslt, ignore.case = TRUE) | is.na(hiv_test_rslt)) ~ "Negative",
      grepl("^Negative$", hiv_test_rslt, ignore.case = TRUE) ~ "Negative",
      grepl("^Positive$", hiv_test_rslt, ignore.case = TRUE) ~ "Positive",
      grepl("No answer|No question asked", hiv_test_rslt, ignore.case = TRUE) | is.na(hiv_test_rslt) ~ NA_character_,
      TRUE ~ NA_character_
    ),
    hiv_test_rslt_bin = factor(
      hiv_test_rslt_bin,
      levels = c("Negative", "Positive")
    ),
    syphilis_test_rslt_3cat = case_when(
      grepl("^Negative$", syphilis_test_rslt, ignore.case = TRUE) ~ "Negative",
      grepl("^Positive$", syphilis_test_rslt, ignore.case = TRUE) ~ "Positive",
      grepl("No answer|No question asked", syphilis_test_rslt, ignore.case = TRUE) ~ "Missing / Unknown",
      TRUE ~ NA_character_
    ),
    syphilis_test_rslt_3cat = factor(
      syphilis_test_rslt_3cat,
      levels = c("Negative", "Positive", "Missing / Unknown")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$hcv_test_rslt_bin, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$hiv_test_rslt_bin, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$syphilis_test_rslt_3cat, useNA = "ifany")

# HIV variables
table(sw_combined_raw$year, sw_combined_raw$hiv_tested_12m, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$hiv_tested_lifetime, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$hiv_status_selfreport, useNA = "ifany")

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    hiv_tested_lifetime_3cat = factor(
      case_when(
        grepl("^Yes$", hiv_tested_lifetime, ignore.case = TRUE) ~ 1,
        grepl("^No$|I have not been tested for HIV|No, it was more than 12 months ago", hiv_tested_lifetime, ignore.case = TRUE) ~ 0,
        grepl("No answer|Difficult to answer|Don't know/don't remember|Refusal to answer|No question asked", hiv_tested_lifetime, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),

    hiv_tested_lifetime_bin = factor(
      case_when(
      hiv_tested_lifetime_3cat == "Yes" ~ 1,
      hiv_tested_lifetime_3cat == "No" ~ 0,
      TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    
    hiv_tested_12m_3cat = factor(
      case_when(
        grepl("Yes, it was during the recent 12 months|Yes, it was within the last 12 months|Within the last 6-12 months|Within the last 6 months", hiv_tested_12m, ignore.case = TRUE) ~ 1,
        grepl("No, it was earlier than 12 months ago|No|I have not been tested for HIV|More than 12 months ago", hiv_tested_12m, ignore.case = TRUE) ~ 0,
        grepl("No answer|Difficult to answer|Don't know/don't remember|Refusal to answer|No question asked", hiv_tested_12m, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    
      hiv_tested_12m_bin = factor(
      case_when(
      hiv_tested_12m_3cat == "Yes" ~ 1,
      hiv_tested_12m_3cat == "No" ~ 0,
      TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),

    hiv_tested_result_3cat = factor(
      case_when(
        grepl("^Yes$|HIV-negative|Yes, HIV-negative", hiv_tested_result, ignore.case = TRUE) ~ 1,
        grepl("^No$|HIV-positive|Yes, HIV-positive|Ні", hiv_tested_result, ignore.case = TRUE) ~ 0,
        grepl("No answer|Difficult to answer|Don't know/don't remember|Refusal to answer|Waiting for a result|No question asked", hiv_tested_result, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    
    hiv_status_selfreport_3cat = factor(
      case_when(
        grepl("HIV negative|HIV-negative|Yes, HIV-negative", hiv_status_selfreport, ignore.case = TRUE) ~ "HIV-negative",
        grepl("HIV positive|HIV-positive|Yes, HIV-positive", hiv_status_selfreport, ignore.case = TRUE) ~ "HIV-positive",
        grepl("No answer|Difficult to answer|Don't know/don't remember|Don't know|Refusal to answer|No question asked|^No$|^Hi$", 
              hiv_status_selfreport, ignore.case = TRUE) ~ "Don't know",
        TRUE ~ NA_character_
      ),
      levels = c("HIV-negative", "HIV-positive", "Don't know")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$hiv_tested_lifetime_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$hiv_tested_12m_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$hiv_tested_result_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$hiv_status_selfreport_3cat, useNA = "ifany")

sw_combined_raw <- sw_combined_raw %>%
  mutate(hiv_positive_aware = factor(
    case_when(
      hiv_status_selfreport_3cat == "HIV-negative" & hiv_test_rslt_bin == "Positive" ~ 0,
      hiv_status_selfreport_3cat == "HIV-positive" & hiv_test_rslt_bin == "Positive" ~ 1,
      hiv_status_selfreport_3cat == "Don't know" & hiv_test_rslt_bin == "Positive" ~ 0,
      TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("HIV-unaware", "HIV-aware")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$hiv_positive_aware, useNA = "ifany")
prop.table(table(sw_combined_raw$hiv_positive_aware, sw_combined_raw$year), margin = 2)

# sexual activity past week
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    sw_days_total_7d_3cat = factor(
      case_when(
        sw_days_total_7d == 0 ~ 0,
        sw_days_total_7d >= 1 & sw_days_total_7d <= 4 ~ 1,
        sw_days_total_7d >= 5 & sw_days_total_7d <= 7 ~ 2,
        grepl("No answer|Difficult to answer|Refusal to answer|Don't know/don't remember|Don’t remember", sw_days_total_7d, ignore.case = TRUE) ~ 3,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2, 3),
      labels = c("0 days", "1–4 days", "5–7 days", "Missing / Unknown")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$sw_days_total_7d_3cat, useNA = "ifany")

# housing (need to fix because its stored so fucking strangely)
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    residence_3cat = factor(
      case_when(
        grepl("Separate apartment|Shared apartment|Shelter|boarding house|children’s home", residence, ignore.case = TRUE) ~ 0,
        grepl("Hostel|Communal apartment|Basement|attic|Street|nowhere to live|Other", residence, ignore.case = TRUE) ~ 1,
        grepl("No answer|Difficult to answer|Refusal to answer", residence, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("Stable housing", "Unstable housing", "Missing / Unknown")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$residence_3cat, useNA = "ifany")

# sex work typology
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    # 6-month typology
    typology_primary_6m_3cat = factor(
      case_when(
        grepl("On a highway|In the street|At stations|At bus stops",
              typology_primary_6m, ignore.case = TRUE) ~ 0,

        grepl("In a sauna|In a casino|club|bar|discotheque|At a hotel|Provide escort services|Phone calls|Internet|Through friends|acquaintances|pimps|other clients|I have regular clients",
              typology_primary_6m, ignore.case = TRUE) ~ 1,

        grepl("No answer|Difficult to answer",
              typology_primary_6m, ignore.case = TRUE) ~ 2,

        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("Street/Outdoor", "Indoor/Clients", "Missing / Unknown")
    ),

    # 30-day typology
    typology_primary_30d_3cat = factor(
      case_when(
        grepl("highways|roads|street|park|square|stations|bus stops|public transport stops|beach|markets|public events",
              typology_primary_30d, ignore.case = TRUE) ~ 0,
        grepl("disco|nightclub|club|strip|sauna|bath|massage|spa|beauty|bar|restaurant|cafe|hotel|motel|casino|fitness|modeling|educational|school|Internet|Tinder|social media|phone|TV|intermediaries|pimp|madam|clients|FSWs|friends|acquaintances",
              typology_primary_30d, ignore.case = TRUE) ~ 1,
        grepl("No answer|Difficult to answer",
              typology_primary_30d, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("Street/Outdoor", "Indoor/Clients", "Missing / Unknown")
    ),

    # typology across years
    typology_primary_3cat = factor(
      case_when(
        year %in% c(2008, 2009, 2011) ~ as.character(typology_primary_6m_3cat),
        year %in% c(2013, 2015, 2017, 2021) ~ as.character(typology_primary_30d_3cat),
        TRUE ~ NA_character_
      ),
      levels = c("Street/Outdoor", "Indoor/Clients", "Missing / Unknown")
    )
  )

# create street based
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    street_sw_bin = case_when(
      typology_primary_3cat == "Street/Outdoor" ~ "Yes",
      typology_primary_3cat == "Indoor/Clients" ~ "No",
      TRUE ~ NA_character_
    ),
    street_sw_bin = factor(street_sw_bin, levels = c("No", "Yes"))
  )
table(sw_combined_raw$street_sw_bin, useNA = "ifany")
table(sw_combined_raw$typology_primary_6m, sw_combined_raw$street_sw_bin, useNA = "ifany")
table(sw_combined_raw$typology_primary_30d, sw_combined_raw$street_sw_bin, useNA = "ifany")
table(sw_combined_raw$typology_primary_6m, sw_combined_raw$typology_primary_6m_3cat, useNA = "ifany")

table(sw_combined_raw$year, sw_combined_raw$typology_primary_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$typology_primary_30d_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$typology_primary_6m_3cat, useNA = "ifany")

# age of partners
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    partners_age_6m_3cat = case_when(
      grepl("Youth|Young men", partners_age_6m, ignore.case = TRUE) ~ 0,
      grepl("middle age", partners_age_6m, ignore.case = TRUE) ~ 1,
      grepl("above 50", partners_age_6m, ignore.case = TRUE) ~ 2,
      TRUE ~ NA_real_
    ),
    partners_age_30d_3cat = case_when(
      grepl("18-25|19-24|25-34|26-35|Young", partners_age_30d, ignore.case = TRUE) ~ 0,
      grepl("35-49|36-50|middle age|Middle-aged", partners_age_30d, ignore.case = TRUE) ~ 1,
      grepl("above 50|over 50", partners_age_30d, ignore.case = TRUE) ~ 2,
      TRUE ~ NA_real_
    ),
    partners_age_3cat = case_when(
      year %in% c(2008, 2009, 2011) ~ partners_age_6m_3cat,
      year %in% c(2013, 2015, 2017, 2021) ~ partners_age_30d_3cat,
      TRUE ~ NA_real_
    ),

    partners_age_3cat = factor(
      partners_age_3cat,
      levels = c(0, 1, 2),
      labels = c("18-35", "36-59", "50+")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$partners_age_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$partners_age_30d_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$partners_age_6m_3cat, useNA = "ifany")

# art use
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    art_current_3cat = factor(
      case_when(
        grepl("^Yes|Yes, currently|I’m currently participating", art_current, ignore.case = TRUE) ~ 1,  # On ART
        grepl("^No$|Participated, but now don’t receive|I used to earlier|No, but|NO, but|I have used but stopped|Had been on ART, but stopped", art_current, ignore.case = TRUE) ~ 0,  # Not on ART
        art_current == "No question asked" & hiv_test_rslt_bin == "Positive" ~ 0,  # tested HIV-positive but not asked (unaware of status), assumed not on ART
        is.na(art_current) & hiv_test_rslt_bin == "Positive" & year == 2011 ~ 0,  # 2011: blank if not asked, assumed not on ART
        grepl("No question asked|No answer", art_current, ignore.case = TRUE) ~ 2,  # Missing / Unknown
        TRUE ~ 2
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),

    art_current_bin = factor(
      case_when(
        art_current_3cat == "No" ~ 0,
        art_current_3cat == "Yes" ~ 1,
      TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")      
    )
  )

# 2013 ART question is busted
sw_combined_raw <- sw_combined_raw %>%
  mutate(art_current_bin = if_else(year == 2013, factor(NA, levels = c("No", "Yes")), art_current_bin))

table(sw_combined_raw$art_current[sw_combined_raw$year == 2013],
      sw_combined_raw$hiv_test_rslt_bin[sw_combined_raw$year == 2013],
      useNA = "ifany")


table(sw_combined_raw$year, sw_combined_raw$art_current_3cat, useNA = "ifany")

# services to clients who inject
sw_combined_raw <- sw_combined_raw %>%
  mutate(across(
    c(client_inject_12m, client_inject_30d),
    ~ factor(
      case_when(
        grepl("^No$", .x, ignore.case = TRUE) ~ 0,
        grepl("^Yes$", .x, ignore.case = TRUE) ~ 1,
        grepl("know|Difficult|No answer|Refusal", .x, ignore.case = TRUE) ~ 2,  # includes refusals
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Don't know / no answer")
    ),
    .names = "{.col}_3cat"
  ))

table(sw_combined_raw$year, sw_combined_raw$client_inject_12m_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$client_inject_30d_3cat, useNA = "ifany")

# violence variables
table(sw_combined_raw$year, sw_combined_raw$violence_any_ever, useNA = "ifany")

sw_combined_raw <- sw_combined_raw %>%
  mutate(
    violence_any_ever_3cat = factor(
      case_when(
        violence_any_ever == "Yes" ~ 1,
        violence_any_ever == "No" ~ 0,
        violence_any_ever == "Refusal to answer" ~ 2,
        violence_any_ever == "Don't know/don't remember" ~ 2,
        violence_any_ever == "Missing/Don't know" ~ 2,
        TRUE ~ 2 
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    )
  )
table(sw_combined_raw$year, sw_combined_raw$violence_any_ever_3cat, useNA = "ifany")

table(sw_combined_raw$violence_rape_ever, useNA = "ifany")
table(sw_combined_raw$violence_forced_any_12m, useNA = "ifany")

violence_vars <- c(
  "violence_rape_ever",
  "violence_forced_free_ever",
  "violence_forced_perv_ever",
  "violence_forced_inject_ever",
  "violence_beaten_ever",
  "violence_humiliated_ever",
  "violence_physical_abuse_ever",
  "violence_client",
  "violence_perm_partner",
  "violence_casual_partner",
  "violence_police",
  "violence_pimp",
  "violence_fsw",
  "violence_support_ngo"
)

for (i in violence_vars) {
  cat("var:", i)
  print(table(sw_combined_raw[[i]]), useNA = "ifany")
}

# make cleaned _3cat violence vars
for (i in violence_vars) {

  sw_combined_raw <- sw_combined_raw %>%
    mutate(
      !!paste0(i, "_3cat") := factor(
        case_when(
          .data[[i]] == "Yes" ~ 1,
          .data[[i]] == "No" ~ 0,
          violence_any_ever_3cat == "No" ~ 0,
          .data[[i]] == "Refusal to answer" ~ 2,
          .data[[i]] == "Don't know/don't remember" ~ 2,
          .data[[i]] == "Missing/Don't know" ~ 2,
          TRUE ~ 2 
        ),
        levels = c(0, 1, 2),
        labels = c("No", "Yes", "Missing/Unknown")
      )
    )  
}

for (i in violence_vars) {
  cat("var:", i, "_3cat")
  print(table(sw_combined_raw[[paste0(i, "_3cat")]], sw_combined_raw$violence_any_ever_3cat, useNA = "ifany"))
  }

# forced sexual service
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    violence_forced_any_ever_3cat = factor(
      case_when(
        violence_forced_free_ever_3cat == "Yes" ~ 1,
        violence_forced_perv_ever_3cat == "Yes" ~ 1,
        violence_forced_free_ever_3cat == "No" ~ 0,
        violence_forced_perv_ever_3cat == "No" ~ 0,
        violence_forced_free_ever_3cat == "Missing / Unknown" ~ 2,
        violence_forced_perv_ever_3cat == "Missing / Unknown" ~ 2,

        TRUE ~ 2 
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    violence_forced_any_ever_bin = factor(
      case_when(
        violence_forced_any_ever_3cat == "Yes" ~ 1,
        violence_forced_any_ever_3cat == "No" ~ 0,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
)

table(sw_combined_raw$violence_forced_free_ever_3cat, useNA = "ifany")
table(sw_combined_raw$violence_forced_perv_ever_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$violence_forced_any_ever_bin, useNA = "ifany")

# past 12 months forced sexual services
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    violence_forced_any_12m_3cat = factor(
      case_when(
        violence_forced_any_12m == "Yes" ~ 1,
        violence_forced_any_12m == "No" ~ 0,
        violence_forced_any_ever_3cat == "No" & year == 2015 ~ 0,
        violence_forced_any_ever_3cat == "No" & year == 2017 ~ 0,
        violence_forced_any_12m == "Refusal to answer" ~ 2,
        violence_forced_any_12m == "Don't know/don't remember" ~ 2,
        violence_forced_any_12m == "Missing/Don't know" ~ 2,
        TRUE ~ 2 
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    ),
    violence_forced_any_12m_bin = factor(
      case_when(
        violence_forced_any_12m_3cat == "No" ~ 0,
        violence_forced_any_12m_3cat == "Yes" ~ 1,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
     )
  )

# violence variables
violence_vars <- c(
  "violence_any_ever",
  "violence_rape_ever",
  "violence_forced_free_ever",
  "violence_forced_perv_ever",
  "violence_forced_any_ever",
  "violence_forced_any_12m",
  "violence_forced_inject_ever",
  "violence_beaten_ever",
  "violence_humiliated_ever",
  "violence_physical_abuse_ever",
  "violence_client",
  "violence_perm_partner",
  "violence_casual_partner",
  "violence_police",
  "violence_pimp",
  "violence_fsw",
  "violence_support_ngo"
)

# make cleaned _bin violence vars
for (i in violence_vars) {

  sw_combined_raw <- sw_combined_raw %>%
    mutate(
      !!paste0(i, "_bin") := factor(
        case_when(
          .data[[paste0(i, "_3cat")]] == "Yes" ~ 1,
          .data[[paste0(i, "_3cat")]] == "No" ~ 0,
          TRUE ~ NA
        ),
        levels = c(0, 1),
        labels = c("No", "Yes")
      )
    )  
}

for (i in violence_vars) {
  cat("var:", i, "_bin")
  print(table(sw_combined_raw[[paste0(i, "_bin")]], useNA = "ifany"))
  }

for (i in violence_vars) {
  cat("var:", i, "_3cat")
  print(table(sw_combined_raw[[paste0(i, "_3cat")]], useNA = "ifany"))
}

print(violence_vars)
length(violence_vars)

# prep
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    prep_12m_3cat = factor(
      case_when(
        grepl("^Yes$|Yes, I have taken PrEP drugs and take it now|Yes, I have taken PrEP drugs but do not take it now", prep_12m, ignore.case = TRUE) ~ 1,
        grepl("^No$|No, I have not", prep_12m, ignore.case = TRUE) ~ 0,
        grepl("No question asked|Don’t remember|Refusal to answer|Don't know/don't remember", prep_12m, ignore.case = TRUE) ~ 2,
        TRUE ~ 2
      ),
      levels = c(0, 1, 2),
      labels = c("No", "Yes", "Missing / Unknown")
    )
  )

# Check distribution by year
table(sw_combined_raw$year, sw_combined_raw$prep_12m_3cat, useNA = "ifany")

# depression and anxiety
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    anxiety_3cat = factor(
      case_when(
        grepl("Absent|Minimal|Mild", anxiety, ignore.case = TRUE) ~ 0,
        grepl("Moderate|Medium", anxiety, ignore.case = TRUE) ~ 1,
        grepl("Severe|High|Moderately severe", anxiety, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("Low / Absent", "Moderate", "High / Severe")
    ),
    
    depression_3cat = factor(
      case_when(
        grepl("Absent|Minimal|Mild", mental_health, ignore.case = TRUE) ~ 0,
        grepl("Moderate|Medium", mental_health, ignore.case = TRUE) ~ 1,
        grepl("Severe|High|Moderately severe", mental_health, ignore.case = TRUE) ~ 2,
        TRUE ~ NA_real_
      ),
      levels = c(0, 1, 2),
      labels = c("Low / Absent", "Moderate", "High / Severe")
    )
  )

table(sw_combined_raw$year, sw_combined_raw$anxiety_3cat, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$depression_3cat, useNA = "ifany")

# stigma questions
avoided_vars <- c(
  "avoided_healthcare_12m_stigma", "avoided_healthcare_12m_disclosure",
  "avoided_healthcare_12m_violence", "avoided_healthcare_12m_police",
  "avoided_hiv_test_12m_stigma", "avoided_hiv_test_12m_disclosure",
  "avoided_hiv_test_12m_violence", "avoided_hiv_test_12m_police",
  "avoided_hiv_care_12m_stigma", "avoided_hiv_care_12m_disclosure",
  "avoided_hiv_care_12_violence", "avoided_hiv_care_12m_police",
  "avoided_hiv_treat_12m_stigma", "avoided_hiv_treat_12m_disclosure",
  "avoided_hiv_treat_12m_violence", "avoided_hiv_treat_12m_police"
)

sw_combined_raw <- sw_combined_raw %>%
  mutate(across(all_of(avoided_vars),
    ~ factor(case_when(
        grepl("^Yes$", ., ignore.case = TRUE) ~ 1,
        grepl("^No$", ., ignore.case = TRUE) ~ 0,
        TRUE ~ NA_real_
      ),
      levels = c(0,1),
      labels = c("No", "Yes")
    )
  ))

table(sw_combined_raw$avoided_healthcare_12m_stigma)

# create ukraine regions
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    ukraine_region = case_when(
      city %in% c("Chernivtsi", "Ivano-Frankivsk", "Lutsk", "Lviv", "Ternopil", "Uzhhorod") ~ "West",
      city %in% c("Cherkasy", "Khmelnytskyi", "Kropyvnytskyi", "Kyiv", "Poltava", "Vinnytsya", "Zhytomyr") ~ "Central",
      city %in% c("Dnipro", "Donetsk", "Kharkiv", "Mariupol") ~ "East",
      city %in% c("Kherson", "Mykolayiv", "Odesa") ~ "South",
      city %in% c("Zaporizhzhya") ~ "South-East",
      city %in% c("Sumy") ~ "North-East",
      city %in% c("Sevastopol", "Simferopol") ~ "Crimea",
      TRUE ~ "Other"
    ),
    ukraine_region_4cat = case_when(
      city %in% c("Chernivtsi", "Ivano-Frankivsk", "Lutsk", "Lviv", "Ternopil", "Uzhhorod", "Rivne") ~ "West",
      city %in% c("Cherkasy", "Khmelnytskyi", "Kropyvnytskyi", "Kyiv", "Poltava", "Vinnytsya", "Zhytomyr", "Bila Tserkva") ~ "Central",
      city %in% c("Dnipro", "Donetsk", "Kharkiv", "Mariupol", "Zaporizhzhya", "Sumy", "Luhansk", "Chernihiv") ~ "East",
      city %in% c("Kherson", "Mykolayiv", "Odesa", "Sevastopol", "Simferopol") ~ "South"
    ),  
    occupied = ifelse(city %in% c("Sevastopol", "Simferopol", "Donetsk", "Mariupol"), "Yes", "No"),
    occupied_partial = ifelse(city %in% c(
      "Sevastopol", "Simferopol",
      "Donetsk", "Mariupol",
      "Kherson",
      "Zaporizhzhya"
    ), "Yes", "No")
  )

table(sw_combined_raw$year, sw_combined_raw$ukraine_region, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$occupied, useNA = "ifany")
table(sw_combined_raw$year, sw_combined_raw$occupied_partial, useNA = "ifany")

# restrict to FSWs
sw_combined_raw <- sw_combined_raw %>%
  mutate(
    gender = ifelse(year %in% c(2008, 2009, 2011, 2013), "Female", gender)
  )

sw_combined_raw <- sw_combined_raw %>%
  filter(gender == "Female")

table(sw_combined_raw$gender, sw_combined_raw$year)

# check and save appended cleaned datasets
dim(sw_combined_raw)
names(sw_combined_raw)
table(sw_combined_raw$year)
saveRDS(sw_combined_raw, "sw_combined_clean.rds")

## client surveys

clients_2009_raw <- read_excel("2009_FSW clients_Data.xlsx")

# find columns by question number (each must match exactly one column)
find_col <- function(df, pattern) {
  col <- grep(pattern, names(df), value = TRUE)
  if (length(col) != 1) stop(pattern, " matched ", length(col), " columns: ", paste(col, collapse = " | "))
  col
}

# how clients found FSWs: check the column names
grep("^A9", names(clients_2009_raw), value = TRUE)

# idu
table(clients_2009_raw[["C3. Some people try to use drugs that are injected with a syringe. Have you used injectable drugs in the last 12 months?"]], useNA = "ifany")
grep("inject|syringe|needle", names(clients_2009_raw), value = TRUE, ignore.case = TRUE)

# variables to rename
rename_map_clients_2009 <- c(
  age = "A1. Your age: ____ years",
  age_first_paid = "B1 How old were you when you first used commercial sexual services, for which you paid (money or other)?",
  paid_sex_freq_12m = "B2 How often did you use commercial sex services from women in the last 12 months?",
  fsw_partners_12m = "B3.1 How many of your female sexual partners in the last 12 months were: Different female sex workers to whom you paid (money or other)",
  fsw_partner_condom_lastsex = "B4 Recall your last sexual contact with a female sex worker in the last 12 months. Did you use a condom during this encounter?",
  hiv_test_rslt = "I3. HIV test result:",
  aids_center = "E7. Are you registered at an AIDS center?",
  idu_12m = "C3. Some people try to use drugs that are injected with a syringe. Have you used injectable drugs in the last 12 months?",
  drugs_12m = "C2. Some people try to use different drugs. Do you use drugs?",
  find_fsw_primary_12m = find_col(clients_2009_raw, "^A9\\.2")
)

# map to vars
clients_2009_clean <- clients_2009_raw %>%
  rename(!!!setNames(rename_map_clients_2009, names(rename_map_clients_2009))) %>%
  select(all_of(names(rename_map_clients_2009)))

# check raw answers
table(clients_2009_clean$paid_sex_freq_12m, useNA = "ifany")
table(clients_2009_clean$fsw_partner_condom_lastsex, useNA = "ifany")
table(clients_2009_clean$hiv_test_rslt, useNA = "ifany")
table(clients_2009_clean$aids_center, useNA = "ifany")

# paid sex contacts per year
paid_sex_freq_map <- c(
  "Every week or almost every week" = 52,
  "Two to three times a month"      = 30,    # 2.5 x 12
  "Once a month"                    = 12,
  "Once every two to three months"  = 4.8,   # 12 / 2.5
  "Once every six months"           = 2,
  "Less than once every six months" = 1
)

# age, age first paid for sex, years buying sex
clients_2009_clean <- clients_2009_clean %>%
  mutate(
    age_numeric = suppressWarnings(as.numeric(age)),
    age_numeric = ifelse(age_numeric < 14 | age_numeric > 90, NA, age_numeric),
    age_first_paid_numeric = suppressWarnings(as.numeric(age_first_paid)),
    age_first_paid_numeric = ifelse(age_first_paid_numeric < 10 | age_first_paid_numeric > 90, NA, age_first_paid_numeric),
    years_buying = age_numeric - age_first_paid_numeric,
    years_buying = ifelse(years_buying < 0, NA, years_buying),
    years_buying_3cat = factor(case_when(
      years_buying <= 3 ~ 0,
      years_buying > 3 & years_buying <= 9 ~ 1,
      years_buying >= 10 ~ 2,
      TRUE ~ NA_real_
    ), levels = c(0, 1, 2), labels = c("0-3", "4-9", "10+"))
  )

summary(clients_2009_clean$age_numeric)
summary(clients_2009_clean$years_buying)
table(clients_2009_clean$years_buying_3cat, useNA = "ifany")

# paid sex contacts per year and number of different FSWs paid in past 12 months
clients_2009_clean <- clients_2009_clean %>%
  mutate(
    paid_sex_contacts_12m = unname(paid_sex_freq_map[paid_sex_freq_12m]),
    fsw_partners_12m_numeric = suppressWarnings(as.numeric(fsw_partners_12m)),
    fsw_partners_12m_numeric = ifelse(fsw_partners_12m_numeric %in% c(97, 98, 99, 997, 998, 999), NA, fsw_partners_12m_numeric),
    acts_per_partner = paid_sex_contacts_12m / fsw_partners_12m_numeric
  )

table(clients_2009_clean$paid_sex_freq_12m, clients_2009_clean$paid_sex_contacts_12m, useNA = "ifany")
summary(clients_2009_clean$fsw_partners_12m_numeric)
summary(clients_2009_clean$acts_per_partner)

# condom at last sex with FSW
clients_2009_clean <- clients_2009_clean %>%
  mutate(
    fsw_partner_condom_lastsex_bin = factor(case_when(
      grepl("^No$", fsw_partner_condom_lastsex, ignore.case = TRUE) ~ 0,
      grepl("^Yes$", fsw_partner_condom_lastsex, ignore.case = TRUE) ~ 1,
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes"))
  )

table(clients_2009_clean$fsw_partner_condom_lastsex, clients_2009_clean$fsw_partner_condom_lastsex_bin, useNA = "ifany")

# HIV test result
clients_2009_clean <- clients_2009_clean %>%
  mutate(
    hiv_test_rslt_bin = factor(case_when(
      hiv_test_rslt == "Negative" ~ 0,
      hiv_test_rslt == "Positive" ~ 1,
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("Negative", "Positive"))
  )

table(clients_2009_clean$hiv_test_rslt_bin, useNA = "ifany")

# registered at AIDS center
table(clients_2009_clean$aids_center, useNA = "ifany")

clients_2009_clean <- clients_2009_clean %>%
  mutate(
    aids_center_bin = factor(case_when(
      grepl("^No$", aids_center, ignore.case = TRUE) ~ 0,
      grepl("^Yes$", aids_center, ignore.case = TRUE) ~ 1,
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes"))
  )

table(clients_2009_clean$aids_center, clients_2009_clean$aids_center_bin, useNA = "ifany")
table(clients_2009_clean$hiv_test_rslt_bin, clients_2009_clean$aids_center_bin, useNA = "ifany")

# injected drugs in past 12 months (not asked if no drug use, so coded as not injecting)
table(clients_2009_clean$drugs_12m, clients_2009_clean$idu_12m, useNA = "ifany")

clients_2009_clean <- clients_2009_clean %>%
  mutate(
    idu_12m_bin = factor(case_when(
      grepl("^Yes$", idu_12m, ignore.case = TRUE) ~ 1,
      grepl("^No$", idu_12m, ignore.case = TRUE) ~ 0,
      grepl("^No$", drugs_12m, ignore.case = TRUE) ~ 0,   # no drug use, not asked C3
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes"))
  )

table(clients_2009_clean$idu_12m_bin, useNA = "ifany")

# save
saveRDS(clients_2009_clean, "clients_2009_clean.rds")

clients_2014_raw <- read_excel("2014_FSW clients_Data.xlsx")

# idu
table(clients_2014_raw[[rename_map_clients_2014[["idu_12m"]]]], useNA = "ifany")
grep("inject|syringe|needle", names(clients_2014_raw), value = TRUE, ignore.case = TRUE)

# how clients found FSWs: check the column names
grep("^A1[23]", names(clients_2014_raw), value = TRUE)

# variables to rename (find_col is defined in the 2009 section)
rename_map_clients_2014 <- c(
  age                        = find_col(clients_2014_raw, "^A1\\."),
  age_first_paid             = find_col(clients_2014_raw, "^B2\\."),
  paid_sex_freq_12m          = find_col(clients_2014_raw, "^B3\\."),
  fsw_partners_12m           = find_col(clients_2014_raw, "^B4\\."),
  fsw_partner_condom_lastsex = find_col(clients_2014_raw, "^B11\\."),
  hiv_test_rslt              = find_col(clients_2014_raw, "^M4\\."),
  art_current                = find_col(clients_2014_raw, "^E11\\."),
  idu_12m                    = find_col(clients_2014_raw, "^C3\\."),
  drugs_12m                  = find_col(clients_2014_raw, "^C2\\."),
  paid_fsw_inject_12m        = find_col(clients_2014_raw, "^C7\\..*Women for commercial sex.*injectable drugs"),
  find_fsw_primary_12m       = find_col(clients_2014_raw, "^A13\\."),
  weight_city                = find_col(clients_2014_raw, "(?i)weight for cities"),
  weight_total               = find_col(clients_2014_raw, "(?i)weight for total")
)

rename_map_clients_2014   # check the matched column names

# map to vars
clients_2014_clean <- clients_2014_raw %>%
  rename(!!!setNames(rename_map_clients_2014, names(rename_map_clients_2014))) %>%
  select(all_of(names(rename_map_clients_2014)))

# check raw answers
table(clients_2014_clean$fsw_partner_condom_lastsex, useNA = "ifany")
table(clients_2014_clean$hiv_test_rslt, useNA = "ifany")

# age, age first paid for sex, years buying sex
clients_2014_clean <- clients_2014_clean %>%
  mutate(
    age_numeric = suppressWarnings(as.numeric(age)),
    age_numeric = ifelse(age_numeric < 14 | age_numeric > 90, NA, age_numeric),
    age_first_paid_numeric = suppressWarnings(as.numeric(age_first_paid)),
    age_first_paid_numeric = ifelse(age_first_paid_numeric < 10 | age_first_paid_numeric > 90, NA, age_first_paid_numeric),
    years_buying = age_numeric - age_first_paid_numeric,
    years_buying = ifelse(years_buying < 0, NA, years_buying),
    years_buying_3cat = factor(case_when(
      years_buying <= 3 ~ 0,
      years_buying > 3 & years_buying <= 9 ~ 1,
      years_buying >= 10 ~ 2,
      TRUE ~ NA_real_
    ), levels = c(0, 1, 2), labels = c("0-3", "4-9", "10+"))
  )

summary(clients_2014_clean$age_numeric)
summary(clients_2014_clean$years_buying)
table(clients_2014_clean$years_buying_3cat, useNA = "ifany")

# paid sex contacts per year and number of different FSWs paid in past 12 months
table(clients_2014_clean$paid_sex_freq_12m, useNA = "ifany")

paid_sex_freq_map_2014 <- c(
  "Once"               = 1,
  "Two to five times"  = 3.5,   # midpoint
  "Six to ten times"   = 8,     # midpoint
  "More than 10 times" = 15     # open-ended category, assumption
)

clients_2014_clean <- clients_2014_clean %>%
  mutate(
    paid_sex_contacts_12m = unname(paid_sex_freq_map_2014[paid_sex_freq_12m]),
    fsw_partners_12m_numeric = suppressWarnings(as.numeric(fsw_partners_12m)),
    fsw_partners_12m_numeric = ifelse(fsw_partners_12m_numeric %in% c(97, 98, 99, 997, 998, 999), NA, fsw_partners_12m_numeric),
    acts_per_partner = paid_sex_contacts_12m / fsw_partners_12m_numeric
  )

summary(clients_2014_clean$paid_sex_contacts_12m)
summary(clients_2014_clean$fsw_partners_12m_numeric)
summary(clients_2014_clean$acts_per_partner)

# condom at last sex with FSW
clients_2014_clean <- clients_2014_clean %>%
  mutate(
    fsw_partner_condom_lastsex_bin = factor(case_when(
      grepl("^No$", fsw_partner_condom_lastsex, ignore.case = TRUE) ~ 0,
      grepl("^Yes$", fsw_partner_condom_lastsex, ignore.case = TRUE) ~ 1,
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes"))
  )

table(clients_2014_clean$fsw_partner_condom_lastsex, clients_2014_clean$fsw_partner_condom_lastsex_bin, useNA = "ifany")

# HIV test result
clients_2014_clean <- clients_2014_clean %>%
  mutate(
    hiv_test_rslt_bin = factor(case_when(
      grepl("^Negative$", hiv_test_rslt, ignore.case = TRUE) ~ 0,
      grepl("^Positive$", hiv_test_rslt, ignore.case = TRUE) ~ 1,
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("Negative", "Positive"))
  )

table(clients_2014_clean$hiv_test_rslt, clients_2014_clean$hiv_test_rslt_bin, useNA = "ifany")

# currently on ART
table(clients_2014_clean$art_current, useNA = "ifany")

clients_2014_clean <- clients_2014_clean %>%
  mutate(
    art_current_bin = factor(case_when(
      grepl("^No$", art_current, ignore.case = TRUE) ~ 0,
      grepl("^Yes$", art_current, ignore.case = TRUE) ~ 1,
      art_current == "No question asked" & hiv_test_rslt_bin == "Positive" ~ 0,  # tested HIV-positive but not asked (unaware of status), assumed not on ART
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes"))
  )

table(clients_2014_clean$art_current, clients_2014_clean$art_current_bin, useNA = "ifany")
table(clients_2014_clean$hiv_test_rslt_bin, clients_2014_clean$art_current_bin, useNA = "ifany")

# injected drugs in past 12 months (not asked if no drug use, so coded as not injecting)
table(clients_2014_clean$drugs_12m, clients_2014_clean$idu_12m, useNA = "ifany")

clients_2014_clean <- clients_2014_clean %>%
  mutate(
    idu_12m_bin = factor(case_when(
      grepl("^Yes$", idu_12m, ignore.case = TRUE) ~ 1,
      grepl("^No$", idu_12m, ignore.case = TRUE) ~ 0,
      grepl("^No$", drugs_12m, ignore.case = TRUE) ~ 0,   # no drug use, not asked C3
      TRUE ~ NA_real_
    ), levels = c(0, 1), labels = c("No", "Yes"))
  )

table(clients_2014_clean$idu_12m_bin, useNA = "ifany")

# save
saveRDS(clients_2014_clean, "clients_2014_clean.rds")

## combine client surveys
clients_combined_clean <- bind_rows(
  clients_2009_clean %>% mutate(across(c(age, age_first_paid, paid_sex_freq_12m, fsw_partners_12m), as.character)),
  clients_2014_clean %>% mutate(across(c(age, age_first_paid, paid_sex_freq_12m, fsw_partners_12m), as.character)),
  .id = "source"
) %>%
  mutate(year = ifelse(source == "1", 2009, 2014)) %>%
  select(-source) %>%
  relocate(year)

table(clients_combined_clean$year, useNA = "ifany")
table(clients_combined_clean$year, clients_combined_clean$hiv_test_rslt_bin, useNA = "ifany")
table(clients_combined_clean$year, clients_combined_clean$fsw_partner_condom_lastsex_bin, useNA = "ifany")

# proportion of clients injecting, and HIV prevalence by injecting status, by year
table(clients_combined_clean$year, clients_combined_clean$idu_12m_bin, useNA = "ifany")

clients_combined_clean %>%
  filter(!is.na(idu_12m_bin), !is.na(hiv_test_rslt_bin)) %>%
  group_by(year, idu_12m_bin) %>%
  summarise(n = n(), prev = mean(hiv_test_rslt_bin == "Positive"), .groups = "drop")

table(clients_combined_clean$paid_sex_freq_12m)

# primary way of finding FSWs in past 12 months (2009 A9.2, 2014 A13)
# check answer categories first and adjust the patterns below if any are missed
clients_combined_clean %>%
  count(year, find_fsw_primary_12m) %>%
  print(n = Inf)

# street-based clients: found FSWs mainly on the street, highways/roads, stations or the port
# (matches the street/outdoor definition used for FSW typology)
clients_combined_clean <- clients_combined_clean %>%
  mutate(
    street_client_bin = factor(
      case_when(
        grepl("street|highway|road|station|bus stop|port", find_fsw_primary_12m, ignore.case = TRUE) ~ 1,
        grepl("hotel|motel|sauna|bath|phone|internet|casino|club|bar|disco|escort|newspaper|magazine|ads|friend|intermediar|taxi|acquaintance|apartment|brothel|dormitor|other", find_fsw_primary_12m, ignore.case = TRUE) ~ 0,
        TRUE ~ NA_real_  # don't know, refusal, no answer
      ),
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )

# checks: raw answer -> street-based
clients_combined_clean %>%
  count(find_fsw_primary_12m, street_client_bin) %>%
  print(n = Inf)

# checks: raw answers not classified (should only be don't know / refusal / no answer)
clients_combined_clean %>%
  filter(!is.na(find_fsw_primary_12m), is.na(street_client_bin)) %>%
  count(year, find_fsw_primary_12m) %>%
  print(n = Inf)

# proportion of street-based clients by year and injecting status
table(clients_combined_clean$year, clients_combined_clean$street_client_bin, useNA = "ifany")
table(clients_combined_clean$idu_12m_bin, clients_combined_clean$street_client_bin, useNA = "ifany")

# save
saveRDS(clients_combined_clean, "clients_combined_clean.rds")
clients_combined_clean <- readRDS("clients_combined_clean.rds")
