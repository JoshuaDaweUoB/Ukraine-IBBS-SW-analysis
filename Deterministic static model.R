## deterministic static FOI: rough HIV incidence by compartment at one point in time

library(tidyverse)

est <- readRDS("model_parameters.rds")
cal <- readRDS("calibration_targets.rds")

## inputs not estimated in script 7

# population sizes
N_C     <- 600000                                   # clients (placeholder)

# observed proportion of FSWs in each stratum, averaged across survey years
share <- cal$obs_shares %>%
  group_by(stratum) %>%
  summarise(p = mean(observed)) %>%
  deframe()

# split non-IDU into never and former injectors using the entry ratio (phi_F_X / phi_F_N)
x_frac <- mean(est$phi_F_X$phi) / (mean(est$phi_F_X$phi) + mean(est$phi_F_N$phi))

N_F_ip  <- c(N_nonSB = share[["nonIDU_nonSB"]] * (1 - x_frac),
             N_SB    = share[["nonIDU_SB"]]    * (1 - x_frac),
             I_nonSB = share[["IDU_nonSB"]],
             I_SB    = share[["IDU_SB"]],
             X_nonSB = share[["nonIDU_nonSB"]] * x_frac,
             X_SB    = share[["nonIDU_SB"]]    * x_frac) * est$N_F$N
phi_C_I <- est$phi_C_I$phi                          # proportion of clients who inject (script 7)

# HIV prevalence and ART coverage among people living with HIV (placeholder)
prev_F <- c(N = 0.04, I = 0.25, X = 0.12)           # FSWs by injecting status
art_F  <- c(N = 0.50, I = 0.40, X = 0.45)
prev_C <- c(N = 0.035, I = 0.18)                    # clients by injecting status
art_C  <- c(N = 0.40, I = 0.30)

# proportion of FSWs ever raped during sex work, by typology (placeholder)
v_F <- c(nonSB = 0.15, SB = 0.35)

# NSP coverage now (n) and at baseline (n0); equal gives R_NSP = 1
n_F_now <- est$n_F$p
n_C_now <- est$n_C$p

## parameters from script 7 (point estimates; calibrated parameters at prior midpoint)

beta_inj <- est$beta_inj$P
e_inj    <- est$e_ART$e
e_sex    <- est$e_ART_S$e
beta_F   <- est$beta_F_sex$P
beta_C   <- est$beta_C_sex$P
RR_cond  <- est$RR_cond$RR
s        <- est$s$mean
HR_rape  <- est$HR_rape$HR
RR_NSP   <- est$RR_NSP$rr

u_F <- setNames(est$u_F$prop, c("I", "X", "N"))    # condom use by injecting status
a_F <- c(I = est$a_I, X = est$a_N, N = est$a_N)    # proportion of clients who inject, by FSW status

# clients per month by typology, 2017-2021 period
k_coef <- setNames(est$k_F_ip$est, est$k_F_ip$term)
k_F <- c(nonSB = k_coef[[1]] * k_coef[[3]],
         SB    = k_coef[[1]] * k_coef[[2]] * k_coef[[3]] * k_coef[[4]])

g_F <- 12 * est$J_F$median * (1 - mean(c(est$q_F$lower, est$q_F$upper)))
g_C <- 12 * est$J_C$median * (1 - mean(c(est$q_C$lower, est$q_C$upper)))

m_F_C <- mean(c(est$m_F_C$lower, est$m_F_C$upper))

z_PWID <- est$z_PWID$z
w_PWID <- est$w_PWID$w[est$w_PWID$wave == 2020]

## weighted HIV prevalence (stage weighting omitted: all assumed chronic)

Q_C <- prev_C * (1 - art_C * e_sex)                 # clients, for sexual FOI
Q_F <- prev_F * (1 - art_F * e_sex)                 # FSWs, for sexual FOI
Z_C <- prev_C[["I"]] * (1 - art_C[["I"]] * e_inj)   # clients who inject, for injecting FOI
Z_F <- prev_F[["I"]] * (1 - art_F[["I"]] * e_inj)   # FSWs who inject, for injecting FOI

## FSW compartments
fsw <- expand_grid(i = c("N", "I", "X"), p = c("nonSB", "SB")) %>%
  mutate(N     = N_F_ip[paste(i, p, sep = "_")],
         k     = k_F[p],
         u     = u_F[i],
         a     = a_F[i],
         v     = v_F[p],
         c     = 12 * k * s * (1 - u + u * RR_cond),
         Q_mix = a * Q_C[["I"]] + (1 - a) * Q_C[["N"]],
         sex   = c * beta_F * Q_mix * (1 - v + v * HR_rape))

## client compartments

# mixing from FSW side: acts with FSWs in each i, p by client injecting status
fsw <- fsw %>%
  mutate(w_I = N * c / (1 - u + u * RR_cond) * a,          # acts with clients who inject
         w_N = N * c / (1 - u + u * RR_cond) * (1 - a))    # acts with clients who do not

acts_C <- 12 * sum(fsw$N * fsw$k) * s / N_C               # acts per client per year (balanced)

client_sex <- function(w) {
  pi <- w / sum(w)
  sum(pi * (1 - fsw$u + fsw$u * RR_cond) * Q_F[fsw$i])
}

clients <- tibble(i = c("N", "I"),
                  sex = acts_C * beta_C * c(client_sex(fsw$w_N), client_sex(fsw$w_I)))

## injecting FOI
H <- function(n) 1 - n + n * RR_NSP

N_F_I <- sum(fsw$N[fsw$i == "I"])
N_C_I <- N_C * phi_C_I
m_C_F <- N_F_I * g_F * m_F_C / (N_C_I * g_C)             # balanced

inj_F <- g_F * beta_inj * (m_F_C * Z_C + (1 - m_F_C) * z_PWID * (1 - w_PWID * e_inj)) *
  H(n_F_now) / H(est$n_F$p)
inj_C <- g_C * beta_inj * (m_C_F * Z_F + (1 - m_C_F) * z_PWID * (1 - w_PWID * e_inj)) *
  H(n_C_now) / H(est$n_C$p)

## incidence by compartment
foi <- bind_rows(
  fsw %>% transmute(pop = "FSW", i, p, sex,
                    inj = if_else(i == "I", inj_F, 0)),
  clients %>% transmute(pop = "Client", i, p = NA_character_, sex,
                        inj = if_else(i == "I", inj_C, 0))) %>%
  mutate(total      = sex + inj,
         per_100py  = 100 * total,
         risk_1yr   = 1 - exp(-total),
         prop_inj   = inj / total)

print(foi, width = Inf)
m_C_F
k_coef
k_F
s
u_F
N_F_ip
fsw %>% select(i, p, k, c, Q_mix, sex)
