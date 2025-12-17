library(dplyr); library(sandwich); library(AER);
library(lmtest); library(stargazer); library(haven); library(car);  
library(marginaleffects); library(ggplot2); library(rdrobust)

df_poll <- read.csv("C:/Users/ual-laptop/Documents/SGPP PhD/Fall 2025/Second Year Paper/df_poll_final.csv")

df_poll <- df_poll |>
  mutate(
    mudS = mudS/100,
    toilethouseS = toilethouseS/100,
    relativeDep    = mudS-toilethouseS,
    relDep         = relativeDep,
    relDepRG       = RG*relDep,
    mudSc          = mudS-mean(mudS, na.rm = T),
    mineRG         = mine*RG,
    mudScRG        = mudSc*RG,
    toilethouseSc  = toilethouseS-mean(toilethouseS, na.rm=T),
    toiletcRG      = toilethouseS*RG,
    y              = lat-mean(lat, na.rm=T),
    x              = lon-mean(lon, na.rm=T),
    s              = size-mean(size, na.rm=T), 
    h              = height- mean(height, na.rm=T),
    protest_c      = protest-0.5,  # center at -0.5  (i.e. protest + 0.5)
    x2             = x^2,
    y2             = y^2,
    xy             = x*y,
    x3             = x^3,
    y3             = y^3,
    x2y            = x^2*y,
    xy2            = x*y^2,
    h2             = h^2,
    s2             = s^2,
    h3             = h^3,
    s3             = s^3
  )


############################################################
## 0) Libraries
############################################################
library(dplyr)
library(sandwich)   # vcovCL()
library(stargazer)

############################################################
## 1) Binary outcomes from diffvs
############################################################
df_poll2 <- df_poll |>
  mutate(
    KeikoWin    = as.integer(diffvs < 0),
    CastilloWin = as.integer(diffvs > 0)
  )

############################################################
## 2) Probit specs with interaction RG * log HH consumption
############################################################
fml_keiko <- KeikoWin ~ RG * lhhequivMc +
  protest + contestedgov + fullgov + slkill + stkill +
  h + s + quechuaz

fml_cast  <- CastilloWin ~ RG * lhhequivMc +
  protest + contestedgov + fullgov + slkill + stkill +
  h + s + quechuaz

############################################################
## 3) Bandwidth subsets: 55, 40, 35, 20, 15 km
############################################################
d55 <- subset(df_poll2, dist <= 55)
d40 <- subset(df_poll2, dist <= 40)
d35 <- subset(df_poll2, dist <= 35)
d20 <- subset(df_poll2, dist <= 20)
d15 <- subset(df_poll2, dist <= 15)

############################################################
## 4) Probit models
############################################################
## --- Keiko ---
m55_k <- glm(fml_keiko, data = d55, family = binomial(link = "probit"))
m40_k <- glm(fml_keiko, data = d40, family = binomial(link = "probit"))
m35_k <- glm(fml_keiko, data = d35, family = binomial(link = "probit"))
m20_k <- glm(fml_keiko, data = d20, family = binomial(link = "probit"))
m15_k <- glm(fml_keiko, data = d15, family = binomial(link = "probit"))

## --- Castillo ---
m55_c <- glm(fml_cast, data = d55, family = binomial(link = "probit"))
m40_c <- glm(fml_cast, data = d40, family = binomial(link = "probit"))
m35_c <- glm(fml_cast, data = d35, family = binomial(link = "probit"))
m20_c <- glm(fml_cast, data = d20, family = binomial(link = "probit"))
m15_c <- glm(fml_cast, data = d15, family = binomial(link = "probit"))

############################################################
## 5) Clustered SEs at UBIGEO
############################################################
V55_k <- vcovCL(m55_k, cluster = d55$UBIGEO); se55_k <- sqrt(diag(V55_k))
V40_k <- vcovCL(m40_k, cluster = d40$UBIGEO); se40_k <- sqrt(diag(V40_k))
V35_k <- vcovCL(m35_k, cluster = d35$UBIGEO); se35_k <- sqrt(diag(V35_k))
V20_k <- vcovCL(m20_k, cluster = d20$UBIGEO); se20_k <- sqrt(diag(V20_k))
V15_k <- vcovCL(m15_k, cluster = d15$UBIGEO); se15_k <- sqrt(diag(V15_k))

V55_c <- vcovCL(m55_c, cluster = d55$UBIGEO); se55_c <- sqrt(diag(V55_c))
V40_c <- vcovCL(m40_c, cluster = d40$UBIGEO); se40_c <- sqrt(diag(V40_c))
V35_c <- vcovCL(m35_c, cluster = d35$UBIGEO); se35_c <- sqrt(diag(V35_c))
V20_c <- vcovCL(m20_c, cluster = d20$UBIGEO); se20_c <- sqrt(diag(V20_c))
V15_c <- vcovCL(m15_c, cluster = d15$UBIGEO); se15_c <- sqrt(diag(V15_c))

############################################################
## 6) Stargazer tables 
############################################################
keep_terms <- c("RG", "lhhequivMc", "RG:lhhequivMc")

stargazer(
  m55_k, m40_k, m35_k, m20_k, m15_k,
  se             = list(se55_k, se40_k, se35_k, se20_k, se15_k),
  type           = "latex",
  title          = "Binary Probit with Interaction: Pr(Keiko Wins)",
  dep.var.labels = "KeikoWin (diffvs < 0)",
  column.labels  = c("55km","40km","35km","20km","15km"),
  digits         = 3,
  keep           = keep_terms,
  omit.stat      = c("f","ser","adj.rsq")
)

stargazer(
  m55_c, m40_c, m35_c, m20_c, m15_c,
  se             = list(se55_c, se40_c, se35_c, se20_c, se15_c),
  type           = "latex",
  title          = "Binary Probit with Interaction: Pr(Castillo Wins)",
  dep.var.labels = "CastilloWin (diffvs > 0)",
  column.labels  = c("55km","40km","35km","20km","15km"),
  digits         = 3,
  keep           = keep_terms,
  omit.stat      = c("f","ser","adj.rsq")
)


## =========================
## 0) Libraries
## =========================
library(dplyr)
library(MASS)       # polr()
library(sandwich)   # vcovCL()
library(lmtest)     # coeftest()
library(stargazer)  # LaTeX / text tables

## =========================
## 1) Ordered outcome from diffvs
##    diffvs < 0  -> FujimoriWin
##    diffvs = 0  -> Tie
##    diffvs > 0  -> CastilloWin
## =========================
df_poll2 <- df_poll |>
  mutate(
    dp_ord_raw = case_when(
      diffvs < 0  ~ "FujimoriWin",
      diffvs == 0 ~ "Tie",
      diffvs > 0  ~ "CastilloWin",
      TRUE        ~ NA_character_
    ),
    dp_ord = ordered(
      dp_ord_raw,
      levels = c("FujimoriWin", "Tie", "CastilloWin")
    )
  ) |>
  filter(!is.na(dp_ord))

## =========================
## 2) Model formula
## =========================
fml1 <- dp_ord ~ RG + protest + 
  contestedgov + fullgov + slkill + stkill +
  h + s + x + y + quechuaz

## =========================
## 3) Bandwidth subsets: 30, 25, 20, 15, 10, 5 km
## =========================
df_30 <- subset(df_poll2, dist <= 30)
df_25 <- subset(df_poll2, dist <= 25)
df_20 <- subset(df_poll2, dist <= 20)
df_15 <- subset(df_poll2, dist <= 15)
df_10 <- subset(df_poll2, dist <= 10)
df_5  <- subset(df_poll2, dist <= 5)

## =========================
## 4) Ordered probit models (MASS::polr with probit link)
## =========================
m30 <- polr(fml1, data = df_30, method = "probit", Hess = TRUE)
m25 <- polr(fml1, data = df_25, method = "probit", Hess = TRUE)
m20 <- polr(fml1, data = df_20, method = "probit", Hess = TRUE)
m15 <- polr(fml1, data = df_15, method = "probit", Hess = TRUE)
m10 <- polr(fml1, data = df_10, method = "probit", Hess = TRUE)
m5  <- polr(fml1, data = df_5,  method = "probit", Hess = TRUE)

## =========================
## 5) Cluster-robust vcov at UBIGEO
## =========================
V30 <- vcovCL(m30, cluster = df_30$UBIGEO)
V25 <- vcovCL(m25, cluster = df_25$UBIGEO)
V20 <- vcovCL(m20, cluster = df_20$UBIGEO)
V15 <- vcovCL(m15, cluster = df_15$UBIGEO)
V10 <- vcovCL(m10, cluster = df_10$UBIGEO)
V5  <- vcovCL(m5,  cluster = df_5$UBIGEO)

se30 <- sqrt(diag(V30))
se25 <- sqrt(diag(V25))
se20 <- sqrt(diag(V20))
se15 <- sqrt(diag(V15))
se10 <- sqrt(diag(V10))
se5  <- sqrt(diag(V5))

## =========================
## 6) Log Likelihood and AIC table
## =========================
ll30  <- as.numeric(logLik(m30))
ll25  <- as.numeric(logLik(m25))
ll20  <- as.numeric(logLik(m20))
ll15  <- as.numeric(logLik(m15))
ll10  <- as.numeric(logLik(m10))
ll5   <- as.numeric(logLik(m5))

aic30 <- AIC(m30)
aic25 <- AIC(m25)
aic20 <- AIC(m20)
aic15 <- AIC(m15)
aic10 <- AIC(m10)
aic5  <- AIC(m5)

fit_tab <- data.frame(
  Bandwidth_km  = c(30, 25, 20, 15, 10, 5),
  LogLikelihood = c(ll30, ll25, ll20, ll15, ll10, ll5),
  AIC           = c(aic30, aic25, aic20, aic15, aic10, aic5)
)

## =========================
## 7) Ordered probit table with LL and AIC inside stargazer
## =========================
stargazer(
  m30, m25, m20, m15, m10, m5,
  se              = list(se30, se25, se20, se15, se10, se5),
  type            = "latex",
  title           = "Ordered Probit: Rebel Governance and 2021 Runoff Outcome",
  dep.var.labels  = "Vote Outcome (Fujimori < Tie < Castillo)",
  column.labels   = c("30km", "25km", "20km", "15km", "10km", "5km"),
  digits          = 3,
  add.lines = list(
    c("Log Likelihood",
      sprintf("%.3f", ll30),
      sprintf("%.3f", ll25),
      sprintf("%.3f", ll20),
      sprintf("%.3f", ll15),
      sprintf("%.3f", ll10),
      sprintf("%.3f", ll5)),
    c("AIC",
      sprintf("%.3f", aic30),
      sprintf("%.3f", aic25),
      sprintf("%.3f", aic20),
      sprintf("%.3f", aic15),
      sprintf("%.3f", aic10),
      sprintf("%.3f", aic5))
  )
)


library(dplyr)
library(MASS)       # polr()
library(sandwich)   # vcovCL()
library(lmtest)     # coeftest()
library(stargazer)  # LaTeX / text tables

## =========================
## 1) Ordered outcome from diffvs
## =========================
df_poll2 <- df_poll |>
  mutate(
    dp_ord_raw = case_when(
      diffvs < 0  ~ "FujimoriWin",
      diffvs == 0 ~ "Tie",
      diffvs > 0  ~ "CastilloWin",
      TRUE        ~ NA_character_
    ),
    dp_ord = ordered(
      dp_ord_raw,
      levels = c("FujimoriWin", "Tie", "CastilloWin")
    )
  ) |>
  filter(!is.na(dp_ord))

## =========================
## 2) Model formula
## =========================
fml1 <- dp_ord ~
  RG * lhhequivMc +
  protest + contestedgov + fullgov + slkill + stkill +
  h + s + quechuaz + distlimaM + mudS + toilethouseS +
  peasant_idS + localbornS + ageM + QUES + kidsM + infantsM +
  schoolyearsM + maleS

## =========================
## 3) Bandwidth subsets: 55, 40, 35, 20, 15 km
## =========================
df_55 <- subset(df_poll2, dist <= 55)
df_40 <- subset(df_poll2, dist <= 40)
df_35 <- subset(df_poll2, dist <= 35)
df_20 <- subset(df_poll2, dist <= 20)
df_15 <- subset(df_poll2, dist <= 15)

## =========================
## 4) Ordered probit models
## =========================
m55 <- polr(fml1, data = df_55, method = "probit", Hess = TRUE)
m40 <- polr(fml1, data = df_40, method = "probit", Hess = TRUE)
m35 <- polr(fml1, data = df_35, method = "probit", Hess = TRUE)
m20 <- polr(fml1, data = df_20, method = "probit", Hess = TRUE)
m15 <- polr(fml1, data = df_15, method = "probit", Hess = TRUE)

## =========================
## 5) Cluster-robust vcov at UBIGEO
## =========================
V55 <- vcovCL(m55, cluster = df_55$UBIGEO)
V40 <- vcovCL(m40, cluster = df_40$UBIGEO)
V35 <- vcovCL(m35, cluster = df_35$UBIGEO)
V20 <- vcovCL(m20, cluster = df_20$UBIGEO)
V15 <- vcovCL(m15, cluster = df_15$UBIGEO)

se55 <- sqrt(diag(V55))
se40 <- sqrt(diag(V40))
se35 <- sqrt(diag(V35))
se20 <- sqrt(diag(V20))
se15 <- sqrt(diag(V15))

## =========================
## 6) Log Likelihood and AIC
## =========================
ll55  <- as.numeric(logLik(m55));  aic55 <- AIC(m55)
ll40  <- as.numeric(logLik(m40));  aic40 <- AIC(m40)
ll35  <- as.numeric(logLik(m35));  aic35 <- AIC(m35)
ll20  <- as.numeric(logLik(m20));  aic20 <- AIC(m20)
ll15  <- as.numeric(logLik(m15));  aic15 <- AIC(m15)

fit_tab <- data.frame(
  Bandwidth_km  = c(55, 40, 35, 20, 15),
  LogLikelihood = c(ll55, ll40, ll35, ll20, ll15),
  AIC           = c(aic55, aic40, aic35, aic20, aic15)
)

fit_tab  # view

## =========================
## 7) Stargazer table 
## =========================
stargazer(
  m55, m40, m35, m20, m15,
  se              = list(se55, se40, se35, se20, se15),
  type            = "latex",
  title           = "Ordered Probit: Rebel Governance and 2021 Runoff Outcome",
  dep.var.labels  = "Vote Outcome (Fujimori < Tie < Castillo)",
  column.labels   = c("55km", "40km", "35km", "20km", "15km"),
  digits          = 3,
  add.lines = list(
    c("Log Likelihood",
      sprintf("%.3f", ll55),
      sprintf("%.3f", ll40),
      sprintf("%.3f", ll35),
      sprintf("%.3f", ll20),
      sprintf("%.3f", ll15)),
    c("AIC",
      sprintf("%.3f", aic55),
      sprintf("%.3f", aic40),
      sprintf("%.3f", aic35),
      sprintf("%.3f", aic20),
      sprintf("%.3f", aic15))
  )
)


