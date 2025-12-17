## =========================
## 0) Libraries
## =========================
library(dplyr)
library(ggplot2)
library(marginaleffects)
library(ggthemes)      # theme_tufte()
library(grid)          # unit()

## =========================
## 1) Binary DVs from diffvs
##    diffvs < 0  -> FujimoriWin = 1
##    diffvs > 0  -> CastilloWin = 1
##    (Drop ties to keep binary win/loss clean)
## =========================
df_poll2 <- df_poll |>
  mutate(
    FujimoriWin = as.integer(diffvs < 0),
    CastilloWin = as.integer(diffvs > 0)
  ) |>
  filter(
    diffvs != 0,
    !is.na(lhhequivMc),
    !is.na(RG),
    !is.na(UBIGEO)
  )

## =========================
## 2) Model formulas (binary probit) with RG * welfare
## =========================
fml_fuj <- FujimoriWin ~
  RG * lhhequivMc +
  protest + contestedgov + fullgov + slkill + stkill +
  h + s + quechuaz + distlimaM + mudS + toilethouseS +
  peasant_idS + localbornS + ageM + QUES + kidsM + infantsM +
  schoolyearsM + maleS

fml_cast <- CastilloWin ~
  RG * lhhequivMc +
  protest + contestedgov + fullgov + slkill + stkill +
  h + s + quechuaz + distlimaM + mudS + toilethouseS +
  peasant_idS + localbornS + ageM + QUES + kidsM + infantsM +
  schoolyearsM + maleS

## =========================
## 3) Bandwidth subsets: 35, 45, 55 km
## =========================
df_35 <- subset(df_poll2, dist <= 35)
df_45 <- subset(df_poll2, dist <= 45)
df_55 <- subset(df_poll2, dist <= 55)

## =========================
## 4) Binary probit models (glm with probit link)
## =========================
## 35km
m35_fuj  <- glm(fml_fuj,  data = df_35, family = binomial(link = "probit"))
m35_cast <- glm(fml_cast, data = df_35, family = binomial(link = "probit"))

## 45km
m45_fuj  <- glm(fml_fuj,  data = df_45, family = binomial(link = "probit"))
m45_cast <- glm(fml_cast, data = df_45, family = binomial(link = "probit"))

## 55km
m55_fuj  <- glm(fml_fuj,  data = df_55, family = binomial(link = "probit"))
m55_cast <- glm(fml_cast, data = df_55, family = binomial(link = "probit"))

## =========================
## 5) Helper: grid over lhhequivMc
## =========================
make_lh_grid <- function(df, n = 50) {
  seq(
    from = min(df$lhhequivMc, na.rm = TRUE),
    to   = max(df$lhhequivMc, na.rm = TRUE),
    length.out = n
  )
}

lh_35 <- make_lh_grid(df_35)
lh_45 <- make_lh_grid(df_45)
lh_55 <- make_lh_grid(df_55)

## =========================
## 6) Prediction grids (RG = 0/1, continuous welfare)
## =========================
grid_35 <- datagrid(model = m35_cast, RG = c(0, 1), lhhequivMc = lh_35)
grid_45 <- datagrid(model = m45_cast, RG = c(0, 1), lhhequivMc = lh_45)
grid_55 <- datagrid(model = m55_cast, RG = c(0, 1), lhhequivMc = lh_55)

## =========================
## 7) Predicted probabilities with UBIGEO clustering
##    (Binary -> type = "response")
## =========================
## 35 km
p35_cast <- predictions(m35_cast, newdata = grid_35, type = "response", vcov = ~ UBIGEO) |>
  mutate(candidate = "Castillo", bandwidth = "35km")

p35_fuj <- predictions(m35_fuj, newdata = grid_35, type = "response", vcov = ~ UBIGEO) |>
  mutate(candidate = "Fujimori", bandwidth = "35km")

## 45 km
p45_cast <- predictions(m45_cast, newdata = grid_45, type = "response", vcov = ~ UBIGEO) |>
  mutate(candidate = "Castillo", bandwidth = "45km")

p45_fuj <- predictions(m45_fuj, newdata = grid_45, type = "response", vcov = ~ UBIGEO) |>
  mutate(candidate = "Fujimori", bandwidth = "45km")

## 55 km
p55_cast <- predictions(m55_cast, newdata = grid_55, type = "response", vcov = ~ UBIGEO) |>
  mutate(candidate = "Castillo", bandwidth = "55km")

p55_fuj <- predictions(m55_fuj, newdata = grid_55, type = "response", vcov = ~ UBIGEO) |>
  mutate(candidate = "Fujimori", bandwidth = "55km")

## =========================
## 8) Stack & recode RG, bandwidth, candidate
## =========================
pred_all <- bind_rows(
  p35_cast, p35_fuj,
  p45_cast, p45_fuj,
  p55_cast, p55_fuj
) |>
  mutate(
    RG        = ifelse(RG == 1, "RG", "No RG"),
    bandwidth = factor(bandwidth, levels = c("35km", "45km", "55km")),
    RG        = factor(RG, levels = c("No RG", "RG")),
    candidate = factor(candidate, levels = c("Castillo", "Fujimori"))
  )

ymin <- min(pred_all$conf.low,  na.rm = TRUE)
ymax <- max(pred_all$conf.high, na.rm = TRUE)

## =========================
## 9) Estimation sample for rugs
## =========================
est_data <- bind_rows(
  df_35 |> mutate(bandwidth = "35km"),
  df_45 |> mutate(bandwidth = "45km"),
  df_55 |> mutate(bandwidth = "55km")
) |>
  mutate(bandwidth = factor(bandwidth, levels = c("35km", "45km", "55km")))

## =========================
## 10) Plot: binary probit Pr(win)
##     – solid line, dotted CI, NO points, rugs, facet
## =========================
p_bpr <- ggplot(
  pred_all,
  aes(x = lhhequivMc, y = estimate,
      colour = RG, linetype = RG, group = RG)
) +
  geom_line(linewidth = 0.9) +
  geom_line(aes(y = conf.low),  linetype = "dotted", linewidth = 0.6, show.legend = FALSE) +
  geom_line(aes(y = conf.high), linetype = "dotted", linewidth = 0.6, show.legend = FALSE) +
  geom_rug(
    data = est_data,
    aes(x = lhhequivMc),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.45
  ) +
  facet_grid(candidate ~ bandwidth) +
  coord_cartesian(
    xlim = range(est_data$lhhequivMc, na.rm = TRUE),
    ylim = c(max(0, ymin), min(1, ymax))
  ) +
  theme_tufte(base_size = 20, ticks = TRUE) +
  theme(
    legend.position   = "bottom",
    panel.spacing.x   = unit(8, "pt"),
    panel.border      = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    strip.background  = element_rect(fill = "grey92", colour = "black", linewidth = 0.6),
    strip.text        = element_text(colour = "black"),
    plot.title        = element_text(hjust = 0.5)
  ) +
  labs(
    x = "Log Household Consumption",
    y = "Predicted probability",
    title  = "Probit: Predicted Probability by Rebel Governance and Welfare",
    colour = "Rebel Governance",
    linetype = "Rebel Governance"
  ) +
  guides(
    colour   = guide_legend(nrow = 1),
    linetype = guide_legend(nrow = 1)
  )

p_bpr

## Optional: save
ggsave(
  filename = "binaryprobit_castillo_fujimori_RG_lhhequivMc_bw_35_45_55.pdf",
  plot     = p_bpr,
  width    = 10,
  height   = 7,
  units    = "in"
)

## =========================
## 0) Libraries
## =========================
library(dplyr)
library(ggplot2)
library(MASS)          # polr()
library(marginaleffects)
library(ggthemes)      # theme_tufte()
library(grid)          # unit()

## =========================
## 1) Ordered DV from diffvs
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
  filter(
    !is.na(dp_ord),
    !is.na(lhhequivMc),
    !is.na(RG)
  )

## =========================
## 2) Model formula (your fml1)
## =========================
fml1 <- dp_ord ~
  RG * lhhequivMc + 
  protest + contestedgov + fullgov + slkill + stkill +
  h + s + quechuaz + distlimaM + mudS + toilethouseS +
  peasant_idS + localbornS + ageM + QUES + kidsM + infantsM +
  schoolyearsM + maleS

## =========================
## 3) Bandwidth subsets: 35, 45, 55 km
## =========================
df_35 <- subset(df_poll2, dist <= 35)
df_45 <- subset(df_poll2, dist <= 45)
df_55 <- subset(df_poll2, dist <= 55)

## =========================
## 4) Ordered probit models (MASS::polr with probit link)
## =========================
m35 <- polr(fml1, data = df_35, method = "probit", Hess = TRUE)
m45 <- polr(fml1, data = df_45, method = "probit", Hess = TRUE)
m55 <- polr(fml1, data = df_55, method = "probit", Hess = TRUE)

## =========================
## 5) Helper: grid over lhhequivMc
## =========================
make_lh_grid <- function(df, n = 50) {
  seq(
    from = min(df$lhhequivMc, na.rm = TRUE),
    to   = max(df$lhhequivMc, na.rm = TRUE),
    length.out = n
  )
}

lh_35 <- make_lh_grid(df_35)
lh_45 <- make_lh_grid(df_45)
lh_55 <- make_lh_grid(df_55)

## =========================
## 6) Prediction grids (RG = 0/1, continuous welfare)
## =========================
grid_35 <- datagrid(
  model = m35,
  RG = c(0, 1),
  lhhequivMc = lh_35
)

grid_45 <- datagrid(
  model = m45,
  RG = c(0, 1),
  lhhequivMc = lh_45
)

grid_55 <- datagrid(
  model = m55,
  RG = c(0, 1),
  lhhequivMc = lh_55
)

## =========================
## 7) Predicted probabilities with UBIGEO clustering
##    We keep BOTH CastilloWin and FujimoriWin
## =========================

## 35 km
p35_all <- predictions(
  m35,
  newdata = grid_35,
  type    = "probs",
  vcov    = ~ UBIGEO      # cluster-robust by UBIGEO
)

p35_cast <- p35_all |>
  filter(group == "CastilloWin") |>
  mutate(
    candidate = "Castillo",
    bandwidth = "35km"
  )

p35_fuj <- p35_all |>
  filter(group == "FujimoriWin") |>
  mutate(
    candidate = "Fujimori",
    bandwidth = "35km"
  )

## 45 km
p45_all <- predictions(
  m45,
  newdata = grid_45,
  type    = "probs",
  vcov    = ~ UBIGEO
)

p45_cast <- p45_all |>
  filter(group == "CastilloWin") |>
  mutate(
    candidate = "Castillo",
    bandwidth = "45km"
  )

p45_fuj <- p45_all |>
  filter(group == "FujimoriWin") |>
  mutate(
    candidate = "Fujimori",
    bandwidth = "45km"
  )

## 55 km
p55_all <- predictions(
  m55,
  newdata = grid_55,
  type    = "probs",
  vcov    = ~ UBIGEO
)

p55_cast <- p55_all |>
  filter(group == "CastilloWin") |>
  mutate(
    candidate = "Castillo",
    bandwidth = "55km"
  )

p55_fuj <- p55_all |>
  filter(group == "FujimoriWin") |>
  mutate(
    candidate = "Fujimori",
    bandwidth = "55km"
  )

## =========================
## 8) Stack & recode RG, bandwidth, candidate
## =========================
pred_all <- bind_rows(
  p35_cast, p35_fuj,
  p45_cast, p45_fuj,
  p55_cast, p55_fuj
) |>
  mutate(
    RG        = ifelse(RG == 1, "RG", "No RG"),
    bandwidth = factor(
      bandwidth,
      levels = c("35km", "45km", "55km")
    ),
    RG        = factor(RG, levels = c("No RG", "RG")),
    candidate = factor(candidate, levels = c("Castillo", "Fujimori"))
  )

ymin <- min(pred_all$conf.low,  na.rm = TRUE)
ymax <- max(pred_all$conf.high, na.rm = TRUE)

## =========================
## 9) Estimation sample for rugs
## =========================
est_data <- bind_rows(
  df_35 |> mutate(bandwidth = "35km"),
  df_45 |> mutate(bandwidth = "45km"),
  df_55 |> mutate(bandwidth = "55km")
) |>
  mutate(
    bandwidth = factor(
      bandwidth,
      levels = c("35km", "45km", "55km")
    )
  )

## =========================
## 10) Plot: ordered probit Pr(CastilloWin / FujimoriWin)
##     – solid line, dotted CI, NO points, rugs, facet
## =========================
p_opr <- ggplot(
  pred_all,
  aes(x = lhhequivMc, y = estimate,
      colour = RG, linetype = RG, group = RG)
) +
  ## Mean predicted probability
  geom_line(linewidth = 0.9) +
  ## Dotted CI lines
  geom_line(
    aes(y = conf.low),
    linetype = "dotted",
    linewidth = 0.6,
    show.legend = FALSE
  ) +
  geom_line(
    aes(y = conf.high),
    linetype = "dotted",
    linewidth = 0.6,
    show.legend = FALSE
  ) +
  ## Rugs: welfare distribution by bandwidth
  geom_rug(
    data = est_data,
    aes(x = lhhequivMc),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.45
  ) +
  ## Rows = candidate, columns = bandwidth
  facet_grid(candidate ~ bandwidth) +
  coord_cartesian(
    xlim = range(est_data$lhhequivMc, na.rm = TRUE),
    ylim = c(max(0, ymin), min(1, ymax))
  ) +
  theme_tufte(base_size = 20, ticks = TRUE) +
  theme(
    legend.position   = "bottom",
    panel.spacing.x   = unit(8, "pt"),
    panel.border      = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    strip.background  = element_rect(fill = "grey92", colour = "black", linewidth = 0.6),
    strip.text        = element_text(colour = "black"),
    plot.title        = element_text(hjust = 0.5)
  ) +
  labs(
    x = "Log Household Consumption",
    y = "Predicted probability",
    title  = "Predicted Probability by Rebel Governance and Welfare",
    colour = "Rebel Governance",
    linetype = "Rebel Governance"
  ) +
  guides(
    colour   = guide_legend(nrow = 1),
    linetype = guide_legend(nrow = 1)
  )

p_opr

## Optional: save
ggsave(
  filename = "orderedprobit_castillo_fujimori_RG_lhhequivMc_bw_35_45_55.pdf",
  plot     = p_opr,
  width    = 10,
  height   = 7,
  units    = "in"
)