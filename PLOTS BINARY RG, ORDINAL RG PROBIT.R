############################################################
## 0) Libraries
############################################################
library(dplyr)
library(ggplot2)
library(marginaleffects)
library(sandwich)      # vcovCL()
library(stargazer)
library(ggthemes)      # theme_tufte()

############################################################
## 1) Binary outcomes from diffvs
############################################################
df_poll2 <- df_poll |>
  mutate(
    CastilloWin = as.integer(diffvs > 0),
    FujimoriWin = as.integer(diffvs < 0)
  )

############################################################
## 2) SIMPLE PROBIT SPEC 
############################################################
fml_pr_castillo <- CastilloWin ~ RG + protest + s + h + quechuaz +
  contestedgov + fullgov + slkill + stkill

fml_pr_fujimori <- FujimoriWin ~ RG + protest + s + h + quechuaz +
  contestedgov + fullgov + slkill + stkill

############################################################
## 3) PROBIT: CASTILLO WIN
############################################################

## ===== Bandwidth 30 =====
df_30 <- subset(df_poll2, dist <= 30)
df_30$RG <- factor(df_30$RG)
m30_c  <- glm(fml_pr_castillo, data = df_30, family = binomial(link = "probit"))
vc30_c <- vcovCL(m30_c, cluster = ~ ubi)
se30_c <- sqrt(diag(vc30_c))
ame30_c <- avg_comparisons(m30_c, variables = "RG", type = "response", vcov = ~ ubi)
ci30_c  <- as.data.frame(ame30_c)

## ===== Bandwidth 25 =====
df_25 <- subset(df_poll2, dist <= 25)
df_25$RG <- factor(df_25$RG)
m25_c  <- glm(fml_pr_castillo, data = df_25, family = binomial(link = "probit"))
vc25_c <- vcovCL(m25_c, cluster = ~ ubi)
se25_c <- sqrt(diag(vc25_c))
ame25_c <- avg_comparisons(m25_c, variables = "RG", type = "response", vcov = ~ ubi)
ci25_c  <- as.data.frame(ame25_c)

## ===== Bandwidth 20 =====
df_20 <- subset(df_poll2, dist <= 20)
df_20$RG <- factor(df_20$RG)
m20_c  <- glm(fml_pr_castillo, data = df_20, family = binomial(link = "probit"))
vc20_c <- vcovCL(m20_c, cluster = ~ ubi)
se20_c <- sqrt(diag(vc20_c))
ame20_c <- avg_comparisons(m20_c, variables = "RG", type = "response", vcov = ~ ubi)
ci20_c  <- as.data.frame(ame20_c)

## ===== Bandwidth 15 =====
df_15 <- subset(df_poll2, dist <= 15)
df_15$RG <- factor(df_15$RG)
m15_c  <- glm(fml_pr_castillo, data = df_15, family = binomial(link = "probit"))
vc15_c <- vcovCL(m15_c, cluster = ~ ubi)
se15_c <- sqrt(diag(vc15_c))
ame15_c <- avg_comparisons(m15_c, variables = "RG", type = "response", vcov = ~ ubi)
ci15_c  <- as.data.frame(ame15_c)

## ===== Bandwidth 10 =====
df_10 <- subset(df_poll2, dist <= 10)
df_10$RG <- factor(df_10$RG)
m10_c  <- glm(fml_pr_castillo, data = df_10, family = binomial(link = "probit"))
vc10_c <- vcovCL(m10_c, cluster = ~ ubi)
se10_c <- sqrt(diag(vc10_c))
ame10_c <- avg_comparisons(m10_c, variables = "RG", type = "response", vcov = ~ ubi)
ci10_c  <- as.data.frame(ame10_c)

## ===== Bandwidth 5 =====
df_5 <- subset(df_poll2, dist <= 5)
df_5$RG <- factor(df_5$RG)
m5_c  <- glm(fml_pr_castillo, data = df_5, family = binomial(link = "probit"))
vc5_c <- vcovCL(m5_c, cluster = ~ ubi)
se5_c <- sqrt(diag(vc5_c))
ame5_c <- avg_comparisons(m5_c, variables = "RG", type = "response", vcov = ~ ubi)
ci5_c  <- as.data.frame(ame5_c)

## ---- Stargazer (Castillo probit, RG only) ----
PR_C_tab <- stargazer(
  m30_c, m25_c, m20_c, m15_c, m10_c, m5_c,
  se             = list(se30_c, se25_c, se20_c, se15_c, se10_c, se5_c),
  type           = "latex",
  dep.var.labels = "Pr(Castillo wins) (Probit)",
  column.labels  = c("30km","25km","20km","15km","10km","5km"),
  digits         = 3,
  keep           = c("RG"),
  omit.stat      = c("f", "ser", "adj.rsq")
)

## ---- AME plot df (Castillo) ----
coef_df_c <- rbind(
  data.frame(bandwidth = 30, estimate = ci30_c$estimate, lo = ci30_c$conf.low, hi = ci30_c$conf.high),
  data.frame(bandwidth = 25, estimate = ci25_c$estimate, lo = ci25_c$conf.low, hi = ci25_c$conf.high),
  data.frame(bandwidth = 20, estimate = ci20_c$estimate, lo = ci20_c$conf.low, hi = ci20_c$conf.high),
  data.frame(bandwidth = 15, estimate = ci15_c$estimate, lo = ci15_c$conf.low, hi = ci15_c$conf.high),
  data.frame(bandwidth = 10, estimate = ci10_c$estimate, lo = ci10_c$conf.low, hi = ci10_c$conf.high),
  data.frame(bandwidth =  5, estimate = ci5_c$estimate, lo = ci5_c$conf.low, hi = ci5_c$conf.high)
)

p_c <- ggplot(coef_df_c, aes(x = bandwidth, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.08, na.rm = TRUE) +
  scale_x_continuous(breaks = c(30,25,20,15,10,5), labels = c("30","25","20","15","10","5")) +
  labs(
    x = "Bandwidth (km)",
    y = "AME of RG on Pr(Castillo wins)",
    title = "Probit: Effect of Rebel Governance (Castillo wins)"
  ) +
  theme_tufte(base_size = 22, ticks = TRUE) +
  theme(
    panel.border     = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(hjust = 0.5)
  )

print(p_c)

ggsave(
  filename = "p_simpleprobit_effect_RG_castillo.pdf",
  plot     = p_c,
  width    = 9,
  height   = 7,
  units    = "in",
  dpi      = 300
)


############################################################
## 4) PROBIT: FUJIMORI WIN
############################################################

## ===== Bandwidth 30 =====
df_30 <- subset(df_poll2, dist <= 30)
df_30$RG <- factor(df_30$RG)
m30_f  <- glm(fml_pr_fujimori, data = df_30, family = binomial(link = "probit"))
vc30_f <- vcovCL(m30_f, cluster = ~ ubi)
se30_f <- sqrt(diag(vc30_f))
ame30_f <- avg_comparisons(m30_f, variables = "RG", type = "response", vcov = ~ ubi)
ci30_f  <- as.data.frame(ame30_f)

## ===== Bandwidth 25 =====
df_25 <- subset(df_poll2, dist <= 25)
df_25$RG <- factor(df_25$RG)
m25_f  <- glm(fml_pr_fujimori, data = df_25, family = binomial(link = "probit"))
vc25_f <- vcovCL(m25_f, cluster = ~ ubi)
se25_f <- sqrt(diag(vc25_f))
ame25_f <- avg_comparisons(m25_f, variables = "RG", type = "response", vcov = ~ ubi)
ci25_f  <- as.data.frame(ame25_f)

## ===== Bandwidth 20 =====
df_20 <- subset(df_poll2, dist <= 20)
df_20$RG <- factor(df_20$RG)
m20_f  <- glm(fml_pr_fujimori, data = df_20, family = binomial(link = "probit"))
vc20_f <- vcovCL(m20_f, cluster = ~ ubi)
se20_f <- sqrt(diag(vc20_f))
ame20_f <- avg_comparisons(m20_f, variables = "RG", type = "response", vcov = ~ ubi)
ci20_f  <- as.data.frame(ame20_f)

## ===== Bandwidth 15 =====
df_15 <- subset(df_poll2, dist <= 15)
df_15$RG <- factor(df_15$RG)
m15_f  <- glm(fml_pr_fujimori, data = df_15, family = binomial(link = "probit"))
vc15_f <- vcovCL(m15_f, cluster = ~ ubi)
se15_f <- sqrt(diag(vc15_f))
ame15_f <- avg_comparisons(m15_f, variables = "RG", type = "response", vcov = ~ ubi)
ci15_f  <- as.data.frame(ame15_f)

## ===== Bandwidth 10 =====
df_10 <- subset(df_poll2, dist <= 10)
df_10$RG <- factor(df_10$RG)
m10_f  <- glm(fml_pr_fujimori, data = df_10, family = binomial(link = "probit"))
vc10_f <- vcovCL(m10_f, cluster = ~ ubi)
se10_f <- sqrt(diag(vc10_f))
ame10_f <- avg_comparisons(m10_f, variables = "RG", type = "response", vcov = ~ ubi)
ci10_f  <- as.data.frame(ame10_f)

## ===== Bandwidth 5 =====
df_5 <- subset(df_poll2, dist <= 5)
df_5$RG <- factor(df_5$RG)
m5_f  <- glm(fml_pr_fujimori, data = df_5, family = binomial(link = "probit"))
vc5_f <- vcovCL(m5_f, cluster = ~ ubi)
se5_f <- sqrt(diag(vc5_f))
ame5_f <- avg_comparisons(m5_f, variables = "RG", type = "response", vcov = ~ ubi)
ci5_f  <- as.data.frame(ame5_f)

## ---- Stargazer (Fujimori probit, RG only) ----
PR_F_tab <- stargazer(
  m30_f, m25_f, m20_f, m15_f, m10_f, m5_f,
  se             = list(se30_f, se25_f, se20_f, se15_f, se10_f, se5_f),
  type           = "latex",
  dep.var.labels = "Pr(Fujimori wins) (Probit)",
  column.labels  = c("30km","25km","20km","15km","10km","5km"),
  digits         = 3,
  keep           = c("RG"),
  omit.stat      = c("f", "ser", "adj.rsq")
)

## ---- AME plot df (Fujimori) ----
coef_df_f <- rbind(
  data.frame(bandwidth = 30, estimate = ci30_f$estimate, lo = ci30_f$conf.low, hi = ci30_f$conf.high),
  data.frame(bandwidth = 25, estimate = ci25_f$estimate, lo = ci25_f$conf.low, hi = ci25_f$conf.high),
  data.frame(bandwidth = 20, estimate = ci20_f$estimate, lo = ci20_f$conf.low, hi = ci20_f$conf.high),
  data.frame(bandwidth = 15, estimate = ci15_f$estimate, lo = ci15_f$conf.low, hi = ci15_f$conf.high),
  data.frame(bandwidth = 10, estimate = ci10_f$estimate, lo = ci10_f$conf.low, hi = ci10_f$conf.high),
  data.frame(bandwidth =  5, estimate = ci5_f$estimate, lo = ci5_f$conf.low, hi = ci5_f$conf.high)
)

p_f <- ggplot(coef_df_f, aes(x = bandwidth, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.08, na.rm = TRUE) +
  scale_x_continuous(breaks = c(30,25,20,15,10,5), labels = c("30","25","20","15","10","5")) +
  labs(
    x = "Bandwidth (km)",
    y = "AME of RG on Pr(Fujimori wins)",
    title = "Probit: Effect of Rebel Governance (Fujimori wins)"
  ) +
  theme_tufte(base_size = 22, ticks = TRUE) +
  theme(
    panel.border     = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(hjust = 0.5)
  )

print(p_f)

ggsave(
  filename = "p_simpleprobit_effect_RG_fujimori.pdf",
  plot     = p_f,
  width    = 9,
  height   = 7,
  units    = "in",
  dpi      = 300
)

############################################################
## 0) Libraries
############################################################
library(dplyr)
library(ggplot2)
library(MASS)          # polr()
library(marginaleffects)
library(sandwich)      # vcovCL()
library(stargazer)
library(ggthemes)      # theme_tufte()

############################################################
## 1) Ordered outcome from diffvs
##    diffvs < 0 → FujimoriWin
##    diffvs = 0 → Tie
##    diffvs > 0 → CastilloWin
############################################################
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
  )

## Focus on Pr(CastilloWin)
top_cat <- "CastilloWin"

############################################################
## 2) SPATIAL RD – ORDERED PROBIT (SIMPLE SPEC)
############################################################

fml_op <- dp_ord ~ RG + protest + s + h + quechuaz +
  contestedgov + fullgov + slkill + stkill

## ===== Bandwidth 30 =====
df_30 <- subset(df_poll2, dist <= 30)
df_30$RG <- factor(df_30$RG)
m30_op  <- polr(fml_op, data = df_30, method = "probit", Hess = TRUE)
vc30_op <- vcovCL(m30_op, cluster = ~ ubi)
se30_op <- sqrt(diag(vc30_op))
ame30_op <- avg_comparisons(
  m30_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  filter(group == top_cat)
ci30_op <- as.data.frame(ame30_op)

## ===== Bandwidth 25 =====
df_25 <- subset(df_poll2, dist <= 25)
df_25$RG <- factor(df_25$RG)
m25_op  <- polr(fml_op, data = df_25, method = "probit", Hess = TRUE)
vc25_op <- vcovCL(m25_op, cluster = ~ ubi)
se25_op <- sqrt(diag(vc25_op))
ame25_op <- avg_comparisons(
  m25_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  filter(group == top_cat)
ci25_op <- as.data.frame(ame25_op)

## ===== Bandwidth 20 =====
df_20 <- subset(df_poll2, dist <= 20)
df_20$RG <- factor(df_20$RG)
m20_op  <- polr(fml_op, data = df_20, method = "probit", Hess = TRUE)
vc20_op <- vcovCL(m20_op, cluster = ~ ubi)
se20_op <- sqrt(diag(vc20_op))
ame20_op <- avg_comparisons(
  m20_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  filter(group == top_cat)
ci20_op <- as.data.frame(ame20_op)

## ===== Bandwidth 15 =====
df_15 <- subset(df_poll2, dist <= 15)
df_15$RG <- factor(df_15$RG)
m15_op  <- polr(fml_op, data = df_15, method = "probit", Hess = TRUE)
vc15_op <- vcovCL(m15_op, cluster = ~ ubi)
se15_op <- sqrt(diag(vc15_op))
ame15_op <- avg_comparisons(
  m15_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  filter(group == top_cat)
ci15_op <- as.data.frame(ame15_op)

## ===== Bandwidth 10 =====
df_10 <- subset(df_poll2, dist <= 10)
df_10$RG <- factor(df_10$RG)
m10_op  <- polr(fml_op, data = df_10, method = "probit", Hess = TRUE)
vc10_op <- vcovCL(m10_op, cluster = ~ ubi)
se10_op <- sqrt(diag(vc10_op))
ame10_op <- avg_comparisons(
  m10_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  filter(group == top_cat)
ci10_op <- as.data.frame(ame10_op)

## ===== Bandwidth 5 =====
df_5 <- subset(df_poll2, dist <= 5)
df_5$RG <- factor(df_5$RG)
m5_op  <- polr(fml_op, data = df_5, method = "probit", Hess = TRUE)
vc5_op <- vcovCL(m5_op, cluster = ~ ubi)
se5_op <- sqrt(diag(vc5_op))
ame5_op <- avg_comparisons(
  m5_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  filter(group == top_cat)
ci5_op <- as.data.frame(ame5_op)

############################################################
## 3) Stargazer table (Ordered Probit, RG only)
############################################################
OP_tab <- stargazer(
  m30_op, m25_op, m20_op, m15_op, m10_op, m5_op,
  se             = list(se30_op, se25_op, se20_op, se15_op, se10_op, se5_op),
  type           = "latex",
  dep.var.labels = "Latent vote index (Ordered Probit)",
  column.labels  = c("30km","25km","20km","15km","10km","5km"),
  digits         = 3,
  keep           = c("RG"),
  omit.stat      = c("f", "ser", "adj.rsq")
)

############################################################
## 4) Build plotting df for AME on Pr(CastilloWin)
############################################################
coef_df_op <- rbind(
  data.frame(
    bandwidth = 30,
    estimate  = ci30_op$estimate,
    lo        = ci30_op$conf.low,
    hi        = ci30_op$conf.high
  ),
  data.frame(
    bandwidth = 25,
    estimate  = ci25_op$estimate,
    lo        = ci25_op$conf.low,
    hi        = ci25_op$conf.high
  ),
  data.frame(
    bandwidth = 20,
    estimate  = ci20_op$estimate,
    lo        = ci20_op$conf.low,
    hi        = ci20_op$conf.high
  ),
  data.frame(
    bandwidth = 15,
    estimate  = ci15_op$estimate,
    lo        = ci15_op$conf.low,
    hi        = ci15_op$conf.high
  ),
  data.frame(
    bandwidth = 10,
    estimate  = ci10_op$estimate,
    lo        = ci10_op$conf.low,
    hi        = ci10_op$conf.high
  ),
  data.frame(
    bandwidth =  5,
    estimate  = ci5_op$estimate,
    lo        = ci5_op$conf.low,
    hi        = ci5_op$conf.high
  )
)

############################################################
## 5) Plot – current style (Tufte, points + CI, horiz 0)
############################################################
p2_op <- ggplot(coef_df_op, aes(x = bandwidth, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey") +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    width = 0.08,
    na.rm = TRUE
  ) +
  scale_x_continuous(
    breaks = c(30, 25, 20, 15, 10, 5),
    labels = c("30", "25", "20", "15", "10", "5")
  ) +
  labs(
    x = "Bandwidth (km)",
    y = "AME of RG on Pr(Castillo wins)",
    title = "Ordered Probit: Effect of Rebel Governance"
  ) +
  theme_tufte(base_size = 22, ticks = TRUE) +
  theme(
    panel.border      = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    plot.title        = element_text(hjust = 0.5)
  )

print(p2_op)

## Save plot
ggsave(
  filename = "p2_orderedprobit_effect_RG.pdf",
  plot     = p2_op,
  width    = 9,
  height   = 7,
  units    = "in",
  dpi      = 300
)

############################################################
## 0) Libraries
############################################################
library(dplyr)
library(ggplot2)
library(MASS)          # polr()
library(marginaleffects)
library(sandwich)      # vcovCL()
library(stargazer)
library(ggthemes)      # theme_tufte()

############################################################
## 1) Ordered outcome from diffvs
##    diffvs < 0 → FujimoriWin (Keiko)
##    diffvs = 0 → Tie
##    diffvs > 0 → CastilloWin
############################################################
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
  )

## Now focus on Pr(FujimoriWin) instead of Pr(CastilloWin)
top_cat <- "FujimoriWin"

############################################################
## 2) SPATIAL RD – ORDERED PROBIT (SIMPLE SPEC)
############################################################

fml_op <- dp_ord ~ RG + protest + s + h + quechuaz +
  contestedgov + fullgov + slkill + stkill

## ===== Bandwidth 30 =====
df_30 <- subset(df_poll2, dist <= 30)
df_30$RG <- factor(df_30$RG)
m30_op  <- polr(fml_op, data = df_30, method = "probit", Hess = TRUE)
vc30_op <- vcovCL(m30_op, cluster = ~ ubi)
se30_op <- sqrt(diag(vc30_op))

ame30_op <- avg_comparisons(
  m30_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  dplyr::filter(group == top_cat)
ci30_op <- as.data.frame(ame30_op)

## ===== Bandwidth 25 =====
df_25 <- subset(df_poll2, dist <= 25)
df_25$RG <- factor(df_25$RG)
m25_op  <- polr(fml_op, data = df_25, method = "probit", Hess = TRUE)
vc25_op <- vcovCL(m25_op, cluster = ~ ubi)
se25_op <- sqrt(diag(vc25_op))

ame25_op <- avg_comparisons(
  m25_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  dplyr::filter(group == top_cat)
ci25_op <- as.data.frame(ame25_op)

## ===== Bandwidth 20 =====
df_20 <- subset(df_poll2, dist <= 20)
df_20$RG <- factor(df_20$RG)
m20_op  <- polr(fml_op, data = df_20, method = "probit", Hess = TRUE)
vc20_op <- vcovCL(m20_op, cluster = ~ ubi)
se20_op <- sqrt(diag(vc20_op))

ame20_op <- avg_comparisons(
  m20_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  dplyr::filter(group == top_cat)
ci20_op <- as.data.frame(ame20_op)

## ===== Bandwidth 15 =====
df_15 <- subset(df_poll2, dist <= 15)
df_15$RG <- factor(df_15$RG)
m15_op  <- polr(fml_op, data = df_15, method = "probit", Hess = TRUE)
vc15_op <- vcovCL(m15_op, cluster = ~ ubi)
se15_op <- sqrt(diag(vc15_op))

ame15_op <- avg_comparisons(
  m15_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  dplyr::filter(group == top_cat)
ci15_op <- as.data.frame(ame15_op)

## ===== Bandwidth 10 =====
df_10 <- subset(df_poll2, dist <= 10)
df_10$RG <- factor(df_10$RG)
m10_op  <- polr(fml_op, data = df_10, method = "probit", Hess = TRUE)
vc10_op <- vcovCL(m10_op, cluster = ~ ubi)
se10_op <- sqrt(diag(vc10_op))

ame10_op <- avg_comparisons(
  m10_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  dplyr::filter(group == top_cat)
ci10_op <- as.data.frame(ame10_op)

## ===== Bandwidth 5 =====
df_5 <- subset(df_poll2, dist <= 5)
df_5$RG <- factor(df_5$RG)
m5_op  <- polr(fml_op, data = df_5, method = "probit", Hess = TRUE)
vc5_op <- vcovCL(m5_op, cluster = ~ ubi)
se5_op <- sqrt(diag(vc5_op))

ame5_op <- avg_comparisons(
  m5_op,
  variables = "RG",
  type = "probs",
  vcov = ~ ubi
) |>
  dplyr::filter(group == top_cat)
ci5_op <- as.data.frame(ame5_op)

############################################################
## 3) Stargazer table (Ordered Probit, RG only)
############################################################
OP_tab_keiko <- stargazer(
  m30_op, m25_op, m20_op, m15_op, m10_op, m5_op,
  se             = list(se30_op, se25_op, se20_op, se15_op, se10_op, se5_op),
  type           = "latex",
  dep.var.labels = "Latent vote index (Ordered Probit)",
  column.labels  = c("30km","25km","20km","15km","10km","5km"),
  digits         = 3,
  keep           = c("RG"),
  omit.stat      = c("f", "ser", "adj.rsq"),
  title          = "Ordered Probit: Effect of Rebel Governance on Pr(Fujimori Wins)"
)

############################################################
## 4) Build plotting df for AME on Pr(FujimoriWin)
############################################################
coef_df_op_keiko <- rbind(
  data.frame(
    bandwidth = 30,
    estimate  = ci30_op$estimate,
    lo        = ci30_op$conf.low,
    hi        = ci30_op$conf.high
  ),
  data.frame(
    bandwidth = 25,
    estimate  = ci25_op$estimate,
    lo        = ci25_op$conf.low,
    hi        = ci25_op$conf.high
  ),
  data.frame(
    bandwidth = 20,
    estimate  = ci20_op$estimate,
    lo        = ci20_op$conf.low,
    hi        = ci20_op$conf.high
  ),
  data.frame(
    bandwidth = 15,
    estimate  = ci15_op$estimate,
    lo        = ci15_op$conf.low,
    hi        = ci15_op$conf.high
  ),
  data.frame(
    bandwidth = 10,
    estimate  = ci10_op$estimate,
    lo        = ci10_op$conf.low,
    hi        = ci10_op$conf.high
  ),
  data.frame(
    bandwidth =  5,
    estimate  = ci5_op$estimate,
    lo        = ci5_op$conf.low,
    hi        = ci5_op$conf.high
  )
)

############################################################
## 5) Plot – AME of RG on Pr(Fujimori wins)
############################################################
p2_op_keiko <- ggplot(coef_df_op_keiko, aes(x = bandwidth, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey") +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = lo, ymax = hi),
    width = 0.08,
    na.rm = TRUE
  ) +
  scale_x_continuous(
    breaks = c(30, 25, 20, 15, 10, 5),
    labels = c("30", "25", "20", "15", "10", "5")
  ) +
  labs(
    x = "Bandwidth (km)",
    y = "AME of RG on Pr(Fujimori wins)",
    title = "Ordered Probit: Effect of Rebel Governance"
  ) +
  theme_tufte(base_size = 22, ticks = TRUE) +
  theme(
    panel.border      = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    plot.title        = element_text(hjust = 0.5)
  )

print(p2_op_keiko)

## Save plot
ggsave(
  filename = "p2_orderedprobit_effect_RG_keiko.pdf",
  plot     = p2_op_keiko,
  width    = 9,
  height   = 7,
  units    = "in",
  dpi      = 300
)