## Install once (comment out after first time)
# install.packages("remotes")
# remotes::install_github("jmcastagnetto/ubigeo")

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
  library(ggplot2)
  library(scales)
  library(stringr)
})

## df_poll is assumed to be already in memory
## df_poll must contain: UBIGEO, diffvs, protest, quechuaz,
##                       RG, actgov1, fullgov, contestedgov

## ---------- Helper: normalize UBIGEO to 6 chars ----------
normalize_ubigeo <- function(x) {
  x |>
    as.character() |>
    str_trim() |>
    str_sub(1, 6) |>
    str_pad(width = 6, side = "left", pad = "0")
}

## =========================================================
## 1. District-level aggregation (estimation sample, UNWEIGHTED)
## =========================================================

dist_data <- df_poll |>
  filter(
    !is.na(diffvs),
    !is.na(protest),
    !is.na(RG)          # estimation sample core: RG defined
  ) |>
  mutate(
    UBIGEO6 = normalize_ubigeo(UBIGEO)
  ) |>
  group_by(UBIGEO6) |>
  summarise(
    ## vote and boycott: unweighted district means
    diff_mean     = mean(diffvs,  na.rm = TRUE),   # Castillo − Fujimori
    boycott_mean  = mean(protest, na.rm = TRUE),   # boycott share
    
    ## modal ecological piso
    quechuaz_mode = {
      tab <- table(quechuaz)
      if (length(tab) == 0) NA_character_ else names(which.max(tab))[1]
    },
    
    ## governance dummies: ANY presence in the district
    RG_any           = as.integer(any(RG           %in% c(1, "1"), na.rm = TRUE)),
    actgov1_any      = as.integer(any(actgov1      %in% c(1, "1"), na.rm = TRUE)),
    fullgov_any      = as.integer(any(fullgov      %in% c(1, "1"), na.rm = TRUE)),
    contestedgov_any = as.integer(any(contestedgov %in% c(1, "1"), na.rm = TRUE)),
    
    n_mesas = dplyr::n(),
    .groups = "drop"
  ) |>
  mutate(
    quechuaz_mode = factor(
      quechuaz_mode,
      levels = c("Chala","Yunga","Quechua","Suni","Puna","Janca",
                 "Omagua","Rupa Rupa")
    ),
    RG_lab = factor(
      RG_any,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    actgov1_lab = factor(
      actgov1_any,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    fullgov_lab = factor(
      fullgov_any,
      levels = c(0, 1),
      labels = c("No", "Yes")
    ),
    contestedgov_lab = factor(
      contestedgov_any,
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )

## =========================================================
## 2. Read shapefile and join
## =========================================================

shp_path <- "C:/Users/ual-laptop/Downloads/Distrital INEI 2023 geogpsperu SuyoPomalia/Distrital INEI 2023 geogpsperu SuyoPomalia.shp"

peru_map <- read_sf(shp_path) |>
  mutate(UBIGEO6 = normalize_ubigeo(UBIGEO)) |>
  left_join(dist_data, by = "UBIGEO6") |>
  st_as_sf()

## No simplification (to avoid geometry error)
pm <- peru_map   # shorthand

## =========================================================
## 3. Map: Castillo − Fujimori vote share difference
## =========================================================

lims_diff <- max(abs(pm$diff_mean), na.rm = TRUE)
if (!is.finite(lims_diff) || lims_diff == 0) lims_diff <- 0.01

g_diff <- ggplot(pm) +
  geom_sf(aes(fill = diff_mean), color = "grey70", linewidth = 0.05) +
  scale_fill_gradient2(
    name     = "Castillo − Fujimori\nvote share",
    low      = "#313695",
    mid      = "white",
    high     = "#A50026",
    midpoint = 0,
    limits   = c(-lims_diff, lims_diff),
    labels   = percent_format(accuracy = 1),
    oob      = squish,
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "District vote share: Castillo − Fujimori",
    subtitle = "Mean difference, estimation sample",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## =========================================================
## 4. Map: Boycott share (protest)
## =========================================================

g_boycott <- ggplot(pm) +
  geom_sf(aes(fill = boycott_mean), color = "grey70", linewidth = 0.05) +
  scale_fill_viridis_c(
    name     = "Boycott share",
    labels   = percent_format(accuracy = 1),
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "District boycott share",
    subtitle = "Mean boycott, estimation sample",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## =========================================================
## 5. Map: Ecological floors (quechuaz)
## =========================================================

g_quechuaz <- ggplot(pm) +
  geom_sf(aes(fill = quechuaz_mode), color = "grey70", linewidth = 0.05) +
  scale_fill_manual(
    name = "Ecological floor",
    values = c(
      "Chala"     = "#fee08b",
      "Yunga"     = "#fdae61",
      "Quechua"   = "#abdda4",
      "Suni"      = "#66c2a5",
      "Puna"      = "#3288bd",
      "Janca"     = "#5e4fa2",
      "Omagua"    = "#006837",
      "Rupa Rupa" = "#1a9641"
    ),
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "Ecological floors by district",
    subtitle = "Modal piso, estimation sample",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## =========================================================
## 6. Governance maps
##    - RG (Uribe)
##    - actgov1 (Uribe)
##    - fullgov = 100% votes annulled (De la Calle)
##    - contestedgov = 50% votes annulled (De la Calle)
## =========================================================

## RG: rebel governance (Uribe)
g_RG <- ggplot(pm) +
  geom_sf(aes(fill = RG_lab), color = "grey70", linewidth = 0.05) +
  scale_fill_manual(
    name   = "Rebel governance (RG)",
    values = c(
      "No"  = "white",
      "Yes" = "#d73027"
    ),
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "Rebel governance by district",
    subtitle = "Any RG = 1 in estimation sample",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## actgov1: RG = 1 and fullgov = 0 and contestedgov = 0
g_actgov1 <- ggplot(pm) +
  geom_sf(aes(fill = actgov1_lab), color = "grey70", linewidth = 0.05) +
  scale_fill_manual(
    name   = "RG without annulment\n(actgov1)",
    values = c(
      "No"  = "white",
      "Yes" = "#4575b4"
    ),
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "Rebel governance without annulment",
    subtitle = "RebGov = 1 if RG = 1, no 100%/50% annulment",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## fullgov: 100% votes annulled
g_fullgov <- ggplot(pm) +
  geom_sf(aes(fill = fullgov_lab), color = "grey70", linewidth = 0.05) +
  scale_fill_manual(
    name   = "100% votes annulled",
    values = c(
      "No"  = "white",
      "Yes" = "#1a9850"
    ),
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "Districts with 100% annulled votes",
    subtitle = "100% = 1 in estimation sample",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## contestedgov: 50% votes annulled
g_contested <- ggplot(pm) +
  geom_sf(aes(fill = contestedgov_lab), color = "grey70", linewidth = 0.05) +
  scale_fill_manual(
    name   = "50% votes annulled",
    values = c(
      "No"  = "white",
      "Yes" = "#f46d43"
    ),
    na.value = "grey90"
  ) +
  coord_sf() +
  labs(
    title    = "Districts with 50% annulled votes",
    subtitle = "50% = 1 in estimation sample",
    caption  = ""
  ) +
  theme_minimal(base_size = 20) +
  theme(
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    plot.subtitle   = element_text(margin = margin(b = 6)),
    legend.position = "right",
    legend.title    = element_text(face = "bold")
  )

## ---------- Save figures ----------
ggsave("map_diffvs_RGcore.png",   g_diff,      width = 8, height = 8, dpi = 300)
ggsave("map_boycott_RGcore.png",  g_boycott,   width = 8, height = 8, dpi = 300)
ggsave("map_quechuaz_RGcore.png", g_quechuaz,  width = 8, height = 8, dpi = 300)
ggsave("map_RG_uribe.png",        g_RG,        width = 8, height = 8, dpi = 300)
ggsave("map_actgov1_uribe.png",   g_actgov1,   width = 8, height = 8, dpi = 300)
ggsave("map_fullgov_dlC.png",     g_fullgov,   width = 8, height = 8, dpi = 300)
ggsave("map_contested_dlC.png",   g_contested, width = 8, height = 8, dpi = 300)
