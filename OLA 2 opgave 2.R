# =====================================================================
# OLA 2 – Opgave 2: Forbrugertillidsindikatorer og fremtidig vækst i husholdningernes forbrugsudgift
# =====================================================================
# Opgave 2 står for sig selv: den henter FORV1 og NKN1 fra DST.
# Opgave 3 og 4 bygger videre på den med source("OLA 2 opgave 2.R").

library(dkstat)
library(tidyverse)   # indeholder dplyr (filter, mutate, group_by ...), tidyr (pivot_wider) og ggplot2


# =====================================================================
# Opgave 2.1: Opdatering af DI's forbrugertillidsindikator
# =====================================================================
# Y = den årlige realvækst i husholdningernes forbrug (NKN1, P.31)
# X = DI's forbrugertillidsindikator (F2, F4, F9, F10) og DST's forbrugertillidsindikator (F1)

# ---- FORV1: hent alle spørgsmål én gang (bruges også i opgave 4) ----
forv1_raadata <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),   # "*" = alle spørgsmål og alle måneder
  lang = "da",
  parse_dst_tid = FALSE                       # behold tiden som tekst, fx "2026M07"
) |>
  mutate(aar     = as.numeric(substr(TID, 1, 4)),
         maaned  = as.numeric(substr(TID, 6, 7)),
         kvartal = paste0(aar, "K", ceiling(maaned / 3)))   # fx "2026K3"

# DI's indikator: gennemsnittet af F2, F4, F9 og F10 i alle kvartalets måneder
di_tillid_kvartal <- forv1_raadata |>
  filter(grepl("^F2 |^F4 |^F9 |^F10 ", INDIKATOR)) |>   # ^ = starter med, mellemrummet gør at F10 ikke tæller som F1
  group_by(kvartal) |>
  summarise(DI_tillid = mean(value)) |>
  rename(TID = kvartal)

forv1_raadata |> filter(grepl("^F2 |^F4 |^F9 |^F10 ", INDIKATOR)) |> distinct(INDIKATOR)
# tjek: skal give præcis 4 spørgsmål

# DST's indikator: den er allerede beregnet af DST, så jeg tager bare gennemsnittet pr. kvartal
dst_tillid_kvartal <- forv1_raadata |>
  filter(grepl("Forbrugertillidsindikatoren", INDIKATOR)) |>
  group_by(kvartal) |>
  summarise(DST_tillid = mean(value)) |>
  rename(TID = kvartal)

# ---- NKN1: husholdningernes forbrug og den årlige realvækst ----
NKN1 <- dst_get_data(
  table = "NKN1",
  query = list(
    TRANSAKT  = "P.31 Husholdningernes forbrugsudgifter",
    PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
    "SÆSON"   = "Sæsonkorrigeret",
    Tid       = "*"
  ),
  lang = "da",
  parse_dst_tid = FALSE
) |>
  arrange(TID) |>                                                  # sorter efter tid, så lag() rammer samme kvartal året før
  mutate(aarlig_realvaekst = (value / lag(value, 4) - 1) * 100)    # vækst ift. samme kvartal året før i procent

# ---- Saml væksten og begge indikatorer i én tabel, fra 2000K1 til seneste kvartal ----
model_data <- NKN1 |>
  select(TID, aarlig_realvaekst) |>
  inner_join(di_tillid_kvartal,  by = "TID") |>   # inner_join beholder kun kvartaler, der findes i begge
  inner_join(dst_tillid_kvartal, by = "TID") |>
  filter(TID >= "2000K1")                      # inner_join har allerede fjernet kvartaler uden forbrugstal
range(model_data$TID)
# fra "2000K1" til seneste kvartal med forbrugstal (nu "2026K2")

# ---- Korrelation og forklaringsgrad for begge indikatorer ----
model_di  <- lm(aarlig_realvaekst ~ DI_tillid,  data = model_data)
model_dst <- lm(aarlig_realvaekst ~ DST_tillid, data = model_data)

sammenligning <- data.frame(
  Indikator       = c("DI-FTI", "DST-FTI"),
  Korrelation     = c(cor(model_data$DI_tillid,  model_data$aarlig_realvaekst),
                      cor(model_data$DST_tillid, model_data$aarlig_realvaekst)),
  Forklaringsgrad = c(summary(model_di)$r.squared, summary(model_dst)$r.squared)
)
sammenligning
# DI-FTI: korrelation 0,61 og R2 37,4 %. DST-FTI: korrelation 0,51 og R2 26,0 %.
# DI's indikator har stadig den stærkeste sammenhæng med forbruget, men begge er faldet
# ift. DI's tal fra 2016 (DI-FTI: r = 0,73 og R2 = 0,54. FTI: r = 0,65 og R2 = 0,42).


# =====================================================================
# Opgave 2.2: Forudsig den årlige realvækst i det næste kvartal
# =====================================================================
sidste_kvartal_med_forbrug <- max(NKN1$TID)                                      # seneste kvartal med forbrugstal, fx "2026K2"
sidste_kvartal_med_forbrug

di_nye_kvartaler  <- di_tillid_kvartal  |> filter(TID > sidste_kvartal_med_forbrug)  # kvartaler med tillid, men uden forbrugstal
dst_nye_kvartaler <- dst_tillid_kvartal |> filter(TID > sidste_kvartal_med_forbrug)

predict(model_di,  newdata = di_nye_kvartaler,  interval = "prediction")
predict(model_dst, newdata = dst_nye_kvartaler, interval = "prediction")
# fit = forudsigelsen, lwr og upr = det 95 %-forudsigelsesinterval
# nu: række 1 = 2026K3 (juli-september) og række 2 = 2026K4 (kun oktober). Til eksamen: 2026K4
# 2026K3: DI -0,24 % (-4,62 til 4,14). DST -0,74 % (-5,53 til 4,06). Bygger på hele 3. kvartal.


# =====================================================================
# Opgave 2.3 og 2.4: Salg resten af året og prognoser fra DI og Nationalbanken
# =====================================================================
# 2.3: Begge modeller peger på en svagt negativ realvækst i 3. kvartal 2026, men intervallerne
#      er brede og dækker både fald og vækst. Forbruget har vokset siden 2. kvartal 2024,
#      og modellen bruger kun forbrugertilliden som forklarende variabel. Så jeg ville ikke
#      være bekymret ud fra modellen alene.
# 2.4: DI (maj 2026) forventer 1,8 % og Nationalbanken (marts 2026) 1,9 % for hele 2026.
#      Begge er højere end mine kvartalsvise estimater, men de gælder hele året og bygger
#      på flere oplysninger end forbrugertilliden.