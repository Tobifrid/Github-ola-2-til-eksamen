# =====================================================================
# OLA 2 – Opgave 2: Forbrugertillidsindikatorer og fremtidig vækst i husholdningernes forbrugsudgift
# =====================================================================
# Opgave 2 står for sig selv: den henter FORV1 og NKN1 fra DST via API'et (dkstat).
# Opgave 3 og 4 bygger videre på den med source("OLA 2 opgave 2.R").

library(dkstat)
library(tidyverse)   # indeholder dplyr (filter, mutate, group_by ...), tidyr (pivot_wider) og ggplot2


# =====================================================================
# Opgave 2.1: Opdatering af DI's forbrugertillidsindikator
# =====================================================================
# Y = den årlige realvækst i husholdningernes forbrug (NKN1, P.31)
# X = DI's forbrugertillidsindikator (gennemsnit af F2, F4, F9 og F10) eller DST's (F1)
# DI's fire spørgsmål står i Boks 1 i artiklen "Forbruget fortsætter fremgangen i 2016":
#   F2  Familiens økonomiske situation i dag sammenlignet med for et år siden
#   F4  Danmarks økonomiske situation i dag sammenlignet med for et år siden
#   F9  Fordelagtigt at anskaffe større forbrugsgoder nu?
#   F10 Hvor meget vil familien bruge på større forbrugsgoder de næste 12 måneder?

# ---- FORV1: hent alle spørgsmål én gang (bruges også i opgave 4) ----
forv1_raadata <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = "*", Tid = "*"),   # "*" = alle spørgsmål og alle måneder
  lang = "da",
  parse_dst_tid = FALSE                       # behold tiden som tekst, fx "2026M07"
) |>
  mutate(aar     = as.numeric(substr(TID, 1, 4)),
         maaned  = as.numeric(substr(TID, 6, 7)),
         kvartal = paste0(aar, "K", ceiling(maaned / 3)))   # måned 1-3 = K1, 4-6 = K2 osv., fx "2026K3"

forv1_raadata |> filter(grepl("^F2 |^F4 |^F9 |^F10 ", INDIKATOR)) |> distinct(INDIKATOR)
# tjek: skal give præcis 4 spørgsmål. ^ = starter med, og mellemrummet gør, at F10 ikke tæller som F1

# DI's indikator: gennemsnittet af F2, F4, F9 og F10 i alle kvartalets måneder
di_tillid_kvartal <- forv1_raadata |>
  filter(grepl("^F2 |^F4 |^F9 |^F10 ", INDIKATOR)) |>
  group_by(kvartal) |>
  summarise(DI_tillid      = mean(value),
            antal_maaneder = n() / 4) |>     # 4 spørgsmål pr. måned, så n() / 4 = antal måneder
  rename(TID = kvartal)

# DST's indikator (F1): den er allerede beregnet af DST, så jeg tager bare gennemsnittet pr. kvartal
dst_tillid_kvartal <- forv1_raadata |>
  filter(grepl("Forbrugertillidsindikatoren", INDIKATOR)) |>
  group_by(kvartal) |>
  summarise(DST_tillid = mean(value)) |>
  rename(TID = kvartal)

tail(di_tillid_kvartal, 3)
# det sidste kvartal har måske kun 1 eller 2 måneder. Det er ok til en forudsigelse, men skal nævnes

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
# Kædede værdier = faste priser, så væksten er REAL (uden inflation). lag(4) fjerner sæsonen.

# ---- Saml væksten og begge indikatorer i én tabel, fra 2000K1 til seneste kvartal ----
model_data <- NKN1 |>
  select(TID, aarlig_realvaekst) |>
  inner_join(di_tillid_kvartal,  by = "TID") |>   # inner_join beholder kun kvartaler, der findes i begge
  inner_join(dst_tillid_kvartal, by = "TID") |>
  filter(TID >= "2000K1")                         # DI's artikel starter også i 2000K1
range(model_data$TID)
# fra "2000K1" til seneste kvartal med forbrugstal

# ---- De to modeller for hele perioden (bruges i 2.2 og opgave 3) ----
model_di  <- lm(aarlig_realvaekst ~ DI_tillid,  data = model_data)
model_dst <- lm(aarlig_realvaekst ~ DST_tillid, data = model_data)
summary(model_di)
summary(model_dst)

# ---- Er DI-FTI fortsat bedre? Samme beregning for to perioder i et loop ----
perioder <- data.frame(navn  = c("DI's periode", "Hele perioden"),
                       start = c("2000K1", "2000K1"),
                       slut  = c("2016K2", max(model_data$TID)))

sammenligning <- data.frame()                                   # tom beholder, før loopet
for (i in 1:nrow(perioder)) {                                   # én runde pr. periode
  data_periode <- model_data |> filter(TID >= perioder$start[i], TID <= perioder$slut[i])
  for (indikator in c("DI_tillid", "DST_tillid")) {             # og én runde pr. indikator
    x <- data_periode[[indikator]]                              # [[ ]] henter kolonnen med det navn, der står i indikator
    y <- data_periode$aarlig_realvaekst
    sammenligning <- bind_rows(sammenligning, data.frame(
      Periode         = paste0(perioder$navn[i], " (", perioder$start[i], "-", perioder$slut[i], ")"),
      Indikator       = indikator,
      Korrelation     = cor(x, y),
      Forklaringsgrad = summary(lm(y ~ x))$r.squared            # i simpel regression er R2 = korrelation^2
    ))
  }
}
sammenligning
# Hele perioden: DI-FTI r = 0,61 og R2 = 0,37. DST-FTI r = 0,51 og R2 = 0,26.
# DI's artikel (2000K1-2016K2): DI-FTI R2 = 0,54 og FTI R2 = 0,42. Med vores data samme periode: 0,44 og 0,32.
# DI-FTI er fortsat bedst, men begge forklarer mindre end i 2016. Corona og energikrisen
# gav store udsving i forbruget, som tilliden ikke fangede (butikkerne var lukket).


# =====================================================================
# Opgave 2.2: Forudsig den årlige realvækst i det næste kvartal
# =====================================================================
sidste_kvartal_med_forbrug <- max(NKN1$TID)              # seneste kvartal med forbrugstal, fx "2026K2"
sidste_kvartal_med_forbrug

# Det næste kvartal: det første kvartal, hvor der er tillidstal, men endnu ikke forbrugstal
di_naeste  <- di_tillid_kvartal  |> filter(TID > sidste_kvartal_med_forbrug) |> head(1)
dst_naeste <- dst_tillid_kvartal |> filter(TID > sidste_kvartal_med_forbrug) |> head(1)
di_naeste    # kvartal, DI-FTI og antal måneder

predict(model_di,  newdata = di_naeste,  interval = "prediction")   # newdata skal have en kolonne, der hedder DI_tillid
predict(model_dst, newdata = dst_naeste, interval = "prediction")
# fit = forudsigelsen, lwr og upr = 95 %-forudsigelsesintervallet
# 2026K4: DI -0,76 % (-5,13 til 3,62). DST -1,36 % (-6,17 til 3,46). (kørt 7. december 2026 med oktober og november)
# Forudsigelsesinterval og ikke konfidensinterval: vi forudsiger ÉT kvartal, så fejlleddet skal med.


# =====================================================================
# Opgave 2.3 og 2.4: Salg resten af året og prognoser fra DI og Nationalbanken
# =====================================================================
# 2.3: Begge modeller peger på en svagt negativ realvækst i 4. kvartal 2026, men intervallerne
#      er brede og dækker både fald og vækst. Forbruget har vokset siden 2. kvartal 2024,
#      og modellen bruger kun forbrugertilliden, som forklarer ca. en tredjedel af variationen.
#      Så jeg ville ikke være bekymret for salget ud fra modellen alene.
# 2.4: DI (maj 2026) forventer 1,8 % og Nationalbanken (marts 2026) 1,9 % for hele 2026.
#      Begge er højere end mine kvartalsvise estimater, men de gælder hele året og bygger
#      på flere oplysninger end forbrugertilliden (løn, beskæftigelse, renter).


# ---- Ekstra til opgave 2.1: rammer modellerne kvartaler, de ikke har set? (leave-one-out) ----
# Ét kvartal tages ud ad gangen. Modellen laves på resten og forudsiger det udtagne kvartal.
loo_rmse <- c()                                                  # tom vektor, før loopet
for (indikator in c("DI_tillid", "DST_tillid")) {               # én runde pr. indikator
  x    <- model_data[[indikator]]
  y    <- model_data$aarlig_realvaekst
  fejl <- c()
  for (k in 1:length(y)) {                                       # ét kvartal ad gangen
    model   <- lm(y[-k] ~ x[-k])                                 # modellen laves uden kvartal k
    gaet    <- coef(model)[1] + coef(model)[2] * x[k]            # forudsig kvartal k: b0 + b1 * x
    fejl[k] <- y[k] - gaet                                       # hvor langt ved siden af
  }
  loo_rmse[indikator] <- sqrt(mean(fejl^2))                      # typisk fejl i procentpoint
}
round(loo_rmse, 2)
# DI-FTI 2,21 og DST-FTI 2,41 procentpoint (kørt 7. december 2026): DI-FTI rammer også bedst på kvartaler, den ikke har set.
