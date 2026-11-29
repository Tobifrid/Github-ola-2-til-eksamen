# =====================================================================
# OLA 2 – Opgave 3: Optimeringsalgoritme, forudsigelser og forklaringsgrad
# =====================================================================
# Opgave 3 bygger på data og modeller fra opgave 2 (model_data, model_di og model_dst).
# source() kører hele opgave 2 først, så alt det findes, før opgave 3 starter.
source("OLA 2 opgave 2.R", encoding = "UTF-8")              # kør opgave 2 først (henter FORV1 og NKN1)


# =====================================================================
# Opgave 3.1: Modellernes forudsigelser (beregnet i hånden)
# =====================================================================
coef(model_di)
coef(model_dst)
# DI: skæring 2,25 og hældning 0,18. DST: skæring 1,44 og hældning 0,15.
# Hældningen 0,18 betyder: 1 point højere DI-FTI giver 0,18 procentpoint højere årlig realvækst.

# Estimeret vækst: y-hat = skæring + hældning * x
model_data <- model_data |>
  mutate(estimeret_di  = coef(model_di)[1]  + coef(model_di)[2]  * DI_tillid,
         estimeret_dst = coef(model_dst)[1] + coef(model_dst)[2] * DST_tillid)

all.equal(unname(model_data$estimeret_di), unname(fitted(model_di)))
# TRUE: mine håndberegnede værdier er de samme, som R selv har regnet (fitted)


# =====================================================================
# Opgave 3.2: Residualer
# =====================================================================
# Residual = faktisk vækst - estimeret vækst (e = y - y-hat)
model_data <- model_data |>
  mutate(residual_di  = aarlig_realvaekst - estimeret_di,
         residual_dst = aarlig_realvaekst - estimeret_dst)

all.equal(unname(model_data$residual_di), unname(residuals(model_di)))
# TRUE

# Residualer mod de estimerede værdier: begge modeller i én figur (pivot_longer = én række pr. model)
model_data |>
  select(TID, estimeret_di, estimeret_dst, residual_di, residual_dst) |>
  pivot_longer(-TID, names_to = c(".value", "model"), names_sep = "_") |>   # giver kolonnerne estimeret, residual og model
  mutate(model = ifelse(model == "di", "DI-FTI", "DST-FTI")) |>
  ggplot(aes(x = estimeret, y = residual)) +
  geom_point(colour = "steelblue") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ model) +                                                    # ét panel pr. model
  labs(title    = "DI-modellens fejl er lidt mindre end DST-modellens (RSS 500 mod 592)",
       subtitle = "Residual (faktisk minus estimeret årlig realvækst) mod estimeret årlig realvækst",
       x = "Estimeret årlig realvækst (%)", y = "Residual (procentpoint)",
       caption = paste0("Kilde: Danmarks Statistik, tabel NKN1 og FORV1, ", min(model_data$TID), "-", max(model_data$TID))) +
  theme_minimal()

# Residualer over tid for begge modeller i samme graf
model_data |>
  ggplot(aes(x = TID)) +
  geom_point(aes(y = residual_di,  colour = "DI-FTI")) +
  geom_point(aes(y = residual_dst, colour = "DST-FTI")) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_discrete(breaks = model_data$TID[seq(1, nrow(model_data), by = 4)]) +   # vis kun hvert 4. kvartal på aksen
  labs(title    = "Modellens fejl ligger i klumper: størst i finanskrisen og efter Corona",
       subtitle = "Residualer for DI- og DST-modellen pr. kvartal",
       x = "Kvartal", y = "Residual (procentpoint)", colour = "Model",
       caption = "Kilde: Danmarks Statistik, tabel NKN1 og FORV1") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Over 0: modellen ramte for lavt. Under 0: modellen ramte for højt.
# De største fejl ses omkring 2008-2009 og 2020-2023. Fejlene ligger i klumper over tid,
# dvs. de hænger sammen fra kvartal til kvartal. Det tyder på, at modellen mangler forklarende variable.


# =====================================================================
# Opgave 3.3: RSS og TSS
# =====================================================================
RSS_di  <- sum(model_data$residual_di^2)    # den variation, DI-modellen ikke kan forklare
RSS_dst <- sum(model_data$residual_dst^2)   # den variation, DST-modellen ikke kan forklare
TSS     <- sum((model_data$aarlig_realvaekst - mean(model_data$aarlig_realvaekst))^2)   # den samlede variation i væksten

RSS_di
RSS_dst
TSS
# RSS_di 499,64, RSS_dst 592,46 og TSS 796,03.
# TSS er den samme for begge, fordi det er den samme vækst (y), der skal forklares.
# Lavest RSS = bedst, fordi modellen så efterlader mindst uforklaret variation.


# =====================================================================
# Opgave 3.4: Forklaringsgraden
# =====================================================================
# R2 = 1 - RSS / TSS: den andel af variationen, som modellen forklarer
R2_di  <- 1 - RSS_di  / TSS
R2_dst <- 1 - RSS_dst / TSS
R2_di
R2_dst
# DI: 0,37 og DST: 0,26

all.equal(R2_di, summary(model_di)$r.squared)
# TRUE: det samme som summary(model)$r.squared i opgave 2.1
