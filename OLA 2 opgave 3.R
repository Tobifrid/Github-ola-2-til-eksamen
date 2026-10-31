# =====================================================================
# OLA 2 – Opgave 3: Optimeringsalgoritme, forudsigelser og forklaringsgrad
# =====================================================================
# Opgave 3 bygger på data og modeller fra opgave 2 (model_data, model_di og model_dst).
# source() kører hele "OLA 2 opgave 2.R" først, så alt det findes, før opgave 3 starter.
# Filen skal ligge i samme mappe som projektet.
source("OLA 2 opgave 2.R", encoding = "UTF-8")                                  # kør opgave 2 først (henter FORV1 og NKN1)


# =====================================================================
# Opgave 3.1: Modellernes forudsigelser (beregnet i hånden)
# =====================================================================
coef(model_di)
coef(model_dst)
# DI: skæring 2,24 og hældning 0,19. DST: skæring 1,42 og hældning 0,16.

# Estimeret vækst = skæring + hældning * indikator. Residual = faktisk vækst - estimeret vækst
model_data <- model_data |>
  mutate(estimeret_di  = coef(model_di)[1]  + coef(model_di)[2]  * DI_tillid,
         estimeret_dst = coef(model_dst)[1] + coef(model_dst)[2] * DST_tillid,
         residual_di   = aarlig_realvaekst - estimeret_di,
         residual_dst  = aarlig_realvaekst - estimeret_dst)
# det samme kan fås med fitted(model_di) og residuals(model_di)


# =====================================================================
# Opgave 3.2: Residualer
# =====================================================================
# Residualer mod de estimerede værdier for hver model
model_data |>
  ggplot(aes(x = estimeret_di, y = residual_di)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residualer vs. estimerede værdier - DI-FTI",
       x = "Estimeret årlig realvækst", y = "Residual") +
  theme_minimal()

model_data |>
  ggplot(aes(x = estimeret_dst, y = residual_dst)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residualer vs. estimerede værdier - DST-FTI",
       x = "Estimeret årlig realvækst", y = "Residual") +
  theme_minimal()

# Residualer over tid for begge modeller i samme graf
model_data |>
  ggplot(aes(x = TID)) +
  geom_point(aes(y = residual_di,  colour = "DI-FTI")) +
  geom_point(aes(y = residual_dst, colour = "DST-FTI")) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_discrete(breaks = model_data$TID[seq(1, nrow(model_data), by = 4)]) +   # vis kun hvert 4. kvartal på aksen
  labs(title    = "Modellens præcision varierer over tid",
       subtitle = "I nogle perioder ligger estimaterne tæt på den faktiske realvækst, mens de\ni andre perioder afviger markant mere.",
       x = "Kvartal", y = "Residualer", colour = "Model",
       caption = "Kilde: Egen tilvirkning efter data fra DST") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Over 0: modellen ramte for lavt. Under 0: modellen ramte for højt.
# De største fejl ses omkring 2008-2009 og 2020-2023.


# =====================================================================
# Opgave 3.3: RSS og TSS
# =====================================================================
RSS_di  <- sum(model_data$residual_di^2)    # den variation, DI-modellen ikke kan forklare
RSS_dst <- sum(model_data$residual_dst^2)   # den variation, DST-modellen ikke kan forklare
TSS     <- sum((model_data$aarlig_realvaekst - mean(model_data$aarlig_realvaekst))^2)   # den samlede variation i væksten

RSS_di
RSS_dst
TSS
# RSS_di 499,20, RSS_dst 590,25 og TSS 797,22.
# TSS er den samme for begge, fordi det er den samme vækst, der skal forklares.


# =====================================================================
# Opgave 3.4: Forklaringsgraden
# =====================================================================
# R2 = 1 - RSS / TSS: den andel af variationen, som modellen forklarer
R2_di  <- 1 - RSS_di  / TSS
R2_dst <- 1 - RSS_dst / TSS
R2_di
R2_dst
# DI: 0,37 og DST: 0,26 – det samme som summary(model)$r.squared i opgave 2.1