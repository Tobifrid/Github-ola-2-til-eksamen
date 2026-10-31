# =====================================================================
# OLA 2 – Opgave 4: Forbrug og forbrugertillidsindikatorer fra DST og DI, samt loops i lister
# =====================================================================
# Opgave 4 bygger på data og modeller fra opgave 2 (forv1_raadata).
# source() kører hele "OLA 2 opgave 2.R" først, så alt det findes, før opgave 4 starter.
# Filen skal ligge i samme mappe som projektet.
source("OLA 2 opgave 2.R", encoding = "UTF-8")                                  # kør opgave 2 først (henter FORV1 og NKN1)
library(scales)      # label_number() til pæne tal på akserne

# ---- Hjælpefunktion ----
# Laver en dato om til et kvartal som tekst, fx 2020-04-01 -> "2020 K2"
kvartal_tekst <- function(dato) paste0(format(dato, "%Y"), " K", (as.numeric(format(dato, "%m")) - 1) %/% 3 + 1)


# =====================================================================
# Opgave 4.1: Illustration af forbrugertillid fra 1996
# =====================================================================
# Månederne laves om til kvartaler: gennemsnittet af de tre måneder for hvert spørgsmål.
# kvartal_dato er første dag i kvartalet, så ggplot kan bruge den som en rigtig dato på x-aksen.
forv1_kvartal <- forv1_raadata |>
  filter(TID >= "1996M01") |>
  mutate(kvartal_dato = as.Date(sprintf("%d-%02d-01", aar, (ceiling(maaned / 3) - 1) * 3 + 1))) |>   # fx 1996-04-01
  group_by(INDIKATOR, kvartal, kvartal_dato) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = INDIKATOR, values_from = value) |>   # ét spørgsmål pr. kolonne
  arrange(kvartal_dato)

names(forv1_kvartal) <- sub(" .*", "", names(forv1_kvartal))   # kun F-nummeret som kolonnenavn, fx "F9"
names(forv1_kvartal)
# "kvartal" "kvartal_dato" "F1" "F10" ... "F9"

# Perioder med kriser (grå) og med gode tider (grønne) til grafen
kriser <- data.frame(
  start  = as.Date(c("2001-03-01", "2007-06-01", "2020-02-01", "2021-10-01", "2024-09-01")),
  slut   = as.Date(c("2003-03-01", "2009-06-01", "2020-07-01", "2023-06-01", "2025-06-01")),
  tekst  = c("IT-boblen", "Finanskrisen", "Covid-19", "Energi- og\ninflationskrise", "Ny amerikansk\npræsident"),
  hoejde = c(22, 22, 22, 16, 22)   # forskellig højde, så teksterne ikke overlapper
)
gode_perioder <- data.frame(
  start  = as.Date(c("1997-01-01", "2005-06-01", "2014-02-01")),
  slut   = as.Date(c("2000-01-01", "2007-06-01", "2016-07-01")),
  tekst  = c("Faldende ledighed\nog god vækst", "Boligpriser der\nsteg voldsomt", "Lav rente og\nstigende boligpriser"),
  hoejde = c(-22, -22, -22)
)

forv1_kvartal |>
  ggplot(aes(x = kvartal_dato, y = F1)) +
  geom_rect(data = kriser, aes(xmin = start, xmax = slut, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey75", alpha = 0.4) +
  geom_rect(data = gode_perioder, aes(xmin = start, xmax = slut, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "lightgreen", alpha = 0.4) +
  geom_text(data = kriser, aes(x = start + (slut - start) / 2, y = hoejde, label = tekst),
            inherit.aes = FALSE, size = 3) +
  geom_text(data = gode_perioder, aes(x = start + (slut - start) / 2, y = hoejde, label = tekst),
            inherit.aes = FALSE, size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 1.08) +
  scale_x_date(date_breaks = "2 years", labels = kvartal_tekst) +
  labs(title = "DST's forbrugertillidsindikator, 1996-i dag", subtitle = "Kvartalsvise værdier",
       x = "Kvartal", y = "DST-FTI", caption = "Kilde: Danmarks Statistik, tabel FORV1.") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Mest optimistiske midt i 2000'erne og i 2014-2016. Mindst optimistiske under Covid-19 og energikrisen.


# =====================================================================
# Opgave 4.2: Gennemsnit af F9 (fordelagtigt at anskaffe større forbrugsgoder?)
# =====================================================================
forv1_fra_2000 <- forv1_kvartal |> filter(kvartal_dato >= as.Date("2000-01-01"))

mean(forv1_fra_2000$F9)
summary(forv1_fra_2000$F9)[c(1, 3, 4, 6)]   # minimum, median, gennemsnit og maksimum
# min -44,43, median -8,05, gennemsnit -10,84 og maks -0,03: aldrig positiv, selv i de bedste kvartaler

forv1_fra_2000 |>
  ggplot(aes(x = kvartal_dato, y = F9)) +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = mean(forv1_fra_2000$F9), colour = "red", linetype = "dashed") +   # gennemsnittet
  annotate("text", x = as.Date("2023-06-01"), y = mean(forv1_fra_2000$F9) + 2,
           label = "Gennemsnit", colour = "red", hjust = 0, size = 3.5) +
  geom_line(linewidth = 1.08) +
  scale_x_date(date_breaks = "2 years", labels = kvartal_tekst) +
  labs(title = "Fordelagtighed ved at anskaffe større forbrugsgoder, 2000-i dag",
       subtitle = "Kvartalsvise værdier med streg for gennemsnittet",
       x = "Kvartal", y = "Nettotal", caption = "Kilde: Danmarks Statistik, tabel FORV1.") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# F9 sammenlignet med DST's forbrugertillidsindikator (F1)
forv1_fra_2000 |>
  ggplot(aes(x = kvartal_dato)) +
  geom_line(aes(y = F1, colour = "Forbrugertillidsindikatoren"), linewidth = 1.08) +
  geom_line(aes(y = F9, colour = "Anskaffelse af forbrugsgoder (fordelagtigt)"), linewidth = 1.08) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_date(date_breaks = "2 years", labels = kvartal_tekst) +
  scale_colour_manual(values = c("Forbrugertillidsindikatoren" = "black",
                                 "Anskaffelse af forbrugsgoder (fordelagtigt)" = "steelblue")) +
  labs(title = "Forbrugertillid vs. holdning til forbrugsgoder", subtitle = "Kvartalsvise værdier, 2000-i dag",
       x = "Kvartal", y = "Nettotal", colour = NULL, caption = "Kilde: Danmarks Statistik, tabel FORV1.") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")
# F9 stiger kun lidt i gode tider, men falder meget i kriser: den virker mest som en pessimisme-indikator


# =====================================================================
# Opgave 4.3: De 15 grupper af forbrug
# =====================================================================
# NAHC021 (år) bruges til "hvad brugte danskerne flest penge på", fordi kædede værdier ikke kan lægges sammen
# NKHC021 (kvartal) bruges til ændringen fra ét kvartal til et andet
forbrug_grupper_aar <- dst_get_data(
  table = "NAHC021",
  query = list(FORMAAAL = "*", PRISENHED = "2020-priser, kædede værdier", Tid = "*"),
  lang = "da",
  parse_dst_tid = FALSE
) |>
  mutate(FORMAAAL = substring(FORMAAAL, 5)) |>   # fjern koden foran navnet på gruppen
  select(FORMAAAL, TID, mio_kr = value)

forbrug_grupper_kvartal <- dst_get_data(
  table = "NKHC021",
  query = list(FORMAAAL = "*", PRISENHED = "2020-priser, kædede værdier", "SÆSON" = "Sæsonkorrigeret", Tid = "*"),
  lang = "da",
  parse_dst_tid = FALSE
) |>
  mutate(FORMAAAL = substring(FORMAAAL, 5)) |>
  select(FORMAAAL, TID, mio_kr = value)

# Hvad brugte danskerne flest penge på i 2025?
forbrug_grupper_aar |>
  filter(TID == "2025", FORMAAAL != "I alt") |>
  ggplot(aes(x = reorder(FORMAAAL, mio_kr), y = mio_kr / 1000)) +   # reorder sorterer søjlerne efter størrelse
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(title = "Danskerne brugte flest penge på boligbenyttelse i 2025",
       subtitle = "Husholdningernes forbrug fordelt på formål - Mia. kr., kædede 2020-priser",
       x = NULL, y = "Mia. kr.", caption = "Kilde: Danmarks Statistik, tabel NAHC021.") +
  theme_minimal()

# Hvilken gruppe steg mest fra 2023K2 til 2026K2?
aendring_i_forbrug <- forbrug_grupper_kvartal |>
  filter(TID %in% c("2023K2", "2026K2"), FORMAAAL != "I alt") |>
  pivot_wider(names_from = TID, values_from = mio_kr) |>   # én kolonne pr. kvartal
  mutate(aendring_procent = (`2026K2` / `2023K2` - 1) * 100)   # backticks, fordi kolonnenavnet starter med et tal

aendring_i_forbrug |>
  ggplot(aes(x = reorder(FORMAAAL, aendring_procent), y = aendring_procent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = 'Gruppen af forbruget der steg mest fra 2023K2\ntil 2026K2 er "Køb af køretøjer"',
       subtitle = "Husholdningernes forbrug fordelt på formål: ændring 2023K2-2026K2.\nProcentvis ændring i forbrug, kædede 2020-priser.",
       x = NULL, y = "Ændring i forbrug (%)", caption = "Kilde: Danmarks Statistik, tabel NKHC021.") +
  theme_minimal()
# Køb af køretøjer steg ca. 49 %. Fødevarer faldt mest.


# =====================================================================
# Opgave 4.4: 30 simple lineære regressioner (15 grupper x 2 indikatorer)
# =====================================================================
# DI's indikator for hvert kvartal: gennemsnittet af F2, F4, F9 og F10
forv1_kvartal <- forv1_kvartal |>
  mutate(DI_tillid = (F2 + F4 + F9 + F10) / 4)

# Én kolonne pr. forbrugsgruppe og én række pr. kvartal fra 2000K1, sat sammen med de to indikatorer
regressions_data <- forbrug_grupper_kvartal |>
  filter(TID >= "2000K1") |>
  pivot_wider(names_from = FORMAAAL, values_from = mio_kr) |>
  inner_join(forv1_kvartal |> select(kvartal, F1, DI_tillid), by = c("TID" = "kvartal"))

forbrugsgrupper <- setdiff(names(regressions_data), c("TID", "I alt", "F1", "DI_tillid"))   # alle kolonner undtagen disse
length(forbrugsgrupper)
# 15 grupper

# Loopet laver 2 regressioner for hver gruppe og gemmer begge summaries i en liste med gruppens navn
regressions_resultater <- list()
for (gruppe in forbrugsgrupper) {                   # loop: gruppe for gruppe
  forbrug <- regressions_data[[gruppe]]              # forbruget i gruppen er y
  regressions_resultater[[gruppe]] <- list(
    DST_lm = summary(lm(forbrug ~ regressions_data$F1)),       # x = DST's indikator
    DI_lm  = summary(lm(forbrug ~ regressions_data$DI_tillid))    # x = DI's indikator
  )
}
length(regressions_resultater)
# 15 lister med 2 summaries hver = 30 regressioner

# Træk R2 ud af alle summaries
forklaringsgrader <- data.frame(
  gruppe = names(regressions_resultater),
  DST_R2 = sapply(regressions_resultater, function(resultat) resultat$DST_lm$r.squared),
  DI_R2  = sapply(regressions_resultater, function(resultat) resultat$DI_lm$r.squared),
  row.names = NULL
) |>
  arrange(desc(DST_R2))
forklaringsgrader
# Højest: Medicin (0,28), Beklædning (0,27) og Boligbenyttelse (0,23). DST slår DI i næsten alle grupper.

forklaringsgrader |>
  pivot_longer(c(DST_R2, DI_R2), names_to = "Indikator", values_to = "R2") |>   # én række pr. gruppe og indikator
  mutate(Indikator = ifelse(Indikator == "DST_R2", "DST-FTI", "DI-FTI"),
         gruppe    = factor(gruppe, levels = rev(forklaringsgrader$gruppe))) |>   # samme rækkefølge som tabellen
  ggplot(aes(x = gruppe, y = R2, fill = Indikator)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = c("DST-FTI" = "steelblue", "DI-FTI" = "grey")) +
  labs(title = "Forklaringsgrad (R²) for DST-FTI vs. DI-FTI",
       subtitle = "Simple lineære regressioner mod de 15 forbrugsgrupper",
       x = NULL, y = "Forklaringsgrad (R²)", fill = NULL,
       caption = "Kilde: Danmarks Statistik, tabel NKHC021 og FORV1, 2000K1 - 2026K2.") +
  theme_bw()