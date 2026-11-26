# =====================================================================
# OLA 2 – Opgave 5: Eurostat og API
# =====================================================================
# Opgave 5 står helt for sig selv: den henter data fra Eurostat og bruger ikke de andre opgaver.

library(tidyverse)   # dplyr, tidyr og ggplot2
library(scales)      # label_number() til pæne tal på akserne
library(eurostat)    # get_eurostat() henter data via Eurostats API

# ---- Hjælpefunktion ----
# Laver en dato om til et kvartal som tekst, fx 2020-04-01 -> "2020 K2"
kvartal_tekst <- function(dato) paste0(format(dato, "%Y"), " K", (as.numeric(format(dato, "%m")) - 1) %/% 3 + 1)


# =====================================================================
# Opgave 5.1: Kvartalsvis årlig realvækst for en række Eurolande
# =====================================================================
source("00_vaelg_lande.R")   # laver vektoren "lande" med landekoderne: DK, BE, NL, SE, AT, DE, FR, IT, ES

# Sådan fandt jeg tabellen og koderne i Eurostat
eurostat_soegning <- search_eurostat("Household final consumption expenditure", type = "dataset")
eurostat_soegning[, c("code", "title")]
# tabellen hedder namq_10_fcs
get_eurostat_dic("na_item") |> filter(code_name == "P31_S14")         # husholdningernes forbrugsudgift
get_eurostat_dic("unit")    |> filter(code_name == "CLV20_MEUR")      # kædede 2020-priser i mio. euro

# Data hentes via Eurostats API: husholdningernes forbrug, kædede 2020-priser, sæsonkorrigeret.
# tryCatch: hvis API'et giver en fejl (fx ingen net), læses den gemte csv-fil i stedet.
eurostat_data <- tryCatch(
  get_eurostat("namq_10_fcs",
               filters = list(geo = lande, na_item = "P31_S14", unit = "CLV20_MEUR", s_adj = "SCA"),
               time_format = "date"),                                  # time bliver en rigtig dato, fx 2020-04-01
  error = function(fejl) read.csv("Eurostat_namq_10_fcs.csv") |> mutate(time = as.Date(time))
)
# write.csv(eurostat_data, "Eurostat_namq_10_fcs.csv", row.names = FALSE)   # sådan blev filen gemt
table(eurostat_data$geo)
# 194 kvartaler for hvert af de 9 lande (1978-2026)

# Landenavne til visning (koden er nøglen, navnet bruges kun i tabeller og grafer)
landekoder <- read.csv2("Landekoder.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
landekoder$TITEL[landekoder$KODE == "NL"] <- "Holland"
iso_kode   <- function(kode) ifelse(kode == "EL", "GR", ifelse(kode == "UK", "GB", kode))   # Eurostat bruger EL og UK
landenavn  <- setNames(landekoder$TITEL[match(iso_kode(lande), landekoder$KODE)], lande)
land_med_kode <- function(kode) paste0(kode, " - ", landenavn[kode])   # fx "DK - Danmark"

# Årlig realvækst: ændringen i forhold til samme kvartal året før, for hvert land for sig
eurostat_vaekst <- eurostat_data |>
  group_by(geo) |>                                                         # uden group_by ville lag() tage tal fra forrige land
  arrange(time, .by_group = TRUE) |>                                       # sorter efter tid inden for hvert land
  mutate(aarlig_realvaekst = (values / lag(values, 4) - 1) * 100) |>      # lag(…, 4) = samme kvartal året før
  ungroup() |>
  filter(time >= as.Date("2000-01-01"))

# Seneste kvartal, hvor alle landene har tal
sidste_kvartal_pr_land <- eurostat_vaekst |>
  filter(!is.na(aarlig_realvaekst)) |>
  group_by(geo) |>
  summarise(sidste = max(time))
seneste_kvartal <- min(sidste_kvartal_pr_land$sidste)

eurostat_vaekst <- eurostat_vaekst |> filter(time <= seneste_kvartal)
kvartal_tekst(range(eurostat_vaekst$time))
# "2000 K1" "2026 K2": 106 kvartaler pr. land

# Én lille graf pr. land, alle med samme y-akse
eurostat_vaekst |>
  mutate(land = land_med_kode(geo)) |>
  ggplot(aes(x = time, y = aarlig_realvaekst)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_line(colour = "steelblue") +
  facet_wrap(~ land, ncol = 3) +                       # ét panel pr. land, samme akse, så de kan sammenlignes
  labs(title    = "Coronakrisen giver de største udsving, størst i Spanien (-29 % og +27 %)",
       subtitle = "Årlig realvækst i husholdningernes forbrug (%, ift. samme kvartal året før), 2000K1-2026K2",
       x = NULL, y = "Årlig realvækst (%)",
       caption = "Kilde: Eurostat, tabel namq_10_fcs (kædede 2020-priser, sæsonkorrigeret)") +
  theme_minimal()


# =====================================================================
# Opgave 5.2: Højeste gennemsnitlige kvartalsvise årlige realvækst
# =====================================================================
gennemsnit_pr_land <- eurostat_vaekst |>
  group_by(geo) |>
  summarise(gennemsnit = mean(aarlig_realvaekst)) |>
  arrange(desc(gennemsnit))
gennemsnit_pr_land
# Sverige 2,22 %, Spanien 1,60 %, Frankrig og Danmark 1,39 % ... Italien laveste med 0,39 %

gennemsnit_pr_land |>
  mutate(land = factor(land_med_kode(geo), levels = rev(land_med_kode(geo)))) |>   # højeste øverst
  ggplot(aes(x = land, y = gennemsnit, fill = geo == gennemsnit_pr_land$geo[1])) + # det højeste land får mørk farve
  geom_col(width = 0.7) +
  geom_text(aes(label = format(round(gennemsnit, 2), decimal.mark = ",")), hjust = -0.2) +   # tallet ved søjlen
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#08519C", "FALSE" = "#9ECAE1")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title    = paste0(landenavn[gennemsnit_pr_land$geo[1]], " har haft den højeste gennemsnitlige forbrugsvækst siden 2000"),
       subtitle = "Gennemsnitlig årlig realvækst i husholdningernes forbrug pr. kvartal, 2000K1-2026K2",
       x = NULL, y = "Gennemsnitlig årlig realvækst (%)",
       caption = "Kilde: Eurostat, tabel namq_10_fcs") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))


# =====================================================================
# Opgave 5.3: Coronakrisen som outlier
# =====================================================================
# Coronakrisen = 2020K1 til 2021K4 for alle lande: faldet i 2020 og genopretningen i 2021.
# Begge år skal fjernes, fordi væksten i 2021 er kunstigt høj, når den sammenlignes med det lave 2020
# (basiseffekt). Fjerner man kun 2020, bliver gennemsnittet for højt.
effekt_af_corona <- eurostat_vaekst |>
  mutate(corona = time >= as.Date("2020-01-01") & time <= as.Date("2021-10-01")) |>   # TRUE i de 8 Coronakvartaler
  group_by(geo) |>
  summarise(med_corona  = mean(aarlig_realvaekst),                 # gennemsnit med alle kvartaler
            uden_corona = mean(aarlig_realvaekst[!corona])) |>     # gennemsnit uden Coronakvartalerne
  mutate(forskel = uden_corona - med_corona,                       # hvor meget Corona trak gennemsnittet ned
         land    = landenavn[geo]) |>
  arrange(desc(forskel))
effekt_af_corona
# Spanien: størst effekt, +0,38 procentpoint (fra 1,60 til 1,98 %). Østrig +0,34.
# Danmark: næsten ingen effekt (-0,03), fordi faldet og genopretningen næsten går lige op.
# OBS: Østrig, Tyskland og Holland har deres højeste vækst i 2022K1 (basiseffekt efter nedlukningen
# i vinteren 2020/21), som ligger uden for perioden. En fast periode for alle lande er en forenkling.

effekt_af_corona |>
  pivot_longer(c(med_corona, uden_corona), names_to = "type", values_to = "gennemsnit") |>
  mutate(type = ifelse(type == "med_corona", "Med Corona", "Uden Corona"),
         geo  = factor(geo, levels = effekt_af_corona$geo)) |>   # sorteret efter Coronaens effekt
  ggplot(aes(x = geo, y = gennemsnit, fill = type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_fill_manual(values = c("Med Corona" = "#9ECAE1", "Uden Corona" = "#08519C")) +
  labs(title    = paste0("Uden Corona stiger gennemsnittet mest i ", effekt_af_corona$land[1], " (", effekt_af_corona$geo[1], ")"),
       subtitle = "Gennemsnitlig årlig realvækst pr. kvartal med og uden Coronakrisen (2020K1-2021K4), 2000K1-2026K2",
       x = "Landekode", y = "Årlig realvækst (%)", fill = NULL,
       caption = "Kilde: Eurostat, tabel namq_10_fcs") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))


# =====================================================================
# Opgave 5.4: I hvilket land faldt væksten mest fra 2020?
# =====================================================================
# Gennemsnittet fra 2020K1 til i dag sammenlignes med gennemsnittet før Corona (2000K1-2019K4).
# Fald = efter minus før. Det mest negative tal er det land, hvor væksten faldt mest.
vaekst_foer_og_efter <- eurostat_vaekst |>
  group_by(geo) |>
  summarise(foer_2020 = mean(aarlig_realvaekst[time <  as.Date("2020-01-01")]),
            fra_2020  = mean(aarlig_realvaekst[time >= as.Date("2020-01-01")])) |>
  mutate(fald = fra_2020 - foer_2020,
         land = landenavn[geo]) |>
  arrange(fald)
vaekst_foer_og_efter
# Laveste vækst fra 2020: Østrig 0,53 %.
# Største fald: Sverige, fra 2,48 % før 2020 til 1,40 % fra 2020 (-1,09 procentpoint). Danmark faldt -0,82.
# Spanien, Italien og Holland har HØJERE gennemsnit efter 2020 end før.

vaekst_foer_og_efter |>
  mutate(land = factor(land_med_kode(geo), levels = rev(land_med_kode(geo)))) |>
  ggplot(aes(x = land, y = fald, fill = fald < 0)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#08519C", "FALSE" = "#9ECAE1")) +
  labs(title    = paste0("Forbrugsvæksten er faldet mest i ", vaekst_foer_og_efter$land[1], " efter 2020"),
       subtitle = "Gns. årlig realvækst 2020K1-2026K2 minus gns. 2000K1-2019K4",
       x = NULL, y = "Ændring i gennemsnitlig vækst (procentpoint)",
       caption = "Kilde: Eurostat, tabel namq_10_fcs") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))
