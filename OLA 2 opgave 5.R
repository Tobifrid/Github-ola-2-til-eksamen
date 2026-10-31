# =====================================================================
# OLA 2 – Opgave 5: Eurostat og API
# =====================================================================
# Opgave 5 står helt for sig selv: den henter data fra Eurostat og bruger ikke de andre opgaver.

library(tidyverse)   # dplyr, tidyr og ggplot2
library(scales)      # label_number() til pæne tal på akserne
library(eurostat)    # get_eurostat() henter data via Eurostats API

# ---- Datafiler: hentes fra GitHub ned i projektmappen, hvis de ikke allerede ligger der ----
github_mappe <- "https://raw.githubusercontent.com/Tobifrid/Github-ola-2-til-eksamen/main/"   # mit eget repo
datafiler    <- c("Landekoder.csv", "00_vaelg_lande.R")
for (fil in datafiler) {                                                               # loop: fil for fil
  if (!file.exists(fil)) download.file(paste0(github_mappe, fil), destfile = fil, mode = "wb")   # hent kun, hvis filen mangler
}
file.exists(datafiler)
# TRUE TRUE: begge filer ligger i mappen

# ---- Hjælpefunktion ----
# Laver en dato om til et kvartal som tekst, fx 2020-04-01 -> "2020 K2"
kvartal_tekst <- function(dato) paste0(format(dato, "%Y"), " K", (as.numeric(format(dato, "%m")) - 1) %/% 3 + 1)


# =====================================================================
# Opgave 5.1: Kvartalsvis årlig realvækst for en række Eurolande
# =====================================================================
source("00_vaelg_lande.R")   # laver vektoren "lande" med landekoderne, fx c("DK", "BE", "NL" ...)

# Sådan fandt jeg tabellen og koderne i Eurostat
eurostat_soegning <- search_eurostat("Household final consumption expenditure", type = "dataset")
eurostat_soegning[, c("code", "title")]
# tabellen hedder namq_10_fcs
get_eurostat_dic("na_item") |> filter(code_name == "P31_S14")                           # husholdningernes forbrugsudgift
get_eurostat_dic("unit")    |> filter(code_name %in% c("CLV20_MEUR", "CLV_PCH_SM"))     # kædede 2020-priser

# Data hentes via Eurostats API: husholdningernes forbrug, kædede 2020-priser, sæsonkorrigeret
eurostat_data <- get_eurostat("namq_10_fcs",
                              filters = list(geo = lande, na_item = "P31_S14", unit = "CLV20_MEUR", s_adj = "SCA"),
                              time_format = "date")   # time bliver en rigtig dato, fx 2020-04-01
table(eurostat_data$geo)

# Landenavne til visning (koden er nøglen, navnet bruges kun i tabeller og grafer)
landekoder <- read.csv2("Landekoder.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
landekoder$TITEL[landekoder$KODE == "NL"] <- "Holland"
iso_kode   <- function(kode) ifelse(kode == "EL", "GR", ifelse(kode == "UK", "GB", kode))   # Eurostat bruger EL og UK
landenavn  <- setNames(landekoder$TITEL[match(iso_kode(lande), landekoder$KODE)], lande)
land_med_kode <- function(kode) paste0(kode, " - ", landenavn[kode])   # fx "DK - Danmark"

# Årlig realvækst (kolonnen aarlig_realvaekst): ændringen i forhold til samme kvartal året før, for hvert land for sig
eurostat_vaekst <- eurostat_data |>
  group_by(geo) |>
  arrange(time, .by_group = TRUE) |>                               # sorter efter tid inden for hvert land
  mutate(aarlig_realvaekst = (values / lag(values, 4) - 1) * 100) |>          # lag(…, 4) = samme kvartal året før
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
# fra 2000 K1 til seneste fælles kvartal

# Én lille graf pr. land
eurostat_vaekst |>
  mutate(land = land_med_kode(geo)) |>
  ggplot(aes(x = time, y = aarlig_realvaekst, colour = geo)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_line() +
  geom_point(size = 0.8) +
  facet_wrap(~ land, ncol = 3, scales = "free_y") +   # ét panel pr. land med sin egen y-akse
  labs(title = paste0("Årlig realvækst i husholdningernes forbrug i ", length(lande), " lande, 2000K1 til dags dato"),
       x = NULL, y = "Realvækst i % (samme kvartal året før)",
       caption = "Kilde: Eurostat, tabel namq_10_fcs. Plot: genereret i RStudio") +
  theme_minimal() +
  theme(legend.position = "none")


# =====================================================================
# Opgave 5.2: Højeste gennemsnitlige kvartalsvise årlige realvækst
# =====================================================================
gennemsnit_pr_land <- eurostat_vaekst |>
  group_by(geo) |>
  summarise(gennemsnit = mean(aarlig_realvaekst)) |>
  arrange(desc(gennemsnit))
gennemsnit_pr_land
# Sverige 2,22 %, Spanien 1,60 % ... Italien laveste med 0,41 %

gennemsnit_pr_land |>
  mutate(land = factor(land_med_kode(geo), levels = rev(land_med_kode(geo)))) |>   # højeste øverst
  ggplot(aes(x = land, y = gennemsnit, fill = geo == gennemsnit_pr_land$geo[1])) + # det højeste land får mørk farve
  geom_col(width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#08519C", "FALSE" = "#9ECAE1")) +
  labs(title = paste0(landenavn[gennemsnit_pr_land$geo[1]], " har haft den højeste gennemsnitlige forbrugsvækst siden 2000"),
       subtitle = "Gennemsnitlig årlig realvækst i husholdningernes forbrug pr. kvartal, 2000K1 til dags dato",
       x = NULL, y = "Gennemsnitlig årlig realvækst (%)",
       caption = "Kilde: Eurostat, tabel namq_10_fcs. Plot: genereret i RStudio") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))


# =====================================================================
# Opgave 5.3: Coronakrisen som outlier
# =====================================================================
# Coronakrisen = 2020K1 til 2021K4 for alle lande: faldet i 2020 og genopretningen i 2021.
# Begge år skal fjernes, fordi væksten i 2021 er kunstigt høj, når den sammenlignes med det lave 2020.
effekt_af_corona <- eurostat_vaekst |>
  mutate(corona = time >= as.Date("2020-01-01") & time <= as.Date("2021-10-01")) |>   # TRUE i Coronakvartalerne
  group_by(geo) |>
  summarise(med_corona  = mean(aarlig_realvaekst),                 # gennemsnit med alle kvartaler
            uden_corona = mean(aarlig_realvaekst[!corona])) |>     # gennemsnit uden Coronakvartalerne
  mutate(forskel = uden_corona - med_corona,            # hvor meget Corona trak gennemsnittet ned
         land    = landenavn[geo]) |>
  arrange(desc(forskel))
effekt_af_corona
# Spanien: størst effekt, +0,38 procentpoint (fra 1,60 til 1,98 %). Danmark: næsten ingen effekt (-0,02)

effekt_af_corona |>
  pivot_longer(c(med_corona, uden_corona), names_to = "type", values_to = "gennemsnit") |>
  mutate(type = ifelse(type == "med_corona", "Med Corona", "Uden Corona"),
         geo  = factor(geo, levels = effekt_af_corona$geo)) |>   # sorteret efter Coronaens effekt
  ggplot(aes(x = geo, y = gennemsnit, fill = type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_fill_manual(values = c("Med Corona" = "#9ECAE1", "Uden Corona" = "#08519C")) +
  labs(title = paste0("Uden Corona stiger gennemsnittet mest i ", effekt_af_corona$land[1], " (", effekt_af_corona$geo[1], ")"),
       subtitle = "Gennemsnitlig årlig realvækst pr. kvartal med og uden Coronakrisen (2020K1-2021K4), 2000K1 til dags dato",
       x = "Landekode", y = "Årlig realvækst (%)", fill = NULL,
       caption = "Kilde: Eurostat, tabel namq_10_fcs. Plot: genereret i RStudio") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))


# =====================================================================
# Opgave 5.4: Laveste gennemsnitlige vækst fra 2020K1 til i dag
# =====================================================================
gennemsnit_fra_2020 <- eurostat_vaekst |>
  filter(time >= as.Date("2020-01-01")) |>
  group_by(geo) |>
  summarise(gennemsnit = mean(aarlig_realvaekst)) |>
  arrange(gennemsnit)
gennemsnit_fra_2020
# Østrig laveste med 0,69 %, Spanien højeste med 2,00 %

gennemsnit_fra_2020 |>
  mutate(land = factor(land_med_kode(geo), levels = rev(land_med_kode(geo)))) |>
  ggplot(aes(x = land, y = gennemsnit, fill = geo == gennemsnit_fra_2020$geo[1])) +   # det laveste land får mørk farve
  geom_col(width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#08519C", "FALSE" = "#9ECAE1")) +
  labs(title = paste0(landenavn[gennemsnit_fra_2020$geo[1]], " har haft den laveste gennemsnitlige vækst fra 2020 til i dag"),
       subtitle = "Gennemsnitlig årlig realvækst pr. kvartal, 1. kvartal 2020 til dags dato",
       x = NULL, y = "Gennemsnitlig årlig realvækst (%)",
       caption = "Kilde: Eurostat, tabel namq_10_fcs. Plot: genereret i RStudio") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))