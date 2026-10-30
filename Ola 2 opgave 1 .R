library(readr)
newhomes_til_ola_2 <- read_csv("newhomes_til_ola_2.csv")   # boligdata fra Newhomes (bruges i opgave 1.3)


library(dkstat)
library(tidyverse)   # indeholder dplyr (filter, mutate, group_by ...), tidyr (pivot_wider) og ggplot2
library(scales)      # label_number() til pæne tal på akserne

# ---- Datafiler: hentes fra GitHub ned i projektmappen, hvis de ikke allerede ligger der ----
github_mappe <- "https://raw.githubusercontent.com/Tobifrid/Github-ola-2-til-eksamen/main/"   # mit eget repo
datafiler    <- c("DST_BY1.csv", "Landekoder.csv", "00_vaelg_lande.R")
for (fil in datafiler) {                                                               # loop: fil for fil
  if (!file.exists(fil)) download.file(paste0(github_mappe, fil), destfile = fil, mode = "wb")   # hent kun, hvis filen mangler
}
file.exists(datafiler)
# TRUE TRUE TRUE: alle 3 filer ligger nu i mappen

# ---- Hjælpefunktioner, som bruges flere steder ----

# Laver et bynavn om til samme format i både boligdata og DST-data, fx "Sønderborg" -> "soenderborg"
til_slug <- function(tekst) {
  tekst <- tolower(tekst)                  # små bogstaver
  tekst <- gsub("æ", "ae", tekst)
  tekst <- gsub("ø", "oe", tekst)
  tekst <- gsub("å", "aa", tekst)
  tekst <- gsub("[^a-z0-9]+", "-", tekst)  # alt der ikke er bogstav eller tal bliver til "-"
  gsub("^-+|-+$", "", tekst)               # fjern "-" i starten og slutningen
}

# Laver et tal om til kroner med punktum som tusindtalsskilletegn, fx 44352 -> "44.352 kr."
kroner <- function(tal) paste0(format(round(tal), big.mark = ".", decimal.mark = ",", trim = TRUE), " kr.")

# Laver en dato om til et kvartal som tekst, fx 2020-04-01 -> "2020 K2"
kvartal_tekst <- function(dato) paste0(format(dato, "%Y"), " K", (as.numeric(format(dato, "%m")) - 1) %/% 3 + 1)


# =====================================================================
# Opgave 1.1: Find en tabel med byer og indbyggertal
# =====================================================================
tabel_soegning <- dst_search(string = "befolkning", field = "text")   # søg i DST's tabeller efter ordet "befolkning"
nrow(tabel_soegning)
# 133 tabeller

# Søgningen kigger kun i titlen, så vi samler hver tabels variabelnavne til én tekst og søger i den
tabel_soegning$variabel_tekst <- sapply(tabel_soegning$variables, paste, collapse = ", ")

tabeller_med_by <- tabel_soegning |>
  filter(grepl("by", variabel_tekst, ignore.case = TRUE)) |>   # kun tabeller, hvor en variabel indeholder "by"
  select(id, text, variabel_tekst)
tabeller_med_by
# BY1, BY2 og BY3 – vi vælger BY1, fordi den giver de rå indbyggertal pr. byområde

by1_meta <- dst_meta(table = "BY1", lang = "da")   # hvilke variable og værdier har BY1?
by1_meta$variables
# BYER, ALDER, KØN og Tid


# =====================================================================
# Opgave 1.2: Kategorivariabel (bycat)
# =====================================================================
# BY1 er hentet som CSV for 1. januar 2026 (alle byer, alle aldre og begge køn samlet)
byer_raadata <- read.csv("DST_BY1.csv", stringsAsFactors = FALSE, encoding = "UTF-8")

# BYER ser fx sådan her ud: "15101100 151-01100 Ballerup (del af Hovedstadsområdet)"
# De første 8 tegn er koden: 3 tegn til kommunen og 5 tegn til bynummeret
byer_alle <- byer_raadata |>
  mutate(kode     = substr(BYER, 1, 8),
         kommune  = substr(kode, 1, 3),
         bynummer = substr(kode, 4, 8),
         navn     = sub("^[0-9]{8} [0-9]{3}-[0-9]{5} ", "", BYER),   # fjern koderne foran navnet
         navn     = sub(" \\(del af.*\\)$", "", navn))               # fjern "(del af Hovedstadsområdet)"

# Fjern de rækker, der ikke er rigtige byer
byer <- byer_alle |>
  filter(kode != "00001100",                    # hele Hovedstadsområdet (vi bruger kommunedelene i stedet)
         bynummer != "99999",                   # landdistrikter
         bynummer != "99997",                   # uden fast bopæl
         bynummer != paste0("00", kommune))     # kommunetotaler
nrow(byer)
# ca. 1.618 byområder

# Byer med samme navn lægges sammen, og hver by får en kategori ud fra indbyggertallet
byer <- byer |>
  mutate(by_slug = til_slug(navn)) |>
  group_by(by_slug) |>
  summarise(indbyggere = sum(value)) |>
  mutate(bycat = cut(indbyggere,
                     breaks = c(-Inf, 1000, 5000, 20000, 100000, Inf),   # grænserne mellem kategorierne
                     labels = c("landsby", "lille by", "almindelig by", "større by", "storby"),
                     right  = FALSE))                                    # right = FALSE: 1.000 hører til "lille by"

byer |> count(bycat)
# landsby 983, lille by 378, almindelig by 95, større by 46, storby 5

# Tabellen til rapporten: vores kategorier bygger på DST's egne størrelsesklasser
kategori_tabel <- data.frame(
  Kategori    = c("landsby", "lille by", "almindelig by", "større by", "storby"),
  Indbyggere  = c("under 1.000", "1.000 - 4.999", "5.000 - 19.999", "20.000 - 99.999", "100.000 eller flere"),
  DST_klasser = c("landdistrikt, 200-249, 250-499, 500-999", "1.000-1.999, 2.000-4.999",
                  "5.000-9.999, 10.000-19.999", "20.000-49.999, 50.000-99.999", "100.000-999.999"),
  Antal_byer  = as.numeric(table(byer$bycat))
)
kategori_tabel


# =====================================================================
# Opgave 1.3: Merge boligdata (OLA 1) med bycat
# =====================================================================
# newhomes_til_ola_2 er indlæst øverst i scriptet. Den er rå tekst, fx pris = "3.200.000 kr.", kvm = "126 m²" og zip = "Vivild, 8961 Allingåbro"
boliger <- newhomes_til_ola_2 |>
  filter(!is.na(bolig_id)) |>                                            # fjern tomme rækker
  distinct(bolig_id, .keep_all = TRUE) |>                                # samme bolig må kun være med én gang
  mutate(pris    = as.numeric(gsub("[^0-9]", "", pris)),                 # fjern alt der ikke er tal: "3.200.000 kr." -> 3200000
         kvm     = ifelse(grepl("^[0-9.]+ m", kvm), as.numeric(gsub("[^0-9]", "", kvm)), NA),   # kun rigtige m², fx "126 m²" -> 126
         postnr  = as.numeric(sub(".*([0-9]{4}) .*", "\\1", zip)),      # de 4 cifre i zip: "Vivild, 8961 Allingåbro" -> 8961
         by      = sub(".*[0-9]{4} ", "", zip),                          # teksten efter postnummeret: "Allingåbro"
         kvmpris = pris / kvm,                                           # pris pr. kvadratmeter
         by_slug = til_slug(by))                                         # samme format som DST-byerne, så de kan sættes sammen
nrow(boliger)
# 11.339 boliger, når tomme rækker og dubletter er fjernet

mean(boliger$by_slug %in% byer$by_slug)
# kun ca. 74 % af boligerne matcher direkte på bynavn

boliger |>
  filter(!by_slug %in% byer$by_slug) |>   # de boliger, der ikke matcher
  count(by_slug, sort = TRUE) |>
  head(15)
# mange har et retningssuffiks (koebenhavn-s, aarhus-c) eller er bydele i Hovedstadsområdet (kastrup, valby, hellerup)

# Bydele i Hovedstadsområdet kobles via postnummer til DST's kommunedel (fx Hellerup -> Gentofte)
# Det er en tilnærmelse, fordi postnumre ikke følger kommunegrænserne helt præcist
postnummer_til_kommunedel <- c(
  "2100" = "koebenhavn",      "2150" = "koebenhavn",      "2200" = "koebenhavn",
  "2300" = "koebenhavn",      "2400" = "koebenhavn",      "2450" = "koebenhavn",
  "2500" = "koebenhavn",      "2700" = "koebenhavn",      "2720" = "koebenhavn",
  "2600" = "glostrup",        "2605" = "broendby",        "2660" = "broendby",
  "2610" = "roedovre",        "2620" = "albertslund",     "2625" = "vallensbaek",
  "2665" = "vallensbaek",     "2635" = "ishoej",          "2650" = "hvidovre",
  "2670" = "greve-strand",    "2730" = "herlev",          "2740" = "ballerup",
  "2750" = "ballerup",        "2760" = "ballerup",        "2770" = "taarnby",
  "2800" = "lyngby-taarbaek", "2830" = "lyngby-taarbaek",
  "2840" = "rudersdal",       "2850" = "rudersdal",       "2950" = "rudersdal",
  "2860" = "gladsaxe",        "2880" = "gladsaxe",
  "2820" = "gentofte",        "2870" = "gentofte",        "2900" = "gentofte",
  "2920" = "gentofte",        "2930" = "gentofte"
)

# Håndlavede aliasser, hvor Newhomes' bynavn afviger fra DST's
alias <- c("nykoebing-sj" = "nykoebing-s",
           "risskov"      = "aarhus",
           "hoejbjerg"    = "aarhus")

# Vi matcher i fire trin. case_when() tager det første trin, der er TRUE
boliger <- boliger |>
  mutate(postnummer_by = case_when(
    postnr >= 1000 & postnr <= 1799 ~ "koebenhavn",
    postnr >= 1800 & postnr <= 2000 ~ "frederiksberg",
    TRUE ~ unname(postnummer_til_kommunedel[as.character(postnr)])),   # resten slås op i listen ovenfor
    uden_suffiks = sub("-[a-z]{1,3}$", "", by_slug),                       # "aarhus-c" og "randers-soe" bliver til "aarhus" og "randers"
    match_slug = case_when(
      by_slug %in% names(alias)      ~ unname(alias[by_slug]),   # 1) alias
      !is.na(postnummer_by)          ~ postnummer_by,            # 2) postnummer i Hovedstadsområdet
      by_slug %in% byer$by_slug      ~ by_slug,                  # 3) direkte match på bynavn
      uden_suffiks %in% byer$by_slug ~ uden_suffiks,             # 4) uden retningssuffiks
      TRUE                           ~ NA_character_))           # ellers intet match

# left_join() = merge(all.x = TRUE): alle boliger beholdes, også dem uden match
boliger_med_bycat <- boliger |>
  left_join(byer |> select(by_slug, indbyggere, bycat), by = c("match_slug" = "by_slug"))

sum(!is.na(boliger_med_bycat$bycat))
nrow(boliger_med_bycat)
# 10.527 af 11.339 boliger (92,8 %) har fået en bycat

boliger_med_bycat |>
  filter(is.na(bycat)) |>   # de boliger, der stadig ikke har en bycat
  count(by_slug, sort = TRUE) |>
  head(15)
# lokale stednavne, som DST ikke opgør som byområder, fx alleroed, smoerum og egaa


# =====================================================================
# Opgave 1.4: Dataframe og plot
# =====================================================================
# De første 10 boliger med by, pris, kvadratmeterpris og bycat, sorteret efter by
eksempel_boliger <- boliger_med_bycat |>
  filter(!is.na(by), !is.na(bycat), !grepl("^[0-9]", by)) |>     # spring bynavne over, der starter med et tal
  select(by, pris, kvmpris, bycat) |>
  arrange(by) |>
  head(10) |>
  mutate(pris    = kroner(pris),
         kvmpris = format(round(kvmpris), big.mark = ".", decimal.mark = ",", trim = TRUE))
eksempel_boliger

# Kun boliger med både bycat og kvadratmeterpris
boliger_til_plot <- boliger_med_bycat |>
  filter(!is.na(bycat), !is.na(kvmpris))

# Gennemsnit og median pr. bytype
pris_pr_bytype <- boliger_til_plot |>
  group_by(bycat) |>
  summarise(gennemsnit_kvmpris = mean(kvmpris),
            median_kvmpris     = median(kvmpris),
            antal              = n())
pris_pr_bytype
# Gennemsnittet er højere for landsby end for lille by, fordi enkelte meget dyre boliger trækker det op.
# Vi bruger derfor medianen, som er mere robust over for outliers.

# Hvor mange gange dyrere er en storby end en landsby?
faktor <- pris_pr_bytype$median_kvmpris[pris_pr_bytype$bycat == "storby"] /
  pris_pr_bytype$median_kvmpris[pris_pr_bytype$bycat == "landsby"]
faktor
# ca. 3,8

pris_pr_bytype |>
  ggplot(aes(x = bycat, y = median_kvmpris, fill = bycat)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = kroner(median_kvmpris)), vjust = -0.6, size = 4, fontface = "bold") +   # prisen over hver søjle
  scale_fill_brewer(palette = "Blues") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title    = paste0("Boliger i storbyer koster ca. ", format(round(faktor, 1), decimal.mark = ","),
                         " gange så meget pr. m² som i landsbyer"),
       subtitle = "Median kvadratmeterpris efter bytype. Landsby og lille by ligger på samme niveau.",
       x = NULL, y = "Median pris pr. m² (kr.)",
       caption  = paste0("Kilde: Newhomes og Danmarks Statistik (BY1). ",
                         format(nrow(boliger_til_plot), big.mark = ".", decimal.mark = ","), " boliger.")) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))

# De 3 dyreste byer i hver bytype (kun byer med mindst 10 boliger)
bynavne <- byer_alle |>
  mutate(match_slug = til_slug(navn)) |>
  distinct(match_slug, .keep_all = TRUE) |>   # ét navn pr. by
  select(match_slug, By = navn)

top3_pr_bytype <- boliger_til_plot |>
  group_by(match_slug, bycat) |>
  summarise(median_kvmpris = median(kvmpris), antal = n(), .groups = "drop") |>
  filter(antal >= 10) |>
  left_join(bynavne, by = "match_slug") |>
  group_by(bycat) |>
  slice_max(median_kvmpris, n = 3, with_ties = FALSE) |>   # de 3 højeste i hver bytype
  mutate(Rang = row_number()) |>
  ungroup() |>
  transmute(Bytype = bycat, Rang, By,
            `Median pris pr. m²` = kroner(median_kvmpris),
            `Antal boliger`      = antal)
top3_pr_bytype
# Storby: Frederiksberg (ca. 66.600 kr.), København (ca. 58.200 kr.) og Aarhus (ca. 41.900 kr.)
