# =====================================================================
# OLA 2 – Opgave 1: Boliger og DST
# =====================================================================
# Opgave 1 står for sig selv: den henter BY1 og Newhomes-data og bruger ikke de andre opgaver.

library(readr)
library(dkstat)      # DST's API: dst_search(), dst_meta() og dst_get_data()
library(tidyverse)   # indeholder dplyr (filter, mutate, group_by ...), tidyr (pivot_wider) og ggplot2
library(scales)      # label_number() til pæne tal på akserne

newhomes_til_ola_2 <- read_csv("newhomes_til_ola_2.csv", show_col_types = FALSE)   # boligdata fra Newhomes (bruges i 1.3)

# ---- Hjælpefunktioner ----
# Laver et bynavn om til samme format i både boligdata og DST-data, fx "Sønderborg" -> "soenderborg"
lav_ensrettet_bynavn <- function(tekst) {
  tekst <- tolower(tekst)                  # små bogstaver
  tekst <- gsub("æ", "ae", tekst)
  tekst <- gsub("ø", "oe", tekst)
  tekst <- gsub("å", "aa", tekst)
  tekst <- gsub("[^a-z0-9]+", "-", tekst)  # alt der ikke er bogstav eller tal bliver til "-"
  gsub("^-+|-+$", "", tekst)               # fjern "-" i starten og slutningen
}

# Laver et tal om til kroner med punktum som tusindtalsskilletegn, fx 44352 -> "44.352 kr."
kroner <- function(tal) paste0(format(round(tal), big.mark = ".", decimal.mark = ",", trim = TRUE), " kr.")


# =====================================================================
# Opgave 1.1: Find en tabel med byer og indbyggertal
# =====================================================================
tabel_soegning <- dst_search(string = "befolkning", field = "text")   # søg i DST's tabeller efter ordet "befolkning"
nrow(tabel_soegning)
# 133 tabeller

# Søgningen kigger kun i titlen, så jeg samler hver tabels variabelnavne til én tekst og søger i den
tabel_soegning$variabel_tekst <- sapply(tabel_soegning$variables, paste, collapse = ", ")

tabeller_med_by <- tabel_soegning |>
  filter(grepl("by", variabel_tekst, ignore.case = TRUE)) |>   # kun tabeller, hvor en variabel indeholder "by"
  select(id, text, variabel_tekst)
tabeller_med_by
# BY1, BY2 og BY3 – jeg vælger BY1, fordi den giver de rå indbyggertal pr. byområde.
# BY2 har allerede en færdig størrelsesinddeling, men opgaven beder mig selv lave kategorierne.

by1_meta <- dst_meta(table = "BY1", lang = "da")   # hvilke variable og værdier har BY1?
by1_meta$variables
# BYER, ALDER, KØN og Tid. ALDER og KØN udelades, så jeg får det samlede indbyggertal.

# Sådan hentes BY1 via API'et. Resultatet er gemt som DST_BY1.csv, så scriptet også virker uden net.
# by1 <- dst_get_data(table = "BY1", query = list(BYER = "*", Tid = "2026"), lang = "da")
# write.csv(by1, "DST_BY1.csv", row.names = FALSE)


# =====================================================================
# Opgave 1.2: Kategorivariabel (by_kategori)
# =====================================================================
# BY1 for 1. januar 2026 (alle byer, alle aldre og begge køn samlet)
byer_raadata <- read.csv("DST_BY1.csv", stringsAsFactors = FALSE, encoding = "UTF-8")

# BYER ser fx sådan her ud: "15101100 151-01100 Ballerup (del af Hovedstadsområdet)"
# De første 8 tegn er koden: 3 tegn til kommunen og 5 tegn til bynummeret
byer_alle <- byer_raadata |>
  mutate(kode     = substr(BYER, 1, 8),
         kommune  = substr(kode, 1, 3),
         bynummer = substr(kode, 4, 8),
         navn     = sub("^[0-9]{8} [0-9]{3}-[0-9]{5} ", "", BYER),        # fjern koderne foran navnet
         navn     = sub(" \\(del af.*\\)$", "", navn))                  # fjern "(del af Hovedstadsområdet)" og "(del af flere kommuner)"

# Fjern de rækker, der ikke er rigtige byer
byer <- byer_alle |>
  filter(kode != "00001100",                    # hele Hovedstadsområdet (jeg bruger kommunedelene i stedet)
         bynummer != "99999",                   # landdistrikter
         bynummer != "99997",                   # uden fast bopæl
         bynummer != paste0("00", kommune))     # kommunetotaler
nrow(byer)
# 1.618 rækker

# Trin 1: dele af SAMME by lægges sammen. En by, der ligger i flere kommuner, har samme bynummer
# og samme navn i hver kommune (fx Billund 7.446 + 0). aggregate() summerer pr. bynummer og navn.
# Navnet skal med, fordi alle kommunedele af Hovedstadsområdet deler bynummer 01100.
byer <- aggregate(value ~ bynummer + navn, data = byer, FUN = sum)
names(byer)[names(byer) == "value"] <- "indbyggere"

# Nogle byer har 0 indbyggere, fordi de er vokset sammen med en større by (fx Malling og Beder,
# som nu tælles med i Aarhus, og Espergærde i Helsingør). De er ikke landsbyer, så de fjernes.
byer <- byer[byer$indbyggere > 0, ]
byer$bynavn_ensrettet <- lav_ensrettet_bynavn(byer$navn)

# Trin 2: FORSKELLIGE byer med samme navn (fx to byer, der hedder Assens) har forskelligt bynummer.
# Boligdata har kun bynavnet, så jeg kan ikke se hvilken af dem, en bolig ligger i.
# Jeg beholder den største, fordi de fleste boliger til salg ligger dér.
byer <- byer[order(byer$indbyggere, decreasing = TRUE), ]                  # største by først
byer <- byer[!duplicated(byer$bynavn_ensrettet), ]                        # behold første (= største) pr. navn
nrow(byer)
# 1.335 byer med hvert sit navn

# Hver by får en kategori ud fra indbyggertallet
byer$by_kategori <- cut(byer$indbyggere,
                        breaks = c(-Inf, 1000, 5000, 20000, 100000, Inf),  # grænserne mellem kategorierne
                        labels = c("landsby", "lille by", "almindelig by", "større by", "storby"),
                        right  = FALSE)                                    # right = FALSE: 1.000 hører til "lille by"

table(byer$by_kategori)
# landsby 817, lille by 374, almindelig by 93, større by 46, storby 5

# Tabellen til rapporten: mine kategorier bygger på DST's egne størrelsesklasser
kategori_tabel <- data.frame(
  Kategori    = c("landsby", "lille by", "almindelig by", "større by", "storby"),
  Indbyggere  = c("under 1.000", "1.000 - 4.999", "5.000 - 19.999", "20.000 - 99.999", "100.000 eller flere"),
  DST_klasser = c("landdistrikt, 200-249, 250-499, 500-999", "1.000-1.999, 2.000-4.999",
                  "5.000-9.999, 10.000-19.999", "20.000-49.999, 50.000-99.999", "100.000-999.999"),
  Antal_byer  = as.numeric(table(byer$by_kategori))
)
kategori_tabel


# =====================================================================
# Opgave 1.3: Merge boligdata (OLA 1) med by_kategori
# =====================================================================
# newhomes er rå tekst, fx pris = "3.200.000 kr.", kvm = "126 m²" og zip = "Vivild, 8961 Allingåbro"
boliger <- newhomes_til_ola_2 |>
  filter(!is.na(bolig_id)) |>                                            # fjern tomme rækker
  distinct(bolig_id, .keep_all = TRUE) |>                                # samme bolig må kun være med én gang
  mutate(pris    = as.numeric(gsub("[^0-9]", "", pris)),                 # fjern alt der ikke er tal: "3.200.000 kr." -> 3200000
         kvm     = ifelse(grepl("^[0-9.]+ m", kvm), as.numeric(gsub("[^0-9]", "", kvm)), NA),   # kun rigtige m², fx "126 m²" -> 126
         postnr  = as.numeric(sub(".*([0-9]{4}) .*", "\\1", zip)),      # de 4 cifre i zip: "Vivild, 8961 Allingåbro" -> 8961
         by      = sub(".*[0-9]{4} ", "", zip),                          # teksten efter postnummeret: "Allingåbro"
         kvadratmeterpris = pris / kvm,                                  # pris pr. kvadratmeter
         bynavn_ensrettet = lav_ensrettet_bynavn(by))                    # samme format som DST-byerne
nrow(boliger)
# 11.339 boliger, når tomme rækker og dubletter er fjernet (samme tal som i OLA 1)

mean(boliger$bynavn_ensrettet %in% byer$bynavn_ensrettet)
# kun 73,6 % af boligerne matcher direkte på bynavn

boliger |>
  filter(!bynavn_ensrettet %in% byer$bynavn_ensrettet) |>   # de boliger, der ikke matcher
  count(bynavn_ensrettet, sort = TRUE) |>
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
bynavn_alias <- c("nykoebing-sj" = "nykoebing-s",
                  "risskov"      = "aarhus",
                  "hoejbjerg"    = "aarhus")

# Matchingen i fire trin med indeks-tildeling. Alle starter som NA, og hvert trin udfylder
# kun dem, der stadig mangler (is.na). Så vinder det første trin, der rammer.
boliger$bynavn_uden_endelse <- sub("-[a-z]{1,3}$", "", boliger$bynavn_ensrettet)   # "aarhus-c" -> "aarhus", "randers-nv" -> "randers"
boliger$bynavn_til_match    <- NA

# 1) alias
mangler <- is.na(boliger$bynavn_til_match) & boliger$bynavn_ensrettet %in% names(bynavn_alias)
boliger$bynavn_til_match[mangler] <- bynavn_alias[boliger$bynavn_ensrettet[mangler]]

# 2) postnummer i Hovedstadsområdet: 1000-1799 er København K/V/Ø osv., 1800-2000 er Frederiksberg
mangler <- is.na(boliger$bynavn_til_match)
boliger$bynavn_til_match[mangler & boliger$postnr >= 1000 & boliger$postnr <= 1799] <- "koebenhavn"
boliger$bynavn_til_match[mangler & boliger$postnr >= 1800 & boliger$postnr <= 2000] <- "frederiksberg"
mangler <- is.na(boliger$bynavn_til_match) & as.character(boliger$postnr) %in% names(postnummer_til_kommunedel)
boliger$bynavn_til_match[mangler] <- postnummer_til_kommunedel[as.character(boliger$postnr[mangler])]

# 3) direkte match på bynavn
mangler <- is.na(boliger$bynavn_til_match) & boliger$bynavn_ensrettet %in% byer$bynavn_ensrettet
boliger$bynavn_til_match[mangler] <- boliger$bynavn_ensrettet[mangler]

# 4) bynavn uden retningssuffiks
mangler <- is.na(boliger$bynavn_til_match) & boliger$bynavn_uden_endelse %in% byer$bynavn_ensrettet
boliger$bynavn_til_match[mangler] <- boliger$bynavn_uden_endelse[mangler]

# merge() med all.x = TRUE er en left join: alle boliger beholdes, også dem uden match (de får NA)
boliger_med_by_kategori <- merge(boliger,
                                 byer[, c("bynavn_ensrettet", "indbyggere", "by_kategori")],
                                 by.x  = "bynavn_til_match",
                                 by.y  = "bynavn_ensrettet",
                                 all.x = TRUE)

nrow(boliger_med_by_kategori)                     # skal stadig være 11.339: ingen boliger er tabt eller fordoblet
sum(!is.na(boliger_med_by_kategori$by_kategori))
mean(!is.na(boliger_med_by_kategori$by_kategori))
# 10.422 af 11.339 boliger (91,9 %) har fået en by_kategori

boliger_med_by_kategori |>
  filter(is.na(by_kategori)) |>   # de boliger, der stadig ikke har en by_kategori
  count(bynavn_ensrettet, sort = TRUE) |>
  head(15)
# lokale stednavne, som DST ikke opgør som byområder, fx alleroed, smoerum og egaa


# =====================================================================
# Opgave 1.4: Dataframe og plot
# =====================================================================
# De første 10 boliger med by, pris, kvadratmeterpris og by_kategori, sorteret efter by
eksempel_boliger <- boliger_med_by_kategori |>
  filter(!is.na(by), !is.na(by_kategori), !grepl("^[0-9]", by)) |>     # spring bynavne over, der starter med et tal
  select(by, pris, kvadratmeterpris, by_kategori) |>
  arrange(by) |>
  head(10) |>
  mutate(pris             = kroner(pris),
         kvadratmeterpris = format(round(kvadratmeterpris), big.mark = ".", decimal.mark = ",", trim = TRUE))
eksempel_boliger

# Kun boliger med både by_kategori og kvadratmeterpris
boliger_til_plot <- boliger_med_by_kategori |>
  filter(!is.na(by_kategori), !is.na(kvadratmeterpris))

# Gennemsnit og median pr. bytype
pris_pr_by_kategori <- boliger_til_plot |>
  group_by(by_kategori) |>
  summarise(gennemsnit_kvadratmeterpris = mean(kvadratmeterpris),
            median_kvadratmeterpris     = median(kvadratmeterpris),
            antal                       = n())
pris_pr_by_kategori
# Gennemsnittet ligger over medianen i alle kategorier, fordi enkelte meget dyre boliger trækker det op.
# Med gennemsnit ser landsby (14.328 kr.) dyrere ud end lille by (14.235 kr.). Med median er det omvendt.
# Jeg bruger derfor medianen, som er mere robust over for outliers.

# Hvor mange gange dyrere er en storby end en landsby?
storby_gange_landsby <- pris_pr_by_kategori$median_kvadratmeterpris[pris_pr_by_kategori$by_kategori == "storby"] /
  pris_pr_by_kategori$median_kvadratmeterpris[pris_pr_by_kategori$by_kategori == "landsby"]
storby_gange_landsby
# ca. 4,2 (45.032 kr. mod 10.690 kr.)

pris_pr_by_kategori |>
  ggplot(aes(x = by_kategori, y = median_kvadratmeterpris, fill = by_kategori)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = kroner(median_kvadratmeterpris)), vjust = -0.6, size = 4, fontface = "bold") +   # prisen over hver søjle
  scale_fill_brewer(palette = "Blues") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title    = paste0("Boliger i storbyer koster ca. ", format(round(storby_gange_landsby, 1), decimal.mark = ","),
                         " gange så meget pr. m² som i landsbyer"),
       subtitle = "Median kvadratmeterpris efter bytype. Prisen stiger med byens størrelse.",
       x = NULL, y = "Median pris pr. m² (kr.)",
       caption  = paste0("Kilde: Newhomes og Danmarks Statistik (BY1). ",
                         format(nrow(boliger_til_plot), big.mark = ".", decimal.mark = ","), " boliger.")) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))

# De 3 dyreste byer i hver bytype (kun byer med mindst 10 boliger, så én dyr villa ikke afgør det)
top3_pr_by_kategori <- boliger_til_plot |>
  group_by(bynavn_til_match, by_kategori) |>
  summarise(median_kvadratmeterpris = median(kvadratmeterpris), antal = n(), .groups = "drop") |>
  filter(antal >= 10) |>
  left_join(byer |> select(bynavn_ensrettet, By = navn), by = c("bynavn_til_match" = "bynavn_ensrettet")) |>
  group_by(by_kategori) |>
  slice_max(median_kvadratmeterpris, n = 3, with_ties = FALSE) |>   # de 3 højeste i hver bytype
  mutate(Rang = row_number()) |>
  ungroup() |>
  transmute(Bytype = by_kategori, Rang, By,
            `Median pris pr. m²` = kroner(median_kvadratmeterpris),
            `Antal boliger`      = antal)
top3_pr_by_kategori
# Storby: Frederiksberg (66.600 kr.), København (58.229 kr.) og Aarhus (41.946 kr.).
# Landsby-toppen er sommerhus- og kystbyer (Rørvig, Blokhus og Knebel).
