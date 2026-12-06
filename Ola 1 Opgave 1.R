# =====================================================
# OLA 1 - Opgave 1: Kan man stole på scrapede boligdata?
# =====================================================

library(readr)   # pakke med parse_number(), som laver tekst om til tal
options(scipen = 999)   # vis store tal som 45000000 i stedet for 4.5e+07


# ---- Indlæs data ----

# Læs csv-filen. Alt læses som tekst,
# ellers læser R fx "41.595" som 41,595 i stedet for 41595
bolig <- read.csv("boligsiden (1).csv", colClasses = "character")
dim(bolig)   # 2552 rækker, 12 kolonner

# Fortæl R at punktum er tusindtalsseparator (som på dansk)
dansk <- locale(grouping_mark = ".", decimal_mark = ",")

# Lav de tre kolonner om til tal, fx "3.195.000 kr." -> 3195000
bolig$pris      <- parse_number(bolig$pris, locale = dansk)
bolig$kvmpris   <- parse_number(bolig$kvmpris, locale = dansk)
bolig$størrelse <- parse_number(bolig$størrelse, locale = dansk)


# ---- Opgave 1.1: Find data ----

# Find husene fra billederne (tallet til venstre i outputtet er rækkenummeret)
subset(bolig, vej == "tousvej" & vejnr == "106")   # række 71
subset(bolig, vej == "egevej" & vejnr == "20")     # række 2202

# Tousvej: hvilken pris passer med kvmpris 41.595?
# pris / kvmpris = det areal, Boligsiden har regnet med
5998000 / 41595   # 144,2 m2 -> Boligsidens pris giver mening
3195000 / 41595   # 76,8 m2  -> csv-filens pris er forkert (huset er 120 m2)


# ---- Opgave 1.2: Vælg ----

# Find mine to boliger
subset(bolig, vej == "krogagervej" & vejnr == "59")   # række 1026 (blok 2)
subset(bolig, vej == "pilevang" & vejnr == "5")       # række 213 (blok 1)

# Krogagervej: giver Boligsiden og csv samme vægtede areal?
1950000 / 12311   # 158,4 m2 (Boligsiden: salgspris / m2-pris)
2195000 / 13857   # 158,4 m2 (csv: pris / kvmpris) -> rækken passer

# Pilevang: vægtet areal fra Boligsiden, og hvilken pris passer med csv-kvmprisen?
1600000 / 10343   # 154,7 m2 (Boligsiden)
12250 * 154.7     # ca. 1.895.000 kr. -> csv-prisen på 6.995.000 kr. er forkert


# ---- Opgave 1.3: Beskriv variabler ----

# Antal NA i hver kolonne
colSums(is.na(bolig))

# Mangler de fire adressekolonner i de samme rækker?
sum(is.na(bolig$vej) & is.na(bolig$vejnr) & is.na(bolig$postnr) & is.na(bolig$by))   # 173 -> ja

# De 5 rækker uden nøgletal: 2 tomme rækker + 3 med kun adresse og pris
subset(bolig, is.na(kvmpris))

# Del boligerne op efter, om de har en adresse (uden de 2 tomme rækker)
uden_adresse <- subset(bolig, is.na(vej) & !is.na(pris))       # 171 boliger
med_adresse  <- subset(bolig, !is.na(vej) & !is.na(kvmpris))

# Er boligerne uden adresse anderledes?
median(uden_adresse$størrelse)   # 155 m2
median(med_adresse$størrelse)    # 150 m2
median(uden_adresse$kvmpris)     # 20.077 kr. -> dyrere
median(med_adresse$kvmpris)      # ca. 14.050 kr.

# Liggetid: ingen boliger har 0 dage, men mange har 1 dag
sum(bolig$liggetid == "0 dag", na.rm = TRUE)   # 0
sum(bolig$liggetid == "1 dag", na.rm = TRUE)   # 269

# Kan adressen bruges som unik nøgle?
adresse <- paste(med_adresse$vej, med_adresse$vejnr, med_adresse$postnr)
sum(duplicated(adresse))   # 10 -> adressen er ikke unik


# ---- Ekstra analyse: Er fejlen ved Tousvej et mønster? ----

# Række 1 og 502 er tomme og deler filen i to scrapes.
# Jeg fjerner rækker uden kvmpris, så der ikke er NA.
blok1 <- subset(bolig[1:501, ], !is.na(kvmpris))
blok2 <- subset(bolig[502:2552, ], !is.na(kvmpris))

# De to blokke har forskellig liggetid
table(blok1$liggetid)   # 1-3 dage
table(blok2$liggetid)   # 6-20 dage

# Hvorfor grænserne 0,95-1,35?
# I blok 2 er medianen 1,07, og halvdelen af boligerne ligger mellem 1,03 og 1,17
summary(blok2$pris / blok2$kvmpris / blok2$størrelse)

# Funktion: andel boliger hvor pris / kvmpris passer med boligarealet
andel_passer <- function(data, lav, hoej) {
  forhold <- data$pris / data$kvmpris / data$størrelse
  mean(forhold > lav & forhold < hoej)
}

andel_passer(blok1, 0.95, 1.35)   # 0,12
andel_passer(blok2, 0.95, 1.35)   # 0,93

# Er resultatet følsomt over for grænserne? Nej:
andel_passer(blok1, 1.00, 1.25)   # 0,08
andel_passer(blok2, 1.00, 1.25)   # 0,77
andel_passer(blok1, 0.90, 1.50)   # 0,18
andel_passer(blok2, 0.90, 1.50)   # 0,98

# Sammenhæng mellem pris og kvmpris
cor(blok1$pris, blok1$kvmpris)   # -0,01 -> ingen sammenhæng: prisen er forskudt
cor(blok2$pris, blok2$kvmpris)   #  0,89 -> stærk sammenhæng, som forventet

# Samme boliger to gange med forskellig pris
bolig[194:209, ]

# Ekstreme priser: Esbjerg (blok 1) og Klampenborg (blok 2)
bolig[c(329, 1256), ]

10657 * 193      # ca. 2,1 mio. kr. -> Esbjerg til 45 mio. kr. er en fejl

51000000 / 169014  # 302 m2 -> passer med 285 m2, Klampenborg er reel
