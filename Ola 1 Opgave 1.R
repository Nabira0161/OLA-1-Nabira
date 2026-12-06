# =====================================================
# OLA 1 - Opgave 1: Kan man stole på scrapede boligdata?
# =====================================================

library(readr)   # pakke med parse_number(), som laver tekst om til tal


# ---- Indlæs data ----

# Læs csv-filen. Alt læses som tekst,
# ellers læser R fx "41.595" som 41,595 i stedet for 41595
bolig <- read.csv("boligsiden (1).csv", colClasses = "character")

# Fortæl R at punktum er tusindtalsseparator (som på dansk)
dansk <- locale(grouping_mark = ".", decimal_mark = ",")

# Lav de tre kolonner om til tal, fx "3.195.000 kr." -> 3195000
bolig$pris      <- parse_number(bolig$pris, locale = dansk)
bolig$kvmpris   <- parse_number(bolig$kvmpris, locale = dansk)
bolig$størrelse <- parse_number(bolig$størrelse, locale = dansk)


# ---- Opgave 1.1: Find de to huse ----

# Find husene fra billederne (tallet til venstre i outputtet er rækkenummeret)
subset(bolig, vej == "tousvej" & vejnr == "106")   
subset(bolig, vej == "egevej" & vejnr == "20")     

# Tousvej: hvilken pris passer med kvmpris 41.595?
# pris / kvmpris = det areal, Boligsiden har regnet med

5998000 / 41595   # 144,2 m2 -> Boligsidens pris giver mening
3195000 / 41595   # 76,8 m2  -> csv-filens pris er forkert (huset er 120 m2)

# Samme tjek for alle boliger:
# TRUE hvis pris / kvmpris ligger tæt på boligarealet

bolig$passer <- bolig$pris / bolig$kvmpris > 0.95 * bolig$størrelse &
  bolig$pris / bolig$kvmpris < 1.35 * bolig$størrelse

# Del filen i de to scrapes (række 1 og 502 er tomme)
# og fjern rækker uden kvmpris, så der ikke er NA
blok1 <- subset(bolig[1:501, ], !is.na(kvmpris))
blok2 <- subset(bolig[502:2552, ], !is.na(kvmpris))

# Andel af boliger hvor prisen passer
mean(blok1$passer)   # 0,12 -> prisen passer næsten aldrig i blok 1
mean(blok2$passer)   # 0,93 -> prisen passer næsten altid i blok 2

# Sammenhæng mellem pris og kvmpris
cor(blok1$pris, blok1$kvmpris)   # -0,01 -> ingen sammenhæng: prisen er forskudt
cor(blok2$pris, blok2$kvmpris)   #  0,89 -> stærk sammenhæng, som forventet


# ---- Opgave 1.2: To udvalgte boliger ----

# Find vores to boliger
subset(bolig, vej == "faurskovvej" | vej == "vaebnerhatten")   # række 2466 og 750

# Passer pris og kvmpris sammen i rækken?
2495000 / 24533   # 101,7 m2 -> passer med det vægtede areal på Boligsiden
6500000 / 20386   # 318,8 m2 -> passer ikke (boligen er 165 m2)


# ---- Opgave 1.3: NA-værdier ----

# Antal NA i hver af de 12 oprindelige kolonner
colSums(is.na(bolig[, 1:12]))

# Del boligerne op efter, om de har en adresse
uden_adresse <- subset(bolig, is.na(vej) & !is.na(pris))       # 171 boliger
med_adresse  <- subset(bolig, !is.na(vej) & !is.na(kvmpris))

# Er boligerne uden adresse anderledes? (median-kvmpris)
median(uden_adresse$kvmpris)   # 20.077 kr. -> dyrere
median(med_adresse$kvmpris)    # ca. 14.050 kr.


# ---- Opgave 1.3: Kan adressen bruges som unik nøgle? ----

# Sæt vej, vejnr og postnr sammen til en adresse
adresse <- paste(med_adresse$vej, med_adresse$vejnr, med_adresse$postnr)

# Tæl adresser der optræder mere end en gang
sum(duplicated(adresse))   # 10 -> adressen er ikke unik
