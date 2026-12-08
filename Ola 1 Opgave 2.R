# =====================================================
# OLA 1 - Opgave 2: Korrelation og simpel lineær regression
# =====================================================

library(readr)          # parse_number(): tekst til tal
library(ggplot2)        # grafer
options(scipen = 999)   # vis store tal normalt


# ---- Indlæs data ----

# Læs filen som tekst
bolig <- read.csv("boligsiden (1).csv", colClasses = "character")

# Dansk talformat: punktum = tusindtal, komma = decimal
dansk <- locale(grouping_mark = ".", decimal_mark = ",")

# Tekst til tal
bolig$pris      <- parse_number(bolig$pris, locale = dansk)
bolig$kvmpris   <- parse_number(bolig$kvmpris, locale = dansk)
bolig$størrelse <- parse_number(bolig$størrelse, locale = dansk)
bolig$grund     <- parse_number(bolig$grund, locale = dansk)
bolig$mdudg     <- parse_number(bolig$mdudg, locale = dansk)
bolig$værelser  <- as.numeric(bolig$værelser)
bolig$opført    <- as.numeric(bolig$opført)
postnr_tal      <- as.numeric(bolig$postnr)


# ---- Nye variable ----

# Alder (antager data er fra 2026)
bolig$alder <- 2026 - bolig$opført

# Storby: København, Aarhus, Odense eller Aalborg. | = eller
bolig$storby <- ifelse(
  (postnr_tal >= 1000 & postnr_tal <= 2999) |   # København
    (postnr_tal >= 8000 & postnr_tal <= 8270) |   # Aarhus
    (postnr_tal >= 5000 & postnr_tal <= 5270) |   # Odense
    (postnr_tal >= 9000 & postnr_tal <= 9220),    # Aalborg
  "storby", "resten")


# ---- Vælg rækker ----

# Kun rigtige priser: række 503-2552 (se opgave 1)
rigtige_priser <- subset(bolig[502:2552, ], !is.na(kvmpris))   # 2048 boliger

# Alle boliger med kvmpris
data_lm <- subset(bolig, !is.na(kvmpris))                       # 2547 boliger


# ---- Udseende til alle grafer ----

mit_tema <- theme_minimal(base_size = 13) +
  theme(
    plot.title            = element_text(face = "bold", size = 17),          # fed overskrift
    plot.subtitle         = element_text(color = "grey40", margin = margin(t = 8, b = 14)),
    plot.caption          = element_text(color = "grey50", size = 9, hjust = 0, face = "italic"),  # kilde
    plot.title.position   = "plot",                                          # overskrift til venstre
    plot.caption.position = "plot",                                          # kilde til venstre
    panel.grid.minor      = element_blank(),                                 # færre streger
    axis.line             = element_line(color = "black", linewidth = 0.7),  # sorte akser
    axis.ticks            = element_line(color = "black"),
    axis.text.x           = element_text(margin = margin(t = 6)),            # luft
    axis.title.x          = element_text(margin = margin(t = 14)),           # luft
    axis.title.y          = element_text(margin = margin(r = 14)),           # luft
    plot.margin           = margin(20, 25, 15, 20)                           # luft rundt om
  )

blaa   <- "#2f5fb3"
orange <- "#e8833a"


# ---- Opgave 2.1: Beskrivende statistik ----

summary(data_lm[, c("kvmpris", "størrelse", "grund", "værelser", "alder", "mdudg")])

# Pris
median(rigtige_priser$pris)            # 2.370.000 kr.
mean(rigtige_priser$pris)              # 3.359.000 kr.
sd(rigtige_priser$pris)                # 3.503.000 kr. (stor spredning)
sum(rigtige_priser$pris > 20000000)    # 11 boliger over 20 mio.

# Kvadratmeterpris
median(data_lm$kvmpris)   # 14.306 kr.
mean(data_lm$kvmpris)     # 19.099 kr.
sd(data_lm$kvmpris)       # 15.984 kr.

# Størrelse
median(data_lm$størrelse)   # 150 m2
mean(data_lm$størrelse)     # 157 m2
sd(data_lm$størrelse)       # 52 m2

# Outliers
# Kvartiler (samme tal som 1st Qu. og 3rd Qu. i summary)
q1 <- quantile(data_lm$kvmpris, 0.25)   # 8.896 kr.
q3 <- quantile(data_lm$kvmpris, 0.75)   # 23.772 kr.

# Grænse = 3. kvartil + 1,5 x afstanden mellem kvartilerne
graense <- q3 + 1.5 * (q3 - q1)
graense                                                    # 46.084 kr.
sum(data_lm$kvmpris > graense)                             # 148 boliger (6 %)
mean(data_lm$kvmpris >= 5000 & data_lm$kvmpris <= 25000)   # 0,70 = 7 ud af 10

# Graf 1: Outliers i kvadratmeterprisen (histogram)

# Alt over 100.000 kr. samles i en søjle "100+"
data_lm$kvm_graf <- pmin(data_lm$kvmpris / 1000, 101)

graf1 <- ggplot(data_lm, aes(x = kvm_graf, fill = kvmpris > graense)) +
  geom_histogram(binwidth = 2.5, boundary = 0, color = "white") +
  geom_vline(xintercept = graense / 1000, linetype = "dashed", color = "grey30") +   # grænsen
  annotate("text", x = graense / 1000 + 2, y = 330, hjust = 0,
           label = "Grænse: 46.084 kr. pr. m²", color = "grey30") +
  annotate("text", x = 101.25, y = 8, vjust = -0.6, label = "8", fontface = "bold") +
  scale_fill_manual(values = c(blaa, orange), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  scale_x_continuous(breaks = c(seq(0, 90, 10), 101.25),
                     labels = c(seq(0, 90, 10), "100+")) +
  labs(title = "148 boliger (6 %) koster over 46.000 kr. pr. m²",
       subtitle = "Hver søjle viser antal boliger. 7 ud af 10 koster mellem 5.000 og 25.000 kr. pr. m².",
       x = "Kvadratmeterpris (1.000 kr.)", y = "Antal boliger",
       caption = "Kilde: boligsiden.dk (scrapede data) og egne beregninger, 2.547 boliger") +
  mit_tema
graf1
ggsave("graf1.png", graf1, width = 10, height = 6, dpi = 300, bg = "white")

# De mest ekstreme outliers. Jeg sletter dem ikke
subset(bolig, opført < 1500)      # Hobro: år 1200
subset(bolig, størrelse < 20)     # Fjerritslev: 10 m2
subset(bolig, pris >= 45000000)   # Klampenborg, Valby, Esbjerg (Esbjerg = fejl)

# Er kvmpris = pris / størrelse? (1 = helt ens)
forhold <- rigtige_priser$kvmpris / (rigtige_priser$pris / rigtige_priser$størrelse)
mean(forhold > 0.99 & forhold < 1.01)   # 0,08 = kun 8 % ens
mean(forhold < 1)                       # 0,89 = oftest lavere (vægtet areal)

# Postnummer er en kategori
bolig$postnr <- as.factor(bolig$postnr)
length(table(bolig$postnr))     # 494 postnumre
sum(table(bolig$postnr) < 5)    # 318 har under 5 boliger -> brug storby
subset(bolig, postnr_tal < 1000)   # 3 rækker med postnummer 0 eller 1 (fejl)


# ---- Opgave 2.2: Korrelation ----

cor(rigtige_priser$størrelse, rigtige_priser$pris)   # 0,379
cor(data_lm$størrelse, data_lm$pris)                 # 0,294 med forkerte priser

# Tal til graf 2
cor(rigtige_priser$størrelse, rigtige_priser$pris)^2   # 0,14 = 14 %
lm(pris ~ størrelse, data = rigtige_priser)            # ca. 26.300 kr. pr. m2

# Graf 2: Størrelse og pris (punktplot)

graf2 <- ggplot(rigtige_priser,
                aes(x = størrelse, y = pris / 1000000)) +
  geom_point(aes(color = "En prik = en bolig"), alpha = 0.3, size = 1.8) +
  geom_smooth(aes(color = "Regressionslinje"), method = "lm", se = FALSE, linewidth = 1.4) +
  # Rød ring om Klampenborg
  annotate("point", x = 285, y = 51, shape = 21, size = 4, color = "#d62728", stroke = 1.2) +
  annotate("segment", x = 300, xend = 340, y = 51, yend = 51, color = "grey50") +
  annotate("text", x = 345, y = 51, hjust = 0, color = "grey20",
           label = "Klampenborg: 51 mio. kr.") +
  # Forklaring øverst
  scale_color_manual(name = NULL,
                     values = c("En prik = en bolig" = blaa, "Regressionslinje" = orange)) +
  guides(color = guide_legend(override.aes = list(shape = c(16, NA), linetype = c(0, 1),
                                                  alpha = 1, linewidth = c(0, 1.4)))) +
  scale_x_continuous(breaks = seq(50, 550, 50)) +
  labs(title = "Størrelsen forklarer kun 14 % af boligprisen",
       subtitle = "Hver ekstra m² giver ca. 26.000 kr. højere pris (r = 0,38)",
       x = "Størrelse (m²)", y = "Pris (mio. kr.)",
       caption = "Kilde: boligsiden.dk (scrapede data) og egne beregninger, række 503-2552 (2.048 boliger)") +
  mit_tema +
  theme(panel.grid.major.x = element_blank(),
        legend.position = "top",
        legend.justification = "left",
        legend.margin = margin(b = 5))
graf2
ggsave("graf2.png", graf2, width = 10, height = 6, dpi = 300, bg = "white")


# ---- Opgave 2.3: Simple regressioner (y = kvmpris) ----

# Pris er ikke x, fordi kvmpris er regnet ud fra pris
model1 <- lm(kvmpris ~ størrelse, data = data_lm)
model2 <- lm(kvmpris ~ grund, data = data_lm)
model3 <- lm(kvmpris ~ værelser, data = data_lm)
model4 <- lm(kvmpris ~ alder, data = data_lm)
model5 <- lm(kvmpris ~ mdudg, data = data_lm)

# Kig på: Estimate, p-værdi (Pr(>|t|)) og R-squared
summary(model1)   # 38,20    p < 0,001  R2 0,0155
summary(model2)   # -0,1995  p = 0,005  R2 0,0031
summary(model3)   # 1375     p < 0,001  R2 0,0174
summary(model4)   # -21,43   p = 0,002  R2 0,0038
summary(model5)   # 7,054    p < 0,001  R2 0,6561 -> bedst
# Alle er signifikante, men 1-4 forklarer under 2 %

nrow(data_lm)   # 2547 boliger i model 1-5

# Korrelationsmatrix
round(cor(data_lm[, c("kvmpris", "størrelse", "grund",
                      "værelser", "alder", "mdudg")]), 2)

# Model 6: storby
data6 <- subset(data_lm, !is.na(storby))      # 2376 boliger med postnummer
table(data6$storby)                           # resten 1968, storby 408
tapply(data6$kvmpris, data6$storby, median)   # 12.064,5 og 34.622

model6 <- lm(kvmpris ~ storby, data = data6)
summary(model6)   # 25.207 kr. mere i storby, R2 0,3717

# Graf 3: Storby og resten af landet (boxplot)

graf3 <- ggplot(data6, aes(x = storby, y = kvmpris / 1000, fill = storby)) +
  stat_boxplot(geom = "errorbar", width = 0.2, color = "grey30") +   # tværstreger
  geom_boxplot(width = 0.6, color = "grey20", linewidth = 0.4,
               outlier.size = 1.5, outlier.alpha = 0.25, outlier.color = "grey40") +
  # Medianen over hver kasse
  annotate("label", x = c(1, 2), y = c(27, 58), fontface = "bold", size = 3.8,
           label = c("Median 12.065 kr.", "Median 34.622 kr."),
           fill = "white", color = "grey15", linewidth = 0) +
  scale_fill_manual(values = c(blaa, orange), guide = "none") +
  scale_x_discrete(labels = c("Resten af landet\n1.968 boliger (83 %)",
                              "De fire største byer\n408 boliger (17 %)")) +
  labs(title = "En m² i storbyerne koster næsten tre gange så meget",
       subtitle = "Beliggenhed alene forklarer 37 % af kvadratmeterprisen.\nStorby = København, Aarhus, Odense og Aalborg",
       x = NULL, y = "Kvadratmeterpris (1.000 kr.)",
       caption = "Kilde: boligsiden.dk (scrapede data) og egne beregninger, 2.376 boliger med postnummer") +
  mit_tema +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(margin = margin(t = 12), lineheight = 1.3))
graf3
ggsave("graf3.png", graf3, width = 10, height = 6, dpi = 300, bg = "white")

# Ekstra analyse - model 7: flere x på en gang
model7 <- lm(kvmpris ~ storby + størrelse + grund +
               værelser + alder, data = data6)
summary(model7)   # R2 0,3874. Grund og værelser ikke signifikante


# ---- Opgave 2.4: Korrelation og regression ----

# R2 = korrelationen i anden
cor(data_lm$kvmpris, data_lm$mdudg)^2   # 0,656 = R2 i model 5
