# =====================================================
# OLA 1 - Opgave 3: Tilfældigheder og terninger
# =====================================================

library(ggplot2)   # grafer

set.seed(123)   # samme tilfældige tal hver gang jeg kører koden


# ---- 3.1 Funktion til terninger ----

terning <- 1:6   # terningens seks sider

# Slå 25.000 gange. replace = TRUE: samme tal kan komme igen
kast <- sample(terning, 25000, replace = TRUE)

# Tæl 5'erne
antal_femmere <- sum(kast == 5)
antal_femmere                   # 4162

# Sandsynlighed i procent
antal_femmere / 25000 * 100     # 16,65 %


# ---- 3.2 Plot I: 6 terninger, 10.000 gange ----

# Funktion: slå 6 terninger og læg dem sammen
kast6 <- function() {
  seks_kast <- sample(terning, 6, replace = TRUE)
  sum(seks_kast)
}

# Kør funktionen 10.000 gange
resultater <- replicate(10000, kast6())

# Procent for hver sum
procent <- table(resultater) / 10000 * 100

# Tabellen laves om til en dataframe, så ggplot kan bruge den
df10k <- data.frame(procent)
names(df10k) <- c("sum", "procent")
df10k$sum <- as.numeric(as.character(df10k$sum))   # tekst til tal

graf1 <- ggplot(df10k, aes(x = sum, y = procent, fill = sum == 21)) +
  geom_col() +
  annotate("text", x = 21, y = 10.1, label = "9,6 %",
           fontface = "bold", color = "#e8833a", size = 5) +
  scale_fill_manual(values = c("#2f5fb3", "#e8833a"), guide = "none") +
  scale_x_continuous(breaks = seq(6, 36, 3), limits = c(5.4, 36.6)) +
  scale_y_continuous(breaks = seq(0, 9, 3), limits = c(0, 11)) +
  labs(title = "Summen 21 kommer oftest, men kun i hvert 10. kast",
       subtitle = "10.000 kast med 6 terninger. Den forventede sum er 21 (markeret)",
       x = "Sum af 6 terninger",
       y = "Andel af kast (%)",
       caption = "Kilde: egne beregninger (simulering i R), 10.000 kast") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"),
        plot.caption = element_text(color = "grey50", face = "italic", hjust = 0),
        plot.caption.position = "plot",
        panel.grid.minor = element_blank())
graf1
ggsave("graf1.png", graf1, width = 10, height = 6, dpi = 300, bg = "white")   # gem som png

mean(resultater)               # gennemsnit: 21,0
mean(resultater == 21) * 100   # præcis 21: 9,63 %


# ---- 3.3 Plot II: 6 terninger, 1.000.000 gange ----

resultater2 <- replicate(1000000, kast6())   # tager et par sekunder

procent2 <- table(resultater2) / 1000000 * 100

df1m <- data.frame(procent2)
names(df1m) <- c("sum", "procent")
df1m$sum <- as.numeric(as.character(df1m$sum))

# Samme graf som graf 1, bare med de nye tal
graf2 <- ggplot(df1m, aes(x = sum, y = procent, fill = sum == 21)) +
  geom_col() +
  annotate("text", x = 21, y = 9.8, label = "9,3 %",
           fontface = "bold", color = "#e8833a", size = 5) +
  scale_fill_manual(values = c("#2f5fb3", "#e8833a"), guide = "none") +
  scale_x_continuous(breaks = seq(6, 36, 3), limits = c(5.4, 36.6)) +
  scale_y_continuous(breaks = seq(0, 9, 3), limits = c(0, 11)) +
  labs(title = "Med 1 mio. kast bliver fordelingen jævn og symmetrisk",
       subtitle = "1.000.000 kast med 6 terninger. Flere kast giver mindre tilfældig variation",
       x = "Sum af 6 terninger",
       y = "Andel af kast (%)",
       caption = "Kilde: egne beregninger (simulering i R), 1.000.000 kast") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"),
        plot.caption = element_text(color = "grey50", face = "italic", hjust = 0),
        plot.caption.position = "plot",
        panel.grid.minor = element_blank())
graf2
ggsave("graf2.png", graf2, width = 10, height = 6, dpi = 300, bg = "white")   # gem som png

mean(resultater2)               # gennemsnit: 21,0
mean(resultater2 == 21) * 100   # præcis 21: 9,30 %


# ---- 3.4 Lav dine egne data ----

tal <- c(1, 2, 3, 5, 6)

# Bland tallene i tilfældig rækkefølge
tilfaeldig <- sample(tal)
tilfaeldig                      # 5 3 6 1 2

# Matrix: kolonne 1 = 2 til 6, kolonne 2 = den tilfældige række
min_matrix <- cbind(2:6, tilfaeldig)
min_matrix

