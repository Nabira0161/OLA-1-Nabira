# =====================================================
# OLA 1 - Opgave 4: Dataframes
# =====================================================

library(tidyr)     # pivot_wider()
library(ggplot2)   # graf


# ---- 4.1 Månedlige observationer ----

# A, B, C og D ni gange hver
Klasse <- rep(c("A", "B", "C", "D"), each = 9)

# Uge 1 til 9, fire gange (en gang for hver klasse)
Uge    <- rep(seq(1, 9), times = 4)

# Selvvalgte scores (en for hver klasse og uge)
Score <- c(12, 14, 13, 16, 15, 17, 19, 21, 20,   # A
           18, 17, 19, 18, 19, 17, 19, 18, 20,   # B
           22, 21, 23, 19, 20, 18, 16, 17, 15,   # C
           14, 15, 16, 15, 17, 16, 18, 17, 19)   # D

# Saml til dataframe
data <- data.frame(Klasse, Uge, Score)

dim(data)        # 36 rækker, 3 kolonner
head(data, 20)


# ---- 4.2 Kvartalsvise observationer ----

# rbind() skal have noget at tilføje rækker til
data2 <- data.frame(
  Klasse = character(),
  Uge    = numeric(),
  Score  = numeric()
)

for (i in 1:nrow(data)) {
  if (i %% 3 == 0) {
    ny_raekke <- data.frame(
      Klasse = data$Klasse[i],
      Uge    = data$Uge[i],
      # Gennemsnit for uge 1-3, 4-6 og 7-9 - ikke et rullende gennemsnit
      Score  = mean(data$Score[(i - 2):i])
    )
    data2 <- rbind(data2, ny_raekke)
  }
}

data2            # 12 rækker, 3 kolonner


# ---- 4.3 Pivot ----

# pivot_wider gør klasserne til hver sin kolonne - fra langt til bredt format
data3 <- pivot_wider(data2,
                     names_from  = Klasse,
                     values_from = Score)
data3


# ---- Graf: procentvis ændring fra uge 1-3 til uge 7-9 ----

# Række 1 i data3 er uge 1-3, række 3 er uge 7-9
start <- c(data3$A[1], data3$B[1], data3$C[1], data3$D[1])
slut  <- c(data3$A[3], data3$B[3], data3$C[3], data3$D[3])

aendring <- data.frame(Klasse  = c("A", "B", "C", "D"),
                       Procent = (slut - start) / start * 100)
# Tekst til søjlerne, fx "53,8 %"
aendring$Tekst <- paste0(format(round(aendring$Procent, 1), decimal.mark = ",", trim = TRUE), " %")
aendring

graf1 <- ggplot(aendring, aes(x = Klasse, y = Procent, fill = Klasse)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.7) +
  geom_text(aes(label = Tekst,
                vjust = ifelse(Procent > 0, -0.6, 1.6)),
            fontface = "bold", size = 5) +
  scale_fill_manual(values = c("A" = "#2f5fb3", "B" = "#e8833a",
                               "C" = "#2a9d8f", "D" = "#8e5cc4"),
                    guide = "none") +   # klassen står allerede under søjlen
  scale_y_continuous(limits = c(-40, 70), breaks = seq(-40, 60, 20),
                     labels = function(x) paste0(x, " %")) +
  labs(title = "Klasse A forbedrer sig med 54 %, mens klasse C falder med 27 %",
       subtitle = "Ændring i gennemsnitlig score fra uge 1-3 til uge 7-9",
       x = "Klasse",
       y = "Ændring i procent",
       caption = "Kilde: egne data og egne beregninger (R), 36 ugentlige scores") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(color = "grey40", margin = margin(t = 8, b = 14)),
        plot.caption = element_text(color = "grey50", size = 9, hjust = 0, face = "italic"),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.line.y = element_line(color = "black", linewidth = 0.7),
        axis.ticks.y = element_line(color = "black"),
        axis.title.x = element_text(margin = margin(t = 14)),
        axis.title.y = element_text(margin = margin(r = 14)),
        plot.margin = margin(20, 25, 15, 20))
graf1
ggsave("graf1_opg4.png", graf1, width = 10, height = 6, dpi = 300, bg = "white")   # gem som png

