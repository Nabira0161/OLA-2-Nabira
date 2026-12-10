# =====================================================
# OLA 2 - Opgave 3.2: Residualer
# =====================================================

# Kør først OLA2_opgave2_2.R og OLA2_opgave3_1.R.
# Denne fil bruger data_husholdning med de estimerede værdier fra 3.1.

library(ggplot2)


# 1) Residualer: faktisk vækst minus estimeret vækst
# Positiv residual = modellen har gættet for lavt

data_husholdning$residual_di  <- data_husholdning$vækst -
  data_husholdning$estimeret_di
data_husholdning$residual_dst <- data_husholdning$vækst -
  data_husholdning$estimeret_dst

summary(data_husholdning$residual_di)
summary(data_husholdning$residual_dst)


# 2) Fælles akser, så de to residualplot kan sammenlignes

x_graense <- range(c(data_husholdning$estimeret_di, data_husholdning$estimeret_dst))
y_graense <- range(c(data_husholdning$residual_di,  data_husholdning$residual_dst))

# Fælles udseende for alle tre grafer
tema <- theme_minimal() +
  theme(panel.grid        = element_blank(),
        axis.line         = element_line(color = "grey30"),
        axis.ticks        = element_line(color = "grey30"),
        axis.ticks.length = unit(5, "pt"),
        plot.title    = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(color = "grey40", margin = margin(b = 25)),
        plot.caption  = element_text(color = "grey50", face = "italic", hjust = 0,
                                     margin = margin(t = 15)),
        axis.title.x = element_text(margin = margin(t = 12)),
        axis.title.y = element_text(margin = margin(r = 12)),
        plot.margin  = margin(20, 20, 15, 20))

orange <- "#e07b39"   # farve til DI-modellen
grøn   <- "#1b998b"   # smaragd: farve til DST-modellen
lilla  <- "#8e3b85"   # mørk pink-lilla: prikker i graf 7

kilde <- "Kilde: Danmarks Statistik (FORV1 og NKHC1) og egne beregninger"


# 3) Graf 5 - DI-modellen: residualer mod estimerede værdier

graf5 <- ggplot(data_husholdning, aes(x = estimeret_di, y = residual_di)) +
  geom_hline(yintercept = 0, color = "grey60") +
  geom_point(color = orange, size = 2) +
  coord_cartesian(xlim = x_graense, ylim = y_graense) +
  labs(title = "DI-modellen: residualerne er spredt uden tydeligt mønster",
       subtitle = "Residualer mod estimeret årlig realvækst i husholdningernes forbrugsudgift, 2000K1-2026K3",
       x = "Estimeret vækst (%)", y = "Residual (procentpoint)", caption = kilde) +
  tema

graf5
ggsave("graf5_ola2.png", graf5, width = 10, height = 6, dpi = 300, bg = "white")


# 4) Graf 6 - DST-modellen: residualer mod estimerede værdier

graf6 <- ggplot(data_husholdning, aes(x = estimeret_dst, y = residual_dst)) +
  geom_hline(yintercept = 0, color = "grey60") +
  geom_point(color = grøn, size = 2) +
  coord_cartesian(xlim = x_graense, ylim = y_graense) +
  labs(title = "DST-modellen: residualerne spreder sig lidt mere",
       subtitle = "Residualer mod estimeret årlig realvækst i husholdningernes forbrugsudgift, 2000K1-2026K3",
       x = "Estimeret vækst (%)", y = "Residual (procentpoint)", caption = kilde) +
  tema

graf6
ggsave("graf6_ola2.png", graf6, width = 10, height = 6, dpi = 300, bg = "white")


# 5) Graf 7 - DST-modellen: residualer over tid

# Tal til x-aksen: 2016K2 -> 2016.25
data_husholdning$tid <- as.numeric(substr(data_husholdning$kvartal, 1, 4)) +
  (as.numeric(substr(data_husholdning$kvartal, 6, 6)) - 1) / 4

graf7 <- ggplot(data_husholdning, aes(x = tid, y = residual_dst)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_line(color = grøn) +
  geom_point(color = lilla, size = 1.8) +
  scale_x_continuous(breaks = 2000:2026) +   # alle årstal
  labs(title = "DST-modellen har gættet for lavt i alle kvartaler siden midten af 2024",
       subtitle = "Residualer for årlig realvækst i husholdningernes forbrugsudgift, 2000K1-2026K3",
       x = NULL, y = "Residual (procentpoint)", caption = kilde) +
  tema +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

graf7
ggsave("graf7_ola2.png", graf7, width = 10, height = 6, dpi = 300, bg = "white")
