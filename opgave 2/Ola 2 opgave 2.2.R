# =====================================================
# OLA 2 - Opgave 2.2: Forudsigelse af forbruget i næste kvartal
# =====================================================

# Opgaven spørger til husholdningernes forbrugsudgift.
# Forbruget findes til og med seneste kvartal (fx 2026K3),
# så jeg forudsiger det næste kvartal (fx 2026K4) med DI-FTI og DST-FTI.

library(dkstat)    # data fra Danmarks Statistik
library(dplyr)     # filter, summarise osv.
library(tidyr)     # pivot_wider
library(ggplot2)   # graf


# 1) Forbrugertillid fra FORV1 (samme som i 2.1)

meta_forv <- dst_meta("FORV1")
# F1 = DST's forbrugertillidsindikator
# F2, F4, F9 og F10 = de fire spørgsmål i DI's indikator (Baum, 2016)
valgte <- filter(meta_forv$values$INDIKATOR,
                 id %in% c("F1", "F2", "F4", "F9", "F10"))
valgte

forv <- dst_get_data("FORV1", query = list(INDIKATOR = valgte$text,
                                           Tid = "*"))

# Kun fra 2000, ligesom DI (2016)
forv <- filter(forv, TID >= as.Date("2000-01-01"))

# Kort kode for spørgsmålet: "F2 Familiens ..." -> "F2"
forv$kode    <- sub(" .*", "", forv$INDIKATOR)

# Hvilket kvartal måneden hører til, fx "2016K2"
forv$kvartal <- paste0(format(forv$TID, "%Y"), "K",
                       substr(quarters(forv$TID), 2, 2))

# Gennemsnit af de tre måneder i hvert kvartal
tillid <- summarise(group_by(forv, kvartal, kode),
                    value = mean(value), måneder = n(),
                    .groups = "drop")

# Kun hele kvartaler (alle tre måneder)
tillid <- filter(tillid, måneder == 3)
tillid$måneder <- NULL

# Fra lang til bred: en kolonne for hvert spørgsmål
tillid <- pivot_wider(tillid, names_from = kode,
                      values_from = value)

# DI-FTI = gennemsnit af de fire spørgsmål, DST-FTI = F1
tillid$di_fti  <- (tillid$F2 + tillid$F4 +
                     tillid$F9 + tillid$F10) / 4
tillid$dst_fti <- tillid$F1

tail(tillid)


# 2) Husholdningernes forbrugsudgift fra NKHC1

husholdning <- dst_get_data("NKHC1", query = list(
  FORBRUGSART = "Husholdningernes forbrugsudgifter",
  PRISENHED   = "2020-priser, kædede værdier",
  SÆSON       = "Sæsonkorrigeret", Tid = "*"))

husholdning <- arrange(husholdning, TID)
husholdning$kvartal <- paste0(format(husholdning$TID, "%Y"), "K",
                              substr(quarters(husholdning$TID), 2, 2))
husholdning$vækst <- (husholdning$value /
                        lag(husholdning$value, 4) - 1) * 100

data_husholdning <- inner_join(tillid,
                               husholdning[, c("kvartal", "vækst")],
                               by = "kvartal")
data_husholdning <- filter(data_husholdning, !is.na(vækst))
range(data_husholdning$kvartal)   # 2000K1 - 2026K3

# Seneste kvartal med både tillid og forbrugsvækst (fx "2026K3")
seneste <- max(data_husholdning$kvartal)


# 3) Model: vækst forklaret af tilliden (2000K1 - seneste kvartal)

model_di  <- lm(vækst ~ di_fti,  data = data_husholdning)
model_dst <- lm(vækst ~ dst_fti, data = data_husholdning)

coef(model_di)    # skæring og hældning
coef(model_dst)


# 4) Tilliden i næste kvartal (fx 2026K4)
# Forbruget findes ikke endnu, men FORV1 har de første måneder

næste <- filter(forv, kvartal > seneste)
unique(næste$TID)   # tjek: hvilke måneder er med

# Gennemsnit af de måneder, der er (her oktober og november)
næste <- summarise(group_by(næste, kvartal, kode),
                   value = mean(value), .groups = "drop")
næste <- pivot_wider(næste, names_from = kode,
                     values_from = value)

næste$di_fti  <- (næste$F2 + næste$F4 +
                    næste$F9 + næste$F10) / 4
næste$dst_fti <- næste$F1
næste


# 5) Forudsig væksten i næste kvartal

# unname() fjerner navnet "1", så kun tallet er tilbage
forudsigelse_di  <- unname(predict(model_di,  newdata = næste))
forudsigelse_dst <- unname(predict(model_dst, newdata = næste))

forudsigelse_di
forudsigelse_dst

# 95 % prædiktionsinterval (lwr = nederste grænse, upr = øverste grænse)
interval_di  <- predict(model_di,  newdata = næste,
                        interval = "prediction", level = 0.95)
interval_dst <- predict(model_dst, newdata = næste,
                        interval = "prediction", level = 0.95)

interval_di
interval_dst


# 6) Graf: vækst i 4. kvartal hvert år og forudsigelsen for 2026K4
# Kun 4. kvartaler, så forudsigelsen sammenlignes med samme kvartal i tidligere år

# Faktisk vækst i 4. kvartal (2000K4 bruger 1999K4 til væksten)
faktisk <- filter(data_husholdning, grepl("K4", kvartal))
faktisk <- data.frame(navn  = substr(faktisk$kvartal, 1, 4),   # "2000K4" -> "2000"
                      vækst = faktisk$vækst,
                      type  = "Faktisk vækst i 4. kvartal",
                      nedre = NA, øvre = NA)

# Forudsigelserne for 2026K4
forudsagt <- data.frame(
  navn  = c("2026 DI", "2026 DST"),
  vækst = c(forudsigelse_di, forudsigelse_dst),
  type  = c("Forudsigelse med DI-FTI", "Forudsigelse med DST-FTI"),
  nedre = c(interval_di[1, "lwr"], interval_dst[1, "lwr"]),
  øvre  = c(interval_di[1, "upr"], interval_dst[1, "upr"]))

graf_data <- rbind(faktisk, forudsagt)
# Behold rækkefølgen på x-aksen
graf_data$navn <- factor(graf_data$navn, levels = graf_data$navn)

graf4 <- ggplot(graf_data, aes(x = navn, y = vækst, fill = type)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(ymin = nedre, ymax = øvre), width = 0.4,
                color = "grey30", na.rm = TRUE) +
  geom_hline(yintercept = 0, color = "grey60") +
  # Stiplet linje skiller faktiske tal fra forudsigelserne
  geom_vline(xintercept = nrow(faktisk) + 0.5,
             linetype = "dashed", color = "grey50") +
  scale_y_continuous(breaks = seq(-8, 8, 2)) +   # tal for hver 2. procentpoint
  scale_fill_manual(values = c("Faktisk vækst i 4. kvartal" = "#1f9bd1",
                               "Forudsigelse med DI-FTI"    = "#e07b39",
                               "Forudsigelse med DST-FTI"   = "grey60"),
                    breaks = c("Faktisk vækst i 4. kvartal", "Forudsigelse med DI-FTI",
                               "Forudsigelse med DST-FTI"),
                    name = NULL) +
  labs(title = "Modellerne forudsiger et lille fald, men usikkerheden er stor",
       subtitle = paste("Årlig realvækst i husholdningernes forbrugsudgift i 4. kvartal, 2000-2025,",
                        "\nog forudsigelse for 2026K4 (streger = 95 % prædiktionsinterval)"),
       x = NULL, y = "Pct.",
       caption = "Kilde: Danmarks Statistik (FORV1 og NKHC1) og egne beregninger") +
  theme_minimal() +
  theme(legend.position = "bottom",
        panel.grid         = element_blank(),
        # Streger ved x- og y-aksen og ved hvert årstal
        axis.line          = element_line(color = "grey30"),
        axis.ticks         = element_line(color = "grey30"),
        axis.ticks.length  = unit(5, "pt"),
        plot.title    = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(color = "grey40", lineheight = 1.2,
                                     margin = margin(b = 25)),
        # Alle årstal, lodret så de ikke overlapper
        axis.text.x   = element_text(angle = 90, vjust = 0.5, hjust = 1),
        plot.caption  = element_text(color = "grey50", face = "italic", hjust = 0,
                                     margin = margin(t = 15)),
        axis.title.y = element_text(margin = margin(r = 12)),
        plot.margin  = margin(20, 20, 15, 20))

graf4
ggsave("graf4_ola2.png", graf4, width = 10, height = 6, dpi = 300, bg = "white")


# ---- 2.3 Salg resten af året ----

# Den faktiske vækst i de seneste kvartaler.
# Bruges til at sammenligne med gruppens forudsigelse for 2026K3
# (DI-FTI -0,24 % og DST-FTI -0,74 %)
tail(data_husholdning[, c("kvartal", "vækst")])

