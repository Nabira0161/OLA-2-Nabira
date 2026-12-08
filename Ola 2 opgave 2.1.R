# =====================================================
# OLA 2 - Opgave 2.1: Opdatering af DI's forbrugertillidsindikator
# =====================================================

library(dkstat)    # data fra Danmarks Statistik
library(dplyr)     # filter, mutate, summarise osv.
library(tidyr)     # pivot_wider
library(ggplot2)   # graf


# ---- 2.1 Opdatering af DI's forbrugertillidsindikator ----

# 1) Forbrugertillid fra FORV1 (månedlig)

meta_forv <- dst_meta("FORV1")
meta_forv$values$INDIKATOR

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


# 2) Privatforbrug fra NKHC1 (kvartalsvis)

forbrug <- dst_get_data("NKHC1", query = list(
  FORBRUGSART = "Privatforbrug",
  PRISENHED   = "2020-priser, kædede værdier",
  SÆSON       = "Sæsonkorrigeret", Tid = "*"))

# Sorter efter tid, så lag() tager det rigtige kvartal
forbrug <- arrange(forbrug, TID)

# Hvilket kvartal, fx "2016K2" (samme format som i tillid)
forbrug$kvartal <- paste0(format(forbrug$TID, "%Y"), "K",
                          substr(quarters(forbrug$TID), 2, 2))

# Årlig realvækst: samme kvartal året før (4 kvartaler tilbage)
forbrug$vækst <- (forbrug$value / lag(forbrug$value, 4) - 1) * 100

tail(forbrug)


# 3) Saml tillid og vækst (kun kvartaler, der findes i begge)

data <- inner_join(tillid, forbrug[, c("kvartal", "vækst")],
                   by = "kvartal")
data <- filter(data, !is.na(vækst))

# Tal til x-aksen i graferne: 2016K2 -> 2016.25
data$tid <- as.numeric(substr(data$kvartal, 1, 4)) +
  (as.numeric(substr(data$kvartal, 6, 6)) - 1) / 4

# Kontrolperiode: samme periode som DI (2016)
kontrol <- filter(data, kvartal <= "2016K2")

# Seneste kvartal med både tillid og forbrugsvækst (fx "2026K3")
seneste <- max(data$kvartal)

range(kontrol$kvartal)   # 2000K1 - 2016K2
range(data$kvartal)      # 2000K1 - seneste kvartal
nrow(kontrol)            # 66 kvartaler
nrow(data)


# 4) Grafer som i DI (2016): søjler = vækst (højre akse), linje = DI-FTI (venstre akse)

# Væksten ganges med 3, så søjlerne passer til venstre akse.
# Højre akse dividerer med 3 igen, så den viser den rigtige vækst i procent.
faktor <- 3

# Funktion, så de to grafer laves på samme måde
lav_graf <- function(df, titel, undertitel) {
  ggplot(df, aes(x = tid)) +
    geom_col(aes(y = vækst * faktor, fill = "Årlig realvækst i privatforbruget (højre akse)"),
             width = 0.18) +
    geom_line(aes(y = di_fti, color = "DI's forbrugertillidsindikator"), linewidth = 1) +
    geom_hline(yintercept = 0, color = "grey60") +
    scale_y_continuous(name = "Nettotal",
                       sec.axis = sec_axis(~ . / faktor, name = "Pct.")) +
    scale_x_continuous(breaks = seq(2000, 2026, 1)) +   # alle årstal
    scale_fill_manual(values = "#1f9bd1", name = NULL) +
    scale_color_manual(values = "grey30", name = NULL) +
    labs(title = titel, subtitle = undertitel, x = NULL,
         caption = "Kilde: Danmarks Statistik (FORV1 og NKHC1), DI (2016) og egne beregninger") +
    guides(fill = guide_legend(order = 1), color = guide_legend(order = 2)) +
    theme_minimal() +
    theme(legend.position = "bottom",
          panel.grid         = element_blank(),
          # Streger ved akserne og ved hvert årstal (samme stil som Graf 4)
          axis.line          = element_line(color = "grey30"),
          axis.ticks         = element_line(color = "grey30"),
          axis.ticks.length  = unit(5, "pt"),
          axis.text.x        = element_text(angle = 90, vjust = 0.5, hjust = 1),
          plot.title    = element_text(face = "bold", margin = margin(b = 10)),
          plot.subtitle = element_text(color = "grey40", margin = margin(b = 25)),
          plot.caption  = element_text(color = "grey50", face = "italic", hjust = 0,
                                       margin = margin(t = 15)),
          axis.title.y       = element_text(margin = margin(r = 12)),
          axis.title.y.right = element_text(margin = margin(l = 12)),
          plot.margin = margin(20, 20, 15, 20))
}

graf2 <- lav_graf(kontrol,
                  "DI's indikator fulgte forbruget tæt frem til 2016",
                  "DI-FTI og årlig realvækst i privatforbruget, 2000K1-2016K2")
graf2
ggsave("graf2_ola2.png", graf2, width = 10, height = 6, dpi = 300, bg = "white")

graf3 <- lav_graf(data,
                  "Siden 2024 er forbruget steget, selvom tilliden er lav",
                  paste0("DI-FTI og årlig realvækst i privatforbruget, 2000K1-", seneste))
graf3
ggsave("graf3_ola2.png", graf3, width = 10, height = 6, dpi = 300, bg = "white")


# 5) Korrelation og R² (i en simpel regression er R² = korrelation²)

resultat <- data.frame(
  periode   = c("2000K1-2016K2", "2000K1-2016K2",
                paste0("2000K1-", seneste), paste0("2000K1-", seneste)),
  indikator = c("DI-FTI", "DST-FTI", "DI-FTI", "DST-FTI"),
  korrelation = c(cor(kontrol$di_fti, kontrol$vækst),
                  cor(kontrol$dst_fti, kontrol$vækst),
                  cor(data$di_fti, data$vækst),
                  cor(data$dst_fti, data$vækst)))
resultat$R2 <- resultat$korrelation^2

resultat$korrelation <- round(resultat$korrelation, 4)
resultat$R2          <- round(resultat$R2, 4)
resultat

