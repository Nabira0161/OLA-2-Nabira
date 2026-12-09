# OPGAVE 4.4 – SIMPLE LINEÆRE REGRESSIONER: FORBRUGSGRUPPER OG FORBRUGERTILLID

# Kør først OLA2_opgave4_1.R (Ftillid) og OLA2_opgave4_3.R (forbrug).
# For hver af de 15 forbrugsgrupper laver vi to regressioner:
#   årlig realvækst ~ DST-FTI   og   årlig realvækst ~ DI-FTI
# = 30 regressioner. Summary gemmes i to lister.

library(tidyverse)
library(ggplot2)


# 1. FORBRUGERTILLID PR. KVARTAL (DST og DI) – samme metode som i opgave 2

# 1a. Kort kode, år, måned og kvartal
tillid <- Ftillid %>%
  mutate(
    kode = sub(" .*", "", indikator),            # "F2 Familiens ..." -> "F2"
    aar  = as.numeric(substr(maaned, 1, 4)),     # tegn 1-4 = år
    mdr  = as.numeric(substr(maaned, 6, 7)),     # tegn 6-7 = måned
    kvartal = ifelse(mdr <= 3, 1,
                     ifelse(mdr <= 6, 2,
                            ifelse(mdr <= 9, 3, 4)))
  )

# 1b. Kun de fem spørgsmål vi skal bruge, fra 2000
tillid <- tillid %>%
  filter(kode %in% c("F1", "F2", "F4", "F9", "F10"), aar >= 2000)

# 1c. Gennemsnit af de tre måneder i hvert kvartal
tillid <- tillid %>%
  group_by(aar, kvartal, kode) %>%
  summarise(vaerdi = mean(vaerdi), maaneder = n(), .groups = "drop")

# 1d. Kun hele kvartaler (tre måneder)
tillid <- tillid %>%
  filter(maaneder == 3)

# 1e. Én kolonne pr. spørgsmål (bred tabel)
tillid <- tillid %>%
  select(aar, kvartal, kode, vaerdi) %>%
  pivot_wider(names_from = kode, values_from = vaerdi)

# 1f. DST-FTI = F1 og DI-FTI = gennemsnit af F2, F4, F9 og F10
tillid$dst_fti <- tillid$F1
tillid$di_fti  <- (tillid$F2 + tillid$F4 + tillid$F9 + tillid$F10) / 4

tillid <- tillid %>%
  select(aar, kvartal, dst_fti, di_fti)

tail(tillid)


# 2. ÅRLIG REALVÆKST I HVER FORBRUGSGRUPPE (Y-variablen)

# 2a. Kun 2020-priser, kædede værdier, sæsonkorrigeret
vaekst_grupper <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret"
  )

# 2b. Sorter efter gruppe og tid
vaekst_grupper <- vaekst_grupper %>%
  arrange(navn, aar, kvartal)

# 2c. Vækst i forhold til samme kvartal året før (1999 bruges til at regne 2000 ud)
vaekst_grupper <- vaekst_grupper %>%
  group_by(navn) %>%
  mutate(vaekst = (Værdi / lag(Værdi, 4) - 1) * 100) %>%
  ungroup() %>%
  select(navn, aar, kvartal, vaekst)


# 3. SAML FORBRUG OG TILLID (2000K1–2026K3)

reg_data <- vaekst_grupper %>%
  inner_join(tillid, by = c("aar", "kvartal")) %>%
  filter(aar >= 2000)

range(reg_data$aar)                    # 2000–2026
sum(is.na(reg_data$vaekst))            # antal NA (skal være 0)
reg_data %>% count(navn)               # antal kvartaler pr. gruppe


# 4. 30 REGRESSIONER – SUMMARY GEMMES I TO LISTER

grupper <- unique(reg_data$navn)       # de 15 forbrugsgrupper

# 4a. 15 regressioner med DI – gemmes i listen summary_di

summary_di <- list()

for (gruppe in grupper) {
  d <- filter(reg_data, navn == gruppe)                       # data for én gruppe
  summary_di[[gruppe]] <- summary(lm(vaekst ~ di_fti, data = d))
}


# 4b. 15 regressioner med DST – gemmes i listen summary_dst

summary_dst <- list()

for (gruppe in grupper) {
  d <- filter(reg_data, navn == gruppe)                       # data for én gruppe
  summary_dst[[gruppe]] <- summary(lm(vaekst ~ dst_fti, data = d))
}

length(summary_di)                    # 15
length(summary_dst)                   # 15

# Eksempel: hele summary for én gruppe
summary_di[["Boligudstyr, husholdningstjenester mv."]]
summary_dst[["Boligudstyr, husholdningstjenester mv."]]


# 5. HENT R², HÆLDNING OG P-VÆRDI UD AF LISTERNE

resultat <- data.frame()

for (gruppe in grupper) {
  
  s_dst <- summary_dst[[gruppe]]
  s_di  <- summary_di[[gruppe]]
  
  ny_raekke <- data.frame(
    navn   = gruppe,
    r2_dst = s_dst$r.squared,               # forklaringsgrad
    r2_di  = s_di$r.squared,
    b_dst  = s_dst$coefficients[2, 1],      # hældning
    b_di   = s_di$coefficients[2, 1],
    p_dst  = s_dst$coefficients[2, 4],      # p-værdi for hældningen
    p_di   = s_di$coefficients[2, 4]
  )
  
  resultat <- bind_rows(resultat, ny_raekke)
}

# Hvilken indikator har højest R²?
resultat$bedst <- ifelse(resultat$r2_di > resultat$r2_dst, "DI", "DST")

# Afrund og sorter efter R² for DI
resultat$r2_dst <- round(resultat$r2_dst, 3)
resultat$r2_di  <- round(resultat$r2_di, 3)
resultat$b_dst  <- round(resultat$b_dst, 3)
resultat$b_di   <- round(resultat$b_di, 3)
resultat$p_dst  <- signif(resultat$p_dst, 2)
resultat$p_di   <- signif(resultat$p_di, 2)

resultat <- arrange(resultat, desc(r2_di))
resultat

# Opsummering
sum(resultat$bedst == "DI")           # antal grupper hvor DI har højest R²
sum(resultat$p_dst < 0.05)            # antal signifikante DST-modeller
sum(resultat$p_di  < 0.05)            # antal signifikante DI-modeller

# Er alle signifikante sammenhænge positive? (skal give samme tal som ovenfor)
sum(resultat$b_di  > 0 & resultat$p_di  < 0.05)
sum(resultat$b_dst > 0 & resultat$p_dst < 0.05)


# 6. GRAF 12 – R² FOR DST OG DI I HVER FORBRUGSGRUPPE

graf12_data <- resultat %>%
  select(navn, r2_dst, r2_di) %>%
  pivot_longer(c(r2_dst, r2_di), names_to = "indikator", values_to = "r2") %>%
  mutate(
    indikator = ifelse(indikator == "r2_di", "DI-FTI", "DST-FTI"),
    r2_pct    = r2 * 100
  )

graf12_data$navn <- factor(graf12_data$navn, levels = resultat$navn[order(resultat$r2_di)])

graf12 <- ggplot(graf12_data, aes(x = navn, y = r2_pct, fill = indikator)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("DI-FTI" = "#1f9bd1", "DST-FTI" = "#e07b39")) +
  scale_y_continuous(labels = function(x) paste0(x, " %"),
                     expand = expansion(mult = c(0, 0.05))) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = "DI's indikator forklarer forbruget bedst i de fleste grupper",
       subtitle = "Forklaringsgrad (R²) for årlig realvækst i hver forbrugsgruppe, 2000K1–2026K3",
       x = NULL, y = "R² (%)", fill = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKHC021) og egne beregninger") +
  theme_minimal(base_size = 12) +
  theme(plot.title          = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.subtitle       = element_text(size = 11, hjust = 0.5, margin = margin(b = 15)),
        plot.title.position = "plot",
        axis.title.x        = element_text(face = "bold", margin = margin(t = 10)),
        legend.position     = "top",
        panel.grid.major.y  = element_blank(),
        panel.grid.minor    = element_blank(),
        plot.caption        = element_text(hjust = 0, size = 9, face = "italic", margin = margin(t = 15)),
        plot.margin         = margin(20, 30, 20, 20))

graf12
ggsave("graf12_ola2.png", graf12, width = 9, height = 6, dpi = 200, bg = "white")


# 7. GRAF 13 – DEN STÆRKESTE SAMMENHÆNG: VÆKST, DST OG DI OVER TID

valgt <- resultat$navn[1]             # gruppen med højest R² for DI (øverst i resultat)
valgt

graf13_data <- reg_data %>%
  filter(navn == valgt) %>%
  mutate(tid = aar + (kvartal - 1) / 4)

faktor <- 2                           # vækst ganges med 2, så den passer til tillidsaksen

graf13 <- ggplot(graf13_data, aes(x = tid)) +
  
  # søjler = årlig realvækst (højre akse)
  geom_col(aes(y = vaekst * faktor, fill = "Årlig realvækst (højre akse)"), width = 0.2) +
  
  # linjer = DST og DI (venstre akse)
  geom_line(aes(y = dst_fti, color = "DST's forbrugertillidsindikator"), linewidth = 1.1) +
  geom_line(aes(y = di_fti,  color = "DI's forbrugertillidsindikator"),  linewidth = 1.1) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.5) +
  
  scale_fill_manual(values = c("Årlig realvækst (højre akse)" = "#9ecae1"), name = NULL) +
  scale_color_manual(values = c("DST's forbrugertillidsindikator" = "#e07b39",
                                "DI's forbrugertillidsindikator"  = "#006d8f"), name = NULL) +
  
  # to y-akser: tillid til venstre, vækst til højre
  scale_y_continuous(name = "Forbrugertillid (nettotal)",
                     sec.axis = sec_axis(~ . / faktor, name = "Årlig realvækst (%)")) +
  scale_x_continuous(breaks = seq(2000, 2026, 2)) +
  
  labs(title = paste("Realvæksten i", tolower(valgt), "følger forbrugertilliden"),
       subtitle = "DST og DI sammenholdt med årlig realvækst, 2000K1–2026K3",
       x = NULL,
       caption = "Kilde: Danmarks Statistik (FORV1 og NKHC021) og egne beregninger") +
  
  theme_minimal(base_size = 12) +
  theme(plot.title          = element_text(size = 15, face = "bold", hjust = 0.5),
        plot.subtitle       = element_text(size = 11, hjust = 0.5, margin = margin(b = 15)),
        plot.title.position = "plot",
        axis.title.y        = element_text(face = "bold"),
        axis.title.y.right  = element_text(face = "bold"),
        legend.position     = "bottom",
        legend.box          = "vertical",
        panel.grid.minor    = element_blank(),
        plot.caption        = element_text(hjust = 0, size = 9, face = "italic", margin = margin(t = 15)),
        plot.margin         = margin(20, 30, 20, 20))

graf13
ggsave("graf13_ola2.png", graf13, width = 9, height = 6, dpi = 200, bg = "white")
