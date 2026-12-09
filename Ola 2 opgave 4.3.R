# OPGAVE 4.3 – HUSHOLDNINGERNES FORBRUG FORDELT PÅ GRUPPER (NKHC021)

# 1. PAKKER

library(dkstat)      # data fra Danmarks Statistik
library(tidyverse)   # databehandling
library(ggplot2)     # grafer


# 2. HENT ALLE FORMÅL, PRISENHEDER, SÆSONER OG KVARTALER (også de nyeste)

forbrug_raw <- dst_get_data(
  table = "NKHC021",
  FORMAAAL = "*",
  PRISENHED = "*",
  SÆSON = "*",
  Tid = "*"
)


# 3. KORTERE KOLONNENAVNE OG UNDERSØG DATA

names(forbrug_raw) <- c("Formål", "Prisenhed", "Sæson", "Tid", "Værdi")

str(forbrug_raw)
unique(forbrug_raw$Prisenhed)
unique(forbrug_raw$Sæson)


# 4. KONTROL AF NA OG DUBLETTER – OG FJERN DEM

sum(is.na(forbrug_raw$Værdi))     # antal NA
sum(duplicated(forbrug_raw))      # antal dubletter

forbrug <- forbrug_raw %>%
  distinct() %>%
  filter(!is.na(Værdi))


# 5. FJERN "I ALT" (det er det samlede forbrug, ikke en gruppe)

forbrug <- forbrug %>%
  filter(Formål != "CPT I alt")

length(unique(forbrug$Formål))    # antal forbrugsgrupper (15)


# 6. ÅR OG KVARTAL UD FRA DATOEN ("2026-07-01" = 2026K3)

forbrug <- forbrug %>%
  mutate(
    aar = as.numeric(substr(Tid, 1, 4)),   # tegn 1-4 = år
    mdr = as.numeric(substr(Tid, 6, 7)),   # tegn 6-7 = første måned i kvartalet
    kvartal = ifelse(
      mdr <= 3, 1,
      ifelse(
        mdr <= 6, 2,
        ifelse(
          mdr <= 9, 3, 4
        )
      )
    ),
    navn = substr(Formål, 5, 100)          # navn uden koden "CPA " osv.
  )

# Kontrol: hvilke kvartaler findes i 2026 (skal gå til og med K3)
forbrug %>%
  filter(aar == 2026) %>%
  distinct(aar, kvartal)


# 7. HVAD BRUGTE DANSKERNE FLEST PENGE PÅ I 2022?
# Løbende priser og ikke sæsonkorrigeret = de kroner, der faktisk blev brugt.
# Her må kvartalerne gerne lægges sammen.

forbrug_2022 <- forbrug %>%
  filter(
    Prisenhed == "V Løbende priser",
    Sæson == "N Ikke sæsonkorrigeret",
    aar == 2022
  ) %>%
  group_by(navn) %>%
  summarise(
    mio_kr = sum(Værdi),
    kvartaler = n(),          # skal være 4
    .groups = "drop"
  ) %>%
  arrange(desc(mio_kr))

forbrug_2022                  # alle 15 grupper
head(forbrug_2022, 1)         # størst


# 8. HVAD BRUGTE DANSKERNE FLEST PENGE PÅ I 2026? (faktiske tal, K1–K3)

forbrug_2026 <- forbrug %>%
  filter(
    Prisenhed == "V Løbende priser",
    Sæson == "N Ikke sæsonkorrigeret",
    aar == 2026
  ) %>%
  group_by(navn) %>%
  summarise(
    mio_kr = sum(Værdi),
    kvartaler = n(),          # 3 (K1–K3)
    .groups = "drop"
  ) %>%
  arrange(desc(mio_kr))

forbrug_2026                  # alle 15 grupper
head(forbrug_2026, 1)         # størst


# 9. GRAF 10 – ANDEL AF FORBRUGET I 2022 OG 2026 (kun faktiske tal)
# Procent i stedet for kroner, så de to år kan sammenlignes trods prisstigninger.

graf10_data <- forbrug %>%
  filter(
    Prisenhed == "V Løbende priser",
    Sæson == "N Ikke sæsonkorrigeret",
    aar == 2022 | aar == 2026          # hele 2022 (K1–K4) og 2026 (K1–K3, de seneste data)
  ) %>%
  group_by(aar, navn) %>%
  summarise(mio_kr = sum(Værdi), .groups = "drop") %>%
  group_by(aar) %>%
  mutate(andel = mio_kr / sum(mio_kr) * 100) %>%
  ungroup() %>%
  mutate(aar = as.factor(aar))

print(graf10_data %>% arrange(aar, desc(andel)), n = 30)

graf10 <- ggplot(graf10_data, aes(x = reorder(navn, andel), y = andel, fill = aar)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("2022" = "grey60", "2026" = "#1f9bd1")) +
  scale_y_continuous(labels = function(x) paste0(x, " %"),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Boligbenyttelse er danskernes største forbrugspost i både 2022 og 2026",
       subtitle = "Andel af danskernes forbrug, 2022K1–2026K3",
       x = NULL, y = "Andel af forbruget (%)", fill = NULL,
       caption = "Kilde: Danmarks Statistik (NKHC021) og egne beregninger") +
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

graf10
ggsave("graf10_ola2.png", graf10, width = 9, height = 6, dpi = 200, bg = "white")


# 10. HVILKEN GRUPPE STEG MEST FRA 2020 TIL 2023 OG TIL 2026?
# Kædede værdier må IKKE lægges sammen, så vi bruger gennemsnittet af kvartalerne.
# Data er sæsonkorrigeret, så 2026 (K1–K3) kan sammenlignes med hele 2020 og 2023.

forbrug_aar <- forbrug %>%
  filter(
    Prisenhed == "LKV 2020-priser, kædede værdier",
    Sæson == "Y Sæsonkorrigeret",
    aar %in% c(2020, 2023, 2026)
  ) %>%
  group_by(navn, aar) %>%
  summarise(
    gennemsnit = mean(Værdi),
    kvartaler = n(),          # 4 i 2020 og 2023, 3 i 2026
    .groups = "drop"
  )

vaekst <- forbrug_aar %>%
  select(navn, aar, gennemsnit) %>%
  pivot_wider(names_from = aar, values_from = gennemsnit) %>%
  mutate(
    vaekst_2023 = (`2023` / `2020` - 1) * 100,   # 2020 -> 2023 (opgavens periode)
    vaekst_pct  = (`2026` / `2020` - 1) * 100    # 2020 -> 2026 (seneste data)
  ) %>%
  arrange(desc(vaekst_pct))

vaekst %>% select(navn, vaekst_2023, vaekst_pct)   # alle 15 grupper
vaekst[which.max(vaekst$vaekst_2023), "navn"]      # steg mest til 2023
vaekst[which.max(vaekst$vaekst_pct), "navn"]       # steg mest til 2026


# GRAF 11 – PROCENTVIS ÆNDRING FRA 2020 TIL 2023 OG TIL 2026

graf11_data <- vaekst %>%
  select(navn, vaekst_2023, vaekst_pct) %>%
  pivot_longer(c(vaekst_2023, vaekst_pct), names_to = "periode", values_to = "pct") %>%
  mutate(periode = ifelse(periode == "vaekst_2023", "2020–2023", "2020–2026 (K1–K3)"))

# rækkefølge: sorteret efter ændringen 2020–2023
graf11_data$navn <- factor(graf11_data$navn, levels = vaekst$navn[order(vaekst$vaekst_2023)])

graf11 <- ggplot(graf11_data, aes(x = navn, y = pct, fill = periode)) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  geom_hline(yintercept = 0, color = "grey30") +
  scale_fill_manual(values = c("2020–2023" = "#9ecae1", "2020–2026 (K1–K3)" = "#006d8f")) +
  scale_y_continuous(labels = function(x) paste0(x, " %")) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(title = "Restauranter og hoteller steg mest – både til 2023 og til 2026",
       subtitle = "2026 indeholder data til og med 3. kvartal",
       x = NULL, y = "Ændring fra 2020 (%)", fill = NULL,
       caption = "Kilde: Danmarks Statistik (NKHC021) og egne beregninger") +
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

graf11
ggsave("graf11_ola2.png", graf11, width = 9, height = 6, dpi = 200, bg = "white")

