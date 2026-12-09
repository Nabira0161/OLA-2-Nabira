# OPGAVE 4.2 – GENNEMSNIT AF UNDERSPØRGSMÅL F9 (2000K1–2026K3)

# Kør først OLA2_opgave4_1.R – denne fil bruger Ftillid derfra.

# 1. PAKKER

library(dkstat)      # data fra Danmarks Statistik
library(tidyverse)   # databehandling
library(ggplot2)     # grafer


# 2. BEHOLD KUN F9 (større forbrugsgoder, fordelagtigt at købe nu?)

F9 <- Ftillid %>%
  filter(
    indikator == "F9 Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket"
  )

nrow(F9)       # antal måneder
str(F9)


# 3. LAV ÅR OG MÅNED UD FRA DATOEN ("2006-01-01")

F9 <- F9 %>%
  mutate(
    aar = as.numeric(substr(maaned, 1, 4)),   # tegn 1-4 = år
    mdr = as.numeric(substr(maaned, 6, 7))    # tegn 6-7 = måned
  )


# 4. MÅNEDER TIL KVARTALER (jan-mar = 1, apr-jun = 2, jul-sep = 3, okt-dec = 4)

F9 <- F9 %>%
  mutate(
    kvartal = ifelse(
      mdr <= 3, 1,
      ifelse(
        mdr <= 6, 2,
        ifelse(
          mdr <= 9, 3, 4
        )
      )
    )
  )


# 5. BEHOLD 2000K1 TIL OG MED 2026K3

F9 <- F9 %>%
  filter(
    aar >= 2000,
    aar < 2026 | kvartal <= 3
  )

sum(is.na(F9$vaerdi))    # antal NA (skal være 0)
head(F9)                 # første måned (januar 2000)
tail(F9)                 # sidste måned (september 2026)


# 6. GENNEMSNIT AF DE TRE MÅNEDER I HVERT KVARTAL

F9_kvartal <- F9 %>%
  group_by(
    aar,
    kvartal
  ) %>%
  summarise(
    vaerdi = mean(vaerdi),
    antal = n(),            # antal måneder i kvartalet (skal være 3)
    .groups = "drop"
  )

nrow(F9_kvartal)            # antal kvartaler (skal være 107)
table(F9_kvartal$antal)     # alle kvartaler har 3 måneder


# 7. GENNEMSNIT FOR HELE PERIODEN (af kvartalerne)

gennemsnit_F9 <- mean(F9_kvartal$vaerdi)
gennemsnit_F9

# Hvor mange kvartaler ligger under 0?
sum(F9_kvartal$vaerdi < 0)


# 8. TID TIL X-AKSEN (K1 = år + 0, K2 = år + 0,25, K3 = år + 0,5, K4 = år + 0,75)

F9_kvartal <- F9_kvartal %>%
  mutate(
    tid = aar + (kvartal - 1) / 4
  )


# 9. GRAF 9 – F9 PR. KVARTAL OG GENNEMSNITTET FOR HELE PERIODEN

tekst_gns <- format(round(gennemsnit_F9, 1), decimal.mark = ",")

graf9 <- ggplot(F9_kvartal, aes(x = tid, y = vaerdi)) +
  
  # gult område +/- 1 omkring gennemsnittet
  annotate("rect", xmin = 1999.5, xmax = 2027,
           ymin = gennemsnit_F9 - 1, ymax = gennemsnit_F9 + 1,
           fill = "gold", alpha = 0.35) +
  
  # orange stiplet linje = gennemsnit for hele perioden
  geom_hline(yintercept = gennemsnit_F9, color = "darkorange", linetype = "dashed", linewidth = 0.9) +
  
  # blå linje og punkter = F9 pr. kvartal
  geom_line(color = "steelblue", linewidth = 1.1) +
  geom_point(color = "steelblue", size = 1.8) +
  
  # akser
  scale_x_continuous(breaks = seq(2000, 2026, 2), limits = c(1999.5, 2027)) +
  scale_y_continuous(breaks = seq(-50, 5, 5), limits = c(-50, 5)) +
  
  # titel, undertitel og kilde
  labs(title = "Lav købelyst præger hele perioden",
       subtitle = paste0("F9 – kvartalsgennemsnit, 2000K1–2026K3. Stiplet linje: gennemsnit for hele perioden (",
                         tekst_gns, ")"),
       x = NULL, y = "Nettotal",
       caption = "Kilde: Danmarks Statistik (FORV1) og egne beregninger") +
  
  # design
  theme_minimal(base_size = 13) +
  theme(plot.title         = element_text(size = 18, face = "bold"),
        plot.subtitle      = element_text(size = 12, lineheight = 1.3, margin = margin(b = 18)),
        axis.title         = element_text(face = "bold"),
        panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.caption       = element_text(hjust = 0, size = 10, lineheight = 1.3, margin = margin(t = 15)),
        plot.margin        = margin(20, 30, 20, 20))

# vis og gem grafen
graf9
ggsave("graf9_ola2.png", graf9, width = 9, height = 5.5, dpi = 200, bg = "white")

