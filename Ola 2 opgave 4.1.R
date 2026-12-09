# OPGAVE 4.1 – ILLUSTRATION AF FORBRUGERTILLID

# 1. PAKKER

library(dkstat)      # data fra Danmarks Statistik
library(tidyverse)   # databehandling
library(ggplot2)     # grafer


# 2. METADATA – se hvilke variable FORV1 har

Ftillid_meta <- dst_meta(
  table = "FORV1",
  lang = "da"
)

Ftillid_meta$variables


# 3. QUERY – "*" henter alle indikatorer og alle måneder (også de nyeste)

Ftillid_query <- list(
  INDIKATOR = "*",
  TID = "*"
)


# 4. HENT DATA

Ftillid <- dst_get_data(
  table = "FORV1",
  query = Ftillid_query,
  lang = "da"
)


# 5. UNDERSØG DATASÆTTET

summary(Ftillid)

str(Ftillid)

names(Ftillid)

unique(Ftillid$INDIKATOR)   # hvilke indikatorer findes


# 6. KORTERE KOLONNENAVNE

Ftillid <- Ftillid %>%
  rename(
    indikator = INDIKATOR,
    maaned = TID,
    vaerdi = value
  )


# 7. KONTROL AF NA (de gamle år før 1996 har mange NA, fordi der kun blev målt nogle måneder)

sum(is.na(Ftillid$vaerdi))

# 8. BEHOLD KUN DST'S FORBRUGERTILLIDSINDIKATOR (F1)

FTI <- Ftillid %>%
  filter(
    indikator == "F1 Forbrugertillidsindikatoren"
  )

nrow(FTI)      # antal måneder

summary(FTI)


# 9. LAV ÅR OG MÅNED UD FRA DATOEN ("2006-01-01")

FTI <- FTI %>%
  mutate(
    aar = as.numeric(substr(maaned, 1, 4)),   # tegn 1-4 = år
    mdr = as.numeric(substr(maaned, 6, 7))    # tegn 6-7 = måned
  )


# 10. BEHOLD DATA FRA JANUAR 1996

FTI <- FTI %>%
  filter(
    aar >= 1996
  )

sum(is.na(FTI$vaerdi))   # antal NA fra 1996 (skal være 0)


# 11. KONTROL: HVILKE MÅNEDER I 2026 ER MED

FTI %>%
  filter(
    aar == 2026
  )


# 12. MÅNEDER TIL KVARTALER (jan-mar = 1, apr-jun = 2, jul-sep = 3, okt-dec = 4)

FTI <- FTI %>%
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


# 13. GENNEMSNIT AF DE TRE MÅNEDER I HVERT KVARTAL

FTI_kvartal <- FTI %>%
  group_by(
    aar,
    kvartal
  ) %>%
  summarise(
    tillid = mean(vaerdi),
    antal = n(),            # antal måneder i kvartalet
    .groups = "drop"
  )

FTI_kvartal


# 14. BEHOLD KUN HELE KVARTALER (tre måneder – 2026K4 fjernes)

FTI_kvartal <- FTI_kvartal %>%
  filter(
    antal == 3
  )


# 15. TID TIL X-AKSEN (K1 = år + 0, K2 = år + 0,25, K3 = år + 0,5, K4 = år + 0,75)

FTI_kvartal <- FTI_kvartal %>%
  mutate(
    tid = aar + (kvartal - 1) / 4
  )


# 16. MEST OPTIMISTISKE KVARTAL (højeste værdi)

mest <- FTI_kvartal[
  which(
    FTI_kvartal$tillid ==
      max(FTI_kvartal$tillid)
  ),
]

mest


# 17. MINDST OPTIMISTISKE KVARTAL (laveste værdi)

mindst <- FTI_kvartal[
  which(
    FTI_kvartal$tillid ==
      min(FTI_kvartal$tillid)
  ),
]

mindst


# 18. GRAF 8 – FORBRUGERTILLID PR. KVARTAL

graf8 <- ggplot(FTI_kvartal, aes(x = tid, y = tillid)) +
  
  # blå linje = forbrugertilliden og nul-linje
  geom_line(color = "#1f9bd1", linewidth = 1.4) +
  geom_hline(yintercept = 0, color = "grey30", linewidth = 0.5) +
  
  # sorte punkter ved mest og mindst optimistiske kvartal
  geom_point(data = mest, color = "black", size = 4) +
  geom_point(data = mindst, color = "black", size = 4) +
  
  # grøn tekst ved mest optimistiske kvartal
  annotate("text", x = mest$tid, y = mest$tillid + 3,
           label = paste("Mest optimistisk:", paste0(mest$aar, "K", mest$kvartal),
                         "\nNettotal:", format(round(mest$tillid, 1), decimal.mark = ",")),
           color = "#1b998b", fontface = "bold", size = 3.5, vjust = 0, lineheight = 1.1) +
  
  # rød tekst ved mindst optimistiske kvartal
  annotate("text", x = mindst$tid, y = mindst$tillid - 3,
           label = paste("Mindst optimistisk:", paste0(mindst$aar, "K", mindst$kvartal),
                         "\nNettotal:", format(round(mindst$tillid, 1), decimal.mark = ",")),
           color = "#d62728", fontface = "bold", size = 3.5, vjust = 1, lineheight = 1.1) +
  
  # akser: hvert andet år og y i trin af 5
  scale_x_continuous(breaks = seq(1996, 2026, 2), limits = c(1996, 2026.6), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(-35, 20, 5), limits = c(-43, 23)) +
  
  # titel, undertitel og kilde
  labs(title = "Danskernes forbrugertillid nåede et historisk lavpunkt i 2022",
       subtitle = "DST's forbrugertillidsindikator, kvartalsgennemsnit 1996K1–2026K3",
       x = "Årstal", y = "Nettotal",
       caption = "Kilde: Danmarks Statistik (FORV1) og egne beregninger") +
  
  # design
  theme_classic() +
  theme(plot.title    = element_text(size = 17, face = "bold"),
        plot.subtitle = element_text(size = 11, margin = margin(b = 20)),
        axis.title.x  = element_text(size = 11, face = "bold", margin = margin(t = 10)),
        axis.title.y  = element_text(size = 11, face = "bold"),
        axis.text     = element_text(size = 9),
        panel.grid.major.y = element_line(color = "grey80", linewidth = 0.5),
        plot.caption  = element_text(hjust = 0, size = 9, face = "italic", margin = margin(t = 20)),
        plot.margin   = margin(t = 15, r = 25, b = 10, l = 15))

# vis og gem grafen
graf8
ggsave("graf8_ola2.png", graf8, width = 9, height = 5.5, dpi = 200, bg = "white")

