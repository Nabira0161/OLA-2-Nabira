# =====================================================
# OLA 2 - Opgave 1: Boliger og DST
# =====================================================

library(dkstat)    # data fra Danmarks Statistik
library(dplyr)     # mutate, summarise, left_join osv.
library(ggplot2)   # graf


# ---- 1.1 Det første skridt ----

# Hent listen over alle DST's tabeller og find dem om postnumre (id starter med POSTNR)
tabeller <- dst_get_tables(lang = "da")
tabeller[grepl("POSTNR", tabeller$id), c("id", "text")]

# Se hvad tabellen POSTNR1 indeholder
meta <- dst_meta("POSTNR1")
meta$variables
meta$values$KØN
meta$values$ALDER
meta$values$Tid

# Hent indbyggertal for alle postnumre i 2026
query <- list(PNR20 = "*",
              KØN   = "I alt",
              ALDER = "Alder i alt",
              Tid   = "2026")
dst <- dst_get_data("POSTNR1", query = query)

head(dst$PNR20)   # fx "8000 8000 Aarhus C (Århus Kommune)" - postnummeret står to gange

# Del PNR20 op i postnummer og bynavn
dst <- dst %>%
  slice(-1) %>%                                       # række 1 er "Hele landet"
  mutate(postnr = as.numeric(substr(PNR20, 1, 4)),    # postnummer = tegn 1-4
         by     = substr(PNR20, 11, 100))             # bynavn = tegn 11 og frem

# Rens bynavnet, så fx "Aalborg Øst (Aalborg Kommune)" bliver til "Aalborg"
dst <- dst %>%
  mutate(by = sub(" \\(.*", "", by),                                    # fjern kommunen i parentes
         by = sub(" (C|K|V|Ø|N|S|M|NV|NØ|SV|SØ|Øst)$", "", by))          # fjern bydelen til sidst

# Læg postnumre med samme by sammen
byer <- dst %>%
  group_by(by) %>%
  summarise(indbyggertal = sum(value)) %>%
  arrange(desc(indbyggertal))

# De 10 største byer
head(byer, 10)


# ---- 1.2 Kategori-variabel ----

# Grænser fra DST's byopgørelse: 10.000, 20.000, 50.000 og 100.000 indbyggere
byer <- byer %>%
  mutate(bycat = case_when(
    indbyggertal < 10000  ~ "landsby",
    indbyggertal < 20000  ~ "lille by",
    indbyggertal < 50000  ~ "almindelig by",
    indbyggertal < 100000 ~ "større by",
    TRUE                  ~ "storby"
  ))

head(byer, 10)
count(byer, bycat)   # antal byer i hver kategori


# ---- 1.3 Merge de to dataframes ----

bolig <- read.csv("boligsiden (1).csv")   # postnr bliver automatisk til tal

# Først får hvert postnummer sin bys kategori
postnr_bycat <- dst %>%
  left_join(byer, by = "by") %>%
  select(postnr, bycat)

# Så kobles bycat på boligerne via postnummer
# left_join: alle boliger bliver i datasættet, også dem uden match
bolig_merge <- bolig %>% left_join(postnr_bycat, by = "postnr")

# Kontrol
nrow(bolig)                       # 2.552
nrow(bolig_merge)                 # skal også være 2.552
sum(is.na(bolig_merge$bycat))     # boliger uden bykategori
sum(is.na(bolig_merge$postnr))    # heraf uden postnummer


# ---- 1.4 Plot ----

# Andel boliger i hver kategori (kun boliger med bycat)
plot_data <- bolig_merge %>%
  filter(!is.na(bycat)) %>%
  count(bycat) %>%
  mutate(procent = n / sum(n) * 100,
         tekst   = paste0(format(round(procent, 1), decimal.mark = ",", trim = TRUE), " %"),
         bycat   = factor(bycat, levels = c("landsby", "lille by", "almindelig by",
                                            "større by", "storby")))   # rigtig rækkefølge
plot_data

graf1 <- ggplot(plot_data, aes(x = bycat, y = procent, fill = bycat)) +
  geom_col() +
  geom_text(aes(label = tekst), vjust = -0.5) +   # procent over søjlerne
  labs(title = "Næsten 4 ud af 10 boliger til salg ligger i en landsby",
       x = "Bykategori",
       y = "Andel af boliger (%)",
       fill = "Bykategori",
       caption = "Kilde: boligsiden.dk (scrapede data), Danmarks Statistik (POSTNR1) og egne beregninger") +
  theme_minimal() +
  theme(plot.caption = element_text(color = "grey50", face = "italic", hjust = 0,
                                    margin = margin(t = 15)),          # kilden grå og skrå
        plot.title   = element_text(face = "bold", margin = margin(b = 20)),   # fed overskrift med luft under
        axis.title.x = element_text(margin = margin(t = 12)),          # luft over x-aksens titel
        axis.title.y = element_text(margin = margin(r = 12)),          # luft til højre for y-aksens titel
        plot.margin  = margin(20, 20, 15, 20))                         # luft rundt om hele grafen
graf1
ggsave("graf1_ola2.png", graf1, width = 10, height = 6, dpi = 300, bg = "white")   # gem som png
