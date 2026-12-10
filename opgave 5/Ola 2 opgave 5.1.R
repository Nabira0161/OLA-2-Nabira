# OLA2 – Opgave 5.1: Kvartalsvis årlig realvækst i husholdningernes forbrug (Eurostat)

library(eurostat)
library(dplyr)
library(ggplot2)


# 1. HENT DATA FRA EUROSTAT (API)

# ni lande med landekode og dansk navn
lande <- c(DK = "Danmark", BE = "Belgien", NL = "Holland", SE = "Sverige", AT = "Østrig",
           DE = "Tyskland", FR = "Frankrig", IT = "Italien", ES = "Spanien")

# husholdningernes forbrug, faste priser (kædede 2020-værdier), ikke sæsonkorrigeret
forbrug <- get_eurostat("namq_10_gdp", time_format = "raw",
                        filters = list(geo = names(lande),
                                       na_item = "P31_S14_S15",
                                       unit = "CLV20_MEUR",
                                       s_adj = "NSA",
                                       freq = "Q"))


# 2. KONTROL AF DATA

head(forbrug)                              # se hvordan data ser ud
names(forbrug)                             # kolonnenavne
unique(forbrug$geo)                        # skal være de ni lande
sum(is.na(forbrug$values))                 # antal manglende værdier


# 3. RYD OP: TEKST, LAND, ÅR OG KVARTAL

forbrug <- forbrug %>%
  mutate(
    geo     = as.character(geo),
    tid     = as.character(time),                   # fx "2000-Q1"
    land    = unname(lande[geo]),                   # dansk navn
    aar     = as.numeric(substr(tid, 1, 4)),
    kvartal = as.numeric(substr(tid, 7, 7))
  ) %>%
  filter(!is.na(values)) %>%
  select(land, tid, aar, kvartal, values) %>%
  arrange(land, aar, kvartal)


# 4. SENESTE KVARTAL SOM ALLE NI LANDE HAR

seneste <- forbrug %>%
  group_by(land) %>%
  summarise(sidste = max(tid))

seneste                                    # seneste kvartal pr. land
slut <- min(seneste$sidste)                # seneste fælles kvartal
slut


# 5. ÅRLIG REALVÆKST (SAMME KVARTAL ÅRET FØR)

# 1999 bruges kun til at regne væksten i 2000 ud
vaekst <- forbrug %>%
  group_by(land) %>%
  mutate(vaekst = (values / lag(values, 4) - 1) * 100) %>%
  ungroup() %>%
  filter(aar >= 2000, tid <= slut)


# 6. KONTROL AF VÆKST

sum(is.na(vaekst$vaekst))                  # skal være 0
vaekst %>% count(land)                     # samme antal kvartaler for alle lande
range(vaekst$tid)                          # første og sidste kvartal


# 7. GRAF 14: ALLE LANDE, FIRE LANDE FREMHÆVET

slut_k <- sub("-Q", "K", slut)                                      # fx "2026K3"
kilde  <- "Kilde: Eurostat (namq_10_gdp) og egne beregninger"

# tid til x-aksen (K1 = år + 0, K2 = år + 0,25 osv.)
vaekst <- vaekst %>%
  mutate(x = aar + (kvartal - 1) / 4)

fremhaev <- c("Danmark", "Spanien", "Italien", "Sverige")
farver   <- c(Danmark = "darkgreen", Spanien = "darkorange", Italien = "blue", Sverige = "deeppink")

graf14 <- ggplot() +
  geom_line(data = filter(vaekst, !land %in% fremhaev),
            aes(x = x, y = vaekst, group = land), color = "grey80", linewidth = 0.3) +
  geom_line(data = filter(vaekst, land %in% fremhaev),
            aes(x = x, y = vaekst, color = land), linewidth = 0.6) +
  scale_color_manual(values = farver) +
  scale_x_continuous(breaks = seq(2000, 2025, 5), labels = paste0(seq(2000, 2025, 5), "K1")) +
  scale_y_continuous(labels = function(x) format(x, decimal.mark = ",")) +
  labs(title = "Coronakrisen gav de største udsving i forbruget i alle ni lande",
       subtitle = paste0("Kvartalsvis årlig realvækst i husholdningernes forbrug, 2000K1–", slut_k),
       x = "Kvartal", y = "Årlig realvækst (%)", color = "Land", caption = kilde) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(margin = margin(b = 25)),
        axis.text.x = element_text(angle = 45, hjust = 1))

graf14
ggsave("graf14_ola2.png", graf14, width = 12, height = 7, dpi = 200, bg = "white")

