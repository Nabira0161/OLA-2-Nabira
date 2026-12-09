# OLA2 – Opgave 5.3: Coronakrisen som outlier (kør 5.1 og 5.2 først)

library(dplyr)
library(ggplot2)


# 1. CORONAPERIODEN SOM FJERNES

corona_start <- 2020.00                   # 2020K1
corona_slut  <- 2021.75                   # 2021K4


# 2. GENNEMSNIT UDEN CORONA

gns_uden <- vaekst %>%
  filter(x < corona_start | x > corona_slut) %>%
  group_by(land) %>%
  summarise(gns_uden = mean(vaekst), kvartaler = n())

gns_uden                                  # 8 kvartaler færre end i 5.2


# 3. FORSKEL MED OG UDEN CORONA

corona <- gns %>%
  select(land, gns_med = gns) %>%
  left_join(select(gns_uden, land, gns_uden), by = "land") %>%
  mutate(forskel = gns_uden - gns_med) %>%
  arrange(desc(forskel))

corona
valgt <- corona$land[1]                   # landet hvor corona trækker mest ned
valgt


# 4. GRAF 16: ZOOM PÅ DET LAND, DER ER MEST PÅVIRKET

graf16 <- ggplot(filter(vaekst, land == valgt), aes(x = x, y = vaekst)) +
  geom_line(color = "#00BA38", linewidth = 1.2) +
  geom_vline(xintercept = c(corona_start, corona_slut), linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = corona_start, y = Inf, label = "2020K1", hjust = 1.1, vjust = 1.5) +
  annotate("text", x = corona_slut, y = Inf, label = "2021K4", hjust = -0.1, vjust = 1.5) +
  scale_x_continuous(breaks = seq(2000, 2025, 5), labels = paste0(seq(2000, 2025, 5), "K1")) +
  labs(title = paste(valgt, "havde markante udsving under coronakrisen"),
       subtitle = "Kvartalsvis årlig realvækst i husholdningernes forbrug",
       x = "Kvartal", y = "Årlig realvækst (%)", caption = kilde) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(margin = margin(b = 25)),
        axis.text.x = element_text(angle = 45, hjust = 1))

graf16
ggsave("graf16_ola2.png", graf16, width = 12, height = 7, dpi = 200, bg = "white")


# 5. DATA TIL GRAF 17 (MED OG UDEN CORONA)

graf_data <- bind_rows(
  corona %>% mutate(periode = "Med corona", vaerdi = gns_med),
  corona %>% mutate(periode = "Uden corona (2020K1–2021K4 fjernet)", vaerdi = gns_uden)
) %>%
  mutate(
    land  = factor(land, levels = corona$land),            # sorteret efter forskel
    tekst = format(round(vaerdi, 2), nsmall = 2, decimal.mark = ",")
  )


# 6. GRAF 17: GENNEMSNIT MED OG UDEN CORONA

graf17 <- ggplot(graf_data, aes(x = land, y = vaerdi, fill = periode)) +
  geom_col(position = position_dodge(width = 0.9)) +
  geom_text(aes(label = tekst), position = position_dodge(width = 0.9), vjust = -0.4, size = 2.6) +
  scale_fill_manual(values = c("grey60", "#1f9bd1")) +
  scale_y_continuous(labels = function(x) format(x, decimal.mark = ",")) +
  labs(title = paste0("Coronaperioden påvirker ", valgt, "s gennemsnit mest"),
       subtitle = paste0("Gennemsnitlig årlig realvækst, 2000K1–", slut_k),
       x = "Land", y = "Gennemsnitlig årlig realvækst (%)", fill = "Periode", caption = kilde) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(margin = margin(b = 25)),
        legend.position = "bottom")

graf17
ggsave("graf17_ola2.png", graf17, width = 12, height = 7, dpi = 200, bg = "white")

