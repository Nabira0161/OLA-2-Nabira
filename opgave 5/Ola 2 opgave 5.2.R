# OLA2 – Opgave 5.2: Højeste gennemsnitlige årlige realvækst (kør 5.1 først)

library(dplyr)
library(ggplot2)


# 1. GENNEMSNIT PR. LAND

gns <- vaekst %>%
  group_by(land) %>%
  summarise(
    gns       = mean(vaekst),
    kvartaler = n()                       # samme antal for alle lande
  ) %>%
  arrange(desc(gns))

gns


# 2. TAL MED KOMMA TIL GRAFEN

gns <- gns %>%
  mutate(tekst = paste0(format(round(gns, 2), nsmall = 2, decimal.mark = ","), " %"))


# 3. GRAF 15: GENNEMSNITLIG VÆKST PR. LAND

graf15 <- ggplot(gns, aes(x = reorder(land, gns), y = gns)) +
  geom_col(fill = "steelblue", width = 0.9) +
  geom_text(aes(label = tekst), hjust = 1.15, color = "white", size = 3.2) +
  coord_flip() +
  scale_y_continuous(labels = function(x) format(x, decimal.mark = ",")) +
  labs(title = paste(gns$land[1], "har den højeste gennemsnitlige årlige realvækst i forbruget"),
       subtitle = paste0("Gennemsnit af den kvartalsvise årlige realvækst, 2000K1–", slut_k),
       x = "Land", y = "Gennemsnitlig årlig realvækst (%)", caption = kilde) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(margin = margin(b = 25)))

graf15
ggsave("graf15_ola2.png", graf15, width = 12, height = 7, dpi = 200, bg = "white")

