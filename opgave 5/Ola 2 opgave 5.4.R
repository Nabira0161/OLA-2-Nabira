# OLA2 – Opgave 5.4: Hvor faldt væksten mest under corona? (kør 5.1 først)

library(dplyr)
library(ggplot2)


# 1. GENNEMSNIT FØR CORONA (2000K1–2019K4)

foer <- vaekst %>%
  filter(x < 2020) %>%
  group_by(land) %>%
  summarise(gns_foer = mean(vaekst))


# 2. GENNEMSNIT UNDER CORONA (2020K1–2023K2, som i opgaven)

under <- vaekst %>%
  filter(x >= 2020, x <= 2023.25) %>%
  group_by(land) %>%
  summarise(gns_corona = mean(vaekst), kvartaler = n())      # 14 kvartaler


# 3. FALD = UNDER CORONA MINUS FØR CORONA

fald <- foer %>%
  left_join(under, by = "land") %>%
  mutate(
    fald  = gns_corona - gns_foer,
    tekst = format(round(fald, 2), nsmall = 2, decimal.mark = ",")
  ) %>%
  arrange(fald)

fald
gns_alle <- mean(fald$fald)                # gennemsnit for de ni lande
gns_alle


# 4. GRAF 18: FALD I VÆKSTEN PR. LAND

graf18 <- ggplot(fald, aes(x = reorder(land, -fald), y = fald)) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_hline(yintercept = gns_alle, linetype = "dashed", color = "grey30") +
  annotate("text", x = 0.5, y = gns_alle, hjust = -0.05, size = 3, color = "grey30",
           label = paste0("Gennemsnit for de ni lande: ", format(round(gns_alle, 2), decimal.mark = ","))) +
  geom_text(aes(label = tekst, hjust = ifelse(fald < 0, 1.15, -0.15)), size = 3.2) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = 0.15), labels = function(x) format(x, decimal.mark = ",")) +
  labs(title = paste(fald$land[1], "fik det største fald i forbrugsvæksten under corona"),
       subtitle = "Gennemsnit 2020K1–2023K2 minus gennemsnit 2000K1–2019K4",
       x = "Land", y = "Ændring i gennemsnitlig årlig realvækst (procentpoint)", caption = kilde) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold", margin = margin(b = 10)),
        plot.subtitle = element_text(margin = margin(b = 25)))

graf18
ggsave("graf18_ola2.png", graf18, width = 12, height = 7, dpi = 200, bg = "white")

