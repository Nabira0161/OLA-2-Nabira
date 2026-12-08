# =====================================================
# OLA 2 - Opgave 3.4: Forklaringsgraden
# =====================================================

# Kør først OLA2_opgave2_2.R, OLA2_opgave3_1.R, OLA2_opgave3_2.R og OLA2_opgave3_3.R.
# Denne fil bruger RSS_di, RSS_dst og TSS fra 3.3.


# 1) Forklaringsgraden: R² = 1 - RSS / TSS
# Den del af udsvingene i væksten, som modellen forklarer

R2_di  <- 1 - RSS_di  / TSS
R2_dst <- 1 - RSS_dst / TSS

R2_di
R2_dst

# I procent
R2_di  * 100
R2_dst * 100


# 2) Kontrol: samme som R² fra summary() i opgave 2

summary(model_di)$r.squared
summary(model_dst)$r.squared
