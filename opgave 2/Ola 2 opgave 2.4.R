# =====================================================
# OLA 2 - Opgave 2.4: Prognoser fra DI og Nationalbanken
# =====================================================

# Kør først OLA2_opgave2_2.R.
# Denne fil bruger husholdning, forudsigelse_di og forudsigelse_dst derfra.

# DI og Nationalbanken giver en prognose for hele året 2026,
# mens min forudsigelse kun gælder 2026K4.
# Et kvartal kan ikke sammenlignes direkte med et helt år,
# så jeg regner begge dele om til det samme.

# OBS: Prognoserne gælder privatforbruget, mens min model bruger
# husholdningernes forbrugsudgift. De to følges tæt, men er ikke helt ens.


# 1) Prognose for realvæksten i privatforbruget i 2026 (pct.)
# DI (maj 2026) og Nationalbanken (september 2026) forventer begge 1,8 %

prognose <- 1.8


# 2) Forbruget i hvert kvartal (mio. kr., 2020-priser)
# Forbruget for et helt år = summen af årets fire kvartaler

k <- husholdning$value
names(k) <- husholdning$kvartal   # så man kan skrive k["2025K4"]

år_2025  <- sum(k[c("2025K1", "2025K2", "2025K3", "2025K4")])
tre_2026 <- sum(k[c("2026K1", "2026K2", "2026K3")])   # de tre kendte kvartaler

k4_2025  <- unname(k["2025K4"])                       # 4. kvartal sidste år

år_2025
tre_2026


# 3) Hvor stor skal væksten i 2026K4 være, for at prognosen holder?

# Forbruget i hele 2026 og i 2026K4, hvis prognosen holder
år_2026_prognose <- år_2025 * (1 + prognose / 100)
k4_2026_prognose <- år_2026_prognose - tre_2026

# Årlig vækst i 2026K4 (mod 2025K4), som prognosen kræver
vækst_k4_prognose <- (k4_2026_prognose / k4_2025 - 1) * 100
vækst_k4_prognose


# 4) Hvilken vækst for hele 2026 giver min forudsigelse?

# Forbruget i 2026K4 med min forudsigelse
k4_2026_di  <- k4_2025 * (1 + forudsigelse_di / 100)
k4_2026_dst <- k4_2025 * (1 + forudsigelse_dst / 100)

år_vækst_di  <- ((tre_2026 + k4_2026_di)  / år_2025 - 1) * 100
år_vækst_dst <- ((tre_2026 + k4_2026_dst) / år_2025 - 1) * 100

år_vækst_di
år_vækst_dst

