# =====================================================
# OLA 2 - Opgave 3.1: Modellens forudsigelser
# =====================================================

# Kør først OLA2_opgave2_2.R.
# Denne fil bruger model_di, model_dst og data_husholdning derfra.


# 1) De estimerede koefficienter fra opgave 2
# [1] = skæring, [2] = hældning

b_di  <- coef(model_di)
b_dst <- coef(model_dst)
b_di
b_dst


# 2) Estimerede værdier for hvert kvartal (2000K1 - 2026K3)
# estimeret vækst = skæring + hældning * tillid

data_husholdning$estimeret_di <-
  b_di[1] + b_di[2] * data_husholdning$di_fti

data_husholdning$estimeret_dst <-
  b_dst[1] + b_dst[2] * data_husholdning$dst_fti


# 3) Faktisk og estimeret vækst for de seneste 10 kvartaler

resultat_3_1 <- data_husholdning[, c("kvartal", "vækst",
                                     "estimeret_di", "estimeret_dst")]
resultat_3_1[, 2:4] <- round(resultat_3_1[, 2:4], 2)
tail(resultat_3_1, 10)
