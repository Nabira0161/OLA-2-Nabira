# =====================================================
# OLA 2 - Opgave 3.3: RSS og TSS
# =====================================================

# Kør først OLA2_opgave2_2.R, OLA2_opgave3_1.R og OLA2_opgave3_2.R.
# Denne fil bruger residualerne fra 3.2.


# 1) RSS = summen af de kvadrerede residualer
# Hvor meget af væksten modellen IKKE forklarer

RSS_di  <- sum(data_husholdning$residual_di^2)
RSS_dst <- sum(data_husholdning$residual_dst^2)


# 2) TSS = summen af de kvadrerede afvigelser fra gennemsnittet
# Hvor meget væksten svinger i alt (samme for begge modeller)

gns_vækst <- mean(data_husholdning$vækst)
TSS <- sum((data_husholdning$vækst - gns_vækst)^2)

RSS_di
RSS_dst
TSS


# 3) Eksempel: residualer i anden for de seneste 5 kvartaler

data_husholdning$residual_di_2  <- data_husholdning$residual_di^2
data_husholdning$residual_dst_2 <- data_husholdning$residual_dst^2

eksempel_3_3 <- data_husholdning[, c("kvartal", "vækst",
                                     "residual_di",  "residual_di_2",
                                     "residual_dst", "residual_dst_2")]
eksempel_3_3[, 2:6] <- round(eksempel_3_3[, 2:6], 2)
tail(eksempel_3_3, 5)
