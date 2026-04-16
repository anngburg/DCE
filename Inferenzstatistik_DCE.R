install.packages("corrtable")
library(corrtable)

Daten_DCE <- read_csv("DatenDCE_final.csv")
corrDaten_DCE <- Daten_DCE %>% select(PHQ2_Sum, GAD2_Sum, PHQ4_Sum, WHO5_MW, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, 
                                      KÜ_int_MW, KÜ_ext_MW, Digi_KoKo_MW, Digi_DVB_MW, Digi_Erst_MW, Digi_Sich_MW, Digi_Prob_MW,
                                      SEK27_MW, NEO_Off_MW)

corrTabelle_DCE <- correlation_matrix(
  corrDaten_DCE,
  type = "pearson",
  digits = 2,
  decimal.mark = ".",
  use = "lower",
  show_significance = FALSE,
  replace_diagonal = TRUE,
  replacement = "--"
)

write.xlsx(corrTabelle_DCE, "corrTabelle_DCE.xlsx")

corrDaten2_DCE <- Daten_DCE %>% select(Rang_Wartezeit, Rang_Kontaktaufn, Rang_Medium, Rang_Frequenz, Rang_Flexibilität,
                                       PHQ2_Sum, GAD2_Sum, PHQ4_Sum, WHO5_MW, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, 
                                       KÜ_int_MW, KÜ_ext_MW, Digi_KoKo_MW, Digi_DVB_MW, Digi_Erst_MW, Digi_Sich_MW, Digi_Prob_MW,
                                       SEK27_MW, NEO_Off_MW)

corrTabelle2_DCE <- correlation_matrix(
  corrDaten2_DCE,
  type = "pearson",
  digits = 2,
  decimal.mark = ".",
  use = "lower",
  show_significance = TRUE,
  replace_diagonal = TRUE,
  replacement = "--"
)

write.xlsx(corrTabelle2_DCE, "corrTabelle2_DCE.xlsx")
