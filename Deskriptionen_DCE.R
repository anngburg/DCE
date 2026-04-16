library(tidyverse)
library(psych)
library(xlsx)

Daten_DCE <- read_csv("DatenDCE_final.csv")

##### händische Deskriptionen #####
#Einstellung ggü. Psychotherapie
describe(Daten_DCE$MHSAS_MW) #Deskriptionen 

Rel_MHSAS <- psych::alpha(Daten_DCE[, c("MHSAS_01", "MHSAS_02", "MHSAS_03", "MHSAS_04", "MHSAS_05", "MHSAS_06", "MHSAS_07", "MHSAS_08", "MHSAS_09")]) #Cronbach's Alpha frü Reliabilität
print(Rel_MHSAS$total$raw_alpha) #.87

#Kontrollüberzeugungen
describe(Daten_DCE$KÜ_int_MW)
describe(Daten_DCE$KÜ_ext_MW)

Rel_KÜ_int <- cor(Daten_DCE$KÜ_int_01, Daten_DCE$KÜ_int_02, method = "spearman") #Spearman-Korrelation für Reliabilität, da lediglich 2 Items 
print(Rel_KÜ_int) #.47
Rel_KÜ_ext <- cor(Daten_DCE$KÜ_ext_01, Daten_DCE$KÜ_ext_02, method = "spearman") 
print(Rel_KÜ_ext) #.30


#Depression Literacy
describe(Daten_DCE$DepSter_Lit_MW)
describe(Daten_DCE$DepSter_Mis_MW)

Rel_DepSter_Lit <- psych::alpha(Daten_DCE[, c("DepSter_Lit_01", "DepSter_Lit_02", "DepSter_Lit_03", "DepSter_Lit_04", "DepSter_Lit_05", "DepSter_Lit_06")])
print(Rel_DepSter_Lit$total$raw_alpha) #.66
Rel_DepSter_Mis <- psych::alpha(Daten_DCE[, c("DepSter_Mis_01", "DepSter_Mis_02", "DepSter_Mis_03", "DepSter_Mis_04", "DepSter_Mis_05", "DepSter_Mis_06", "DepSter_Mis_07", "DepSter_Mis_08")])
print(Rel_DepSter_Mis$total$raw_alpha) #.79


#Digitale Kompetenzen
describe(Daten_DCE$Digi_KoKo_MW)
describe(Daten_DCE$Digi_DVB_MW)
describe(Daten_DCE$Digi_Erst_MW)
describe(Daten_DCE$Digi_Sich_MW)
describe(Daten_DCE$Digi_Prob_MW)

Rel_Digi_KoKo <- cor(Daten_DCE$Digi_KoKo_01, Daten_DCE$Digi_KoKo_02, method = "spearman")
print(Rel_Digi_KoKo) #.61

Rel_Digi_DVB <- psych::alpha(Daten_DCE[, c("Digi_DVB_01", "Digi_DVB_02", "Digi_DVB_03")])
print(Rel_Digi_DVB$total$raw_alpha) #.83

Rel_Digi_Erst <- psych::alpha(Daten_DCE[, c("Digi_Erst_01", "Digi_Erst_02", "Digi_Erst_03")])
print(Rel_Digi_Erst$total$raw_alpha) #.83

Rel_Digi_Sich <- psych::alpha(Daten_DCE[, c("Digi_Sich_01", "Digi_Sich_02", "Digi_Sich_03")])
print(Rel_Digi_Sich$total$raw_alpha) #.85

Rel_Digi_Prob <- psych::alpha(Daten_DCE[, c("Digi_Prob_01", "Digi_Prob_02", "Digi_Prob_03", "Digi_Prob_04")])
print(Rel_Digi_Prob$total$raw_alpha) #.72


#Emotionale Kompetenzen
describe(Daten_DCE$SEK27_MW)

Rel_SEK27 <- psych::alpha(Daten_DCE[, c("SEK_01", "SEK_02", "SEK_03", "SEK_04", "SEK_05", "SEK_06", "SEK_07", "SEK_08", "SEK_09", "SEK_10", "SEK_11", "SEK_12", "SEK_13", "SEK_14",
                                        "SEK_15", "SEK_16", "SEK_17", "SEK_18", "SEK_19", "SEK_20", "SEK_21", "SEK_22", "SEK_23", "SEK_24", "SEK_25", "SEK_26", "SEK_27")])
print(Rel_SEK27$total$raw_alpha) #.92


#Offenheit für Erfahrung
describe(Daten_DCE$NEO_Off_MW)

Rel_NEO_Off <- psych::alpha(Daten_DCE[, c("NEO_Off_01", "NEO_Off_02", "NEO_Off_03", "NEO_Off_04", "NEO_Off_05", "NEO_Off_06", "NEO_Off_07", "NEO_Off_08", 
                                          "NEO_Off_09", "NEO_Off_10", "NEO_Off_11", "NEO_Off_12")])
print(Rel_NEO_Off$total$raw_alpha) #.76


#Psychisches Wohlbefinden
describe(Daten_DCE$WHO5_MW)

Rel_WHO5 <- psych::alpha(Daten_DCE[, c("WHO_01", "WHO_02", "WHO_03", "WHO_04", "WHO_05")])
print(Rel_WHO5$total$raw_alpha) #.87


#Psychische Symptome
describe(Daten_DCE$PHQ2_Sum)
describe(Daten_DCE$GAD2_Sum)
describe(Daten_DCE$PHQ4_Sum)

Rel_PHQ2 <- cor(Daten_DCE$PHQ_Dep_01, Daten_DCE$PHQ_Dep_02, method = "spearman")
print(Rel_PHQ2) #.65
Rel_GAD2 <- cor(Daten_DCE$PHQ_Ang_01, Daten_DCE$PHQ_Ang_02, method = "spearman")
print(Rel_GAD2) #.52
Rel_PHQ4 <- psych::alpha(Daten_DCE[, c("PHQ_Dep_01", "PHQ_Dep_02", "PHQ_Ang_01", "PHQ_Ang_02")])
print(Rel_PHQ4$total$raw_alpha) #.84

#Ranking
describe(Daten_DCE$Rang_Wartezeit)
describe(Daten_DCE$Rang_Kontaktaufn)
describe(Daten_DCE$Rang_Medium)
describe(Daten_DCE$Rang_Frequenz)
describe(Daten_DCE$Rang_Flexibilität)



##### Deskriptionen-Tabelle ALLE #####

Deskriptionen_Tabelle <- select(Daten_DCE, c(SD_Alter, PHQ2_Sum, GAD2_Sum, PHQ4_Sum, WHO5_MW, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, 
                                             KÜ_int_MW, KÜ_ext_MW, Digi_KoKo_MW, Digi_DVB_MW, Digi_Erst_MW, Digi_Sich_MW, Digi_Prob_MW,
                                             SEK27_MW, NEO_Off_MW)) 

Deskriptionen_Tabelle <- data.frame(t(Deskriptionen_Tabelle)) 
Deskriptionen_Tabelle <- Deskriptionen_Tabelle %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X209))),
    Min = min(c_across(X1:X209), na.rm = TRUE),
    Max = max(c_across(X1:X209), na.rm = TRUE),
    AM = mean(c_across(X1:X209), na.rm = TRUE),
    SD = sd(c_across(X1:X209), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Deskriptionen_Tabelle <- Deskriptionen_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Deskriptionen_Tabelle <- as.matrix(Deskriptionen_Tabelle)

Zeilenbeschriftung <- c("Alter", "Depressivität (PHQ-2)", "Ängstlichkeit (GAD-2)", "Psychische Symptome (PHQ-4)", "Psychisches Wohlbefinden (WHO-5)", "Einstellung ggü. Psychotherapie (MHSAS)",
                        "Depression Literacy (DepSter)", "Depression Misconceptions (DepSter)", "Internale Kontrollüberzeugungen (IE-4)", "Externale Kontrollüberzeugungen (IE-4)",
                        "Digitale Kompetenz - Kommunikation & Kooperation (DigKomp 2.2)", "Digitale Kompetenz - Datenverarbeitung & -bewertung (DigKomp 2.2)", 
                        "Digitale Kompetenz - Erstellen von Inhalten (DigKomp 2.2)", "Digitale Kompetenz - Sicherheit (DigKomp 2.2)", "Digitale Kompetenz - Problemlösung (DigKomp 2.2)",
                        "Emotionale Kompetenz (SEK-27)", "Offenheit für Erfahrung (NEO-FFI)")                       

row.names(Deskriptionen_Tabelle) <- Zeilenbeschriftung

Deskriptionen_Tabelle <- Deskriptionen_Tabelle [ , c("N", "AM", "SD", "Spanne")]

Reliabilitäten_berechnen <- function(data) {
  
  #leeren Vektor erstellen  
  Reliabilitäten_alle <- c()
  
  Reliabilitäten_alle["Rel_Alter"] <- NA
  #Reliabilitäten berechnen und in den Vektor einfügen
  Rel_PHQ2 <- cor.test(data$PHQ_Dep_01, data$PHQ_Dep_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_PHQ2"] <- Rel_PHQ2$estimate
  
  Rel_GAD2 <- cor.test(data$PHQ_Ang_01, data$PHQ_Ang_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_GAD2"] <- Rel_GAD2$estimate
  
  Rel_PHQ4 <- psych::alpha(data[, c("PHQ_Dep_01", "PHQ_Dep_02", "PHQ_Ang_01", "PHQ_Ang_02")])
  Reliabilitäten_alle["RelRaw_PHQ4"] <- Rel_PHQ4$total$raw_alpha
  
  Rel_WHO5 <- psych::alpha(data[, c("WHO_01", "WHO_02", "WHO_03", "WHO_04", "WHO_05")])
  Reliabilitäten_alle["RelRaw_WHO5"] <- Rel_WHO5$total$raw_alpha
  
  Rel_MHSAS <- psych::alpha(data[, c("MHSAS_01", "MHSAS_02", "MHSAS_03", "MHSAS_04", "MHSAS_05", "MHSAS_06", "MHSAS_07", "MHSAS_08", "MHSAS_09")])
  Reliabilitäten_alle["RelRaw_MHSAS"] <- Rel_MHSAS$total$raw_alpha

  Rel_DepSter_Lit <- psych::alpha(data[, c("DepSter_Lit_01", "DepSter_Lit_02", "DepSter_Lit_03", "DepSter_Lit_04", "DepSter_Lit_05")])
  Reliabilitäten_alle["RelRaw_DepSter_Lit"] <- Rel_DepSter_Lit$total$raw_alpha
  
  Rel_DepSter_Mis <- psych::alpha(data[, c("DepSter_Mis_01", "DepSter_Mis_02", "DepSter_Mis_03", "DepSter_Mis_04", "DepSter_Mis_05", "DepSter_Mis_06", "DepSter_Mis_07", "DepSter_Mis_08")])
  Reliabilitäten_alle["RelRaw_DepSter_Mis"] <- Rel_DepSter_Mis$total$raw_alpha
  
  Rel_KÜ_int <- cor.test(data$KÜ_int_01, data$KÜ_int_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_KÜ_int"] <- Rel_KÜ_int$estimate
  
  Rel_KÜ_ext <- cor.test(data$KÜ_ext_01, data$KÜ_ext_02, method = 'spearman', use = "complete.obs")
  Reliabilitäten_alle["RelRaw_KÜ_ext"] <- Rel_KÜ_ext$estimate
  
  Rel_Digi_KoKo <- cor.test(data$Digi_KoKo_01, data$Digi_KoKo_02, method = "spearman")
  Reliabilitäten_alle["RelRaw_Digi_KoKo"] <- Rel_Digi_KoKo$estimate
  
  Rel_Digi_DVB <- psych::alpha(data[, c("Digi_DVB_01", "Digi_DVB_02", "Digi_DVB_03")])
  Reliabilitäten_alle["RelRaw_Digi_DVB"] <- Rel_Digi_DVB$total$raw_alpha
  
  Rel_Digi_Erst <- psych::alpha(data[, c("Digi_Erst_01", "Digi_Erst_02", "Digi_Erst_03")])
  Reliabilitäten_alle["RelRaw_Digi_Erst"] <- Rel_Digi_Erst$total$raw_alpha
  
  Rel_Digi_Sich <- psych::alpha(data[, c("Digi_Sich_01", "Digi_Sich_02", "Digi_Sich_03")])
  Reliabilitäten_alle["RelRaw_Digi_Sich"] <- Rel_Digi_Sich$total$raw_alpha
  
  Rel_Digi_Prob <- psych::alpha(data[, c("Digi_Prob_01", "Digi_Prob_02", "Digi_Prob_03", "Digi_Prob_04")])
  Reliabilitäten_alle["RelRaw_Digi_Prob"] <- Rel_Digi_Prob$total$raw_alpha
  
  Rel_SEK27 <- psych::alpha(data[, c("SEK_01", "SEK_02", "SEK_03", "SEK_04", "SEK_05", "SEK_06", "SEK_07", "SEK_08", "SEK_09", "SEK_10", "SEK_11", "SEK_12", "SEK_13", "SEK_14",
                                          "SEK_15", "SEK_16", "SEK_17", "SEK_18", "SEK_19", "SEK_20", "SEK_21", "SEK_22", "SEK_23", "SEK_24", "SEK_25", "SEK_26", "SEK_27")])
  Reliabilitäten_alle["RelRaw_SEK27"] <- Rel_SEK27$total$raw_alpha
  
  Rel_NEO_Off <- psych::alpha(data[, c("NEO_Off_01", "NEO_Off_02", "NEO_Off_03", "NEO_Off_04", "NEO_Off_05", "NEO_Off_06", "NEO_Off_07", "NEO_Off_08", 
                                            "NEO_Off_09", "NEO_Off_10", "NEO_Off_11", "NEO_Off_12")])
  Reliabilitäten_alle["RelRaw_NEO_Off"] <- Rel_NEO_Off$total$raw_alpha
  
  Reliabilitäten_alle <- as.matrix(Reliabilitäten_alle)
  return(Reliabilitäten_alle)
  
}

Reliabilitäten <- Reliabilitäten_berechnen(Daten_DCE)
Reliabilitäten <- ifelse(!is.na(Reliabilitäten),
                            round(Reliabilitäten, 2), NA)

Deskriptionen_Tabelle <- cbind(Deskriptionen_Tabelle [, "N", drop = FALSE], Reliabilitäten, Deskriptionen_Tabelle[, -1])
colnames(Deskriptionen_Tabelle) [2] = "Rel."

write.xlsx(Deskriptionen_Tabelle, "DeskriptionenTabelle_DCE.xlsx")

# Ranking Tabelle
Ranking_Tabelle <- Daten_DCE %>% select(Rang_Wartezeit, Rang_Kontaktaufn, Rang_Medium, Rang_Frequenz, Rang_Flexibilität)

Ranking_Tabelle <- data.frame(t(Ranking_Tabelle)) 
Ranking_Tabelle <- Ranking_Tabelle %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X209))),
    Min = min(c_across(X1:X209), na.rm = TRUE),
    Max = max(c_across(X1:X209), na.rm = TRUE),
    AM = mean(c_across(X1:X209), na.rm = TRUE),
    SD = sd(c_across(X1:X209), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

Ranking_Tabelle <- Ranking_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

Ranking_Tabelle <- as.matrix(Ranking_Tabelle)

Rangbeschriftung <- c("Wartezeit (Att.1)", "Kontaktaufnahme (Att.2)", "Medium (Att.3)", "Frequenz (Att.4)", "Flexibilität (Att.5)")                       

row.names(Ranking_Tabelle) <- Rangbeschriftung

Ranking_Tabelle <- Ranking_Tabelle [ , c("N", "AM", "SD", "Spanne")]

write.xlsx(Ranking_Tabelle, "Ranking_Tabelle.xlsx")

##### Deskriptionen-Tabelle 2 GRUPPEN #####

#nur Psych
nurPsych_Daten_DCE <- Daten_DCE %>% filter(psychStudis_dich == 1)

nurPsych_Deskriptionen_Tabelle <- select(nurPsych_Daten_DCE, c(SD_Alter, PHQ2_Sum, GAD2_Sum, PHQ4_Sum, WHO5_MW, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, 
                                             KÜ_int_MW, KÜ_ext_MW, Digi_KoKo_MW, Digi_DVB_MW, Digi_Erst_MW, Digi_Sich_MW, Digi_Prob_MW,
                                             SEK27_MW, NEO_Off_MW)) 

nurPsych_Deskriptionen_Tabelle <- data.frame(t(nurPsych_Deskriptionen_Tabelle)) 
nurPsych_Deskriptionen_Tabelle <- nurPsych_Deskriptionen_Tabelle %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X96))),
    Min = min(c_across(X1:X96), na.rm = TRUE),
    Max = max(c_across(X1:X96), na.rm = TRUE),
    AM = mean(c_across(X1:X96), na.rm = TRUE),
    SD = sd(c_across(X1:X96), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

nurPsych_Deskriptionen_Tabelle <- nurPsych_Deskriptionen_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

nurPsych_Deskriptionen_Tabelle <- as.matrix(nurPsych_Deskriptionen_Tabelle)

row.names(nurPsych_Deskriptionen_Tabelle) <- Zeilenbeschriftung

nurPsych_Deskriptionen_Tabelle <- nurPsych_Deskriptionen_Tabelle [ , c("N", "AM", "SD", "Spanne")]

nurPsych_Reliabilitäten <- Reliabilitäten_berechnen(nurPsych_Daten_DCE)
nurPsych_Reliabilitäten <- ifelse(!is.na(nurPsych_Reliabilitäten),
                         round(nurPsych_Reliabilitäten, 2), NA)

nurPsych_Deskriptionen_Tabelle <- cbind(nurPsych_Deskriptionen_Tabelle [, "N", drop = FALSE], nurPsych_Reliabilitäten, nurPsych_Deskriptionen_Tabelle[, -1])
colnames(nurPsych_Deskriptionen_Tabelle) [2] = "Rel."

#Andere
andere_Daten_DCE <- Daten_DCE %>% filter(psychStudis_dich == 2)

andere_Deskriptionen_Tabelle <- select(andere_Daten_DCE, c(SD_Alter, PHQ2_Sum, GAD2_Sum, PHQ4_Sum, WHO5_MW, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, 
                                                               KÜ_int_MW, KÜ_ext_MW, Digi_KoKo_MW, Digi_DVB_MW, Digi_Erst_MW, Digi_Sich_MW, Digi_Prob_MW,
                                                               SEK27_MW, NEO_Off_MW)) 

andere_Deskriptionen_Tabelle <- data.frame(t(andere_Deskriptionen_Tabelle)) 
andere_Deskriptionen_Tabelle <- andere_Deskriptionen_Tabelle %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X112))),
    Min = min(c_across(X1:X112), na.rm = TRUE),
    Max = max(c_across(X1:X112), na.rm = TRUE),
    AM = mean(c_across(X1:X112), na.rm = TRUE),
    SD = sd(c_across(X1:X112), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

andere_Deskriptionen_Tabelle <- andere_Deskriptionen_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

andere_Deskriptionen_Tabelle <- as.matrix(andere_Deskriptionen_Tabelle)

row.names(andere_Deskriptionen_Tabelle) <- Zeilenbeschriftung

andere_Deskriptionen_Tabelle <- andere_Deskriptionen_Tabelle [ , c("N", "AM", "SD", "Spanne")]

andere_Reliabilitäten <- Reliabilitäten_berechnen(andere_Daten_DCE)
andere_Reliabilitäten <- ifelse(!is.na(andere_Reliabilitäten),
                                  round(andere_Reliabilitäten, 2), NA)

andere_Deskriptionen_Tabelle <- cbind(andere_Deskriptionen_Tabelle [, "N", drop = FALSE], andere_Reliabilitäten, andere_Deskriptionen_Tabelle[, -1])
colnames(andere_Deskriptionen_Tabelle) [2] = "Rel."

gruppiert_Deskriptionen_Tabelle <- cbind(nurPsych_Deskriptionen_Tabelle, andere_Deskriptionen_Tabelle)

write.xlsx(gruppiert_Deskriptionen_Tabelle, "gruppiert_Deskriptionen_Tabelle.xlsx")

# Ranking Tabelle
nurPsych_Ranking_Tabelle <- nurPsych_Daten_DCE %>% select(Rang_Wartezeit, Rang_Kontaktaufn, Rang_Medium, Rang_Frequenz, Rang_Flexibilität)

nurPsych_Ranking_Tabelle <- data.frame(t(nurPsych_Ranking_Tabelle)) 
nurPsych_Ranking_Tabelle <- nurPsych_Ranking_Tabelle %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X96))),
    Min = min(c_across(X1:X96), na.rm = TRUE),
    Max = max(c_across(X1:X96), na.rm = TRUE),
    AM = mean(c_across(X1:X96), na.rm = TRUE),
    SD = sd(c_across(X1:X96), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

nurPsych_Ranking_Tabelle <- nurPsych_Ranking_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

nurPsych_Ranking_Tabelle <- as.matrix(nurPsych_Ranking_Tabelle)

Rangbeschriftung <- c("Wartezeit (Att.1)", "Kontaktaufnahme (Att.2)", "Medium (Att.3)", "Frequenz (Att.4)", "Flexibilität (Att.5)")                       

row.names(nurPsych_Ranking_Tabelle) <- Rangbeschriftung

nurPsych_Ranking_Tabelle <- nurPsych_Ranking_Tabelle [ , c("N", "AM", "SD", "Spanne")]


andere_Ranking_Tabelle <- andere_Daten_DCE %>% select(Rang_Wartezeit, Rang_Kontaktaufn, Rang_Medium, Rang_Frequenz, Rang_Flexibilität)

andere_Ranking_Tabelle <- data.frame(t(andere_Ranking_Tabelle)) 
andere_Ranking_Tabelle <- andere_Ranking_Tabelle %>% rowwise() %>% 
  mutate(
    N = sum(!is.na(c_across(X1:X112))),
    Min = min(c_across(X1:X112), na.rm = TRUE),
    Max = max(c_across(X1:X112), na.rm = TRUE),
    AM = mean(c_across(X1:X112), na.rm = TRUE),
    SD = sd(c_across(X1:X112), na.rm = TRUE)
  ) %>% mutate_if(is.numeric, round, digits = 2) 

andere_Ranking_Tabelle <- andere_Ranking_Tabelle %>% mutate(Spanne = paste0("[", Min, "-", Max, "]")) %>% select(-Min, -Max)

andere_Ranking_Tabelle <- as.matrix(andere_Ranking_Tabelle)

row.names(andere_Ranking_Tabelle) <- Rangbeschriftung

andere_Ranking_Tabelle <- andere_Ranking_Tabelle [ , c("N", "AM", "SD", "Spanne")]

gruppiert_Ranking_Tabelle <- cbind(nurPsych_Ranking_Tabelle, andere_Ranking_Tabelle)
write.xlsx(gruppiert_Ranking_Tabelle, "gruppiert_Ranking_Tabelle.xlsx")
