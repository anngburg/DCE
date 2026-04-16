Daten_DCE <- read_csv("DatenDCE_final.csv")

# Getrennt nach PsychStudis vs. nicht
nurPsych_Daten_DCE <- Daten_DCE %>% filter(psychStudis_dich == 1)
andere_Daten_DCE <- Daten_DCE %>% filter(psychStudis_dich == 2)


#Modelle mit Interaktionstermen
DCE_data <- read_csv("DatenDCE_final.csv")
Optionen <- c("1", "2")

##### Mit SD Variablen als Kontrollvariablen (Geschlecht, Alter, psychStudis, Diagnose) ##### 
SD_l_Daten_DCE <- Daten_DCE %>% select(Case, SD_Alter, SD_Geschlecht, psychStudis_dich, Diagnose_zsm, B1.C01:B3.C18) %>% filter(!is.na(psychStudis_dich) & !is.na(SD_Alter) & !is.na(SD_Geschlecht) & (SD_Geschlecht < 3) & !is.na(Diagnose_zsm)
) %>% pivot_longer(
  cols = c(B1.C01:B3.C18),
  names_to = "Card",
  values_to = "Choice_alt"
) %>% crossing(alternative = Optionen 
) %>% mutate(
  Choice = if_else(Choice_alt == alternative, 1L, 0L), 
  ChoiceCard = str_c(Card, ".A", alternative)
)

ChoiceCards <- read_csv2("ChoiceCards.csv") #in dieser CSV-Datei sind die Namen der ChoiceCards (z.B. B1.C01.A2) verknüpft mit der Zusammensetzung der Attributstufen

SD_fullDaten_DCE <- full_join(ChoiceCards, SD_l_Daten_DCE) #hier werden die beiden Datensätze nun basierend auf den Namen der ChoiceCards verknüpft und zusammengefügt

SD_modeldata_DCE <- SD_fullDaten_DCE %>% select(Case, ChoiceCard, SD_Alter, SD_Geschlecht, psychStudis_dich, Diagnose_zsm, Att1, Att2, Att3, Att4, Att5, Choice) %>% arrange(Case) #damit die zwei Alternativen immer untereinander sind

SD_modeldata_DCE <- SD_modeldata_DCE %>%
  separate(ChoiceCard, into = c("Block", "ChoiceSet", "Alternative"), #die Codierung aufsplitten, damit auf die Aspekte einzeln zugegriffen werden kann
           sep = "\\.", remove = FALSE) 

SD_modeldata_DCE$ChoiceCard <- gsub("[^a-zA-Z0-9]", "", SD_modeldata_DCE$ChoiceCard) #Punkte aus der Gesamtcodierung entfernen
SD_modeldata_DCE$Alternative <- gsub("[^0-9]", "", SD_modeldata_DCE$Alternative) #Alternative auf die Zahlen 1 vs 2 reduzieren

SD_modeldata_DCE <- SD_modeldata_DCE %>%
  filter(!is.na(Choice)) %>% 
  mutate(
    Att1 = as.factor(Att1),
    Att2 = as.factor(Att2),
    Att3 = as.factor(Att3),
    Att4 = as.factor(Att4),
    Att5 = as.factor(Att5),
    Case = as.numeric(Case),
    Alternative = as.numeric(Alternative)
  )

contrasts(SD_modeldata_DCE$Att1) <- contr.sum(nlevels(SD_modeldata_DCE$Att1))
contrasts(SD_modeldata_DCE$Att2) <- contr.sum(nlevels(SD_modeldata_DCE$Att2))
contrasts(SD_modeldata_DCE$Att3) <- contr.sum(nlevels(SD_modeldata_DCE$Att3))
contrasts(SD_modeldata_DCE$Att4) <- contr.sum(nlevels(SD_modeldata_DCE$Att4))
contrasts(SD_modeldata_DCE$Att5) <- contr.sum(nlevels(SD_modeldata_DCE$Att5))

SD_modeldata_DCE <- SD_modeldata_DCE %>% unite("uniqueID", "Case", "ChoiceSet", remove = FALSE)

SD_modeldata_DCE$uniqueID <- gsub("[^0-9]", "", SD_modeldata_DCE$uniqueID)

SD_modeldata_DCE$uniqueID <- as.numeric(SD_modeldata_DCE$uniqueID)

saveRDS(SD_modeldata_DCE, file = "SD_modeldata_DCE.rds")

# Schritt 4: Kontrollieren
sum(is.na(SD_modeldata_DCE$uniqueID))  # muss 0 sein
length(unique(SD_modeldata_DCE$uniqueID))  # Anzahl unique Choices

# Prüfe vorher die Stufenbezeichnungen:
# levels(SD_modeldata_DCE$Att1) usw.
# und passe die Werte in case_when entsprechend an

SD_modeldata_DCE <- SD_modeldata_DCE %>%
  mutate(
    
    # ── Effects Coding der Kontrollvariablen ──────────────────────────────
    
    # Alter: zentrieren
    SD_Alter_c = SD_Alter - mean(SD_Alter, na.rm = TRUE),
    
    # Geschlecht (binär)
    Geschlecht_EC = ifelse(SD_Geschlecht == 1, 1, -1),
    
    # psychStudis (binär)
    psychStudis_EC = ifelse(psychStudis_dich == 1, 1, -1),
    
    # Diagnose (3-stufig): Stufe 3 = Referenz
    Diagnose_EC1 = case_when(Diagnose_zsm == 1 ~ 1, Diagnose_zsm == 3 ~ -1, TRUE ~ 0),
    Diagnose_EC2 = case_when(Diagnose_zsm == 2 ~ 1, Diagnose_zsm == 3 ~ -1, TRUE ~ 0),
    Diagnose_EC3 = case_when(Diagnose_zsm == 3 ~ 1, Diagnose_zsm == 3 ~ -1, TRUE ~ 0),
    
    # ── Effects Coding der Attribute (für Interaktionen) ─────────────────
    
    # Attribut 1 (Wartezeit, 3-stufig)
    Att1_EC1 = case_when(Att1 == levels(Att1)[1] ~  1, Att1 == levels(Att1)[3] ~ -1, TRUE ~ 0),
    Att1_EC2 = case_when(Att1 == levels(Att1)[2] ~  1, Att1 == levels(Att1)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 2 (Kontaktaufnahme, 3-stufig)
    Att2_EC1 = case_when(Att2 == levels(Att2)[1] ~  1, Att2 == levels(Att2)[3] ~ -1, TRUE ~ 0),
    Att2_EC2 = case_when(Att2 == levels(Att2)[2] ~  1, Att2 == levels(Att2)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 3 (Medium, 2-stufig)
    Att3_EC1 = case_when(Att3 == levels(Att3)[1] ~  1, Att3 == levels(Att3)[2] ~ -1, TRUE ~ 0),
    
    # Attribut 4 (Frequenz, 3-stufig)
    Att4_EC1 = case_when(Att4 == levels(Att4)[1] ~  1, Att4 == levels(Att4)[3] ~ -1, TRUE ~ 0),
    Att4_EC2 = case_when(Att4 == levels(Att4)[2] ~  1, Att4 == levels(Att4)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 5 (Flexibilität, 2-stufig)
    Att5_EC1 = case_when(Att5 == levels(Att5)[1] ~  1, Att5 == levels(Att5)[2] ~ -1, TRUE ~ 0),
    
    # Interaktionen mit Alter
    Att1_EC1xAlter = Att1_EC1 * SD_Alter_c,
    Att1_EC2xAlter = Att1_EC2 * SD_Alter_c,
    Att2_EC1xAlter = Att2_EC1 * SD_Alter_c,
    Att2_EC2xAlter = Att2_EC2 * SD_Alter_c,
    Att3_EC1xAlter = Att3_EC1 * SD_Alter_c,
    Att4_EC1xAlter = Att4_EC1 * SD_Alter_c,
    Att4_EC2xAlter = Att4_EC2 * SD_Alter_c,
    Att5_EC1xAlter = Att5_EC1 * SD_Alter_c,
    
    # Interaktionen mit Geschlecht
    Att1_EC1xGeschlecht = Att1_EC1 * Geschlecht_EC,
    Att1_EC2xGeschlecht = Att1_EC2 * Geschlecht_EC,
    Att2_EC1xGeschlecht = Att2_EC1 * Geschlecht_EC,
    Att2_EC2xGeschlecht = Att2_EC2 * Geschlecht_EC,
    Att3_EC1xGeschlecht = Att3_EC1 * Geschlecht_EC,
    Att4_EC1xGeschlecht = Att4_EC1 * Geschlecht_EC,
    Att4_EC2xGeschlecht = Att4_EC2 * Geschlecht_EC,
    Att5_EC1xGeschlecht = Att5_EC1 * Geschlecht_EC,
    
    # Interaktionen mit psychStudis
    Att1_EC1xpsych = Att1_EC1 * psychStudis_EC,
    Att1_EC2xpsych = Att1_EC2 * psychStudis_EC,
    Att2_EC1xpsych = Att2_EC1 * psychStudis_EC,
    Att2_EC2xpsych = Att2_EC2 * psychStudis_EC,
    Att3_EC1xpsych = Att3_EC1 * psychStudis_EC,
    Att4_EC1xpsych = Att4_EC1 * psychStudis_EC,
    Att4_EC2xpsych = Att4_EC2 * psychStudis_EC,
    Att5_EC1xpsych = Att5_EC1 * psychStudis_EC,
    
    # Interaktionen mit Diagnose
    Att1_EC1xDiag1 = Att1_EC1 * Diagnose_EC1,
    Att1_EC2xDiag1 = Att1_EC2 * Diagnose_EC1,
    Att2_EC1xDiag1 = Att2_EC1 * Diagnose_EC1,
    Att2_EC2xDiag1 = Att2_EC2 * Diagnose_EC1,
    Att3_EC1xDiag1 = Att3_EC1 * Diagnose_EC1,
    Att4_EC1xDiag1 = Att4_EC1 * Diagnose_EC1,
    Att4_EC2xDiag1 = Att4_EC2 * Diagnose_EC1,
    Att5_EC1xDiag1 = Att5_EC1 * Diagnose_EC1,
    Att1_EC1xDiag2 = Att1_EC1 * Diagnose_EC2,
    Att1_EC2xDiag2 = Att1_EC2 * Diagnose_EC2,
    Att2_EC1xDiag2 = Att2_EC1 * Diagnose_EC2,
    Att2_EC2xDiag2 = Att2_EC2 * Diagnose_EC2,
    Att3_EC1xDiag2 = Att3_EC1 * Diagnose_EC2,
    Att4_EC1xDiag2 = Att4_EC1 * Diagnose_EC2,
    Att4_EC2xDiag2 = Att4_EC2 * Diagnose_EC2,
    Att5_EC1xDiag2 = Att5_EC1 * Diagnose_EC2
  )

# Choice-Model
SD_choicemodelD <- logitr(
  data    = SD_modeldata_DCE,
  outcome = "Choice",
  obsID   = "uniqueID",
  pars    = c(
    # Haupteffekte
    "Att1", "Att2", "Att3", "Att4", "Att5",
    
    # Alter
    "Att1_EC1xAlter", "Att1_EC2xAlter",
    "Att2_EC1xAlter", "Att2_EC2xAlter",
    "Att3_EC1xAlter",
    "Att4_EC1xAlter", "Att4_EC2xAlter",
    "Att5_EC1xAlter",
    
    # Geschlecht
    "Att1_EC1xGeschlecht", "Att1_EC2xGeschlecht",
    "Att2_EC1xGeschlecht", "Att2_EC2xGeschlecht",
    "Att3_EC1xGeschlecht",
    "Att4_EC1xGeschlecht", "Att4_EC2xGeschlecht",
    "Att5_EC1xGeschlecht",
    
    # psychStudis
    "Att1_EC1xpsych", "Att1_EC2xpsych",
    "Att2_EC1xpsych", "Att2_EC2xpsych",
    "Att3_EC1xpsych",
    "Att4_EC1xpsych", "Att4_EC2xpsych",
    "Att5_EC1xpsych",
    # Diagnose
    "Att1_EC1xDiag1", "Att1_EC2xDiag1",
    "Att2_EC1xDiag1", "Att2_EC2xDiag1",
    "Att3_EC1xDiag1",
    "Att4_EC1xDiag1", "Att4_EC2xDiag1",
    "Att5_EC1xDiag1",
    "Att1_EC1xDiag2", "Att1_EC2xDiag2",
    "Att2_EC1xDiag2", "Att2_EC2xDiag2",
    "Att3_EC1xDiag2",
    "Att4_EC1xDiag2", "Att4_EC2xDiag2",
    "Att5_EC1xDiag2"
  )
)
summary(SD_choicemodel)

#####  Mit psychologischen Konstrukten als Kontrollvariablen (MHSAS, DepSter, IE-4, SEK-27, NEO-FFI) ##### 
psyK_l_Daten_DCE <- Daten_DCE %>% select(Case, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, KÜ_int_MW, KÜ_ext_MW, SEK27_MW, NEO_Off_MW, Digi_KoKo_MW, Digi_Prob_MW, B1.C01:B3.C18) %>% pivot_longer(
  cols = c(B1.C01:B3.C18),
  names_to = "Card",
  values_to = "Choice_alt"
) %>% crossing(alternative = Optionen 
) %>% mutate(
  Choice = if_else(Choice_alt == alternative, 1L, 0L), 
  ChoiceCard = str_c(Card, ".A", alternative)
)

ChoiceCards <- read_csv2("ChoiceCards.csv") #in dieser CSV-Datei sind die Namen der ChoiceCards (z.B. B1.C01.A2) verknüpft mit der Zusammensetzung der Attributstufen

psyK_fullDaten_DCE <- full_join(ChoiceCards, psyK_l_Daten_DCE) #hier werden die beiden Datensätze nun basierend auf den Namen der ChoiceCards verknüpft und zusammengefügt

psyK_modeldata_DCE <- psyK_fullDaten_DCE %>% select(Case, ChoiceCard, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, KÜ_int_MW, KÜ_ext_MW, SEK27_MW, NEO_Off_MW, Digi_KoKo_MW, Digi_Prob_MW, Att1, Att2, Att3, Att4, Att5, Choice) %>% arrange(Case) #damit die zwei Alternativen immer untereinander sind

psyK_modeldata_DCE <- psyK_modeldata_DCE %>%
  separate(ChoiceCard, into = c("Block", "ChoiceSet", "Alternative"), #die Codierung aufsplitten, damit auf die Aspekte einzeln zugegriffen werden kann
           sep = "\\.", remove = FALSE) 

psyK_modeldata_DCE$ChoiceCard <- gsub("[^a-zA-Z0-9]", "", psyK_modeldata_DCE$ChoiceCard) #Punkte aus der Gesamtcodierung entfernen
psyK_modeldata_DCE$Alternative <- gsub("[^0-9]", "", psyK_modeldata_DCE$Alternative) #Alternative auf die Zahlen 1 vs 2 reduzieren

psyK_modeldata_DCE <- psyK_modeldata_DCE %>% unite("uniqueID", "Case", "ChoiceSet")

psyK_modeldata_DCE$uniqueID <- gsub("[^0-9]", "", psyK_modeldata_DCE$uniqueID)

psyK_modeldata_DCE$uniqueID <- as.numeric(psyK_modeldata_DCE$uniqueID)

psyK_modeldata_DCE <- psyK_modeldata_DCE %>%
  filter(!is.na(Choice)) %>% mutate(Att1 = as.factor(Att1), #alle Attribute als Factor, damit sie nicht kontinuierlich interpretiert werden
                                    Att2 = as.factor(Att2),
                                    Att3 = as.factor(Att3),
                                    Att4 = as.factor(Att4),
                                    Att5 = as.factor(Att5),
                                    Alternative = as.numeric(Alternative)) #als numerisch

contrasts(psyK_modeldata_DCE$Att1) <- contr.sum(nlevels(psyK_modeldata_DCE$Att1)) #Kontraste berechnen für Effects Coding
contrasts(psyK_modeldata_DCE$Att2) <- contr.sum(nlevels(psyK_modeldata_DCE$Att2))
contrasts(psyK_modeldata_DCE$Att3) <- contr.sum(nlevels(psyK_modeldata_DCE$Att3))
contrasts(psyK_modeldata_DCE$Att4) <- contr.sum(nlevels(psyK_modeldata_DCE$Att4))
contrasts(psyK_modeldata_DCE$Att5) <- contr.sum(nlevels(psyK_modeldata_DCE$Att5))

psyK_modeldata_DCE <- psyK_modeldata_DCE %>%
  mutate(
    # Effects Coding der Attribute (für Interaktionen) 
    
    # Attribut 1 (Wartezeit, 3-stufig)
    Att1_EC1 = case_when(Att1 == levels(Att1)[1] ~  1, Att1 == levels(Att1)[3] ~ -1, TRUE ~ 0),
    Att1_EC2 = case_when(Att1 == levels(Att1)[2] ~  1, Att1 == levels(Att1)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 2 (Kontaktaufnahme, 3-stufig)
    Att2_EC1 = case_when(Att2 == levels(Att2)[1] ~  1, Att2 == levels(Att2)[3] ~ -1, TRUE ~ 0),
    Att2_EC2 = case_when(Att2 == levels(Att2)[2] ~  1, Att2 == levels(Att2)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 3 (Medium, 2-stufig)
    Att3_EC1 = case_when(Att3 == levels(Att3)[1] ~  1, Att3 == levels(Att3)[2] ~ -1, TRUE ~ 0),
    
    # Attribut 4 (Frequenz, 3-stufig)
    Att4_EC1 = case_when(Att4 == levels(Att4)[1] ~  1, Att4 == levels(Att4)[3] ~ -1, TRUE ~ 0),
    Att4_EC2 = case_when(Att4 == levels(Att4)[2] ~  1, Att4 == levels(Att4)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 5 (Flexibilität, 2-stufig)
    Att5_EC1 = case_when(Att5 == levels(Att5)[1] ~  1, Att5 == levels(Att5)[2] ~ -1, TRUE ~ 0),
    
    # Interaktionen mit MHSAS
    Att1_EC1xMHSAS = Att1_EC1 * MHSAS_MW,
    Att1_EC2xMHSAS = Att1_EC2 * MHSAS_MW,
    Att2_EC1xMHSAS = Att2_EC1 * MHSAS_MW,
    Att2_EC2xMHSAS = Att2_EC2 * MHSAS_MW,
    Att3_EC1xMHSAS = Att3_EC1 * MHSAS_MW,
    Att4_EC1xMHSAS = Att4_EC1 * MHSAS_MW,
    Att4_EC2xMHSAS = Att4_EC2 * MHSAS_MW,
    Att5_EC1xMHSAS = Att5_EC1 * MHSAS_MW,
    
    # Interaktionen mit DepSter_Lit
    Att1_EC1xDepSter_Lit = Att1_EC1 * DepSter_Lit_MW,
    Att1_EC2xDepSter_Lit = Att1_EC2 * DepSter_Lit_MW,
    Att2_EC1xDepSter_Lit = Att2_EC1 * DepSter_Lit_MW,
    Att2_EC2xDepSter_Lit = Att2_EC2 * DepSter_Lit_MW,
    Att3_EC1xDepSter_Lit = Att3_EC1 * DepSter_Lit_MW,
    Att4_EC1xDepSter_Lit = Att4_EC1 * DepSter_Lit_MW,
    Att4_EC2xDepSter_Lit = Att4_EC2 * DepSter_Lit_MW,
    Att5_EC1xDepSter_Lit = Att5_EC1 * DepSter_Lit_MW,
    
    # Interaktionen mit DepSter_Mis
    Att1_EC1xDepSter_Mis = Att1_EC1 * DepSter_Mis_MW,
    Att1_EC2xDepSter_Mis = Att1_EC2 * DepSter_Mis_MW,
    Att2_EC1xDepSter_Mis = Att2_EC1 * DepSter_Mis_MW,
    Att2_EC2xDepSter_Mis = Att2_EC2 * DepSter_Mis_MW,
    Att3_EC1xDepSter_Mis = Att3_EC1 * DepSter_Mis_MW,
    Att4_EC1xDepSter_Mis = Att4_EC1 * DepSter_Mis_MW,
    Att4_EC2xDepSter_Mis = Att4_EC2 * DepSter_Mis_MW,
    Att5_EC1xDepSter_Mis = Att5_EC1 * DepSter_Mis_MW,
    
    # Interaktionen mit KÜ_int
    Att1_EC1xKÜ_int = Att1_EC1 * KÜ_int_MW,
    Att1_EC2xKÜ_int = Att1_EC2 * KÜ_int_MW,
    Att2_EC1xKÜ_int = Att2_EC1 * KÜ_int_MW,
    Att2_EC2xKÜ_int = Att2_EC2 * KÜ_int_MW,
    Att3_EC1xKÜ_int = Att3_EC1 * KÜ_int_MW,
    Att4_EC1xKÜ_int = Att4_EC1 * KÜ_int_MW,
    Att4_EC2xKÜ_int = Att4_EC2 * KÜ_int_MW,
    Att5_EC1xKÜ_int = Att5_EC1 * KÜ_int_MW,
    
    # ── Interaktionen mit KÜ_ext ───────
    Att1_EC1xKÜ_ext = Att1_EC1 * KÜ_ext_MW,
    Att1_EC2xKÜ_ext = Att1_EC2 * KÜ_ext_MW,
    Att2_EC1xKÜ_ext = Att2_EC1 * KÜ_ext_MW,
    Att2_EC2xKÜ_ext = Att2_EC2 * KÜ_ext_MW,
    Att3_EC1xKÜ_ext = Att3_EC1 * KÜ_ext_MW,
    Att4_EC1xKÜ_ext = Att4_EC1 * KÜ_ext_MW,
    Att4_EC2xKÜ_ext = Att4_EC2 * KÜ_ext_MW,
    Att5_EC1xKÜ_ext = Att5_EC1 * KÜ_ext_MW,
    
    # Interaktionen mit SEK27
    Att1_EC1xSEK27 = Att1_EC1 * SEK27_MW,
    Att1_EC2xSEK27 = Att1_EC2 * SEK27_MW,
    Att2_EC1xSEK27 = Att2_EC1 * SEK27_MW,
    Att2_EC2xSEK27 = Att2_EC2 * SEK27_MW,
    Att3_EC1xSEK27 = Att3_EC1 * SEK27_MW,
    Att4_EC1xSEK27 = Att4_EC1 * SEK27_MW,
    Att4_EC2xSEK27 = Att4_EC2 * SEK27_MW,
    Att5_EC1xSEK27 = Att5_EC1 * SEK27_MW,
    
    # ── Interaktionen mit NEO_Off ───────
    Att1_EC1xNEO_Off = Att1_EC1 * NEO_Off_MW,
    Att1_EC2xNEO_Off = Att1_EC2 * NEO_Off_MW,
    Att2_EC1xNEO_Off = Att2_EC1 * NEO_Off_MW,
    Att2_EC2xNEO_Off = Att2_EC2 * NEO_Off_MW,
    Att3_EC1xNEO_Off = Att3_EC1 * NEO_Off_MW,
    Att4_EC1xNEO_Off = Att4_EC1 * NEO_Off_MW,
    Att4_EC2xNEO_Off = Att4_EC2 * NEO_Off_MW,
    Att5_EC1xNEO_Off = Att5_EC1 * NEO_Off_MW,
    
    # Interaktionen mit Digi_KoKo 
    Att1_EC1xDigi_KoKo = Att1_EC1 * Digi_KoKo_MW,
    Att1_EC2xDigi_KoKo = Att1_EC2 * Digi_KoKo_MW,
    Att2_EC1xDigi_KoKo = Att2_EC1 * Digi_KoKo_MW,
    Att2_EC2xDigi_KoKo = Att2_EC2 * Digi_KoKo_MW,
    Att3_EC1xDigi_KoKo = Att3_EC1 * Digi_KoKo_MW,
    Att4_EC1xDigi_KoKo = Att4_EC1 * Digi_KoKo_MW,
    Att4_EC2xDigi_KoKo = Att4_EC2 * Digi_KoKo_MW,
    Att5_EC1xDigi_KoKo = Att5_EC1 * Digi_KoKo_MW,
    
    # Interaktionen mit Digi_Prob
    Att1_EC1xDigi_Prob = Att1_EC1 * Digi_Prob_MW,
    Att1_EC2xDigi_Prob = Att1_EC2 * Digi_Prob_MW,
    Att2_EC1xDigi_Prob = Att2_EC1 * Digi_Prob_MW,
    Att2_EC2xDigi_Prob = Att2_EC2 * Digi_Prob_MW,
    Att3_EC1xDigi_Prob = Att3_EC1 * Digi_Prob_MW,
    Att4_EC1xDigi_Prob = Att4_EC1 * Digi_Prob_MW,
    Att4_EC2xDigi_Prob = Att4_EC2 * Digi_Prob_MW,
    Att5_EC1xDigi_Prob = Att5_EC1 * Digi_Prob_MW
    )

# Choice-Model
psyK_choicemodel <- logitr( 
  data    = psyK_modeldata_DCE,
  outcome = "Choice",
  obsID   = "uniqueID",
  pars    = c("Att1", "Att2", "Att3", "Att4", "Att5",
              "Att1_EC1xMHSAS", "Att1_EC2xMHSAS", "Att2_EC1xMHSAS", "Att2_EC2xMHSAS", 
              "Att3_EC1xMHSAS", "Att4_EC1xMHSAS", "Att4_EC2xMHSAS", "Att5_EC1xMHSAS", 
              
              "Att1_EC1xDepSter_Lit", "Att1_EC2xDepSter_Lit", "Att2_EC1xDepSter_Lit", "Att2_EC2xDepSter_Lit", 
              "Att3_EC1xDepSter_Lit", "Att4_EC1xDepSter_Lit", "Att4_EC2xDepSter_Lit", "Att5_EC1xDepSter_Lit", 
              
              "Att1_EC1xDepSter_Mis", "Att1_EC2xDepSter_Mis", "Att2_EC1xDepSter_Mis", "Att2_EC2xDepSter_Mis", 
              "Att3_EC1xDepSter_Mis", "Att4_EC1xDepSter_Mis", "Att4_EC2xDepSter_Mis", "Att5_EC1xDepSter_Mis", 
              
              "Att1_EC1xKÜ_int", "Att1_EC2xKÜ_int", "Att2_EC1xKÜ_int", "Att2_EC2xKÜ_int", 
              "Att3_EC1xKÜ_int", "Att4_EC1xKÜ_int", "Att4_EC2xKÜ_int", "Att5_EC1xKÜ_int", 
              
              "Att1_EC1xKÜ_ext", "Att1_EC2xKÜ_ext", "Att2_EC1xKÜ_ext", "Att2_EC2xKÜ_ext", 
              "Att3_EC1xKÜ_ext", "Att4_EC1xKÜ_ext", "Att4_EC2xKÜ_ext", "Att5_EC1xKÜ_ext",
              
              "Att1_EC1xSEK27", "Att1_EC2xSEK27", "Att2_EC1xSEK27", "Att2_EC2xSEK27", 
              "Att3_EC1xSEK27", "Att4_EC1xSEK27", "Att4_EC2xSEK27", "Att5_EC1xSEK27", 
              
              "Att1_EC1xNEO_Off", "Att1_EC2xNEO_Off", "Att2_EC1xNEO_Off", "Att2_EC2xNEO_Off", 
              "Att3_EC1xNEO_Off", "Att4_EC1xNEO_Off", "Att4_EC2xNEO_Off", "Att5_EC1xNEO_Off", 
              
              "Att1_EC1xDigi_KoKo", "Att1_EC2xDigi_KoKo", "Att2_EC1xDigi_KoKo", "Att2_EC2xDigi_KoKo", 
              "Att3_EC1xDigi_KoKo", "Att4_EC1xDigi_KoKo", "Att4_EC2xDigi_KoKo", "Att5_EC1xDigi_KoKo", 
              
              "Att1_EC1xDigi_Prob", "Att1_EC2xDigi_Prob", "Att2_EC1xDigi_Prob", "Att2_EC2xDigi_Prob", 
              "Att3_EC1xDigi_Prob", "Att4_EC1xDigi_Prob", "Att4_EC2xDigi_Prob", "Att5_EC1xDigi_Prob"
              )
)

summary(psyK_choicemodel)

##### Mit psychischer Gesundheit als Kontrollvariablen (PHQ-2, GAD-2, WHO-5) ##### 
psyGe_l_Daten_DCE <- Daten_DCE %>% select(Case, PHQ2_Sum, GAD2_Sum, WHO5_MW, B1.C01:B3.C18) %>% pivot_longer(
  cols = c(B1.C01:B3.C18),
  names_to = "Card",
  values_to = "Choice_alt"
) %>% crossing(alternative = Optionen 
) %>% mutate(
  Choice = if_else(Choice_alt == alternative, 1L, 0L), 
  ChoiceCard = str_c(Card, ".A", alternative)
)

ChoiceCards <- read_csv2("ChoiceCards.csv") #in dieser CSV-Datei sind die Namen der ChoiceCards (z.B. B1.C01.A2) verknüpft mit der Zusammensetzung der Attributstufen

psyGe_fullDaten_DCE <- full_join(ChoiceCards, psyGe_l_Daten_DCE) #hier werden die beiden Datensätze nun basierend auf den Namen der ChoiceCards verknüpft und zusammengefügt

psyGe_modeldata_DCE <- psyGe_fullDaten_DCE %>% select(Case, ChoiceCard, PHQ2_Sum, GAD2_Sum, WHO5_MW, Att1, Att2, Att3, Att4, Att5, Choice) %>% arrange(Case) #damit die zwei Alternativen immer untereinander sind

psyGe_modeldata_DCE <- psyGe_modeldata_DCE %>%
  separate(ChoiceCard, into = c("Block", "ChoiceSet", "Alternative"), #die Codierung aufsplitten, damit auf die Aspekte einzeln zugegriffen werden kann
           sep = "\\.", remove = FALSE) 

psyGe_modeldata_DCE$ChoiceCard <- gsub("[^a-zA-Z0-9]", "", psyGe_modeldata_DCE$ChoiceCard) #Punkte aus der Gesamtcodierung entfernen
psyGe_modeldata_DCE$Alternative <- gsub("[^0-9]", "", psyGe_modeldata_DCE$Alternative) #Alternative auf die Zahlen 1 vs 2 reduzieren

psyGe_modeldata_DCE <- psyGe_modeldata_DCE %>% unite("uniqueID", "Case", "ChoiceSet")

psyGe_modeldata_DCE$uniqueID <- gsub("[^0-9]", "", psyGe_modeldata_DCE$uniqueID)

psyGe_modeldata_DCE$uniqueID <- as.numeric(psyGe_modeldata_DCE$uniqueID)

psyGe_modeldata_DCE <- psyGe_modeldata_DCE %>%
  filter(!is.na(Choice)) %>% mutate(Att1 = as.factor(Att1), #alle Attribute als Factor, damit sie nicht kontinuierlich interpretiert werden
                                    Att2 = as.factor(Att2),
                                    Att3 = as.factor(Att3),
                                    Att4 = as.factor(Att4),
                                    Att5 = as.factor(Att5), #als numerisch
                                    Alternative = as.numeric(Alternative)) #als numerisch

contrasts(psyGe_modeldata_DCE$Att1) <- contr.sum(nlevels(psyGe_modeldata_DCE$Att1)) #Kontraste berechnen für Effects Coding
contrasts(psyGe_modeldata_DCE$Att2) <- contr.sum(nlevels(psyGe_modeldata_DCE$Att2))
contrasts(psyGe_modeldata_DCE$Att3) <- contr.sum(nlevels(psyGe_modeldata_DCE$Att3))
contrasts(psyGe_modeldata_DCE$Att4) <- contr.sum(nlevels(psyGe_modeldata_DCE$Att4))
contrasts(psyGe_modeldata_DCE$Att5) <- contr.sum(nlevels(psyGe_modeldata_DCE$Att5))

psyGe_modeldata_DCE <- psyGe_modeldata_DCE %>%
  mutate(
    # ── Effects Coding der Attribute (für Interaktionen) ─────────────────
    
    # Attribut 1 (Wartezeit, 3-stufig)
    Att1_EC1 = case_when(Att1 == levels(Att1)[1] ~  1, Att1 == levels(Att1)[3] ~ -1, TRUE ~ 0),
    Att1_EC2 = case_when(Att1 == levels(Att1)[2] ~  1, Att1 == levels(Att1)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 2 (Kontaktaufnahme, 3-stufig)
    Att2_EC1 = case_when(Att2 == levels(Att2)[1] ~  1, Att2 == levels(Att2)[3] ~ -1, TRUE ~ 0),
    Att2_EC2 = case_when(Att2 == levels(Att2)[2] ~  1, Att2 == levels(Att2)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 3 (Medium, 2-stufig)
    Att3_EC1 = case_when(Att3 == levels(Att3)[1] ~  1, Att3 == levels(Att3)[2] ~ -1, TRUE ~ 0),
    
    # Attribut 4 (Frequenz, 3-stufig)
    Att4_EC1 = case_when(Att4 == levels(Att4)[1] ~  1, Att4 == levels(Att4)[3] ~ -1, TRUE ~ 0),
    Att4_EC2 = case_when(Att4 == levels(Att4)[2] ~  1, Att4 == levels(Att4)[3] ~ -1, TRUE ~ 0),
    
    # Attribut 5 (Flexibilität, 2-stufig)
    Att5_EC1 = case_when(Att5 == levels(Att5)[1] ~  1, Att5 == levels(Att5)[2] ~ -1, TRUE ~ 0),
    
    # Interaktionen mit PHQ2 
    Att1_EC1xPHQ2 = Att1_EC1 * PHQ2_Sum,
    Att1_EC2xPHQ2 = Att1_EC2 * PHQ2_Sum,
    Att2_EC1xPHQ2 = Att2_EC1 * PHQ2_Sum,
    Att2_EC2xPHQ2 = Att2_EC2 * PHQ2_Sum,
    Att3_EC1xPHQ2 = Att3_EC1 * PHQ2_Sum,
    Att4_EC1xPHQ2 = Att4_EC1 * PHQ2_Sum,
    Att4_EC2xPHQ2 = Att4_EC2 * PHQ2_Sum,
    Att5_EC1xPHQ2 = Att5_EC1 * PHQ2_Sum,
    
    # Interaktionen mit GAD2
    Att1_EC1xGAD2 = Att1_EC1 * GAD2_Sum,
    Att1_EC2xGAD2 = Att1_EC2 * GAD2_Sum,
    Att2_EC1xGAD2 = Att2_EC1 * GAD2_Sum,
    Att2_EC2xGAD2 = Att2_EC2 * GAD2_Sum,
    Att3_EC1xGAD2 = Att3_EC1 * GAD2_Sum,
    Att4_EC1xGAD2 = Att4_EC1 * GAD2_Sum,
    Att4_EC2xGAD2 = Att4_EC2 * GAD2_Sum,
    Att5_EC1xGAD2 = Att5_EC1 * GAD2_Sum,
    
    # Interaktionen mit WHO5
    Att1_EC1xWHO5 = Att1_EC1 * WHO5_MW,
    Att1_EC2xWHO5 = Att1_EC2 * WHO5_MW,
    Att2_EC1xWHO5 = Att2_EC1 * WHO5_MW,
    Att2_EC2xWHO5 = Att2_EC2 * WHO5_MW,
    Att3_EC1xWHO5 = Att3_EC1 * WHO5_MW,
    Att4_EC1xWHO5 = Att4_EC1 * WHO5_MW,
    Att4_EC2xWHO5 = Att4_EC2 * WHO5_MW,
    Att5_EC1xWHO5 = Att5_EC1 * WHO5_MW
    )

# Choice-Model
psyGe_choicemodel <- logitr( 
  data    = psyGe_modeldata_DCE,
  outcome = "Choice",
  obsID   = "uniqueID",
  pars    = c("Att1", "Att2", "Att3", "Att4", "Att5",
              "Att1_EC1xPHQ2", "Att1_EC2xPHQ2", "Att2_EC1xPHQ2", "Att2_EC2xPHQ2",
              "Att3_EC1xPHQ2", "Att4_EC1xPHQ2", "Att4_EC2xPHQ2", "Att5_EC1xPHQ2",
              
              "Att1_EC1xGAD2", "Att1_EC2xGAD2", "Att2_EC1xGAD2", "Att2_EC2xGAD2",
              "Att3_EC1xGAD2", "Att4_EC1xGAD2", "Att4_EC2xGAD2", "Att5_EC1xGAD2",
              
              "Att1_EC1xWHO5", "Att1_EC2xWHO5", "Att2_EC1xWHO5", "Att2_EC2xWHO5",
              "Att3_EC1xWHO5", "Att4_EC1xWHO5", "Att4_EC2xWHO5", "Att5_EC1xWHO5"
              )
)

summary(psyGe_choicemodel)
