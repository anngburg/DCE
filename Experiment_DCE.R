library(tidyverse)
library(psych)
library(stats)

Daten_DCE <- read_csv("DatenDCE_final.csv")

#SCHRITT 1) Datensatz grundlegend umformatieren
Optionen <- c("1", "2")

l_Daten_DCE <- Daten_DCE %>% pivot_longer(
                                   cols = c(B1.C01:B3.C18),
                                   names_to = "Aufgabe",
                                   values_to = "Entscheidung"
                            ) %>% crossing(alternative = Optionen 
                            ) %>% mutate(
                                    wert = if_else(Entscheidung == alternative, 1L, 0L), 
                                    ChoiceCard = str_c(Aufgabe, ".A", alternative)
                            ) %>% select(ChoiceCard, Case, wert
                            ) %>% pivot_wider(
                                  names_from  = Case,
                                  values_from = wert)

##der Datensatz wurde sozusagen "geflippt": jede Zeile entspricht nun einer ChoiceCard (also einem spezifischen Angebot) und die Spalten enthalten die Angabe, 
##ob sich die jeweiligen Proband:innen für oder gegen dieses Angebot entschieden haben. Hierbei steht "1" für "wurde gewählt" und "0" für "nicht gewählt"

#SCHRITT 2) Dem umformatierten Datensatz die Information übergeben, welche Attributstufen die jeweiligen Angebote enthalten haben 
ChoiceCards <- read_csv2("ChoiceCards.csv") #in dieser CSV-Datei sind die Namen der ChoiceCards (z.B. B1.C01.A2) verknüpft mit der Zusammensetzung der Attributstufen

fullDaten_DCE <- full_join(ChoiceCards, l_Daten_DCE) #hier werden die beiden Datensätze nun basierend auf den Namen der ChoiceCards verknüpft und zusammengefügt

fullDaten_DCE_sums <- fullDaten_DCE %>% mutate(Wahl = rowSums(select(., -c(ChoiceCard, Att1:Att5)), na.rm = TRUE)) #nun wird aufaddiert, wie häufig sich die Proband:innen insgesamt für jedes Angebot entschieden haben

redDaten_DCE <- fullDaten_DCE_sums %>% select(ChoiceCard, Att1:Att5, Wahl) #hier werden nur die Spalten mit den Namen der ChoiceCards, den Attributen und der Summe der Entschiedungen ausgewählt 


#SCHRITT 3) Testung der Hypothesen

#Wartezeit
corAtt1 <- corTest(redDaten_DCE$Att1, redDaten_DCE$Wahl, method = "spearman") #eine Spearman-Korrelation zwischen der Wartezeit und der Entscheidung

print(corAtt1)

Att1 <- redDaten_DCE %>% select(Att1, Wahl) %>% group_by(Att1) %>% #zusätzlich ein Chi²-Test (nicht notwendig für die Hypothesentestung), erst Erstellen einer Tabelle, welche die absoluten Werte enthält, wie oft die drei Kategorien gewählt wurden
  summarise(
    Summe = sum(Wahl, na.rm = TRUE),
    .groups = "drop")

Att1_chiTest <- chisq.test(Att1$Summe) #Berechnung des Chi²-Tests

Att1_X2 <- as.numeric(Att1_chiTest$statistic) #Berechnung von omega als Maß der Effektstärke (damit wir nicht nur wissen, ob ein Unterschied besteht, sondern auch wie groß dieser ist)
Att1_N  <- sum(Att1$Summe)
Att1_w <- sqrt(Att1_X2 / Att1_N) 

print(Att1_chiTest)
print(Att1_w)

#Kontaktaufnahme
Att2 <- redDaten_DCE %>% select(Att2, Wahl) %>% group_by(Att2) %>% #Erstellen einer Tabelle, welche nur die absoluten Werte enthält, wie oft die drei Kategorien jeweils gewählt wurden
  summarise(
    Summe = sum(Wahl, na.rm = TRUE),
    .groups = "drop")

Att2_chiTest <- chisq.test(Att2$Summe) #Berechnung des Chi²-Tests

Att2_X2 <- as.numeric(Att2_chiTest$statistic) #Berechnung von omega
Att2_N  <- sum(Att2$Summe)
Att2_w <- sqrt(Att2_X2 / Att2_N)

print(Att2_chiTest)
print(Att2_w)

##der Test sagt uns ja lediglich, dass ein signifianter Unterschied besteht, allerdings nicht zwischen welchen der drei Kategorien - daher testen wir post-hoc die drei Kategorien paarweise gegeneinander
AvB_Att2 <- Att2[1:2, 2] #selektiert nur die Werte für A und B aus der Tabelle
BvC_Att2 <- Att2[2:3, 2] #selektiert nur die Werte für B und C aus der Tabelle
AvC_Att2 <- Att2[-2, 2] #selektiert nur die Werte für A und C aus der Tabelle

AvB_Att2_chiTest <- chisq.test(AvB_Att2) #Berechnung des Chi²-Tests

AvB_Att2_X2 <- as.numeric(AvB_Att2_chiTest$statistic) #Berechnung von omega
AvB_Att2_N  <- sum(AvB_Att2$Summe)
AvB_Att2_w <- sqrt(AvB_Att2_X2 / AvB_Att2_N)

print(AvB_Att2_chiTest)
print(AvB_Att2_w)

BvC_Att2_chiTest <- chisq.test(BvC_Att2) #Berechnung des Chi²-Tests

BvC_Att2_X2 <- as.numeric(BvC_Att2_chiTest$statistic) #Berechnung von omega
BvC_Att2_N  <- sum(BvC_Att2$Summe)
BvC_Att2_w <- sqrt(BvC_Att2_X2 / BvC_Att2_N)

print(BvC_Att2_chiTest)
print(BvC_Att2_w)

AvC_Att2_chiTest <- chisq.test(AvC_Att2) #Berechnung des Chi²-Tests

AvC_Att2_X2 <- as.numeric(AvC_Att2_chiTest$statistic) #Berechnung von omega
AvC_Att2_N  <- sum(AvC_Att2$Summe)
AvC_Att2_w <- sqrt(AvC_Att2_X2 / AvC_Att2_N)

print(AvC_Att2_chiTest)
print(AvC_Att2_w)

#Medium
Att3 <- redDaten_DCE %>% select(Att3, Wahl) %>% group_by(Att3) %>% #Erstellen einer Tabelle, welche nur die absoluten Werte enthält, wie oft die zwei Kategorien jeweils gewählt wurden
  summarise(
    Summe = sum(Wahl, na.rm = TRUE),
    .groups = "drop")

Att3_chiTest <- chisq.test(Att3$Summe) #Berechnung des Chi²-Tests

Att3_X2 <- as.numeric(Att3_chiTest$statistic) #Berechnung von omega
Att3_N  <- sum(Att3$Summe)
Att3_w <- sqrt(Att3_X2 / Att3_N)

print(Att3_chiTest)
print(Att3_w)

#Frequenz
Att4 <- redDaten_DCE %>% select(Att4, Wahl) %>% group_by(Att4) %>% #Erstellen einer Tabelle, welche nur die absoluten Werte enthält, wie oft die drei Kategorien jeweils gewählt wurden
  summarise(
    Summe = sum(Wahl, na.rm = TRUE),
    .groups = "drop")

Att4_chiTest <- chisq.test(Att4$Summe) #Berechnung des Chi²-Tests

Att4_X2 <- as.numeric(Att4_chiTest$statistic) #Berechnung von omega
Att4_N  <- sum(Att4$Summe)
Att4_w <- sqrt(Att4_X2 / Att4_N)

print(Att4_chiTest)
print(Att4_w)

##der Test sagt uns ja lediglich, dass ein signifianter Unterschied besteht, allerdings nicht zwischen welchen der drei Kategorien - daher testen wir post-hoc die drei Kategorien paarweise gegeneinander
AvB_Att4 <- Att4[1:2, 2] #selektiert nur die Werte für A und B aus der Tabelle
BvC_Att4 <- Att4[2:3, 2] #selektiert nur die Werte für B und C aus der Tabelle
AvC_Att4 <- Att4[-2, 2] #selektiert nur die Werte für A und C aus der Tabelle

AvB_Att4_chiTest <- chisq.test(AvB_Att4) #Berechnung des Chi²-Tests

AvB_Att4_X2 <- as.numeric(AvB_Att4_chiTest$statistic) #Berechnung von omega
AvB_Att4_N  <- sum(AvB_Att4$Summe)
AvB_Att4_w <- sqrt(AvB_Att4_X2 / AvB_Att4_N)

print(AvB_Att4_chiTest)
print(AvB_Att4_w)

BvC_Att4_chiTest <- chisq.test(BvC_Att4) #Berechnung des Chi²-Tests

BvC_Att4_X2 <- as.numeric(BvC_Att4_chiTest$statistic) #Berechnung von omega
BvC_Att4_N  <- sum(BvC_Att4$Summe)
BvC_Att4_w <- sqrt(BvC_Att4_X2 / BvC_Att4_N)

print(BvC_Att4_chiTest)
print(BvC_Att4_w)

AvC_Att4_chiTest <- chisq.test(AvC_Att4) #Berechnung des Chi²-Tests

AvC_Att4_X2 <- as.numeric(AvC_Att4_chiTest$statistic) #Berechnung von omega
AvC_Att4_N  <- sum(AvC_Att4$Summe)
AvC_Att4_w <- sqrt(AvC_Att4_X2 / AvC_Att4_N)

print(AvC_Att4_chiTest)
print(AvC_Att4_w)

#Flexibilität
Att5 <- redDaten_DCE %>% select(Att5, Wahl) %>% group_by(Att5) %>% #Erstellen einer Tabelle, welche nur die absoluten Werte enthält, wie oft die zwei Kategorien jeweils gewählt wurden
  summarise(
    Summe = sum(Wahl, na.rm = TRUE),
    .groups = "drop")

Att5_chiTest <- chisq.test(Att5$Summe) #Berechnung des Chi²-Tests

Att5_X2 <- as.numeric(Att5_chiTest$statistic) #Berechnung von omega
Att5_N  <- sum(Att5$Summe)
Att5_w <- sqrt(Att5_X2 / Att5_N)

print(Att5_chiTest)
print(Att5_w)
