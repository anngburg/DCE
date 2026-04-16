library(tidyverse)
library(psych)
library(xlsx)

Daten_DCE <- read_csv("DatenDCE_final.csv")

##### Händische Sozio #####
describe(Daten_DCE$SD_Alter)

table(Daten_DCE$SD_Geschlecht) #1	männlich, 2	weiblich

table(Daten_DCE$SD_Bildung) #1	kein Abschluss, 2	Hauptschulabschluss, 3	Mittlere Reife, 4	Fachhochschulreife, 5	Abitur, 6	Bachelor/Vordiplom, 7	Master/Diplom/Magister, 8	Promotion, 9	Anderes:

table(Daten_DCE$SD_Tätigkeit) #1	keine Tätigkeit (arbeitsunfähig), 2	keine Tätigkeit (arbeitssuchend), 3	Schule, 4	Ausbildung, 5	Studium, 6	Angestelltentätigkeit, 7	Selbstständigkeit, 8	Rente, 9	Anderes:
  
table(Daten_DCE$SD_Beruf) #1	Praktisch-technisch , 2	Wissenschaftlich-forschend, 3	Künstlerisch-sprachlich, 4	Sozial, erziehend oder pflegerisch, 5	Wirtschaftlich, 6	Verwaltung, 7	Rechtlich, 8	Anderer Bereich
  
describe(Daten_DCE$SD_Arbeitszeit) 
  
table(Daten_DCE$SD_Beziehung) #1	Single/Ledig, 2	In fester Partnerschaft, 3	Verheiratet, 4	In Trennung/geschieden, 5	Verwitwet, 6	Anderes

table(Daten_DCE$SD_Kinder) #1	Nein, ich habe keine Kinder, 2	Ja, bei mir wohnend, 3	Ja, anteilig bei mir wohnend, 4	Ja, aber nicht bei mir wohnend

describe(Daten_DCE$SD_Kinder_Anzahl)

table(Daten_DCE$SD_Wohnen) #1	Mit Partner:in zusammen lebend, 2	In einer WG/mit Freund:innen zusammen lebend, 3	Bei/mit sonstiger Familie zusammen lebend, 
#4	Alleine mit meinen Kindern zusammen lebend, 5	Alleine lebend, 6	Anderes
  

##### Tabelle erstellen #####

Sozio_Tabelle <- Daten_DCE %>% select(c("profHilfe", "Diagnose", "SD_Geschlecht", "SD_Bildung", "SD_Beruf", "SD_Beziehung", "SD_Kinder", "SD_Wohnen", "SD_Tätigkeit", "psychStudis_dich"))

Sozio_Tabelle <- Sozio_Tabelle %>%
  pivot_longer(cols = everything(),
               names_to = "variable",
               values_to = "value") %>%
  count(variable, value) %>%
  pivot_wider(id_expand = TRUE,
              names_from = "variable",
              values_from = n,
              values_fill = list(n = 0)) %>%
  select(!"value")

view(Sozio_Tabelle)

#Labels erstellen
profHilfe_label <- c("Ja, ich habe in der Vergangenheit eine solche Behandlung in Anspruch genommen.", "Ja, ich bin aktuell in einer solchen Behandlung.", 
                      "Ja, ich hatte ein Erst- bzw. Beratungsgespräch.", "Nein, aber ich habe mich aufgrund meiner Gemütslage an meine Hausarztpraxis gewandt.",
                      "Nein, ich habe keine solche Hilfe in Anspruch genommen.")

Diagnose_label <- c("Ja, ich habe eine Diagnose durch Ärzt/innen und/oder Therapeut/innen erhalten.", "Ja, mir wurde durch Ärzt/innen und/oder Therapeut/innen der Verdacht geäußert.",
                    "Mir wurde der Verdacht in meinem privaten Umfeld geäußert.", "Ich habe selber diesen Verdacht.", "Ich bin mir nicht sicher.", "Nein, definitiv nicht.", "Sonstiges")

Geschlecht_label <- c("männlich", "weiblich", "divers")

Bildung_label <- c("kein Abschluss", "Hauptschulabschluss", "Mittlere Reife", "Fachhochschulreife", "Abitur", "Bachelor/Vordiplom", "Master/Diplom/Magister/Staatsexamen", 
                   "Promotion o. höher", "Sonstiges")

Beruf_label <- c("praktisch-technisch", "wissenschaftlich-forschend", "künstlerisch-sprachlich", "sozial-erziehend-pflegend", "wirtschaftlich", 
                      "verwaltend", "rechtlich", "Sonstiges")

Tätigkeit_label <- c("keine Tätigkeit (arbeitsunfähig)", "keine Tätigkeit (arbeitssuchend)", "Schule", "Ausbildung", "Studium", "Angestellten-/Beamtentätigkeit", 
                     "Selbstständigkeit", "Rente", "Sonstiges")

Beziehung_label <- c("Single/Ledig", "In fester Partnerschaft", "Verheiratet", "In Trennung/Geschieden", "Verwitwet", "Sonstiges")

Kinder_label <- c("Nein, ich habe keine Kinder", "Ja, bei mir wohnend", "Ja, anteilig bei mir wohnend", "Ja, aber nicht bei mir wohnend")

Wohnen_label <- c("Mit Partner:in zusammen lebend", "In einer WG/mit Freund:innen zusammen lebend", "Bei/mit sonstiger Familie zusammen lebend", 
                         "Alleine mit meinen Kindern zusammen lebend", "Alleine lebend")

psychStudis_label <- c("Ich studiere Psychologie", "Ich bin kein:e Psychologie-Student:in")

#Tabellen
profHilfe <- as.data.frame(Sozio_Tabelle$profHilfe) #Spalte für ohne Kontakt extrahieren
profHilfe <- as.data.frame(profHilfe[-6:-10,]) #leere Zeilen entfernen
row.names(profHilfe) <- profHilfe_label

Diagnose <- as.data.frame(Sozio_Tabelle$Diagnose) #Spalte für ohne Kontakt extrahieren
Diagnose <- as.data.frame(Diagnose[-8:-10,]) #leere Zeilen entfernen
row.names(Diagnose) <- Diagnose_label

Geschlecht <- as.data.frame(Sozio_Tabelle$SD_Geschlecht)
Geschlecht <- as.data.frame(Geschlecht[-4:-10,])
row.names(Geschlecht) <- Geschlecht_label

Bildung <- as.data.frame(Sozio_Tabelle$SD_Bildung) #Spalte für ohne Kontakt extrahieren
Bildung <- as.data.frame(Bildung[-10,]) #leere Zeilen entfernen
row.names(Bildung) <- Bildung_label

Beruf <- as.data.frame(Sozio_Tabelle$SD_Beruf) #Spalte für ohne Kontakt extrahieren
Beruf <- as.data.frame(Beruf[-9:-10,]) #leere Zeilen entfernen
row.names(Beruf) <- Beruf_label

Tätigkeit <- as.data.frame(Sozio_Tabelle$SD_Tätigkeit) #Spalte für ohne Kontakt extrahieren
Tätigkeit <- as.data.frame(Tätigkeit[-10,]) #leere Zeilen entfernen
row.names(Tätigkeit) <- Tätigkeit_label

Beziehung <- as.data.frame(Sozio_Tabelle$SD_Beziehung) #Spalte für ohne Kontakt extrahieren
Beziehung <- as.data.frame(Beziehung[-7:-10,]) #leere Zeilen entfernen
row.names(Beziehung) <- Beziehung_label

Kinder <- as.data.frame(Sozio_Tabelle$SD_Kinder) #Spalte für ohne Kontakt extrahieren
Kinder <- as.data.frame(Kinder[-5:-10,]) #leere Zeilen entfernen
row.names(Kinder) <- Kinder_label

Wohnen <- as.data.frame(Sozio_Tabelle$SD_Wohnen) #Spalte für ohne Kontakt extrahieren
Wohnen <- as.data.frame(Wohnen[-6:-10,]) #leere Zeilen entfernen
row.names(Wohnen) <- Wohnen_label

psychStudis <- as.data.frame(Sozio_Tabelle$psychStudis_dich)
psychStudis <- as.data.frame(psychStudis[-3:-10,])
row.names(psychStudis) <- psychStudis_label

#Alle Tabellen als einzelne Arbeitsblätter in eine Excel-Datei printen
write.xlsx(profHilfe, file="SD_Tabelle_DCE.xlsx", sheetName="profHilfe")
    write.xlsx(Diagnose, file="SD_Tabelle_DCE.xlsx", sheetName="Diagnose", append=TRUE)
    write.xlsx(Geschlecht, file="SD_Tabelle_DCE.xlsx", sheetName="Geschlecht", append=TRUE)
    write.xlsx(Bildung, file="SD_Tabelle_DCE.xlsx", sheetName="Bildung", append=TRUE)
    write.xlsx(Beruf, file="SD_Tabelle_DCE.xlsx", sheetName="Beruf", append=TRUE)
    write.xlsx(Tätigkeit, file="SD_Tabelle_DCE.xlsx", sheetName="Tätigkeit", append=TRUE)
    write.xlsx(Beziehung, file="SD_Tabelle_DCE.xlsx", sheetName="Beziehung", append=TRUE)
    write.xlsx(Kinder, file="SD_Tabelle_DCE.xlsx", sheetName="Kinder", append=TRUE)
    write.xlsx(Wohnen, file="SD_Tabelle_DCE.xlsx", sheetName="Wohnen", append=TRUE)
    write.xlsx(psychStudis, file="SD_Tabelle_DCE.xlsx", sheetName="psychStudis", append=TRUE)
    