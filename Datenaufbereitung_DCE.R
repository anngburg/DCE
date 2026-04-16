#install.packages("tidyverse")
#install.packages("psych")
library(tidyverse)
library(psych)
library(xlsx)

RohdatenDCE <- read_csv("data_DCEpsych_2026.csv")

DatenDCE_umbenannt <- RohdatenDCE %>% rename(Datenschutz = DS01,
                                             Volljährig = DS02,
                                             Block = UR01_01,
                                             psychStudis = VP03,
                                             Case = CASE,
                                             Bearbeitungsdauer = TIME_SUM,
                                             
                                             SD_Alter = SD02_01, #Soziodemographie
                                             SD_Geschlecht = SD11,
                                             SD_Bildung = SD03,
                                             SD_Bildung_anderes = SD03_09,
                                             SD_Tätigkeit = SD04,
                                             SD_Tätigkeit_anderes = SD04_09,
                                             SD_Beruf = SD05,
                                             SD_Beruf_anderes = SD05_08,
                                             SD_Arbeitszeit = SD12_01,
                                             SD_Beziehung = SD06,
                                             SD_Kinder = SD07,
                                             SD_Kinder_Anzahl = SD10_01,
                                             SD_Wohnen = SD08,
                                             
                                             offen_Hürden = OF01_01, #offene (qualitative) Fragen
                                             offen_Unterstützung = OF02_01,
                                             
                                             profHilfe = PS01, #wurde professionelle Unterstützung aufgesucht?
                                             Diagnose = PS02, #besteht eine psychische Diagnose?
                                             Diagnose_was = PS06_01, #welche Diagnose(n)?
                                             
                                             Umfeld_Anzahl = PS08, #Kennen Sie jemanden, der oder die eine psychische Erkrankung hat/hatte?
                                             Umfeld_nein = PS08_01,
                                             Umfeld_eng = PS08_02,
                                             Umfeld_weit = PS08_03,
                                             Umfeld_unnkalr = PS08_04,
                                             
                                             Rang_Wartezeit = RK01_01,
                                             Rang_Kontaktaufn = RK01_02,
                                             Rang_Medium = RK01_03,
                                             Rang_Frequenz = RK01_04,
                                             Rang_Flexibilität = RK01_05,
                                             
                                             PHQ_Dep_01 = PS03_01, #Depressivität (PHQ-4 bzw. PHQ-2)
                                             PHQ_Dep_02 = PS03_02,
                                             PHQ_Ang_01 = PS03_03, #Ängstlichkeit (PHQ-4 bzw. GAD-2)
                                             PHQ_Ang_02 = PS03_04,
                                             
                                             WHO_01 = PS04_01, #Psychisches Wohlbefinden (WHO-5)
                                             WHO_02 = PS04_02,
                                             WHO_03 = PS04_03,
                                             WHO_04 = PS04_04,
                                             WHO_05 = PS04_05,
                                             
                                             MHSAS_01 = KO01_01, #Einstellungen ggü. Psychotherapie (MHSAS)
                                             MHSAS_02 = KO01_02,
                                             MHSAS_03 = KO01_03,
                                             MHSAS_04 = KO01_04,
                                             MHSAS_05 = KO01_05,
                                             MHSAS_06 = KO01_06,
                                             MHSAS_07 = KO01_07,
                                             MHSAS_08 = KO01_08,
                                             MHSAS_09 = KO01_09,
                                             
                                             KÜ_ext_01 = KO03_01, #externale Kontrollüberzeugungen (IE-4)
                                             KÜ_ext_02 = KO03_02,
                                             KÜ_int_01 = KO03_03, #internale Kontrollüberzeugungen (IE-4)
                                             KÜ_int_02 = KO03_04,
                                             
                                             NEO_Off_01 = KO06_01, #Offenheit für Erfahrung (NEO-FFI)
                                             NEO_Off_02 = KO06_02,
                                             NEO_Off_03 = KO06_03,
                                             NEO_Off_04 = KO06_04,
                                             NEO_Off_05 = KO06_05,
                                             NEO_Off_06 = KO06_06,
                                             NEO_Off_07 = KO06_07,
                                             NEO_Off_08 = KO06_08,
                                             NEO_Off_09 = KO06_09,
                                             NEO_Off_10 = KO06_10,
                                             NEO_Off_11 = KO06_11,
                                             NEO_Off_12 = KO06_12,
                                             
                                             DepSter_Lit_01 = KO12_01, #Depression Literacy (DepSter)
                                             DepSter_Lit_02 = KO12_02,
                                             DepSter_Lit_03 = KO12_03,
                                             DepSter_Lit_04 = KO12_04,
                                             DepSter_Lit_05 = KO12_05,
                                             DepSter_Lit_06 = KO12_06,
                                             DepSter_Mis_01 = KO12_07, #Depression Misconception (DepSter)
                                             DepSter_Mis_02 = KO12_08,
                                             DepSter_Mis_03 = KO12_09,
                                             DepSter_Mis_04 = KO12_10,
                                             DepSter_Mis_05 = KO12_11,
                                             DepSter_Mis_06 = KO12_12,
                                             DepSter_Mis_07 = KO12_13,
                                             DepSter_Mis_08 = KO12_14,
                                             
                                             Digi_KoKo_01 = KO07_01, #Digitale Kompetenzen (DigKomp2.2) - Kommunikation & Kooperation
                                             Digi_KoKo_02 = KO07_02,
                                             Digi_DVB_01 = KO08_01, #Digitale Kompetenzen (DigKomp2.2) - Datenverarbeitung und -bewertung
                                             Digi_DVB_02 = KO08_02,
                                             Digi_DVB_03 = KO08_03,
                                             Digi_Erst_01 = KO09_01, #Digitale Kompetenzen (DigKomp2.2) - Erstellen von Inhalten
                                             Digi_Erst_02 = KO09_02,
                                             Digi_Erst_03 = KO09_03,
                                             Digi_Sich_01 = KO10_01, #Digitale Kompetenzen (DigKomp2.2) - Sicherheit
                                             Digi_Sich_02 = KO10_02,
                                             Digi_Sich_03 = KO10_03,
                                             Digi_Prob_01 = KO11_01, #Digitale Kompetenzen (DigKomp2.2) - Problemlösen
                                             Digi_Prob_02 = KO11_02,
                                             Digi_Prob_03 = KO11_03,
                                             Digi_Prob_04 = KO11_04,
                                             
                                             SEK_01 = KO05_01, #emotionale Kompetenzen (SEK-27)
                                             SEK_02 = KO05_02,
                                             SEK_03 = KO05_03,
                                             SEK_04 = KO05_04,
                                             SEK_05 = KO05_05,
                                             SEK_06 = KO05_06,
                                             SEK_07 = KO05_07,
                                             SEK_08 = KO05_08,
                                             SEK_09 = KO05_09,
                                             SEK_10 = KO05_10,
                                             SEK_11 = KO05_11,
                                             SEK_12 = KO05_12,
                                             SEK_13 = KO05_13,
                                             SEK_14 = KO05_14,
                                             SEK_15 = KO05_15,
                                             SEK_16 = KO05_16,
                                             SEK_17 = KO05_17,
                                             SEK_18 = KO05_18,
                                             SEK_19 = KO05_19,
                                             SEK_20 = KO05_20,
                                             SEK_21 = KO05_21,
                                             SEK_22 = KO05_22,
                                             SEK_23 = KO05_23,
                                             SEK_24 = KO05_24,
                                             SEK_25 = KO05_25,
                                             SEK_26 = KO05_26,
                                             SEK_27 = KO05_27,
                                             
                                             B1.C01 = B101, #umbenennen aller Entscheidungen innerhalb des DCE Block 1
                                             B1.C02 = B102,
                                             B1.C03 = B103,
                                             B1.C04 = B104,
                                             B1.C05 = B105,
                                             B1.C06 = B106,
                                             B1.C07 = B107,
                                             B1.C08 = B108,
                                             B1.C09 = B109,
                                             B1.C10 = B110,
                                             B1.C11 = B111,
                                             B1.C12 = B112,
                                             B1.C13 = B113,
                                             B1.C14 = B114,
                                             B1.C15 = B115,
                                             B1.C16 = B116,
                                             B1.C17 = B117,
                                             B1.C18 = B118,
                                             
                                             B2.C01 = B201, #umbenennen aller Entscheidungen innerhalb des DCE Block 2
                                             B2.C02 = B202,
                                             B2.C03 = B203,
                                             B2.C04 = B204,
                                             B2.C05 = B205,
                                             B2.C06 = B206,
                                             B2.C07 = B207,
                                             B2.C08 = B208,
                                             B2.C09 = B209,
                                             B2.C10 = B210,
                                             B2.C11 = B211,
                                             B2.C12 = B212,
                                             B2.C13 = B213,
                                             B2.C14 = B214,
                                             B2.C15 = B215,
                                             B2.C16 = B216,
                                             B2.C17 = B217,
                                             B2.C18 = B218,
                                             
                                             B3.C01 = B301, #umbenennen aller Entscheidungen innerhalb des DCE Block 3
                                             B3.C02 = B302,
                                             B3.C03 = B303,
                                             B3.C04 = B304,
                                             B3.C05 = B305,
                                             B3.C06 = B306,
                                             B3.C07 = B307,
                                             B3.C08 = B308,
                                             B3.C09 = B309,
                                             B3.C10 = B310,
                                             B3.C11 = B311,
                                             B3.C12 = B312,
                                             B3.C13 = B313,
                                             B3.C14 = B314,
                                             B3.C15 = B315,
                                             B3.C16 = B316,
                                             B3.C17 = B317,
                                             B3.C18 = B318
                                             )

DatenDCE_reduziert <- DatenDCE_umbenannt %>% select(-SERIAL, #das Minuszeichen vor der Variablen gibt an, dass diese entfernt werden sollen -
                                                    -REF,    #ohne das Minus würden wir einen dataframe nur mit den hier aufgeführten Variablen erhalten
                                                    -QUESTNNR,
                                                    -MODE,
                                                    -STARTED,
                                                    -(TIME001:TIME072),
                                                    -MAILSENT,
                                                    -LASTDATA,
                                                    -STATUS,
                                                    -FINISHED,
                                                    -Q_VIEWER,
                                                    -LASTPAGE,
                                                    -MAXPAGE,
                                                    -MISSREL,
                                                    -TIME_RSI)

DatenDCE_recodiert <- DatenDCE_reduziert %>% mutate(MHSAS_02 = 8 - MHSAS_02,
                                                    MHSAS_05 = 8 - MHSAS_05,
                                                    MHSAS_06 = 8 - MHSAS_06,
                                                    MHSAS_08 = 8 - MHSAS_08,
                                                    MHSAS_09 = 8 - MHSAS_09,
                                                    
                                                    PHQ_Dep_01 = PHQ_Dep_01 - 1,
                                                    PHQ_Dep_02 = PHQ_Dep_02 - 1,
                                                    PHQ_Ang_01 = PHQ_Ang_01 - 1,
                                                    PHQ_Ang_02 = PHQ_Ang_02 - 1,
                                                    
                                                    NEO_Off_01 = 5 - NEO_Off_01, #wir kombinieren hier das umcodieren im Sinne der invertierten Items + das ändern der Skalierung auf 0-4
                                                    NEO_Off_02 = 5 - NEO_Off_02,
                                                    NEO_Off_04 = 5 - NEO_Off_04,
                                                    NEO_Off_05 = 5 - NEO_Off_05,
                                                    NEO_Off_07 = 5 - NEO_Off_07,
                                                    NEO_Off_08 = 5 - NEO_Off_08,
                                                    NEO_Off_10 = 5 - NEO_Off_10,
                                                    
                                                    NEO_Off_03 = NEO_Off_03 - 1, #diese werden lediglich auf 0-4 umcodiert (vorher: 1-5)
                                                    NEO_Off_06 = NEO_Off_06 - 1,
                                                    NEO_Off_09 = NEO_Off_09 - 1,
                                                    NEO_Off_11 = NEO_Off_11 - 1,
                                                    NEO_Off_12 = NEO_Off_12 - 1,
                                                    
                                                    across(SEK_01:SEK_27, ~ . - 1), #hier passiert dasselbe, wie bei den fünf NEO-Items direkt hier drüber, nur kürzen wir den Code ab
                                                    across(WHO_01:WHO_05, ~ . - 1)
                                                    
                                       ) %>% mutate(SD_Bildung = case_when(
                                                      Case %in% c() ~ 1, #kA
                                                      Case %in% c() ~ 2, #Haupt
                                                      Case %in% c(727, 426, 1113) ~ 3, #MiReif
                                                      Case %in% c() ~ 4, #Fachho
                                                      Case %in% c() ~ 5, #Abi
                                                      Case %in% c() ~ 6, #BaVoDi
                                                      Case %in% c(285, 736) ~ 7, #MaDiStaa
                                                      Case %in% c(583) ~ 8, #Prom
                                                      Case %in% c(726) ~ 9, #Meister
                                                      TRUE ~ SD_Bildung),
                                                    
                                                    SD_Tätigkeit = case_when(
                                                      Case %in% c() ~ 1, #k -au
                                                      Case %in% c() ~ 2, #k - as
                                                      Case %in% c() ~ 3, #Schu
                                                      Case %in% c() ~ 4, #Ausb
                                                      Case %in% c(416, 522, 648, 727, 772, 1150) ~ 5, #Stud
                                                      Case %in% c(553, 583) ~ 6, #Ange
                                                      Case %in% c(242) ~ 7, #Selbst
                                                      Case %in% c() ~ 8, #Rent
                                                      Case %in% c(964) ~ 9, #Sonst
                                                      TRUE ~ SD_Tätigkeit),
                                                    
                                                    SD_Beruf = case_when(
                                                      Case %in% c(648) ~ 1, #pt
                                                      Case %in% c(285, 318, 344, 349, 373, 449, 456, 457, 684, 268, 542) ~ 2, #wf
                                                      Case %in% c(660) ~ 3, #ks
                                                      Case %in% c(250) ~ 4, #sep
                                                      Case %in% c(1150, 501, 524, 298, 528, 459, 1072, 647) ~ 5, #wi
                                                      Case %in% c(975) ~ 6, #ver
                                                      Case %in% c() ~ 7, #rech
                                                      Case %in% c(1106, 522, 465, 551, 300, 324, 347, 421, 340) ~ 8, #nicht zuordbar
                                                      TRUE ~ SD_Beruf)
                                                      ) 
                                       
                                       
                                       


DatenDCE_mitNAs <- DatenDCE_recodiert %>% mutate(NAs = rowSums(is.na(.)))

DatenDCE_gefiltert <- DatenDCE_mitNAs %>% filter(NAs < 55)

DatenDCE_erweitert <- DatenDCE_gefiltert %>% select(order(colnames(.))
                                       ) %>% mutate(MHSAS_MW = rowMeans(select(., MHSAS_01:MHSAS_09), na.rm = TRUE),
                                                    WHO5_MW = rowMeans(select(., WHO_01:WHO_05), na.rm = TRUE),
                                                    NEO_Off_MW = rowMeans(select(., NEO_Off_01:NEO_Off_12), na.rm = TRUE),
                                                    DepSter_Lit_MW = rowMeans(select(., DepSter_Lit_01:DepSter_Lit_06), na.rm = TRUE),
                                                    DepSter_Mis_MW = rowMeans(select(., DepSter_Mis_01:DepSter_Mis_08), na.rm = TRUE),
                                                    SEK27_MW = rowMeans(select(., SEK_01:SEK_27), na.rm = TRUE),
                                                    PHQ2_Sum = rowSums(select(., PHQ_Dep_01:PHQ_Dep_02), na.rm = TRUE),
                                                    GAD2_Sum = rowSums(select(., PHQ_Ang_01:PHQ_Ang_02), na.rm = TRUE),
                                                    PHQ4_Sum = rowSums(select(., PHQ_Ang_01:PHQ_Dep_02), na.rm = TRUE),
                                                    KÜ_int_MW = rowMeans(select(., KÜ_int_01:KÜ_int_02), na.rm = TRUE),
                                                    KÜ_ext_MW = rowMeans(select(., KÜ_ext_01:KÜ_ext_02), na.rm = TRUE),
                                                    Digi_KoKo_MW = rowMeans(select(., Digi_KoKo_01:Digi_KoKo_02), na.rm = TRUE),
                                                    Digi_DVB_MW = rowMeans(select(., Digi_DVB_01:Digi_DVB_03), na.rm = TRUE),
                                                    Digi_Erst_MW = rowMeans(select(., Digi_Erst_01:Digi_Erst_03), na.rm = TRUE),
                                                    Digi_Sich_MW = rowMeans(select(., Digi_Sich_01:Digi_Sich_03), na.rm = TRUE),
                                                    Digi_Prob_MW = rowMeans(select(., Digi_Prob_01:Digi_Prob_04), na.rm = TRUE)
                                       ) %>% mutate(psychStudis_dich = case_when(psychStudis == 1 ~ 1, psychStudis %in% c(2, 3) ~ 2)
                                       ) %>% mutate(Diagnose_zsm = case_when(Diagnose %in% c(1, 2) ~ 1,
                                                                             Diagnose %in% c(2, 3) ~ 2,
                                                                             Diagnose %in% c(4, 5) ~ 3,
                                                                             Diagnose == 7 ~ NA_real_))



DatenDCE_final <- DatenDCE_erweitert
write_csv(DatenDCE_final, "DatenDCE_final.csv")
write.xlsx(DatenDCE_final, "DatenDCE_final.xlsx")                                                    
