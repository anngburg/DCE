install.packages("mlogit")
install.packages("dfidx")
install.packages("logitr")
library(logitr)
library(tidyverse)
library(psych)
library(mlogit)
library(anngburg)
library(dfidx)

DCE_data <- read_csv("DatenDCE_final.csv")

Optionen <- c("1", "2")

l_Daten_DCE <- DCE_data %>% select(Case, B1.C01:B3.C18) %>% pivot_longer(
                                        cols = c(B1.C01:B3.C18),
                                        names_to = "Card",
                                        values_to = "Choice_alt"
                                        ) %>% crossing(alternative = Optionen 
                                        ) %>% mutate(
                                          Choice = if_else(Choice_alt == alternative, 1L, 0L), 
                                          ChoiceCard = str_c(Card, ".A", alternative)
                                        )

ChoiceCards <- read_csv2("ChoiceCards.csv") #in dieser CSV-Datei sind die Namen der ChoiceCards (z.B. B1.C01.A2) verknüpft mit der Zusammensetzung der Attributstufen

fullDaten_DCE <- full_join(ChoiceCards, l_Daten_DCE) #hier werden die beiden Datensätze nun basierend auf den Namen der ChoiceCards verknüpft und zusammengefügt

modeldata_DCE <- fullDaten_DCE %>% select(Case, ChoiceCard, Att1, Att2, Att3, Att4, Att5, Choice) %>% arrange(Case) #damit die zwei Alternativen immer untereinander sind

modeldata_DCE <- modeldata_DCE %>%
  separate(ChoiceCard, into = c("Block", "ChoiceSet", "Alternative"), #die Codierung aufsplitten, damit auf die Aspekte einzeln zugegriffen werden kann
           sep = "\\.", remove = FALSE) 

modeldata_DCE$ChoiceCard <- gsub("[^a-zA-Z0-9]", "", modeldata_DCE$ChoiceCard) #Punkte aus der Gesamtcodierung entfernen
modeldata_DCE$Alternative <- gsub("[^0-9]", "", modeldata_DCE$Alternative) #Alternative auf die Zahlen 1 vs 2 reduzieren

modeldata_DCE <- modeldata_DCE %>%
  filter(!is.na(Choice)) %>% mutate(Att1 = as.factor(Att1), #alle Attribute als Factor, damit sie nicht kontinuierlich interpretiert werden
                                    Att2 = as.factor(Att2),
                                    Att3 = as.factor(Att3),
                                    Att4 = as.factor(Att4),
                                    Att5 = as.factor(Att5),
                                    Case = as.numeric(Case), #als numerisch
                                    Alternative = as.numeric(Alternative)) #als numerisch

contrasts(modeldata_DCE$Att1) <- contr.sum(nlevels(modeldata_DCE$Att1)) #Kontraste berechnen für Effects Coding
contrasts(modeldata_DCE$Att2) <- contr.sum(nlevels(modeldata_DCE$Att2))
contrasts(modeldata_DCE$Att3) <- contr.sum(nlevels(modeldata_DCE$Att3))
contrasts(modeldata_DCE$Att4) <- contr.sum(nlevels(modeldata_DCE$Att4))
contrasts(modeldata_DCE$Att5) <- contr.sum(nlevels(modeldata_DCE$Att5))

modeldata_DCE <- modeldata_DCE %>% unite("uniqueID", "Case", "ChoiceSet", remove = FALSE) #einen unique identifier schaffen
modeldata_DCE$uniqueID <- gsub("[^0-9]", "", modeldata_DCE$uniqueID)

saveRDS(modeldata_DCE, file = "modeldata_DCE.rds")

choicemodel <- logitr( #Modell berechnen
  data    = modeldata_DCE,
  outcome = "Choice",
  obsID   = "uniqueID",
  pars    = c("Att1", "Att2", "Att3", "Att4", "Att5")
)

summary(choicemodel)

#### simples logit-Modell ####
logit <- glm(Choice ~ Att1 + Att2 + Att3 + Att4 + Att5, 
             data = modeldata_DCE, 
             family = binomial(link = "logit"),
             contrasts = list(
               Att1 = contr.sum(nlevels(modeldata_DCE$Att1)),
               Att2 = contr.sum(nlevels(modeldata_DCE$Att2)),
               Att3 = contr.sum(nlevels(modeldata_DCE$Att3)),
               Att4 = contr.sum(nlevels(modeldata_DCE$Att4)),
               Att5 = contr.sum(nlevels(modeldata_DCE$Att5))
             ))

anngburg::function_logReg_Tabelle(logit, modeldata_DCE, "Choice")



