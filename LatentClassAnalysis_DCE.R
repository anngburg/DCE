install.packages("apollo")
library(apollo)
library(tidyverse)

####### kA ########

modeldata_effects <- modeldata_DCE %>%
  mutate(
    Att1_EC1 = contrasts(Att1)[Att1, 1],
    Att1_EC2 = contrasts(Att1)[Att1, 2],
    Att2_EC1 = contrasts(Att2)[Att2, 1],
    Att2_EC2 = contrasts(Att2)[Att2, 2],
    Att3_EC1 = contrasts(Att3)[Att3, 1],
    Att4_EC1 = contrasts(Att4)[Att4, 1],
    Att4_EC2 = contrasts(Att4)[Att4, 2],
    Att5_EC1 = contrasts(Att5)[Att5, 1]
  )

choice_var <- modeldata_effects %>%
  filter(Choice == 1) %>%
  select(uniqueID, choice = Alternative) %>%
  mutate(choice = as.numeric(choice))

modeldata_wide <- modeldata_effects %>%
  select(Case, uniqueID, Alternative,
         Att1_EC1, Att1_EC2,
         Att2_EC1, Att2_EC2,
         Att3_EC1,
         Att4_EC1, Att4_EC2,
         Att5_EC1) %>%
  pivot_wider(
    names_from  = Alternative,          # "1" oder "2"
    values_from = c(Att1_EC1, Att1_EC2,
                    Att2_EC1, Att2_EC2,
                    Att3_EC1,
                    Att4_EC1, Att4_EC2,
                    Att5_EC1),
    names_sep   = "_A"                  # → z.B. Att1_EC1_A1, Att1_EC1_A2
  ) %>%
  left_join(choice_var, by = "uniqueID") %>%
  rename(ID = Case)

# Kontrolle: sollte 1 Zeile pro uniqueID haben
nrow(modeldata_wide) == n_distinct(modeldata_wide$uniqueID)

apollo_initialise()

apollo_control <- list(
  modelName       = "MNL_baseline",
  modelDescr      = "Einfaches MNL mit Effects Coding",
  indivID         = "ID",
  panelData       = FALSE,
  outputDirectory = "output/"
)

# Startparameter (alle 0 als Startwerte)
apollo_beta <- c(
  b_Att1_EC1 = 0, b_Att1_EC2 = 0,
  b_Att2_EC1 = 0, b_Att2_EC2 = 0,
  b_Att3_EC1 = 0,
  b_Att4_EC1 = 0, b_Att4_EC2 = 0,
  b_Att5_EC1 = 0
)

apollo_fixed <- c()  # keine Parameter fixieren

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))
  
  P <- list()
  
  mnl_settings <- list(
    alternatives = c(alt1 = 1, alt2 = 2),
    avail        = list(alt1 = 1, alt2 = 1),
    choiceVar    = choice,
    utilities    = list(
      alt1 = b_Att1_EC1 * Att1_EC1_A1 + b_Att1_EC2 * Att1_EC2_A1 +
        b_Att2_EC1 * Att2_EC1_A1 + b_Att2_EC2 * Att2_EC2_A1 +
        b_Att3_EC1 * Att3_EC1_A1 +
        b_Att4_EC1 * Att4_EC1_A1 + b_Att4_EC2 * Att4_EC2_A1 +
        b_Att5_EC1 * Att5_EC1_A1,
      alt2 = b_Att1_EC1 * Att1_EC1_A2 + b_Att1_EC2 * Att1_EC2_A2 +
        b_Att2_EC1 * Att2_EC1_A2 + b_Att2_EC2 * Att2_EC2_A2 +
        b_Att3_EC1 * Att3_EC1_A2 +
        b_Att4_EC1 * Att4_EC1_A2 + b_Att4_EC2 * Att4_EC2_A2 +
        b_Att5_EC1 * Att5_EC1_A2
    )
  )
  
  P[["model"]] <- apollo_mnl(mnl_settings, functionality)
  #P[["model"]] <- apollo_panelProd(P[["model"]], apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

database <- modeldata_wide

apollo_inputs <- apollo_validateInputs(
      apollo_beta = apollo_beta,
      apollo_fixed = apollo_fixed,
      database = modeldata_wide,
      apollo_control = apollo_control
)

model_mnl <- apollo_estimate(
  apollo_beta, apollo_fixed,
  apollo_probabilities, apollo_inputs
)

apollo_modelOutput(model_mnl, modelOutput_settings = list(printPVal = TRUE))

####### SD ########

SD_modeldata_DCE <- readRDS("SD_modeldata_DCE.rds")
# EC-Kontraste extrahieren
SD_modeldata_apollo <- SD_modeldata_DCE %>%
  mutate(
    Att1_EC1 = contrasts(Att1)[Att1, 1],
    Att1_EC2 = contrasts(Att1)[Att1, 2],
    Att2_EC1 = contrasts(Att2)[Att2, 1],
    Att2_EC2 = contrasts(Att2)[Att2, 2],
    Att3_EC1 = contrasts(Att3)[Att3, 1],
    Att4_EC1 = contrasts(Att4)[Att4, 1],
    Att4_EC2 = contrasts(Att4)[Att4, 2],
    Att5_EC1 = contrasts(Att5)[Att5, 1]
  )

# Kontrolle
SD_modeldata_apollo %>% count(uniqueID) %>% pull(n) %>% unique()  # nur "2"
SD_modeldata_apollo %>% count(Case) %>% pull(n) %>% unique()      # nur "36"

# Choice-Variable umkodieren: 0/1 pro Zeile → 1 oder 2 pro Choice-Set
SD_modeldata_apollo <- SD_modeldata_apollo %>%
  group_by(uniqueID) %>%
  mutate(
    choice_alt = ifelse(Choice == 1, Alternative, NA)
  ) %>%
  fill(choice_alt, .direction = "updown") %>%  # Wert auf beide Zeilen des Choice-Sets übertragen
  ungroup() %>%
  mutate(choice_alt = as.numeric(choice_alt))

# Kontrolle
SD_modeldata_apollo %>% 
  select(uniqueID, Alternative, Choice, choice_alt) %>% 
  head(6)

apollo_initialise()

apollo_control <- list(
  modelName       = "LCCM_K2",
  modelDescr      = "Latent Class Choice Model, 2 Klassen, keine Kovariaten",
  indivID         = "Case",
  panelData       = TRUE,
  noValidation    = TRUE,
  outputDirectory = "output/"
)

apollo_beta <- c(
  # Nutzenwichte Klasse 1
  b_Att1_EC1_k1 = 0, b_Att1_EC2_k1 = 0,
  b_Att2_EC1_k1 = 0, b_Att2_EC2_k1 = 0,
  b_Att3_EC1_k1 = 0,
  b_Att4_EC1_k1 = 0, b_Att4_EC2_k1 = 0,
  b_Att5_EC1_k1 = 0,
  
  # Nutzenwichte Klasse 2
  b_Att1_EC1_k2 = 0, b_Att1_EC2_k2 = 0,
  b_Att2_EC1_k2 = 0, b_Att2_EC2_k2 = 0,
  b_Att3_EC1_k2 = 0,
  b_Att4_EC1_k2 = 0, b_Att4_EC2_k2 = 0,
  b_Att5_EC1_k2 = 0,
  
  # Klassenkonstante (Klasse 1 = Referenz)
  delta_k2 = 0
)

apollo_fixed <- c()
n_indivs <- n_distinct(SD_modeldata_apollo$Case)

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))
  
  P <- list()
  
  # --- Klasse 1 ---
  mnl_k1 <- list(
    alternatives  = c(alt1 = 1, alt2 = 2),
    avail         = list(alt1 = 1, alt2 = 1),
    choiceVar     = choice_alt,
    componentName = "k1",
    utilities     = list(
      alt1 = b_Att1_EC1_k1 * Att1_EC1 + b_Att1_EC2_k1 * Att1_EC2 +
        b_Att2_EC1_k1 * Att2_EC1 + b_Att2_EC2_k1 * Att2_EC2 +
        b_Att3_EC1_k1 * Att3_EC1 +
        b_Att4_EC1_k1 * Att4_EC1 + b_Att4_EC2_k1 * Att4_EC2 +
        b_Att5_EC1_k1 * Att5_EC1,
      alt2 = b_Att1_EC1_k1 * Att1_EC1 + b_Att1_EC2_k1 * Att1_EC2 +
        b_Att2_EC1_k1 * Att2_EC1 + b_Att2_EC2_k1 * Att2_EC2 +
        b_Att3_EC1_k1 * Att3_EC1 +
        b_Att4_EC1_k1 * Att4_EC1 + b_Att4_EC2_k1 * Att4_EC2 +
        b_Att5_EC1_k1 * Att5_EC1
    )
  )
  P[["k1"]] <- apollo_mnl(mnl_k1, functionality)
  P[["k1"]] <- apollo_panelProd(P[["k1"]], apollo_inputs, functionality)
  
  # --- Klasse 2 ---
  mnl_k2 <- list(
    alternatives  = c(alt1 = 1, alt2 = 2),
    avail         = list(alt1 = 1, alt2 = 1),
    choiceVar     = choice_alt,
    componentName = "k2",
    utilities     = list(
      alt1 = b_Att1_EC1_k2 * Att1_EC1 + b_Att1_EC2_k2 * Att1_EC2 +
        b_Att2_EC1_k2 * Att2_EC1 + b_Att2_EC2_k2 * Att2_EC2 +
        b_Att3_EC1_k2 * Att3_EC1 +
        b_Att4_EC1_k2 * Att4_EC1 + b_Att4_EC2_k2 * Att4_EC2 +
        b_Att5_EC1_k2 * Att5_EC1,
      alt2 = b_Att1_EC1_k2 * Att1_EC1 + b_Att1_EC2_k2 * Att1_EC2 +
        b_Att2_EC1_k2 * Att2_EC1 + b_Att2_EC2_k2 * Att2_EC2 +
        b_Att3_EC1_k2 * Att3_EC1 +
        b_Att4_EC1_k2 * Att4_EC1 + b_Att4_EC2_k2 * Att4_EC2 +
        b_Att5_EC1_k2 * Att5_EC1
    )
  )
  P[["k2"]] <- apollo_mnl(mnl_k2, functionality)
  P[["k2"]] <- apollo_panelProd(P[["k2"]], apollo_inputs, functionality)
  
  # --- Klassenwahrscheinlichkeiten ---
  pi_k1 <- rep(1 / (1 + exp(delta_k2)), n_indivs)
  pi_k2 <- rep(exp(delta_k2) / (1 + exp(delta_k2)), n_indivs)
  
  lc_settings <- list(
    inClassProb = list(k1 = P[["k1"]], k2 = P[["k2"]]),
    classProb   = list(k1 = pi_k1, k2 = pi_k2)
  )
  P[["model"]] <- apollo_lc(lc_settings, apollo_inputs, functionality)
  
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

database      <- SD_modeldata_apollo
apollo_inputs <- apollo_validateInputs()

model_lc2 <- apollo_estimate(
  apollo_beta, apollo_fixed,
  apollo_probabilities, apollo_inputs
)

apollo_modelOutput(model_lc2, modelOutput_settings = list(printPVal = TRUE))