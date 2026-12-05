# 18-Mar-2026                          
# ============================================================================ # 
#                              SCALE OF EFFECT ANALYSIS
# ============================================================================ # 

# DESCRIPTION: 
# Creating Generalized Additive Models of SR as a function of landscape-level 
# canopy cover to determine scale effect.

# I want to test if scale of effect is different between seasons, and if scale 
# of effect is more or less important than local yard features for SR

# PACKAGES USED:
library(readr)
library(tidyverse)
library(dplyr)
library(stringr)
library(ggplot2)
library(itsadug)
library(mgcv)
# library(gratia)
library(patchwork)
library(tidyr)
library(DHARMa)
library(mgcViz)
library(MuMIn)


# ============================================================================ # 
# 1. PREPARATION FOR GENERALIZED ADDITIVE MIXED MODELLING
# ============================================================================ # 

# --- 1.1 LANDSCAPE CHARACTERISTICS DATA FRAME PREPARATION --- #

landscape_characteristics_split <- read_csv("2 - Cleaned/landscape_characteristics_split.csv")

# 1.11 Create data frame for GAMM model
canopy_GAM_df <- landscape_characteristics_split %>%
  # convert columns to correct class
  mutate(Yard.Code = as.factor(Yard.Code), 
         season = as.factor(season),
         richness = as.integer(richness),
         low_canopy_25m = as.numeric(low_canopy_25m),
         low_canopy_50m = as.numeric(low_canopy_50m),
         low_canopy_100m = as.numeric(low_canopy_100m),
         low_canopy_200m = as.numeric(low_canopy_200m),
         low_canopy_400m = as.numeric(low_canopy_400m),
         high_canopy_25m = as.numeric(high_canopy_25m),
         high_canopy_50m = as.numeric(high_canopy_50m),
         high_canopy_100m = as.numeric(high_canopy_100m),
         high_canopy_200m = as.numeric(high_canopy_200m),
         high_canopy_400m = as.numeric(high_canopy_400m))
  # scale all continuous variables between 2 and -2
  # mutate_if(is.numeric, .funs = list(scale = ~as.numeric(scale(.x))))


write.csv(canopy_GAM_df, file="2 - Cleaned/canopy_GAM_df.csv", row.names=FALSE)

# 1.12 Create data frames for each season (migration, breeding)
canopy_migration_GAM_df <- canopy_GAM_df %>%
  filter(season %in% c("migration")) # select migration data

canopy_breeding_GAM_df <- canopy_GAM_df %>%
  filter(season %in% c("breeding")) # select breeding data



# ============================================================================ # 
# 2. MIGRATION GAMMS AT EACH SCALE
# ============================================================================ # 

# --- 2.1 QUESTION & HYPOTHESIS --- #

# 2.11 Research Question
# a. What is the scale of effect for bird species richness during migration?
# b. Is scale of effect different in migration than breeding?
  #  (not answered in this model only - needs the next one too)

# 2.12 Hypothesis & Predictions
# Birds use yards (and green spaces) differently during migration than during 
# the breeding season, thus: 
#   a. Scale of effect will be small during migration
#         Because of previous studies in lab and need for foraging (?)
#   b. Scale of effect will be different during migration than breeding
#         Because birds have different needs across seasons



# --- 2.2 GAMM PREPARATION --- #

# 2.21 Model Components
#   Response Variable: richness
#   Fixed Effects (Predictors): low canopy and high canopy
#   Interactions: none
#   Random Effects: Yard.Code (factor)

# I will create a GAMM at each spatial scale: 25 m, 50 m, 100 m, 200 m, 400 m

# Variables of GAMM data frame and their class
#   season: factor (migration, breeding)
#   high_canopy_scaleX: numeric
#   low_canopy_scaleX: numeric


# 2.22 Notes about model
#   Method = REML (Bayesian) (due to reasoning in Woods, 2011)
#   Factor-smooth interaction = "by" variable smooth
#     Because: entirely different smooth function for each level of 'season'
#   k = 5 
#     Because: k cannot be more than 21, so this is just a first guess



# --- 2.3 MIGRATION GAMM: 25 m SCALE --- #
# All veg layers
mig_25m_veg_GAM <- gam(richness ~
                         s(low_canopy_25m, k = 5) + 
                         s(high_canopy_25m, k = 5)+ 
                         s(Yard.Code, bs="re"),
                       data = canopy_migration_GAM_df,
                       family = nb(),
                       method = "REML")

summary(mig_25m_veg_GAM)
concurvity(mig_25m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just canopy layer
mig_25m_canopy_GAM <- gam(richness ~ 
                            s(high_canopy_25m, k = 5) + 
                            s(Yard.Code, bs="re"),
                          data = canopy_migration_GAM_df,
                          family = nb(),
                          method = "REML")

summary(mig_25m_canopy_GAM)
concurvity(mig_25m_canopy_GAM, full=FALSE) # concurve with Yard.Code

# Generate simulated residuals
sim_mig25m_GAM <- simulateResiduals(
  fittedModel = mig_25m_canopy_GAM,
  n = 1000)
plot(sim_mig25m_GAM) # plot diagnostic results




# --- 2.4 MIGRATION GAM: 50 m SCALE --- #
# All veg
mig_50m_veg_GAM <- gam(richness ~
                            s(low_canopy_50m, k = 5) + 
                            s(high_canopy_50m, k = 5)+ 
                            s(Yard.Code, bs="re"),
                          data = canopy_migration_GAM_df, 
                          family = nb(),
                          method = "REML")

summary(mig_50m_veg_GAM)
concurvity(mig_50m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just canopy 
mig_50m_canopy_GAM <- gam(richness ~
                            s(high_canopy_50m, k = 5) + 
                            s(Yard.Code, bs="re"),,
                          data = canopy_migration_GAM_df, 
                          family = nb(),
                          method = "REML")

summary(mig_50m_canopy_GAM)
concurvity(mig_50m_canopy_GAM, full=FALSE) # concurve with Yard.Code



# --- 2.5 MIGRATION GAM: 100 m SCALE --- #
# All veg
mig_100m_veg_GAM <- gam(richness ~
                            s(low_canopy_100m, k = 5) + 
                            s(high_canopy_100m, k = 5) + 
                            s(Yard.Code, bs="re"),
                          data = canopy_migration_GAM_df, 
                          family = nb(),
                          method = "REML")

summary(mig_100m_veg_GAM)
concurvity(mig_100m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just canopy
mig_100m_canopy_GAM <- gam(richness ~
                             s(high_canopy_100m, k = 5) + 
                             s(Yard.Code, bs="re"),
                           data = canopy_migration_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(mig_100m_canopy_GAM)
concurvity(mig_100m_canopy_GAM, full=FALSE) # concurve with Yard.Code



# --- 2.6 MIGRATION GAM: 200 m SCALE --- #
# All veg
mig_200m_veg_GAM <- gam(richness ~
                             s(low_canopy_200m, k = 5) + 
                             s(high_canopy_200m, k = 5) + 
                             s(Yard.Code, bs="re"),
                           data = canopy_migration_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(mig_200m_veg_GAM)
concurvity(mig_200m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just canopy
mig_200m_canopy_GAM <- gam(richness ~
                             s(high_canopy_200m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_migration_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(mig_200m_canopy_GAM)
concurvity(mig_200m_canopy_GAM, full=FALSE) # concurve with Yard.Code


# --- 2.7 MIGRATION GAM: 400 m SCALE --- #
# All veg
mig_400m_veg_GAM <- gam(richness ~
                             s(low_canopy_400m, k = 5) + 
                             s(high_canopy_400m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_migration_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(mig_400m_veg_GAM)
concurvity(mig_400m_veg_GAM, full=FALSE) # highly concurve

# Just canopy
mig_400m_canopy_GAM <- gam(richness ~
                             s(high_canopy_400m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_migration_GAM_df,
                           family = nb(),
                           method = "REML")

summary(mig_400m_canopy_GAM)
concurvity(mig_400m_canopy_GAM, full=FALSE) # concurve with Yard.Code


# NOTE: all landscape models are highly concurve with Yard.Code



# --- 2.8 QUICK AICc MODEL SELECTION --- #
AIC_mig_veg_GAM <- AICc(mig_25m_veg_GAM, 
                       mig_50m_veg_GAM, 
                       mig_100m_veg_GAM, 
                       mig_200m_veg_GAM, 
                       mig_400m_veg_GAM)
AIC_mig_veg_GAM
# Results: distinct scale of effect in migration at 400m

AIC_mig_canopy_GAM <- AICc(mig_25m_canopy_GAM, 
                          mig_50m_canopy_GAM, 
                          mig_100m_canopy_GAM, 
                          mig_200m_canopy_GAM, 
                          mig_400m_canopy_GAM)
AIC_mig_canopy_GAM
sort(AIC_mig_canopy_GAM$AIC)
# Results: scale of affect at 200 and 400 m in migration






# ============================================================================ # 
# 3. BREEDING GAMS AT EACH SCALE
# ============================================================================ # 
# --- 3.3 BREEDING GAM: 25 m SCALE --- #
# All veg
bre_25m_veg_GAM <- gam(richness ~
                            s(low_canopy_25m, k = 5) + 
                            s(high_canopy_25m, k = 5) + 
                            s(Yard.Code, bs="re"),,
                          data = canopy_breeding_GAM_df, 
                       family = nb(),
                       method = "REML")

summary(bre_25m_veg_GAM)
concurvity(bre_25m_veg_GAM, full = FALSE) # concurve with Yard.Code

# Just high canopy
bre_25m_canopy_GAM <- gam(richness ~
                            s(high_canopy_25m, k = 5)+ 
                            s(Yard.Code, bs="re"),
                          data = canopy_breeding_GAM_df, 
                          family = nb(),
                          method = "REML")

summary(bre_25m_canopy_GAM)
concurvity(bre_25m_canopy_GAM, full=FALSE) # concurve with Yard.Code


# --- 3.4 BREEDING GAM: 50 m SCALE --- #
# All veg
bre_50m_veg_GAM <- gam(richness ~
                            s(low_canopy_50m, k = 5) + 
                            s(high_canopy_50m, k = 5) + 
                            s(Yard.Code, bs="re"),
                          data = canopy_breeding_GAM_df, 
                       family = nb(),
                       method = "REML")

summary(bre_50m_veg_GAM)
concurvity(bre_50m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just high canopy
bre_50m_canopy_GAM <- gam(richness ~
                            s(high_canopy_50m, k = 5) + 
                            s(Yard.Code, bs="re"),
                          data = canopy_breeding_GAM_df, 
                          family = nb(),
                          method = "REML")

summary(bre_50m_canopy_GAM)
concurvity(bre_50m_canopy_GAM, full=FALSE) # concurve with Yard.Code 



# --- 3.5 BREEDING GAM: 100 m SCALE --- #
# All veg
bre_100m_veg_GAM <- gam(richness ~
                             s(low_canopy_100m, k = 5) + 
                             s(high_canopy_100m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_breeding_GAM_df, 
                        family = nb(),
                        method = "REML")

summary(bre_100m_veg_GAM)
concurvity(bre_100m_veg_GAM, full = FALSE) # concurve with Yard.Code

# Just high canopy
bre_100m_canopy_GAM <- gam(richness ~
                             s(high_canopy_100m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_breeding_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(bre_100m_canopy_GAM)
concurvity(bre_100m_canopy_GAM, full=FALSE) # concurve with Yard.Code




# --- 3.6 BREEDING GAM: 200 m SCALE --- #
# All veg
bre_200m_veg_GAM <- gam(richness ~
                             s(low_canopy_200m, k = 5) + 
                             s(high_canopy_200m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_breeding_GAM_df, 
                        family = nb(),
                        method = "REML")

summary(bre_200m_veg_GAM)
concurvity(bre_200m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just high canopy
bre_200m_canopy_GAM <- gam(richness ~
                             s(high_canopy_200m, k = 5) + 
                             s(Yard.Code, bs="re"),
                           data = canopy_breeding_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(bre_200m_canopy_GAM)
concurvity(bre_200m_canopy_GAM, full=FALSE) # concurve with Yard.Code


# --- 3.7 BREEDING GAM: 400 m SCALE --- #
# All veg
bre_400m_veg_GAM <- gam(richness ~
                             s(low_canopy_400m, k = 5) + 
                             s(high_canopy_400m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_breeding_GAM_df, 
                        family = nb(),
                        method = "REML")

summary(bre_400m_veg_GAM)
concurvity(bre_400m_veg_GAM, full=FALSE) # concurve with Yard.Code

# Just high canopy
bre_400m_canopy_GAM <- gam(richness ~
                             s(high_canopy_400m, k = 5)+ 
                             s(Yard.Code, bs="re"),
                           data = canopy_breeding_GAM_df, 
                           family = nb(),
                           method = "REML")

summary(bre_400m_canopy_GAM)
concurvity(bre_400m_canopy_GAM, full=FALSE) # concurve with Yard.Code



# --- 3.8 QUICK AICc MODEL SELECTION --- #

AIC_bre_veg_GAM <- AICc(bre_25m_veg_GAM, 
                       bre_50m_veg_GAM, 
                       bre_100m_veg_GAM, 
                       bre_200m_veg_GAM, 
                       bre_400m_veg_GAM)
sort(AIC_bre_veg_GAM$AIC)
# Results: No definitive scale of effect

AIC_bre_canopy_GAM <- AICc(bre_25m_canopy_GAM, 
                          bre_50m_canopy_GAM,
                          bre_100m_canopy_GAM, 
                          bre_200m_canopy_GAM, 
                          bre_400m_canopy_GAM)
AIC_bre_canopy_GAM
sort(AIC_bre_canopy_GAM$AIC)
# Results: Slight scale of effect at 25 and 50 m during breeding




# ============================================================================ # 
# 4. AICc MODEL SELECTION DATAFRAMES BY SEASON
# ============================================================================ # 

# --- 5.1 CREATE AICc DF FUNCTION --- # 

# Function to create an AICc model comparison table

compare_GAMMs <- function(models) {
  
  library(MuMIn)
  
  # Calculate AICc
  AICc_values <- sapply(models, MuMIn::AICc)
  
  # Calculate delta AICc
  delta_AICc <- AICc_values - min(AICc_values)
  
  # Calculate AICc weights
  AICc_weights <- MuMIn::Weights(AICc_values)
  
  # Calculate negative log-likelihood
  negLL <- sapply(models, function(m) {
    -as.numeric(logLik(m))
  })
  
  # Create comparison table
  comparison_table <- data.frame(
    Model = names(models),
    n = sapply(models, nobs),
    K = sapply(models, function(m) attr(logLik(m), "df")),
    logLik = sapply(models, function(m) as.numeric(logLik(m))),
    negLL = negLL,
    AICc = AICc_values,
    delta_AICc = delta_AICc,
    AICc_weight = AICc_weights
  )
  
  # Sort by AICc (lowest to highest)
  comparison_table <- comparison_table[
    order(comparison_table$AICc),
  ]
  
  # Reset row names
  rownames(comparison_table) <- NULL
  
  return(comparison_table)
}



# --- 5.2 MIGRATION MODEL SELECTION DATA FRAME --- # 
# Create a list of candidate models
mig_models <- list(
  m25 = mig_25m_canopy_GAM,
  m50 = mig_50m_canopy_GAM,
  m100 = mig_100m_canopy_GAM,
  m200 = mig_200m_canopy_GAM,
  m400 = mig_400m_canopy_GAM
)

compare_GAMMs(mig_models)


# --- 5.3 BREEDING MODEL SELECTION DATA FRAME --- # 
# Create a list of candidate models
bre_models <- list(
  b25 = bre_25m_canopy_GAM,
  b50 = bre_50m_canopy_GAM,
  b100 = bre_100m_canopy_GAM,
  b200 = bre_200m_canopy_GAM,
  b400 = bre_400m_canopy_GAM
)

compare_GAMMs(bre_models)





# ============================================================================ # 
# 5. FIGURE S3
# ============================================================================ # 

# --- 5.1 BUILD LONG ∆AIC DATA FRAME --- #

# Define spatial scales and seasons (repeated due to long data frame that we're buiding)
scale <- c(25, 50, 100, 200, 400, 25, 50, 100, 200, 400)
scale <- as.factor(scale)
season <- c("migration","migration","migration","migration","migration", 
            "breeding","breeding","breeding","breeding","breeding")

# Calculate ∆AIC for migration season
AIC_mig <- AIC_mig_canopy_GAM$AIC
deltaAIC_mig <- AIC_mig_canopy_GAM$AIC - 126.95
deltaAIC_mig <- c(8.74,6.58,7.41,1.27,0)

# Calculate ∆AIC for breeding season
AIC_bre <- AIC_bre_canopy_GAM$AIC
deltaAIC_bre <- AIC_bre_canopy_GAM$AIC - 94.81
deltaAIC_bre <- c(0,0.88,3.00,3.25,3.08)

# Stack ∆AIC values
AIC <- c(AIC_mig, AIC_bre)
deltaAIC <- c(deltaAIC_mig, deltaAIC_bre)

# Bind all data together to build long data frame
deltaAIC_long <- data.frame(season, scale, AIC, deltaAIC)
deltaAIC_long_mig <- deltaAIC_long[deltaAIC_long$season == "migration",]
deltaAIC_long_bre <- deltaAIC_long[deltaAIC_long$season == "breeding",]


# --- 5.2 PLOT AIC VALUES  --- #
season_cols <- c(
  migration = "#62B751",
  breeding = "#FF4A79")


# Plotting ∆AIC values across scales
ggplot(deltaAIC_long, aes(x = scale, y = deltaAIC, group = season, color = season)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(yintercept = 2, linetype = "dashed") +
  scale_color_manual(values = c(
    "breeding" = "#FF4A79",
    "migration" = "#62B751")) +
  labs(
    x = "Spatial scale (m)",
    y = expression(Delta*AIC[c]),
    color = "Season"
  ) +
  theme_bw()+
  theme(
    legend.title = element_text(size = 18),
    legend.text  = element_text(size = 16),
    axis.title   = element_text(size = 17),
    axis.text    = element_text(size = 15),
    legend.position = "bottom"
  )




