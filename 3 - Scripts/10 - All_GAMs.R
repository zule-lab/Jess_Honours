# 2-Apr-2026                          
# ============================================================================ # 
#                              FINAL MODEL SELECTION
# ============================================================================ # 

# DESCRIPTION: 
# Creating Generalized Additive Mixed Models of SR as a function of landscape-level 
# canopy cover and yard-level habitat features across seasons to determine the 
# best model and scale for predicting avian species richness.

# PACKAGES USED:
library(readr)
library(tidyverse)
library(dplyr)
library(stringr)
library(ggplot2)
library(itsadug)
library(mgcv)
library(gratia)
library(patchwork)
library(DHARMa)
library(mgcViz)
library(MuMIn)




# ============================================================================ # 
# 1. PREPARATION FOR GENERALIZED ADDITIVE MIXED MODELLING
# ============================================================================ # 

# --- 1.1 YARD & LANDSCAPE COMBINED DATA FRAME --- #

# Selected scale for landscape-level: 100 m

landscape_characteristics <- read_csv("2 - Cleaned/landscape_characteristics.csv")
yard_GAM_df <- read_csv("2 - Cleaned/yard_GAM_df.csv")

# Creating big data frame with yard-level and landscape-level data
big_GAM_df <- landscape_characteristics %>%
  # select relevant variables
  select(Yard.Code, 
         high_canopy_25m,
         high_canopy_50m,
         high_canopy_100m,
         high_canopy_200m,
         high_canopy_400m) %>%
  # convert columns to correct class
  mutate(Yard.Code = as.factor(Yard.Code),
         high_canopy_25m = as.numeric(high_canopy_25m),
         high_canopy_50m = as.numeric(high_canopy_50m),
         high_canopy_100m = as.numeric(high_canopy_100m),
         high_canopy_200m = as.numeric(high_canopy_200m),
         high_canopy_400m = as.numeric(high_canopy_400m)) %>%
  # scale all continuous variables between 2 and -2
  mutate_if(is.numeric, .funs = list(scale = ~as.numeric(scale(.x)))) %>%
  # join to scaled yard characteristics df
  right_join(yard_GAM_df, by = c("Yard.Code" = "Yard.Code"))



# ============================================================================ # 
# 2. GENERALIZED ADDITIVE MIXED MODELLING
# ============================================================================ # 

# --- 2.1 QUESTION & HYPOTHESIS --- #

# 2.11 Research Question
# a. Are local yard-level, landscape-level, or a combination of both better 
# predictors of SR?

# 2.12 Hypothesis & Predictions
#   a. Species richness in yards differs between migration and breeding
#         because of presence of migratory birds in yards during migration
#   b. Different yard habitat features are important for species richness in 
#      different seasons
#         because birds use yard habitat features differently between seasons



# --- 2.2 GAMM PREPARATION --- #

# 2.21 Model Components
#   Response Variable: richness
#   Fixed Effects (Predictors): all yard habitat features (continuous), season (factor)
#   Interactions: yard habitat features by season
#   Random Effects: Yard.Code 
#     because multiple observations were taken from each yard

# 2.22 Notes about model
#   Method = REML (Bayesian) (due to reasoning in Woods, 2011)
#   Factor-smooth interaction = "by" variable smooth
#     because: entirely different smooth function for each level of 'season'
#   k = 5 
#     because: k cannot be more than 21, so this is just a first guess





# --- 2.1 YARD HABITAT FEATURE GAMM --- #

yard_global_GAM_nb <- gam(richness ~ season + 
                         s(area_scale, by = season, k = 5) + 
                         s(tree_scale, by = season, k = 5) + 
                         s(shrub_scale, by = season, k = 5) + 
                         s(proportion)
                         s(mean_dbh_scale, by = season, k = 5) +
                         s(Yard.Code, bs="re"),
                       data = big_GAM_df, 
                       family = nb(),
                       method = "REML")
summary(yard_global_GAM_nb)




# --- 2.2 LANDSCAPE HABITAT FEATURE GAMM --- #
# Selected scale for landscape-level: 100 m

landscape_GAM <- gam(richness ~
                       s(high_canopy_100m_scale, by = season, k = 5) +
                       s(Yard.Code, bs="re"),
                     data = big_GAM_df, 
                     family = nb(),
                     method = "REML")
summary(landscape_GAM) # Selected scale for landscape-level: 100 m

# 2.21 Pairwise concurvity testing (observed concurvity needs to be below 0.8)
landscape_concurvity <- concurvity(landscape_GAM, full=FALSE) # full = FALSE is pairwise concurvity
landscape_concurvity$observed

# 2.22 Gam.check
par(mfrow = c(2,2))
gam.check(landscape_GAM)


# MODEL TESTING WITH DHARMa

# 2.23 Generate simulated residuals
sim_landscape_GAM <- simulateResiduals(
  fittedModel = landscape_GAM,
  n = 1000)
plot(sim_landscape_GAM)

# 2.24 Run statistical diagnostic tests
par(mfrow = c(2,2))
testUniformity(sim_landscape_GAM) # test residual uniformity
testDispersion(sim_landscape_GAM) # test overdispersion / underdispersion
testOutliers(sim_landscape_GAM) # test for outliers
testZeroInflation(sim_landscape_GAM) # test for zero inflation

# 2.25 Check residuals against your predictors
# extract the observations actually used by the model
model_data_landscape <- model.frame(landscape_GAM) 
# residuals against fitted values
plotResiduals(sim_landscape_GAM, form = fitted(landscape_GAM)) # SIGNIFICANT PROBLEM AT 100 BUT NOT 400
# residuals against habitat variables
plotResiduals(sim_landscape_GAM, form = model_data_landscape$high_canopy_400m_scale)
# residuals by season
plotResiduals(sim_landscape_GAM, form = model_data_landscape$season)

# 2.26 Test for differences in residual distribution between seasons
testCategorical(sim_landscape_GAM, catPred = model_data_landscape$season)

# 2.27 Check for patterns among your yards
sim_landscape_grouped <- recalculateResiduals( # calculate residuals grouped by yard
  sim_landscape_GAM,
  group = model_data_landscape$Yard.Code)
plot(sim_landscape_grouped) # visualize grouped residuals
# SIGNIFICANT PROBLEM HERE FOR 400 m --> likely due to yard overlap at this scale





# --- 2.3 GLOBAL HABITAT FEATURE GAMM --- #
global_GAM <- gam(richness ~ season + 
                      s(area_scale, by = season, k = 5) + 
                      s(tree_scale, by = season, k = 5) + 
                      s(shrub_scale, by = season, k = 5) + 
                      s(mean_dbh_scale, by = season, k = 5) + 
                      s(high_canopy_400m_scale, by = season, k = 5) +
                      s(Yard.Code, bs="re"),
                    data = big_GAM_df, 
                    family = nb(),
                    method = "REML")
summary(global_GAM)            


# MODEL TESTING WITH DHARMA

# 2.31 Generate simulated residuals
sim_global_GAM <- simulateResiduals(
  fittedModel = global_GAM,
  n = 1000)
plot(sim_global_GAM) # plot diagnostic results
# SIGNIFICANT ISSUE (only when 400m, not 100 m)

# 2.32 Run statistical diagnostic tests
par(mfrow = c(2,2))
testUniformity(sim_global_GAM) # test residual uniformity
testDispersion(sim_global_GAM) # test overdispersion / underdispersion
testOutliers(sim_global_GAM) # test for outliers
testZeroInflation(sim_global_GAM) # test for zero inflation

# 2.33 Check residuals against your predictors
# extract the observations actually used by the model
model_data_global <- model.frame(global_GAM) 
# residuals against fitted values
plotResiduals(sim_global_GAM, form = fitted(global_GAM)) # SIGNIFICANT ISSUE
# residuals against habitat variables
par(mfrow = c(3,2))
plotResiduals(sim_global_GAM, form = model_data_global$area_scale) # ns
plotResiduals(sim_global_GAM, form = model_data_global$tree_scale) # ns
plotResiduals(sim_global_GAM, form = model_data_global$shrub_scale) # SIGNIFICANT ISSUE
plotResiduals(sim_global_GAM, form = model_data_global$mean_dbh_scale) #SIGNIFICANT ISSUE
plotResiduals(sim_global_GAM, form = model_data_global$high_canopy_400m_scale) #ns
# residuals by season
plotResiduals(sim_global_GAM, form = model_data_global$season)

# 2.34 Test for differences in residual distribution between seasons
testCategorical(sim_global_GAM, catPred = model_data_global$season)

# 2.35 Check for patterns among your yards
sim_global_grouped <- recalculateResiduals( # calculate residuals grouped by yard
  sim_global_GAM,
  group = model_data_global$Yard.Code)
plot(sim_global_grouped) # visualize grouped residuals
# SIGNIFICANT ISSUE




# --- 2.4 NULL GAMM --- #
null_GAM <- gam(richness ~ 1 +
                  s(Yard.Code, bs="re"), 
                data = big_GAM_df, 
                family = nb(),
                method = "REML")
summary(null_GAM)

# ============================================================================ # 
# 3. AIC MODEL SELECTION
# ============================================================================ #

# --- 3.1 CREATE AICc DF FUNCTION --- # 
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
big_models <- list(
  global = global_GAM,
  yard = yard_global_GAM_nb,
  landscape = landscape_GAM,
  null = null_GAM
)

compare_GAMMs(big_models)



