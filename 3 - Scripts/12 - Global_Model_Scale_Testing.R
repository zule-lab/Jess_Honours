# 04-Dec-2026                          
# ============================================================================ # 
#                     TESTING GLOBAL MODEL ACROSS SPATIAL SCALES
# ============================================================================ # 

# DESCRIPTION: 
# Creating global Generalized Additive Mixed Models for yard-level and landscape-level
# habitat features and species richness across seasons.
# Goal: determine the weight of landscape scale of effect over local yard features

# PACKAGES USED:
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(itsadug)
library(mgcv)
library(patchwork)
library(tidyr)
library(DHARMa)
library(mgcViz)
library(MuMIn)


# ============================================================================ # 
# 1. PREPARATION FOR GENERALIZED ADDITIVE MIXED MODELLING
# ============================================================================ # 

# --- 1.1 YARD DATA FRAME --- #

yard_characteristics_long <- read_csv("2 - Cleaned/yard_characteristics_long.csv")

# Create data frame for GAMM
yard_GAM_df <- yard_characteristics_long %>%
  # remove correlated variables (density)
  select(-c(density)) %>%
  # remove values of "SR_total", "SR_mig", "SR_breed"
  filter(season %in% c("SR_mig_2024", "SR_mig_2025", 
                       "SR_breed_2024", "SR_breed_2025")) %>%
  # split "season" column into 2 columns: season and year
  mutate(year = str_extract(season, "\\d{4}"),
         season = case_when(str_detect(season,"mig") ~ "migration",
                            str_detect(season, "breed") ~ "breeding"),
         season = as.factor(season)) %>%
  # convert columns to correct class
  mutate(year = as.factor(year),
         Yard.Code = as.factor(Yard.Code), 
         richness = as.integer(richness),
         area = as.numeric(area),
         tree = as.numeric(tree),
         shrub = as.numeric(shrub),
         mean_dbh = as.numeric(mean_dbh),
         proportion_fruit = as.numeric(proportion_fruit),
         proportion_native = as.numeric(proportion_native)) %>%
  # scale all continuous variables between 2 and -2
  mutate_if(is.numeric, .funs = list(scale = ~as.numeric(scale(.x))))



# --- 1.2 YARD & LANDSCAPE COMBINED DATA FRAME --- #

landscape_characteristics <- read_csv("2 - Cleaned/landscape_characteristics.csv")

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
# 2. ALREADY-USED GAMMs
# ============================================================================ # 

# --- 2.1 YARD HABITAT FEATURE GAMM --- #

yard_global_GAM_nb <- gam(richness ~ season + 
                            s(area_scale, by = season, k = 5) + 
                            s(tree_scale, by = season, k = 5) + 
                            s(shrub_scale, by = season, k = 5) + 
                            s(mean_dbh_scale, by = season, k = 5) +
                            s(Yard.Code, bs="re"),
                          data = big_GAM_df, 
                          family = nb(),
                          method = "REML")
summary(yard_global_GAM_nb)

# --- 2.2 NULL GAMM --- #
null_GAM <- gam(richness ~ 1 +
                  s(Yard.Code, bs="re"), 
                data = big_GAM_df, 
                family = nb(),
                method = "REML")
summary(null_GAM)


# ============================================================================ # 
# 3. GAMMs AT NEW SCALES
# ============================================================================ # 

# --- 3.1 25 m GAMM --- #
# 3.11 Landscape
landscape_GAM_25 <- gam(richness ~
                       s(high_canopy_25m_scale, by = season, k = 5) +
                       s(Yard.Code, bs="re"),
                     data = big_GAM_df, 
                     family = nb(),
                     method = "REML")
summary(landscape_GAM_25)

# 3.12 Global
global_GAM_25 <- gam(richness ~ season + 
                    s(area_scale, by = season, k = 5) + 
                    s(tree_scale, by = season, k = 5) + 
                    s(shrub_scale, by = season, k = 5) + 
                    s(mean_dbh_scale, by = season, k = 5) + 
                    s(high_canopy_25m_scale, by = season, k = 5) +
                    s(Yard.Code, bs="re"),
                  data = big_GAM_df, 
                  family = nb(),
                  method = "REML")
summary(global_GAM_25) 

# --- 3.2 50 m GAMM --- #
# 3.21 Landscape
landscape_GAM_50 <- gam(richness ~
                       s(high_canopy_50m_scale, by = season, k = 5) +
                       s(Yard.Code, bs="re"),
                     data = big_GAM_df, 
                     family = nb(),
                     method = "REML")
summary(landscape_GAM_50)
# 3.22 Global
global_GAM_50 <- gam(richness ~ season + 
                    s(area_scale, by = season, k = 5) + 
                    s(tree_scale, by = season, k = 5) + 
                    s(shrub_scale, by = season, k = 5) + 
                    s(mean_dbh_scale, by = season, k = 5) + 
                    s(high_canopy_50m_scale, by = season, k = 5) +
                    s(Yard.Code, bs="re"),
                  data = big_GAM_df, 
                  family = nb(),
                  method = "REML")
summary(global_GAM_50) 

# --- 3.3 100 m GAMM --- #
# 3.31 Landscape
landscape_GAM_100 <- gam(richness ~
                       s(high_canopy_100m_scale, by = season, k = 5) +
                       s(Yard.Code, bs="re"),
                     data = big_GAM_df, 
                     family = nb(),
                     method = "REML")
summary(landscape_GAM_100)
# 3.32 Global
global_GAM_100 <- gam(richness ~ season + 
                    s(area_scale, by = season, k = 5) + 
                    s(tree_scale, by = season, k = 5) + 
                    s(shrub_scale, by = season, k = 5) + 
                    s(mean_dbh_scale, by = season, k = 5) + 
                    s(high_canopy_100m_scale, by = season, k = 5) +
                    s(Yard.Code, bs="re"),
                  data = big_GAM_df, 
                  family = nb(),
                  method = "REML")
summary(global_GAM_100) 

# --- 3.4 200 m GAMM --- #
# 3.41 Landscape
landscape_GAM_200 <- gam(richness ~
                       s(high_canopy_200m_scale, by = season, k = 5) +
                       s(Yard.Code, bs="re"),
                     data = big_GAM_df, 
                     family = nb(),
                     method = "REML")
summary(landscape_GAM_200)
# 3.42 Global
global_GAM_200 <- gam(richness ~ season + 
                    s(area_scale, by = season, k = 5) + 
                    s(tree_scale, by = season, k = 5) + 
                    s(shrub_scale, by = season, k = 5) + 
                    s(mean_dbh_scale, by = season, k = 5) + 
                    s(high_canopy_200m_scale, by = season, k = 5) +
                    s(Yard.Code, bs="re"),
                  data = big_GAM_df, 
                  family = nb(),
                  method = "REML")
summary(global_GAM_200) 

# --- 3.5 400 m GAMM --- #
# 3.51 Landscape
landscape_GAM_400 <- gam(richness ~
                       s(high_canopy_400m_scale, by = season, k = 5) +
                       s(Yard.Code, bs="re"),
                     data = big_GAM_df, 
                     family = nb(),
                     method = "REML")
summary(landscape_GAM_400)
# 3.52 Global
global_GAM_400 <- gam(richness ~ season + 
                    s(area_scale, by = season, k = 5) + 
                    s(tree_scale, by = season, k = 5) + 
                    s(shrub_scale, by = season, k = 5) + 
                    s(mean_dbh_scale, by = season, k = 5) + 
                    s(high_canopy_400m_scale, by = season, k = 5) +
                    s(Yard.Code, bs="re"),
                  data = big_GAM_df, 
                  family = nb(),
                  method = "REML")
summary(global_GAM_400) 




# ============================================================================ # 
# 4. AIC MODEL SELECTION
# ============================================================================ # 

# --- 4.1 CREATE AICc DF FUNCTION --- # 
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

# --- 4.2 25 m --- #
GAM25 <- list(
  global = global_GAM_25,
  yard = yard_global_GAM_nb,
  landscape = landscape_GAM_25,
  null = null_GAM
)
compare_GAMMs(GAM25)

# --- 4.3 50 m --- #
GAM50 <- list(
  global = global_GAM_50,
  yard = yard_global_GAM_nb,
  landscape = landscape_GAM_50,
  null = null_GAM
)
compare_GAMMs(GAM50)


# --- 4.4 100 m --- #
GAM100 <- list(
  global = global_GAM_100,
  yard = yard_global_GAM_nb,
  landscape = landscape_GAM_100,
  null = null_GAM
)
compare_GAMMs(GAM100)

# --- 4.5 200 m --- #
GAM200 <- list(
  global = global_GAM_200,
  yard = yard_global_GAM_nb,
  landscape = landscape_GAM_200,
  null = null_GAM
)
compare_GAMMs(GAM200)

# --- 4.6 400 m --- #
GAM400 <- list(
  global = global_GAM_400,
  yard = yard_global_GAM_nb,
  landscape = landscape_GAM_400,
  null = null_GAM
)
compare_GAMMs(GAM400)

# Results: yard model is the best model in all situations 
        # and somehow the AIC values are exactly the same every time for all models??

# --- LANDSCAPE --- #
GAMLand <- list(
   s25 = landscape_GAM_25,
   s100 = landscape_GAM_100, 
   s200 = landscape_GAM_200, 
   s50 = landscape_GAM_50, 
   s400 = landscape_GAM_400
  )
compare_GAMMs(GAMLand)
# Conclusion: 400m model is best (though not by much)

AIC(landscape_GAM_25, landscape_GAM_100, landscape_GAM_200, landscape_GAM_50, landscape_GAM_400)
# How is it possible that they all have the exact same AIC (374.7154)

