# 11-Feb-2026                          
# ============================================================================ # 
#                            SR ~ YARD FEATURES GAMS
# ============================================================================ # 

# DESCRIPTION: 
# Creating Generalized Additive Mixed Models for yard-level habitat features and
# species richness across seasons.

# PACKAGES USED:
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(itsadug)
library(mgcv)
library(gratia)
library(patchwork)
library(tidyr)
library(DHARMa)
library(mgcViz)
library(MuMIn)
library(cowplot)



# ============================================================================ # 
# 1. PREPARATION FOR GENERALIZED ADDITIVE MIXED MODELLING
# ============================================================================ # 

# --- 1.1 DATA FRAME PREPARATION --- #

# 1.11 All possible variables for GAMM data frame and their desired class
#   Yard.Code: factor (22 yards)
#   year: factor (2024, 2025)
#   season: factor (migration, breeding)
#   richness: integer
#   area: numeric
#   tree: numeric
#   shrub: numeric
#   mean_dbh: numeric
#   proportion_fruit: numeric
#   proportion_native: numeric
#### NOTE: each numeric variable has a scaled version ("variable_scale")

# 1.12 Prepare GAMM data frame from yard_characteristics_long.csv

# Load long data frame for each variable with each season's SR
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

# Export yard_GAM_df data frame
write.csv(yard_GAM_df, file="2 - Cleaned/yard_GAM_df.csv", row.names=FALSE)






# ============================================================================ # 
# 2. YARD GAMM
# ============================================================================ # 

# --- 2.1 QUESTION & HYPOTHESIS --- #

# 2.11 Research Question
# a. How does species richness in yards differ by season, AND 
# b. how do yard-level habitat features affect species richness by season?

# 2.12 Predictions
# We predicted seasonal variation in the influence of local habitat features on 
# avian species richness as a result of different ecological drivers during these 
# two periods of the life cycle (i.e., resting and refuelling versus nesting). 



# --- 2.2 GAMM PREPARATION --- #

# 2.21 Model Components
#   Response Variable: richness
#   Fixed Effects (Predictors): yard area, trees, shrubs, mean_DBH, season (factor)
#   Interactions: yard habitat features by season
#   Random Effects: Yard.Code

# Removed variables due to very low variation: 
#   proportion_fruit_scale: numeric
# Removed due to low variation (only 6 yards had fruiting plants, 5 with 1 plant 
# and the other yard had 2)

# 2.22 Notes about model
#   Method = REML (Bayesian) (due to reasoning in Woods, 2011)
#   Factor-smooth interaction = "by" variable smooth
#     because: entirely different smooth function for each level of 'season'
#   k = 5 
#     because: k cannot be more than 21, so this is just a first guess



# --- 2.3 YARD GAMM --- #

# 2.31 Variables of GAMM data frame and their class
#   Yard.Code: factor (22 yards)
#   season: factor (migration, breeding)
#   richness: integer
#   area_scale: numeric
#   tree_scale: numeric
#   shrub_scale: numeric
#   mean_dbh_scale: numeric
#   proportion_native_scale: numeric


# 2.32 Create and determine teh appropriate family of Yard GAMM
# poisson family GAMM
yard_global_GAM_poi <- gam(richness ~ season + 
                            s(area_scale, by = season, k = 5) + 
                            s(tree_scale, by = season, k = 5) + 
                            s(shrub_scale, by = season, k = 5) + 
                            s(mean_dbh_scale, by = season, k = 5) + 
                            s(proportion_native_scale, by = season, k = 5) +  # significant only in this model
                            s(Yard.Code, bs="re"), 
                          data = yard_GAM_df, 
                          family = poisson(link = "log"),
                          method = "REML")
summary(yard_global_GAM_poi)

# negative binomial family
yard_global_GAM_nb <- gam(richness ~ season + 
                         s(area_scale, by = season, k = 5) + 
                         s(tree_scale, by = season, k = 5) + 
                         s(shrub_scale, by = season, k = 5) +
                         s(mean_dbh_scale, by = season, k = 5) +
                         s(proportion_native_scale, by = season, k = 5) +  
                         s(Yard.Code, bs="re"),
                       data = yard_GAM_df, 
                       family = nb(),
                       method = "REML")
summary(yard_global_GAM_nb)

# AIC test: is Poisson or negative binomial family better fit?
AIC_GAM_family <- AIC(yard_global_GAM_nb, yard_global_GAM_poi)
  # Conclusion: negative binomial has slightly lower AIC, AND although my mean and variance
  # SR in breeding are both 4, the mean and variance in migration are 6 and 29, 
  # suggesting overdispersion


# 2.33 Visualize Yard GAMM with negative binomial family
draw(yard_global_GAM_nb)



# --- 2.4 CONCURVITY --- #

# 2.41 Pairwise concurvity testing (observed concurvity needs to be below 0.8)
yard_concurvity <- concurvity(yard_global_GAM_nb, full=FALSE) # full = FALSE is pairwise concurvity
yard_concurvity$observed

# 2.42 Gam.check
par(mfrow = c(2,2))
gam.check(yard_global_GAM_nb)


# --- 2.5 MODEL TESTING WITH DHARMA --- #

# 2.51 Generate simulated residuals
sim_yard_GAM <- simulateResiduals(
  fittedModel = yard_global_GAM_nb,
  n = 1000)
plot(sim_yard_GAM) # plot diagnostic results


# 2.52 Run statistical diagnostic tests
testUniformity(sim_yard_GAM) # test residual uniformity
testDispersion(sim_yard_GAM) # test overdispersion / underdispersion
testOutliers(sim_yard_GAM) # test for outliers
testZeroInflation(sim_yard_GAM) # test for zero inflation


# 2.53 Check residuals against your predictors
# extract the observations actually used by the model
model_data_yard <- model.frame(yard_global_GAM_nb) 
# residuals against fitted values
plotResiduals(sim_yard_GAM, form = fitted(yard_global_GAM_nb))
# residuals against habitat variables
plotResiduals(sim_yard_GAM, form = model_data_yard$area_scale)
plotResiduals(sim_yard_GAM, form = model_data_yard$tree_scale)
plotResiduals(sim_yard_GAM, form = model_data_yard$shrub_scale)
plotResiduals(sim_yard_GAM, form = model_data_yard$mean_dbh_scale)
# residuals by season
plotResiduals(sim_yard_GAM, form = model_data_yard$season)


# 2.54 Test for differences in residual distribution between seasons
testCategorical(sim_yard_GAM, catPred = model_data_yard$season)


# 2.55 Check for patterns among your yards
sim_yard_grouped <- recalculateResiduals( # calculate residuals grouped by yard
  sim_yard_GAM,
  group = model_data_yard$Yard.Code)
plot(sim_yard_grouped) # visualize grouped residuals


# ============================================================================ # 
# 3. SEASON + AREA GAMM
# ============================================================================ # 

# --- 3.1 QUESTION & HYPOTHESIS --- #

# 3.11 Research Question
# a. How does species richness in yards differ by season, AND 
# b. how does area affect species richness by season?

# 3.12 Hypothesis & Predictions
# Season and area have the strongest effect on species richness given the 
# increased diversity of birds during migration and the species-area relationship 
# observed in urban green spaces.



# --- 3.2 GAMM PREPARATION --- #

# 3.21 Model Components
#   Response Variable: richness
#   Fixed Effects (Predictors): area (numeric), season (factor)
#   Interactions: area by season
#   Random Effects: Yard.Code (factor)

# 3.22 Notes about model
#   Method = REML (Bayesian) (due to reasoning in Woods, 2011)
#   Factor-smooth interaction = "by" variable smooth
#     because: entirely different smooth function for each level of 'season'
#   k = 5 
#     because: k cannot be more than 21, so this is just a first guess



# --- 3.3 SEASON-AREA GAMM --- #

# 3.31 Variables of GAMM data frame and their class
#   season: factor (migration, breeding)
#   richness: integer
#   area_scale: numeric

# 3.32 Season-Area GAMM
yard_season_area_GAM <- gam(richness ~ season + 
                              s(area, by = season, k = 5) +
                              s(Yard.Code, bs="re"),
                            data = yard_GAM_df, 
                            family = nb(),
                            method = "REML")

summary(yard_season_area_GAM)

# Visualize GAMM
draw(yard_season_area_GAM)


# --- 3.4 MODEL CHECKING --- #

# 3.42 Gam.check
par(mfrow = c(2,2))
gam.check(yard_season_area_GAM) # problem: low p-values


# ============================================================================ # 
# 4. NULL GAMM
# ============================================================================ # 

# --- 4.1 QUESTION & HYPOTHESIS --- #

# 4.11 Research Question
# Is bird species richness in yards driven my chance alone?

# 4.12 Hypothesis & Predictions
# Bird species richness in yards is driven by chance
#   Prediction: Species richness in yards is the same for migration and breeding


# --- 4.2 GAMM PREPARATION --- #

# 4.21 Model Components
#   Response Variable: richness
#   Fixed Effects (Predictors): 1
#   Interactions: none
#   Random Effects: Yard.Code

# 4.22 Notes about model
#   Method = REML (Bayesian) (due to reasoning in Woods, 2011)
#   k = 5 
#     because: k cannot be more than 21, so this is just a first guess



# --- 4.3 NULL GAMM --- #

# 4.31 Variables of GAMM data frame and their class
#   season: factor (migration, breeding)
#   richness: integer
#   Yard.Code: factor

# 4.32 Null GAM
yard_null_GAM <- gam(richness ~ 1 + s(Yard.Code, bs="re"),
                     data = yard_GAM_df,
                     family = nb(),
                     method = "REML")

summary(yard_null_GAM)
draw(yard_null_GAM)



# --- 4.4 MODEL CHECKING --- #

# 4.42 Gam.check
par(mfrow = c(2,2))
gam.check(yard_null_GAM)





# ============================================================================ # 
# 5. AIC MODEL SELECTION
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


# --- 5.2 YARD MODEL SELECTION DATA FRAME --- # 
# Create a list of candidate models
yard_models <- list(
  Yard = yard_global_GAM_nb,
  Area = yard_season_area_GAM,
  Null = yard_null_GAM
)

# Use function to compare GAMMs
compare_GAMMs(yard_models)
# result: yard_global_GAM has the lowest AIC value by ~14 units




# ============================================================================ # 
# 6. FIGURE 2
# ============================================================================ # 

# --- 6.1 CREATE DATAFRAME TO PREDICT FROM --- #

# 6.11 Function to create a smooth plot from the GAM model from unscaled data

smooth_plot_df <- function(model, var, data, n = 200) {
  
  # identify scaled version of the variable
  scaled_var <- paste0(var, "_scale")
  
  # create prediction grid in original units
  newdat <- expand.grid(
    # create n evenly spaced values across observed range of variable
    x = seq(min(data[[var]], na.rm = TRUE),
            max(data[[var]], na.rm = TRUE),
            length.out = n),
    season = levels(data$season) # repeat those values for each season
  )
  
  names(newdat)[1] <- var # correctly rename the predictor column
  
  # scale predictor variable correctly (on scale of model)
  newdat[[scaled_var]] <-
    (newdat[[var]] - mean(data[[var]], na.rm = TRUE)) /
    sd(data[[var]], na.rm = TRUE)
    # mean and sd recreate scaled version of variable
  
  # hold other predictors at mean (0 on scaled scale) to isolate effect of variable
  for (v in c("area", "tree", "shrub", "mean_dbh", "proportion_native")) {
    sname <- paste0(v, "_scale")
    if (!sname %in% names(newdat)) { # prevent overwriting
      newdat[[sname]] <- 0
    }
  }
  
  # Include Yard.Code in prediction dataframe
  newdat$Yard.Code <- factor(
    levels(data$Yard.Code)[1],
    levels = levels(data$Yard.Code)
  )
  
  # generate new predictions from the GAMM on link scale, excluding random effects
  pr <- predict(
    model,
    newdata = newdat,
    type = "link",
    se.fit = TRUE,
    exclude = "s(Yard.Code)" # exclude random effects from prediction
  )
  
  # calculate predictions and confidence intervals on link scale,
  # then transform back to response scale
  newdat$fit <- model$family$linkinv(pr$fit)
  
  newdat$lwr <- model$family$linkinv(pr$fit - 1.96 * pr$se.fit)
  
  newdat$upr <- model$family$linkinv(pr$fit + 1.96 * pr$se.fit)
  
  newdat
}


# 6.12 Extract data for plot

# Summary data for global GAM
gam_summ <- summary(yard_global_GAM_nb)

# Extract p-values for smoothed yard variables from global GAM
smooth_pvals <- gam_summ$s.table[, "p-value"]

# For a given predictor and season, check whether the smooth GAM effect for that 
# season is statistically significant
get_sig <- function(var, season, pvals) {
  term <- paste0("s(", var, "_scale):season", season)
  pvals[term] < 0.05
}

# Create list of variables and x-axis labels
vars <- c("area", "tree", "shrub", "mean_dbh", "proportion_native")
xlabels <- c("Area (m²)", "Number of trees",
             "Number of shrubs", "Mean DBH (cm)",
             "Proportion of native plants (individuals)")
season_cols <- c(
  migration = "#8A99FF",#3ED220
  breeding = "#FF4A79")

#season_cols <- c(
  #migration = "#62B751",
  #breeding = "#07A1FF")



# --- 6.2 PREDICT FROM GAM & VISUALIZE WITH DATA POINTS--- #

# 6.21 Five-panel figure for each yard habitat feature with legend below figure

# Create a multi-panel figure showing seasonal smooth effects for predictors
yard_GAM_figs_points <- lapply(seq_along(vars), function(i) { # run function once for each variable
  
  var <- vars[i] # the ith variable
  
  # generate prediction data frame for variable
  df <- smooth_plot_df(
    model = yard_global_GAM_nb,
    var   = var,
    data  = yard_GAM_df
  )
  
  # create small annotation df for p-values
  p_annot <- data.frame(
    season = levels(df$season),
    smooth_pvals = sapply(levels(df$season), function(s) {
      term <- paste0("s(", var, "_scale):season", s)
      smooth_pvals[term]
    })
  )
  p_annot$y <- max(df$upr, na.rm = TRUE) * 1.0 # position of text above curve
  p_annot$x <- quantile(df[[var]], probs = seq(0.15, 0.79, length.out = nrow(p_annot))) # position of text staggered
  
  # build the ggplot multi-panel figure
  df %>%
    ggplot(aes(x = .data[[var]], y = fit, # var is a string, not a col name
               colour = season, fill = season)) +
    
    geom_line(linewidth = 1.1) + # smooth lines, coloured by season
    
    geom_ribbon(aes(ymin = lwr, ymax = upr), # confidence ribbons by season
                alpha = 0.25, colour = NA) + # colour=NA removes borders
    
    geom_point(data = yard_GAM_df, # add data points from original data
               aes(x = .data[[var]], y = richness, 
                   colour = season,
                   shape = season),
               inherit.aes = FALSE,
               alpha = 0.75,
               size = 1.0,
               position = position_jitter(width = 0.05, height = 0)) +
    
    # colour by season
    scale_colour_manual(values = season_cols, name = "Season") +
    scale_fill_manual(values = season_cols, name = "Season") +
    scale_shape_manual(values = c(breeding = 16, migration = 17), name = "Season") +
    
    # add shapes to legend
    guides(
      fill = "none",
      colour = guide_legend(
        override.aes = list(
          fill = NA,          # removes the box
          alpha = 1,          # removes transparency from ribbon
          shape = c(16, 17),  # forces circle + triangle
          size = 3)
      )
    ) +
    
    # add p value stars to plot
    geom_text(data = p_annot,
              aes(x = x, 
                  y = y,
                  colour=season,
                  label = 
                    case_when(
                      smooth_pvals < 0.001 ~ paste0("p < 0.001"),
                      smooth_pvals < 0.01  ~ paste0("p < 0.01 "),
                      smooth_pvals < 0.05  ~ paste0("p < 0.05"),
                      TRUE ~ "")
              ),
              inherit.aes = FALSE,
              show.legend = FALSE,
              size=3
    ) +
    
    labs( # label axes
      x = xlabels[i],
      y = "Predicted species richness"
      #title = paste("Effect of", var, "by season")
    ) +
    theme_bw() +
    theme(
      legend.title = element_text(size = 9),
      legend.text  = element_text(size = 8),
      axis.title = element_text(size = 9),
      axis.text  = element_text(size = 8)
      #legend.position = "top",
      #plot.title = element_text(face = "bold")
    )
})

# Plot multi-panel figure of SR ~ yard habitat feature variables by season
gam_fig_predictive_points <- wrap_plots(yard_GAM_figs_points, ncol = 2) +
  plot_layout(guides = "collect") + 
  plot_annotation(tag_levels = "a") & 
  theme(legend.position = "bottom",
        legend.box.spacing = unit(2, "mm"), # moves legend closer to plots
        legend.margin = margin(t = -3, b = 0), # reduces space around legend
        plot.tag = element_text(size = 11, face = "bold"),
        plot.tag.position = c(0.05,1.03))
gam_fig_predictive_points


# 6.22 Save Figure 2
# tiff
ggsave(
  "Fig2.tiff",
  plot = gam_fig_predictive_points,
  path = "4 - Outputs",
  width = 174,
  height = 180,
  units = "mm",
  dpi = 600,
  compression = "lzw"
)

# png
ggsave(
  filename = "Fig2.png",
  plot = gam_fig_predictive_points,
  path = "4 - Outputs",
  width = 174,
  height = 180,
  units = "mm",
  dpi = 600
)






# ============================================================================ # 
# 7. OTHER TYPES OF VISUALIZATION (NOT IN MANUSCRIPT)
# ============================================================================ # 

# 7.21 Five-panel figure for each yard habitat feature with legend beside panel e

# Extract legend from one panel
gam_legend <- get_legend(
  yard_GAM_figs_points[[1]] +
    theme(
      legend.position = "right",
      legend.box.spacing = unit(0, "cm")
    )
)
# Remove legends from all 5 panels
yard_GAM_figs_no_legend <- lapply(
  yard_GAM_figs_points,
  function(p) p + theme(legend.position = "none")
)
# Arrange panels A-D with labels
top_panels <- plot_grid(
  plot_grid(
    yard_GAM_figs_no_legend[[1]],
    yard_GAM_figs_no_legend[[2]],
    yard_GAM_figs_no_legend[[3]],
    yard_GAM_figs_no_legend[[4]],
    ncol = 2,
    labels = c("a", "b", "c", "d"),
    label_size = 10,
    label_fontface = "bold",
    label_x = 0,
    label_y = 1
  ),
  ncol = 1
)

# Add label E to panel E
bottom_panels <- plot_grid(
  yard_GAM_figs_no_legend[[5]],
  gam_legend,
  ncol = 2,
  rel_widths = c(1, 0.4),
  labels = c("e", ""),
  label_size = 10,
  label_fontface = "bold",
  label_x = 0,
  label_y = 1,
  align = "h"
)

# Combine everything
gam_fig_predictive_points <- plot_grid(
  top_panels,
  bottom_panels,
  ncol = 1,
  rel_heights = c(2, 1)
)

gam_fig_predictive_points


# 7.22 With rug plot to show original data

# Create a multi-panel figure showing seasonal smooth effects for predictors
yard_GAM_figs_rug <- lapply(seq_along(vars), function(i) { # run function once for each variable
  
  var <- vars[i] # the ith variable
  
  # generate prediction data frame for variable
  df <- smooth_plot_df(
    model = yard_global_GAM_nb,
    var   = var,
    data  = yard_GAM_df
  )
  
  # create small annotation df for p-values
  p_annot <- data.frame(
    season = levels(df$season),
    smooth_pvals = sapply(levels(df$season), function(s) {
      term <- paste0("s(", var, "_scale):season", s)
      smooth_pvals[term]
    })
  )
  p_annot$y <- max(df$upr, na.rm = TRUE) * 1.0 # position of text above curve
  p_annot$x <- quantile(df[[var]], probs = seq(0.15, 0.79, length.out = nrow(p_annot))) # position of text staggered
  
  # build the ggplot multi-panel figure
  df %>%
    ggplot(aes(x = .data[[var]], y = fit, # var is a string, not a col name
               colour = season, fill = season)) +
    
    geom_line(linewidth = 1.1) + # smooth lines, coloured by season
    
    geom_ribbon(aes(ymin = lwr, ymax = upr), # confidence ribbons by season
                alpha = 0.25, colour = NA) + # colour=NA removes borders
    
    geom_rug(data = yard_GAM_df, # add rug to the graphs from original data
             aes(x = .data[[var]]),
             inherit.aes = FALSE,
             alpha = 0.4) +
    
    # colour by season
    scale_colour_manual(values = season_cols)+
    scale_fill_manual(values = season_cols) +
    
    # add p value stars to plot
    geom_text(data = p_annot,
      aes(x = x, 
          y = y,
          colour=season,
          label = 
            case_when(
              smooth_pvals < 0.001 ~ paste0("*** ","p = ", signif(smooth_pvals, 2)),
              smooth_pvals < 0.01  ~ paste0("** ","p = ", signif(smooth_pvals, 2)),
              smooth_pvals < 0.05  ~ paste0("* ","p = ", signif(smooth_pvals, 2)),
              TRUE ~ "")
          ),
      inherit.aes = FALSE,
      show.legend = FALSE,
      size=3.0
      ) +
    
    labs( # label axes
      x = xlabels[i],
      y = "Predicted species richness",
      #title = paste("Effect of", var, "by season")
    ) +
    theme_classic() +
    theme(
      #legend.position = "top",
      #plot.title = element_text(face = "bold")
    )
})

# Plot multi-panel figure of SR ~ yard habitat feature variables by season
gam_fig_predictive_rug <- wrap_plots(yard_GAM_figs_rug, ncol = 2) +
  plot_layout(guides = "collect") & theme(legend.position = "top")
gam_fig_predictive_rug



