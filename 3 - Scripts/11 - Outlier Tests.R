# 18-Nov-2026                          
# ============================================================================ # 
#                              OUTLIER REMOVAL EXPERIMENTATION
# ============================================================================ # 

# DESCRIPTION: 
# Removing outlier DBH value and seeing how the relationship changes in GAMMs

# PACKAGES USED:
library(readr)
library(tidyverse)
library(dplyr)
library(stringr)
library(ggplot2)
library(itsadug)
library(mgcv)
library(patchwork)
library(MuMIn)




# ============================================================================ # 
# 1. REMOVING OUTLIER VARIABLE FROM DATA
# ============================================================================ # 

# --- 1.1 REMOVE OUTLIER FROM YARD.CHARACTERISTICS --- #

# Load/create data
yard_characteristics_long <- read_csv("2 - Cleaned/yard_characteristics_long.csv")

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

# Remove outlier DBH value and replace with NA
yard_GAM_df_filtered <- yard_GAM_df %>%
  mutate(mean_dbh = na_if(mean_dbh, 106)) %>%
  mutate(across(c(mean_dbh_scale), ~ ifelse(. > 4, NA, .)))

# Make sure variables are in correct class
yard_GAM_df_filtered$season <- as.factor(yard_GAM_df_filtered$season)
yard_GAM_df_filtered$Yard.Code <- as.factor(yard_GAM_df_filtered$Yard.Code)

# ============================================================================ # 
# 2. RERUN YARD GAM
# ============================================================================ # 
# --- 2.1 RUN MODEL --- #
yard_global_GAM_nb_filtered <- gam(richness ~ season + 
                            s(area_scale, by = season, k = 5) + 
                            s(tree_scale, by = season, k = 5) + 
                            s(shrub_scale, by = season, k = 5) +
                            s(mean_dbh_scale, by = season, k = 5) +
                            s(proportion_native_scale, by = season, k = 5) +
                            s(Yard.Code, bs="re"),
                          data = yard_GAM_df_filtered, 
                          family = nb(),
                          method = "REML")
summary(yard_global_GAM_nb_filtered)


# Visualize
draw(yard_global_GAM_nb_filtered)

# --- 2.2 MODEL CHECKING --- #

# 2.21 Concurvity testing
concurvity(yard_global_GAM_nb_filtered, full=FALSE)

# 2.22 Gam.check
par(mfrow = c(2,2))
gam.check(yard_global_GAM_nb_filtered)




# ============================================================================ # 
# 3. FIGURE S2
# ============================================================================ # 

# --- 3.1 CREATE DATAFRAME TO PREDICT FROM --- #

# Create a function to create a smooth plot from the GAM model from unscaled data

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


# Summary data for global GAM
gam_summ_filtered <- summary(yard_global_GAM_nb_filtered)

# Extract p-values for smoothed yard variables from global GAM
smooth_pvals_filtered <- gam_summ_filtered$s.table[, "p-value"]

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
  migration = "#8A99FF",
  breeding = "#FF4A79")

#season_cols <- c(
#migration = "#62B751",
#breeding = "#07A1FF")




# --- 3.2 PREDICT FROM GAM & VISUALIZE --- #

# 3.21 With data points to show original data

# Create a multi-panel figure showing seasonal smooth effects for predictors
yard_GAM_figs_points_filtered <- lapply(seq_along(vars), function(i) { # run function once for each variable
  
  var <- vars[i] # the ith variable
  
  # generate prediction data frame for variable
  df <- smooth_plot_df(
    model = yard_global_GAM_nb_filtered,
    var   = var,
    data  = yard_GAM_df_filtered
  )
  
  # create small annotation df for p-values
  p_annot <- data.frame(
    season = levels(df$season),
    smooth_pvals_filtered = sapply(levels(df$season), function(s) {
      term <- paste0("s(", var, "_scale):season", s)
      smooth_pvals_filtered[term]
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
    
    geom_point(data = yard_GAM_df_filtered, # add data points from original data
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
                      smooth_pvals_filtered < 0.001 ~ paste0("p < 0.001"),
                      smooth_pvals_filtered < 0.01  ~ paste0("p < 0.01 "),
                      smooth_pvals_filtered < 0.05  ~ paste0("p < 0.05"),
                      TRUE ~ "")
              ),
              inherit.aes = FALSE,
              show.legend = FALSE,
              size=3.
    ) +
    
    labs( # label axes
      x = xlabels[i],
      y = "Predicted species richness"
      #title = paste("Effect of", var, "by season")
    ) +
    theme_bw() +
    theme(
      legend.title = element_text(size = 14),
      legend.text  = element_text(size = 12),
      axis.title = element_text(size = 13),
      axis.text  = element_text(size = 11)
      #legend.position = "top",
      #plot.title = element_text(face = "bold")
    )
})

# Plot multi-panel figure of SR ~ yard habitat feature variables by season
gam_fig_predictive_points_filtered <- wrap_plots(yard_GAM_figs_points_filtered, ncol = 2) +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")
gam_fig_predictive_points_filtered


# --- 3.3 ONLY PLOTTING MEAN DBH --- # 

# 3.31 Generate the mean DBH prediction dataframe using smooth plot function
df_dbh <- smooth_plot_df(
  model = yard_global_GAM_nb_filtered,
  var   = "mean_dbh",
  data  = yard_GAM_df_filtered
)


# 3.32 Create p-value annotation dataframe
# Create p-value annotation dataframe
p_annot_dbh <- data.frame(
  season = levels(df_dbh$season),
  smooth_pvals_filtered = sapply(levels(df_dbh$season), function(s) {
    term <- paste0("s(mean_dbh_scale):season", s)
    smooth_pvals_filtered[term]
  })
)

# Position p-value annotations
p_annot_dbh$y <- max(df_dbh$upr, na.rm = TRUE) * 1.0

p_annot_dbh$x <- quantile(
  df_dbh$mean_dbh,
  probs = seq(0.15, 0.79, length.out = nrow(p_annot_dbh))
)

# 3.33 Create mean DBH plot
gam_dbh_plot <- df_dbh %>%
  ggplot(aes(x = mean_dbh, y = fit,
             colour = season, fill = season)) +
  
  geom_line(linewidth = 0.75) +
  
  geom_ribbon(aes(ymin = lwr, ymax = upr),
              alpha = 0.25, colour = NA) +
  
  geom_point(data = yard_GAM_df_filtered,
             aes(x = mean_dbh, y = richness,
                 colour = season,
                 shape = season),
             inherit.aes = FALSE,
             alpha = 0.75,
             size = 0.75,
             position = position_jitter(width = 0.05, height = 0)) +
  
  # Add p-value annotations
  geom_text(
    data = p_annot_dbh,
    aes(
      x = x,
      y = y,
      colour = season,
      label = case_when(
        smooth_pvals_filtered < 0.001 ~ "p < 0.001",
        smooth_pvals_filtered < 0.01  ~ "p < 0.01",
        smooth_pvals_filtered < 0.05  ~ "p < 0.05",
        TRUE ~ ""
      )
    ),
    inherit.aes = FALSE,
    show.legend = FALSE,
    size = 2.75
  ) +
  
  # Colours and shapes
  scale_colour_manual(values = season_cols, name = "Season") +
  scale_fill_manual(values = season_cols, name = "Season") +
  scale_shape_manual(values = c(breeding = 16, migration = 17),
                     name = "Season") +
  
  guides(
    fill = "none",
    colour = guide_legend(
      override.aes = list(
        fill = NA,
        alpha = 1,
        shape = c(16, 17),
        size = 3
      )
    )
  ) +
  
  labs(
    x = "Mean DBH (cm)",
    y = "Predicted species richness"
  ) +
  
  #coord_cartesian(ylim = c(0, 80)) + # shorten the range of y axis
  
  theme_bw() +
  theme(
    legend.title = element_text(size = 11),
    legend.text  = element_text(size = 10),
    axis.title   = element_text(size = 11),
    axis.text    = element_text(size = 10),
    legend.position = "bottom"
  )

# Display plot
gam_dbh_plot

# --- 3.3 EXPORTING MEAN DBH PLOT --- #
# tiff
ggsave(
  "FigS2.tiff",
  plot = gam_dbh_plot,
  width = 84,
  height = 84,
  units = "mm",
  dpi = 600,
  compression = "lzw"
)

# png
ggsave(
  filename = "FigS2.png",
  plot = gam_dbh_plot,
  path = "4 - Outputs",
  width = 84,
  height = 84,
  units = "mm",
  dpi = 600
)


