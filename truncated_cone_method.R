### SEAL BODY MASS ESTIMATION ###

## Load Packages and Data 

library(dplyr)
library(ggplot2)
library(writexl)

SESE_morph <- read.csv("Body Mass/Reference_seals.csv")
study_data <- read.csv("Body Mass/Morph_SES.csv")


## Calculate Morphometric Body Mass

calculate_SESE_mass <- function(df) {
  
  # Define measurement locations
  
  locations <- c(
    "nose", "ears", "neck", "axilla",
    "sternum", "mid", "umbilicus",
    "pelvis", "ankles", "tail"
  )
  
  girth_locations <- c(
    "ears", "neck", "axilla",
    "sternum", "mid", "umbilicus",
    "pelvis", "ankles"
  )
  
  # Calculate outer radii from girth measurements
  
  for (loc in girth_locations) {
    df[[paste0("r_", loc)]] <- df[[paste0("g", loc)]] / (2 * pi)
  }
  
  df$r_nose <- 0
  df$r_tail <- 0
  
  # Calculate mean blubber thickness 
  
  mean_map <- list(
    neck      = c("uvneck", "udneck", "ulneck"),
    axilla    = c("uvaxilla", "udaxilla", "ulaxilla"),
    sternum   = c("uvsternum", "udsternum", "ulsternum"),
    mid       = c("uvmid", "udmid", "ulmid"),
    umbilicus = c("uvumbilicus", "udumbilicus", "ulumbilicus"),
    pelvis    = c("uvpelvis", "udpelvis", "ulpelvis")
  )
  
  for (loc in names(mean_map)) {
    df[[paste0(loc, "_mean")]] <-
      rowMeans(df[mean_map[[loc]]], na.rm = TRUE)
  }
  
  # Calculate inner radii: inner radius = outer radius - mean blubber depth.
  # Nose and ear have no blubber.
  # Ears and ankles use the outer radius as the inner radius. 

  df$inner_nose <- 0
  df$inner_ears <- df$r_ears
  df$inner_ankles <- df$r_ankles
  df$inner_tail <- 0
  
  inner_locations <- c(
    "neck", "axilla", "sternum",
    "mid", "umbilicus", "pelvis"
  )
  
  for (loc in inner_locations) {
    df[[paste0("inner_", loc)]] <-
      df[[paste0("r_", loc)]] -
      df[[paste0(loc, "_mean")]]
  }
  
  # Helper functions
  
  get_l <- function(loc) {
    if (loc == "nose") return(df$curvilinear)
    if (loc == "tail") return(rep(0, nrow(df)))
    df[[paste0("l", loc)]]
  }
  
  # Calculate volume of a truncated cone
  
  cone_volume <- function(length, r1, r2) {
    ((1 / 3) * pi * length *
       (r1^2 + r1 * r2 + r2^2)) / 1000
  }
  
  # Calculate mass of each body segment
  
  for (i in seq_len(length(locations) - 1)) {
    
    upper <- locations[i]
    lower <- locations[i + 1]
    
    segment <- paste(upper, lower, sep = "_")
    
    # Difference between outer radii 
    rd <- abs(
      df[[paste0("r_", lower)]] -
        df[[paste0("r_", upper)]]
    )
    
    # Difference in longitudinal measurements
    cl <- abs(
      get_l(lower) -
        get_l(upper)
    )
    
    # Calculate segement length
    sl <- sqrt(cl^2 - rd^2)
    
    # Calculate outer volume
    outer_volume <- cone_volume(
      sl,
      df[[paste0("r_", upper)]],
      df[[paste0("r_", lower)]]
    )
    
    # Calculate inner volume 
    inner_volume <- cone_volume(
      sl,
      df[[paste0("inner_", upper)]],
      df[[paste0("inner_", lower)]]
    )
    
    # Calculate blubber volume
    blubber_volume <- outer_volume - inner_volume
    
    # Calculate total segment mass
    df[[paste0("total_mass_", segment)]] <-
      inner_volume * 1.1 +
      blubber_volume * 0.94
  }
  
  # Calculate total estimated body mass
  
  segment_names <- paste(
    locations[-length(locations)],
    locations[-1],
    sep = "_"
  )
  
  total_columns <- paste0("total_mass_", segment_names)
  
  
  df$estimated_mass <- rowSums(df[total_columns], na.rm = FALSE)
  
  df
}

## Apply Morphometric Mass Calculations

# Calculate mass for refernce seals
SESE_morph <- calculate_SESE_mass(SESE_morph)

summary(SESE_morph)

# Calculate mass for study seals
study_data <- calculate_SESE_mass(study_data)


## Calibration Model

# Fit relationship between actual mass and estimated mass
mass_m1 <- lm(mass ~ estimated_mass,
              data = SESE_morph)

summary(mass_m1)

# Plot residuals
plot(SESE_morph$estimated_mass, resid(mass_m1))
abline(h = 0)

## Leave-One-Out Cross-Validation (LOOCV)

calib_data <- SESE_morph

# Create column to store cross-validated predictions
calib_data$shero_pred_cv <- NA

# Leave-one-out cross-validation
for(i in 1:nrow(calib_data)){
  
  # Training dataset: all seals except one
  train <- calib_data[-i, ]
  
  # Test dataset: excluded seal
  test <- calib_data[i, ]
  
  # Fit calibration model
  model <- lm(
    mass ~ estimated_mass, data = train
  )
  
  # Predict mass for excluded seal 
  calib_data$shero_pred_cv[i] <-
    predict(model,newdata = test)
}

calib_data$shero_pred_cv

## Model Performance Validation

# Root mean square error
RMSE <- function(observed, predicted){
  sqrt(mean((observed - predicted)^2))
}
rmse_shero <- RMSE(
  calib_data$mass,
  calib_data$shero_pred_cv
)

rmse_shero

# Mean prediction bias
bias_shero <- mean(
  calib_data$shero_pred_cv - calib_data$mass
)
bias_shero

# Mean absolute error
mae_shero <- mean(
  abs(calib_data$shero_pred_cv - calib_data$mass)
)
mae_shero

# R-squared value
final_shero <- lm(
  mass ~ estimated_mass,
  data = calib_data
)
summary(final_shero)

# Plot observed against predicted mass
ggplot(calib_data, aes(x = mass, y = shero_pred_cv)) +
  geom_point() +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed"
  ) +
  labs(
    x = "Observed mass (kg)",
    y = "Cross-validated morphometric prediction (kg)"
  )


## Bootstrap Prediction and Uncertainty

# Set number of bootstrap iterations
set.seed(123)
B <- 10000

# Fit the original calibration model
final_shero <- lm(mass ~ estimated_mass, data = SESE_morph)

# Create matrices to store bootstrap results

bootstrap_fits <- matrix(
  NA_real_,
  nrow = B,
  ncol = nrow(study_data)
)

bootstrap_predictions <- matrix(
  NA_real_,
  nrow = B,
  ncol = nrow(study_data)
)

# Bootstrap procedure
for (i in 1:B) {
  
  # Resample the 30 reference seals with replacement
  boot_sample <- calib_data[
    sample(seq_len(nrow(calib_data)),
           replace = TRUE),
  ]
  
  # Fit calibration model to bootstrap sample
  boot_model <- lm(mass ~ estimated_mass, data = boot_sample)
  
  # Predict mass for each study seal
  boot_fit <- predict(
    boot_model,
    newdata = study_data
  )
  
  # Store fitted predictions
  bootstrap_fits[i,] <- boot_fit
  
  # Add residual variation to obtain prediction distributions
  bootstrap_predictions[i, ] <- boot_fit +
    rnorm(nrow(study_data), mean = 0, sd = sigma(boot_model))
}


## Calculate final mass estimates and 95% prediction limits

combined_results <- data.frame(
  animal = study_data$animal_field_id,
  sighting_id = study_data$sighting_id,
  
  # Mean estimated mass across bootstrap models
  estimated_mass = colMeans(bootstrap_fits),
  
  # Lower 95% prediction limit
  lower_95 = apply(
    bootstrap_predictions, 2, quantile, probs = 0.025
  ),
  # Upper 95% prediction limit 
  upper_95 = apply(
    bootstrap_predictions, 2, quantile, probs = 0.975
  )
)

# Calculate prediction interval width
combined_results$interval_width <-
  combined_results$upper_95 - combined_results$lower_95

# View results
print(combined_results)


write_xlsx(combined_results, "Body Mass/Estimated body mass.xlsx")



