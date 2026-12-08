library(dplyr)
library(writexl)

## Measured myoglobin concentrations ##

myoglobin_content <- read.csv("Muscle oxygen store/myoglobin_measured.csv",stringsAsFactors = TRUE)

myoglobin_content <- rename(
  myoglobin_content,
  Mb_mg = Myoglobin.mg.g,
  Mb_g = Myoglobin.100g.g
)

summary(myoglobin_content)

female_mb <- na.omit(
  myoglobin_content$Mb_mg[
    myoglobin_content$sex == "Female"
  ]
)

male_mb <- na.omit(
  myoglobin_content$Mb_mg[
    myoglobin_content$sex == "Male"
  ]
)

hist(female_mb, main = "Female myoglobin",
     xlab = "Myoglobin (mg/g)")

hist(male_mb, main = "Male myoglobin",
     xlab = "Myoglobin (mg/g)")

qqnorm(female_mb)
qqline(female_mb)

qqnorm(male_mb)
qqline(male_mb)

range(myoglobin_content$Mb_g,na.rm=TRUE)
mean(myoglobin_content$Mb_g,na.rm=TRUE)
sd(myoglobin_content$Mb_g,na.rm=TRUE)

# Measured female myoglobin concentration
mean(female_mb/10)
sd(female_mb/10)
range(female_mb/10)

# Measured male myoglobin concentration
mean(male_mb/10)
sd(male_mb/10)
range(male_mb/10)

# Relationship between myoglobin concentration and body mass
hist(
  myoglobin_content$Mb_g,
  main = "Myoglobin concentration",
  xlab = "Myoglobin"
)
m <- lm(Mb_g~mass_kg,data=myoglobin_content)
par(mfrow=c(2,2))
plot(m)
summary(m)


## Muscle oxygen store calculations ##

muscle_store <- myoglobin_content

# Muscle mass assumed to represent 28% of body mass
muscle_store$muscle_mass <- muscle_store$mass_kg*0.28

# Check missing myoglobin values
sum(!is.na(muscle_store$Mb_mg))
sum(is.na(muscle_store$Mb_mg))

# Monte Carlo simulation of myoglobin concentrations
set.seed(123)

B <- 10000
n_seals <- nrow(muscle_store)

Mb_sim <- matrix(
  NA_real_,
  nrow = B,
  ncol = n_seals
)
for (i in 1:n_seals) {
  
  if (!is.na(muscle_store$Mb_mg[i])){
    
    # Retain measured myoglobin concentrations
    Mb_sim[, i] <- muscle_store$Mb_mg[i]
       
  } else {
    
    # Select empirical distribution based on sex
    if(muscle_store$sex[i]=='Female') {
      empirical_values <- female_mb
    } else if (muscle_store$sex[i]=='Male'){
      empirical_values <- male_mb
    }
    
    # Randomely sample missing myoglobin concentrations
    Mb_sim[,i] <- sample(
      empirical_values,
      size=B,
      replace=TRUE
    )
  }
}

# Calculate absolute muscle oxygen stores 
# Mb_mg is mg myoglobin per g muscle
# Muscle mass is in kg
# 1.34 is mL O2 per g myoglobin

muscle_O2_sim <- matrix(
  NA_real_,
  nrow=B,
  ncol=n_seals
)

for (i in seq_len(n_seals)) {
  muscle_O2_sim[,i] <- Mb_sim[,i]*muscle_store$muscle_mass[i]* 1.34
}

# Calculate mass-specific muscle oxygen stores
muscle_O2_specific_sim <- matrix(
  NA_real_,
  nrow=B,
  ncol=n_seals
)

for(i in seq_len(n_seals)) {
  muscle_O2_specific_sim[,i] <- muscle_O2_sim[,i]/muscle_store$mass_kg[i]
}

## Absolute muscle oxygen stores (mL O2 per seal) ##

absolute_results <- data.frame(
  animal_field_id = muscle_store$animal_field_id,
  sighting_id = muscle_store$sighting_id,
  muscle_O2_mL = colMeans(muscle_O2_sim),
  lower_95 = apply(muscle_O2_sim, 2, quantile, probs = 0.025),
  upper_95 = apply(muscle_O2_sim, 2, quantile, probs = 0.975)
)

## Mass-specific muscle oxygen stores (mL O2 per kg) ##

specific_results <- data.frame(
  animal_field_id = muscle_store$animal_field_id,
  sighting_id = muscle_store$sighting_id,
  body_mass = muscle_store$mass_kg,
  muscle_O2_mL.kg = colMeans(muscle_O2_specific_sim),
  lower_95 = apply(muscle_O2_specific_sim, 2, quantile, probs = 0.025),
  upper_95 = apply(muscle_O2_specific_sim, 2, quantile, probs = 0.975)
)

library(writexl)
write_xlsx(absolute_results, "Muscle oxygen store/absolute_muscle_store.xlsx")
write_xlsx(specific_results, "Muscle oxygen store/specific_muscle_store.xlsx")

absolute_seal_means <- colMeans(muscle_O2_sim)
specific_seal_means <- colMeans(muscle_O2_specific_sim)

# Absolute muscle oxygen stores
mean(absolute_seal_means)
sd(absolute_seal_means)
range(absolute_seal_means)

# Mass-specific muscle oxygen stores
mean(specific_seal_means)
sd(specific_seal_means)
range(specific_seal_means)

# Mean across all 17 seals for each simulation iteration
absolute_MC <- rowMeans(muscle_O2_sim)
specific_MC <- rowMeans(muscle_O2_specific_sim)

# Absolute muscle oxygen stores
quantile(absolute_MC, c(0.025, 0.975))

# Mass-specific muscle oxygen stores
quantile(specific_MC, c(0.025, 0.975))

## Compare adult females and juvenile males ##

# Female mass-specific muscle oxygen store
female_specific <- colMeans(
  muscle_O2_specific_sim[, muscle_store$sex == "Female", drop = FALSE]
)
mean(female_specific)
sd(female_specific)

# 95% Monte Carlo interval for female mean
female_MC <- rowMeans(
  muscle_O2_specific_sim[, muscle_store$sex == "Female", drop = FALSE]
)
quantile(female_MC, c(0.025, 0.975))

# Male mass-specific muscle oxygen store
male_specific <- colMeans(
  muscle_O2_specific_sim[, muscle_store$sex == "Male", drop = FALSE]
)
mean(male_specific)
sd(male_specific)

# 95% Monte Carlo interval for male mean
male_MC <- rowMeans(
  muscle_O2_specific_sim[, muscle_store$sex == "Male", drop = FALSE]
)
quantile(male_MC, c(0.025, 0.975))

