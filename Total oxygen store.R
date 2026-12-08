library(openxlsx)
library(dplyr)
library(writexl)

# Run previous muscle oxygen simulation script
source("Muscle oxygen store.R")

blood_store <- read.xlsx("Blood oxygen store/Blood_oxygenstore.xlsx")
summary(blood_store)

lung_store <- read.xlsx("Lung oxygen store/Lung_oxygenstore.xlsx")
summary(lung_store)

muscle_store <- muscle_store %>%
  left_join(
    blood_store %>% select(sighting_id, blood_O2_mL),
    by = "sighting_id"
  ) %>%
  left_join(
    lung_store %>% select(sighting_id, lung_O2_mL),
    by = "sighting_id"
  )

summary(muscle_store)

combined_O2_sim <- matrix(
  NA_real_,
  nrow = B,
  ncol = n_seals
)

for(i in seq_len(n_seals)) {
  combined_O2_sim[,i] <-
    muscle_O2_sim[,i]+ muscle_store$blood_O2_mL[i]+ muscle_store$lung_O2_mL[i]
}

combined_specific_O2_sim <- matrix(
  NA_real_,
  nrow = B,
  ncol = n_seals
)

for(i in seq_len(n_seals)) {
  combined_specific_O2_sim[,i] <-
    combined_O2_sim[,i]/muscle_store$mass_kg[i]
}


# Absolute total oxygen stores (mL O2 per seal)
combined_absolute_results <- data.frame(
  animal_field_id = muscle_store$animal_field_id,
  sighting_id = muscle_store$sighting_id,
  sex = muscle_store$sex,
  body_mass = muscle_store$mass_kg,
  total_O2_mL = colMeans(combined_O2_sim),
  lower_95 = apply(combined_O2_sim, 2, quantile, probs = 0.025),
  upper_95 = apply(combined_O2_sim, 2, quantile, probs = 0.975))

# Mass-specific total oxygen stores (mL O2 per kg)
combined_specific_results <- data.frame(
  animal_field_id = muscle_store$animal_field_id,
  sighting_id = muscle_store$sighting_id,
  sex = muscle_store$sex,
  body_mass = muscle_store$mass_kg,
  total_O2_mL.kg = colMeans(combined_specific_O2_sim),
  lower_95 = apply(combined_specific_O2_sim, 2, quantile, probs = 0.025),
  upper_95 = apply(combined_specific_O2_sim, 2, quantile, probs = 0.975))

library(writexl)
write_xlsx(combined_absolute_results, "Total oxygen store/absolute_total_store.xlsx")
write_xlsx(combined_specific_results, "Total oxygen store/massspecific_total_store.xlsx")

# Absolute total oxygen stores (mL O2 per seal)
mean(combined_absolute_results$total_O2_mL)
sd(combined_absolute_results$total_O2_mL)
range(combined_absolute_results$total_O2_mL)

# Mass-specific total oxygen stores (mL O2 kg-1 body mass)
mean(combined_specific_results$total_O2_mL.kg)
sd(combined_specific_results$total_O2_mL.kg)
range(combined_specific_results$total_O2_mL.kg)

# Each row is one simulation iteration; each column is one seal
overall_absolute <- rowMeans(combined_O2_sim)
overall_specific <- rowMeans(combined_specific_O2_sim)

# Overall absolute total oxygen stores
mean(overall_absolute)
quantile(overall_absolute, c(0.025, 0.975))

# Overall mass-specific total oxygen stores
mean(overall_specific)
quantile(overall_specific, c(0.025, 0.975))

# Welch's t-test for mass-specific total oxygen store
hist(combined_specific_results$total_O2_mL.kg)
hist(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'])
hist(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'])

shapiro.test(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'])

shapiro.test(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'])
par(mfrow = c(1, 2))

qqnorm(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'],
       main = "Q-Q Plot - Females")
qqline(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'], col = "red")

qqnorm(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'],
       main = "Q-Q Plot - Males")
qqline(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'], col = "red")

boxplot(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'])

boxplot(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'])

t.test(total_O2_mL.kg ~ sex,
       data = combined_specific_results,
       var.equal = FALSE)

mean(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'])
sd(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'])

mean(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'])
sd(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'])

# Welch's t-test for absolute total oxygen store
hist(combined_absolute_results$total_O2_mL)
hist(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'])
hist(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'])

shapiro.test(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'])

shapiro.test(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'])
par(mfrow = c(1, 2))

qqnorm(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'],
       main = "Q-Q Plot - Females")
qqline(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'], col = "red")

qqnorm(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'],
       main = "Q-Q Plot - Males")
qqline(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'], col = "red")

boxplot(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'])

boxplot(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'])

t.test(total_O2_mL ~ sex, data = combined_absolute_results, var.equal = FALSE)

mean(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'])
sd(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'])

mean(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'])
sd(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'])

# Sex-specific Monte Carlo intervals: mass-specific oxygen stores
female_total_specific <- rowMeans(
  combined_specific_O2_sim[, muscle_store$sex == "Female"])

male_total_specific <- rowMeans(
  combined_specific_O2_sim[, muscle_store$sex == "Male"])

quantile(female_total_specific, c(0.025, 0.975))
quantile(male_total_specific, c(0.025, 0.975))

# Sex-specific Monte Carlo intervals: Total body oxygen stores
female_total_absolute <- rowMeans(
  combined_O2_sim[, muscle_store$sex == "Female"])

male_total_absolute <- rowMeans(
  combined_O2_sim[, muscle_store$sex == "Male"])

quantile(female_total_absolute, c(0.025, 0.975))
quantile(male_total_absolute, c(0.025, 0.975))

# Body mass and sex relationship with absolute total oxygen store
summary(combined_absolute_results)
par(mfrow=c(1,1))
plot(combined_absolute_results$body_mass,combined_absolute_results$mean)

model_sex <- lm(total_O2_mL ~ body_mass + sex, data = combined_absolute_results)
summary(model_sex)

model_interaction <- lm(total_O2_mL ~ body_mass * sex, data = combined_absolute_results)
summary(model_interaction)
anova(model_sex,model_interaction) # interaction improves model

par(mfrow=c(2,2))
plot(model_interaction)

library(car)
Anova(model_interaction,type=3)

boxplot(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Female'])
boxplot(combined_absolute_results$total_O2_mL[combined_absolute_results$sex=='Male'])

# Body mass and sex relationship with mass-specific total oxygen store
summary(combined_specific_results)
par(mfrow=c(1,1))
plot(combined_specific_results$body_mass,combined_specific_results$mean)

model_sex_2 <- lm(total_O2_mL.kg ~ body_mass + sex, data = combined_specific_results)
summary(model_sex_2)

model_interaction_2 <- lm(total_O2_mL.kg ~ body_mass * sex, data = combined_specific_results)
summary(model_interaction_2)

anova(model_sex_2,model_interaction_2) 

Anova(model_interaction_2,type=3)
Anova(model_sex_2,type=2)

boxplot(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Female'])
boxplot(combined_specific_results$total_O2_mL.kg[combined_specific_results$sex=='Male'])
