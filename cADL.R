library(openxlsx)
library(writexl)

source("Total oxygen store.R")

DMR <- read.xlsx("cADL/Diving Metabolic Rate.xlsx")

summary(DMR)

## Calculate cADL for each DMR method ##
cADL_sim <-matrix(
  NA_real_,
  nrow=nrow(combined_O2_sim),
  ncol=ncol(combined_O2_sim)
)

cADL2_sim <- cADL_sim

cADL3_sim <- cADL_sim

for(i in seq_len(ncol(combined_O2_sim))){
  
  cADL_sim[,i]<-combined_O2_sim[,i]/DMR$maresh[i]
  
  cADL2_sim[,i]<-combined_O2_sim[,i]/DMR$webb[i]
  
  cADL3_sim[,i]<-combined_O2_sim[,i]/DMR$hindell[i]
}

cADL_results <- data.frame(
  animal_field_id = DMR$animal_field_id,
  sighting_id = DMR$sighting_id,
  age_class = DMR$age_class,
  # Maresh
  cADL_Maresh = colMeans(cADL_sim),
  Maresh_lower_95 = apply(cADL_sim, 2, quantile, probs = 0.025),
  Maresh_upper_95 = apply(cADL_sim, 2, quantile, probs = 0.975),
  # Webb
  cADL_Webb = colMeans(cADL2_sim),
  Webb_lower_95 = apply(cADL2_sim, 2, quantile, probs = 0.025),
  Webb_upper_95 = apply(cADL2_sim, 2, quantile, probs = 0.975),
  cADL_Hindell = colMeans(cADL3_sim),
  Hindell_lower_95 = apply(cADL3_sim, 2, quantile, probs = 0.025),
  Hindell_upper_95 = apply(cADL3_sim, 2, quantile, probs = 0.975)
  )

overall_summary <- data.frame(
  DMR_method = c("Maresh","Webb","Hindell"),

Mean = c(
  mean(cADL_results$cADL_Maresh),
  mean(cADL_results$cADL_Webb),
  mean(cADL_results$cADL_Hindell)
),
SD = c(
  sd(cADL_results$cADL_Maresh),
  sd(cADL_results$cADL_Webb),
  sd(cADL_results$cADL_Hindell)
),
Minimum = c(
  min(cADL_results$cADL_Maresh),
  min(cADL_results$cADL_Webb),
  min(cADL_results$cADL_Hindell)
),
Maximum = c(
  max(cADL_results$cADL_Maresh),
  max(cADL_results$cADL_Webb),
  max(cADL_results$cADL_Hindell)
)
)

mean_cADL_Maresh <- rowMeans(cADL_sim)
mean_cADL_Webb <- rowMeans(cADL2_sim)
mean_cADL_Hindell <- rowMeans(cADL3_sim)


## Calculate 95% Monte Carlo intervals ##

MC_intervals <- data.frame(
  DMR_method = c("Maresh","Webb","Hindell"),
  
  Mean = c(
    mean(mean_cADL_Maresh),
    mean(mean_cADL_Webb),
    mean(mean_cADL_Hindell)
  ),
  
  Lower_95 = c(
    quantile(mean_cADL_Maresh,0.025),
    quantile(mean_cADL_Webb,0.025),
    quantile(mean_cADL_Hindell,0.025)
  ),
  
  Upper_95 = c(
    quantile(mean_cADL_Maresh,0.975),
    quantile(mean_cADL_Webb,0.975),
    quantile(mean_cADL_Hindell,0.975)
  )
)

## Sex-specific cADL estimates ##

# Maresh
female_cADL_Maresh <- colMeans(
  cADL_sim[, DMR$sex == "Female", drop = FALSE])

male_cADL_Maresh <- colMeans(
  cADL_sim[, DMR$sex == "Male", drop = FALSE])

# Webb
female_cADL_Webb <- colMeans(
  cADL2_sim[, DMR$sex == "Female", drop = FALSE])

male_cADL_Webb <- colMeans(
  cADL2_sim[, DMR$sex == "Male", drop = FALSE])

# Hindell
female_cADL_Hindell <- colMeans(
  cADL3_sim[, DMR$sex == "Female", drop = FALSE])

male_cADL_Hindell <- colMeans(
  cADL3_sim[, DMR$sex == "Male", drop = FALSE])

# Maresh
female_MC_Maresh <- rowMeans(
  cADL_sim[, DMR$sex == "Female", drop = FALSE])

male_MC_Maresh <- rowMeans(
  cADL_sim[, DMR$sex == "Male", drop = FALSE])

# Webb
female_MC_Webb <- rowMeans(
  cADL2_sim[, DMR$sex == "Female", drop = FALSE])

male_MC_Webb <- rowMeans(
  cADL2_sim[, DMR$sex == "Male", drop = FALSE])

# Hindell
female_MC_Hindell <- rowMeans(
  cADL3_sim[, DMR$sex == "Female", drop = FALSE])

male_MC_Hindell <- rowMeans(
  cADL3_sim[, DMR$sex == "Male", drop = FALSE])

sex_summary <- data.frame(
  DMR_method = c(
    "Maresh", "Maresh",
    "Webb", "Webb",
    "Hindell", "Hindell"),
  
  Sex = c(
    "Female", "Male",
    "Female", "Male",
    "Female", "Male"),
  
  Mean = c(
    mean(female_cADL_Maresh),
    mean(male_cADL_Maresh),
    
    mean(female_cADL_Webb),
    mean(male_cADL_Webb),
    
    mean(female_cADL_Hindell),
    mean(male_cADL_Hindell)),
  
  SD = c(
    sd(female_cADL_Maresh),
    sd(male_cADL_Maresh),
    
    sd(female_cADL_Webb),
    sd(male_cADL_Webb),
    
    sd(female_cADL_Hindell),
    sd(male_cADL_Hindell)),
  
  Lower_95 = c(
    quantile(female_MC_Maresh, 0.025),
    quantile(male_MC_Maresh, 0.025),
    
    quantile(female_MC_Webb, 0.025),
    quantile(male_MC_Webb, 0.025),
    
    quantile(female_MC_Hindell, 0.025),
    quantile(male_MC_Hindell, 0.025)),
  
  Upper_95 = c(
    quantile(female_MC_Maresh, 0.975),
    quantile(male_MC_Maresh, 0.975),
    
    quantile(female_MC_Webb, 0.975),
    quantile(male_MC_Webb, 0.975),
    
    quantile(female_MC_Hindell, 0.975),
    quantile(male_MC_Hindell, 0.975))
)
  
write_xlsx(
  list(
    Individual_cADL = cADL_results,
    Overall_summary = overall_summary,
    Monte_Carlo_intervals = MC_intervals,
    Sex_summary = sex_summary
  ),
  "cADL/cADL.xlsx"
)
