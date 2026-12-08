### EVANS BLUE DYE DILUTION: PLASMA AND BLOOD VOLUME CALCULATIONS ###

# Step 1: Load packages and data
library(tidyverse)
library(dplyr)
library(ggplot2)
install.packages("writexl")
library(writexl)

EBdata <- read.csv("Blood oxygen store/EB_data.csv", stringsAsFactors=TRUE)
eb_calibration <- read.csv("Blood oxygen store/eb_calibration.csv")

summary(EBdata)
summary(eb_calibration)

# Step 2: Average absorbance replicates 
Abs_means <- EBdata %>%
  group_by(Plate,Type,ID,concentration,sample,time_mins,EB_injection_mass,Hct,Hb) %>%
  summarise(
    Mean_624nm = mean(absorbance_624),
    Mean_740nm = mean(absorbance_740),
    .groups = "drop"
  )

print(Abs_means)

# Step 3: Evans Blue standards 
standards <- Abs_means %>%
  filter(Type == "Standard")

# Plot standard absorbance measurements
standards %>%
  ggplot(aes(x = Mean_624nm, y = Mean_740nm)) +
  geom_point(size = 3,na.rm=TRUE) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~Plate) +
  labs(
    x = "Mean absorbance at 624 nm",
    y = "Mean absorbance at 740 nm"
  ) +
  theme_minimal()

# Step 4: Background correction for standards

# Calculate correction equation for each plate
background <- standards %>%
  group_by(Plate) %>% 
  summarise(
    m = coef(lm(Mean_740nm ~ Mean_624nm)) [2],
    b = coef(lm(Mean_740nm~Mean_624nm))[1],
    .groups = "drop"
  )

# Correct absorbance at 624nm
E624 <- standards %>%
  left_join(background,by="Plate") %>%
  mutate(
    E624 = Mean_624nm - (m * Mean_740nm + b)
  )

head(E624)

# Step 5: Evans Blue Standard Curves 

# Plot corrected absorbance against known EB concentration
ggplot(E624, aes(x = E624, y = concentration)) +
  geom_point(size = 3, na.rm = TRUE) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~Plate) +
  labs(
    x = "Corrected absorbance at 624 nm",
    y = "EB concentration (mg/L)"
  ) +
  theme_minimal()

ggplot(E624,
       aes(x = E624, y = concentration)) +
  geom_point() +
  geom_smooth(method="lm")


# Calculate EB concentration equation for each plate
EB_coefficients <- E624 %>%
  group_by(Plate) %>%
  summarise(
    m_2 = coef(lm(concentration ~ E624))[2],
    b_2 = coef(lm(concentration ~ E624))[1],
    R2 = summary(lm(concentration ~ E624))$r.squared,
    .groups = "drop"
  )

EB_coefficients

# Step 6: Pre-Evans Blue Background Correction

# Pre-Evans Blue samples 
preEB <- Abs_means %>%
  filter(sample == "PreEB")

# Plot pre-EB absorbance relationship
ggplot(preEB, aes(x = Mean_624nm, y = Mean_740nm)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    x = "Mean absorbance at 624 nm",
    y = "Mean absorbance at 740 nm"
  ) +
  theme_minimal()

# fIT pre-EB correction model
model_3 <- lm(Mean_740nm ~ Mean_624nm, data = preEB)

summary(model_3)
coef(model_3)

m_3 <- coef(model_3)[2]
b_3 <- coef(model_3)[1]


# Step 7: Calculate EB Concentration in Seal Samples

seal <- Abs_means %>%
  filter(Type == "Seal") %>%
  left_join(EB_coefficients, by = "Plate") %>%
  mutate(
    # Correct 624 nm absorbance using pre-EB background
    sample_E624 = Mean_624nm - (m_3 * Mean_740nm + b_3),
    # Convert corrected absorbance into EB concentration
    dye_concentration = m_2 * sample_E624 + b_2,
    # Natural Logarithm of dye concentration
    ln_dye = log(dye_concentration),
    NA_real_
  )

# Remove pre-EB samples
postEB <- seal %>%
  filter(sample != "PreEB")

# Step 8: Regression Analysis of Dye Concentration

# Fit separate regression models for each seal
regression_results <- postEB %>%
  group_by(ID) %>%
  summarise(
    intercept_ln = coef(lm(ln_dye ~ time_mins))[1],
    slope = coef(lm(ln_dye ~ time_mins))[2],
    C0 = exp(intercept_ln),
    R2 = summary(lm(ln_dye ~ time_mins))$r.squared,
    .groups = "drop"
  )

regression_results

# Plot dye concentration over time
ggplot(postEB, aes(x = time_mins, y = ln_dye, group = ID)) +
  geom_point(size = 3) +
  geom_line() +
  scale_x_continuous(limits = c(0, 35)) +
  labs(
    x = "Sampling time (minutes)",
    y = "Natural log dye concentration"
  ) +
  theme_minimal()

# Individual regression plots
ggplot(postEB, aes(x = time_mins, y = ln_dye)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  facet_wrap(~ID) +
  labs(
    x = "Sampling time (minutes)",
    y = "Natural log dye concentration"
  ) +
  theme_minimal()


# Step 9: Estimate Initial Dye Concentration (C2)

# Seals using the mean of EB1, EB2 AND EB3 
geometric_IDs <- c(
  "MIL24002", "MIL24003","MIL24004", "MIL24005", "MIL24006", "MIL25007", "MIL25008", "MIL25009",
  "MIL25010", "MIL25012", "MIL25013", "MIL25014", "MIL25015", "MIL25016", "MIL25017", "MIL25018")


# Calculate mean dye concentration 
average_dye <- postEB %>%
  filter(ID %in% geometric_IDs) %>%
  group_by(ID) %>%
  summarise(
    C2 = exp(mean(ln_dye, na.rm = TRUE)),
    .groups = "drop"
  )

# SESE1125: use mean of EB1 and EB2 
EB_dye <- postEB %>%
  filter(ID == "MIL25011", sample %in% c("EB1", "EB2")) %>%
  mutate(
    C2 = exp(ln_dye)
  ) %>%
  summarise(
    ID = first(ID),
    C2 = mean(C2, na.rm = TRUE)
  )

# Combine final C2 estimates
final_dye <- bind_rows(
average_dye,
  EB_dye
) %>%
  arrange(ID)

final_dye


# Step 10: Injection Volume Calibration

# Fit calibration curve 
eb_lm <- lm(volume ~ mass, data = eb_calibration)

summary(eb_lm)

# Plot calibration curve
ggplot(eb_calibration, aes(x = mass, y = volume)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE)+ 
  labs(
    x = "EB mass",
    y = "EB volume"
  ) + theme_minimal()

# Extract calibration coefficients
m_inj <- coef(eb_lm)[2]
b_inj <- coef(eb_lm)[1]


# Step 11: Calculate Injected EB Mass

postEB <- postEB %>%
  mutate(
    EB_injection_volume = m_inj * EB_injection_mass + b_inj,
    EB_injected_mg = EB_injection_volume * 30                     # mg EB/animal
  )
  

# Step 12: Extract Individual Seal Measurements 

postEB_seal <- postEB %>%
  group_by(ID) %>%
  summarise(
    EB_injection_mass = first(EB_injection_mass),
    Hct = first(Hct),
    Hb = first(Hb),
    EB_injection_volume = first(EB_injection_volume),
    EB_injected_mg = first(EB_injected_mg),
    .groups = "drop"
  )

# Step 13: Calculate Plasma Volume

plasma <- postEB_seal %>%
  left_join(final_dye, by = "ID")%>%
  mutate(
    Plasma_Volume_L = EB_injected_mg / C2,
    Plasma_Volume_mL = Plasma_Volume_L *1000
  )


# Step 14: Calculate Red Blood Cell Volume
plasma <- plasma %>%
  mutate(
    Hct_fraction = Hct / 100,
    Plasma_fraction = 1 - Hct_fraction,
    RBC_volume_mL = (Hct_fraction * Plasma_Volume_mL) / Plasma_fraction
  )

# Step 15: Calculate blood volume 
plasma <- plasma %>%
  mutate(
    Blood_Volume_mL = Plasma_Volume_mL + RBC_volume_mL
  )

summary(plasma)

library(openxlsx)
# Step 16: Calculate blood volume per kg body mass
body_mass <-  read.xlsx("Body Mass/full_morphometric.xlsx")

summary(body_mass)

plasma <- plasma %>%
  left_join(
    body_mass %>% select(sighting_id, body_mass),
    by = c("ID" = "sighting_id")
  ) %>%
  mutate(
    Blood_Volume_mL_kg = Blood_Volume_mL / body_mass
  )


final_results <- plasma %>%
  select(
    ID,
    EB_injection_mass,
    EB_injection_volume,
    EB_injected_mg,
    C2,
    Hct,
    Hb,
    Plasma_Volume_mL,
    RBC_volume_mL,
    Blood_Volume_mL,
    Blood_Volume_mL_kg
  )

write_xlsx(final_results, "Blood oxygen store/Blood_volume.xlsx")
