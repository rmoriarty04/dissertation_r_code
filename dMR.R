# dive Metabolic Rate

# Kleiber relationship: 70 * M^0.75 where M is body mass in kg
# Kleiber is in kcal/day. Convert to Kj/day by multiplying by 4.184
# 1440 minutes in a day. Covert to Kj/minute by dividing by 1440
# Convert into mL O2/min. 0.0201 Kj = 1 mL O2. Divide Kj/minute by 0.0201

library(openxlsx)

metabolic <- read.xlsx("Body Mass/full_morphometric.xlsx")
metabolic$date <- as.Date(metabolic$date, origin = "1899-12-30")

## Maresh et al DMR ##
# Calculate Kleiber's basal metabolic rate
metabolic$kleiber <- 70 * (metabolic$body_mass)^0.75

# Calculate Maresh values using sex-specific correction factors
metabolic$maresh <- ifelse(
  metabolic$sex == "Female",
  metabolic$kleiber * 1.05,
  metabolic$kleiber * 1)

# Convert kcal to kJ
metabolic$maresh <- metabolic$maresh * 4.184

# Convert daily energy expenditure to per-minute values
metabolic$maresh <- metabolic$maresh / 1440

# Divide by 0.0201
metabolic$maresh <- metabolic$maresh / 0.0201

## Webb et al DMR ##
metabolic$webb <- metabolic$body_mass * 3.32

## Hindell and Lea DMR ##
metabolic$hindell <- metabolic$body_mass * 3.64

library(writexl)
write_xlsx(metabolic, "cADL/Diving Metabolic Rate.xlsx")

