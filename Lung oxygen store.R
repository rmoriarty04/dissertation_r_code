# Lung O2 store
# diving lung volume = 21.1 ml/kg
# extractable oxygen from diving lung air = 15%

lung <- read.csv("Lung oxygen store/lung_O2_store.csv", stringsAsFactors=TRUE)

summary(lung)

# raw data: animal id, sighting id, Sex, mass_kg

lung$lung_O2_mL <- lung$mass_kg * 21.1*0.15

lung$lung_O2_mL.kg <- lung$lung_O2_mL/lung$mass_kg

library(writexl)
write_xlsx(lung, "Lung oxygen store/Lung_oxygenstore.xlsx")
