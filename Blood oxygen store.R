## Blood O2 store ##

# haemoglobin oxygen-binding capacity = 1.34ml O2/g

# O2_arterial = Blood volume (ml) * 0.33 * (Hb/100)*1.34 * (0.95-0.2)

# O2_venous = Blood volume (ml) * 0.67 * [((Hb/100)*1.34*0.95)-0.05]


blood <- read.csv("Blood oxygen store/Blood_parameters.csv", stringsAsFactors=TRUE)

blood$Blood_Volume_mL

blood$O2_arterial <- blood$Blood_Volume_mL*0.33*((blood$Hb/100)*1.34)*(0.95-0.2)

blood$O2_venous <- blood$Blood_Volume_mL*0.67*((((blood$Hb/100)*1.34)*0.95)-0.05)

blood$blood_O2_mL <- blood$O2_arterial + blood$O2_venous

blood$blood_O2_mL.kg <- blood$blood_O2/blood$body_mass

install.packages("writexl")
library(writexl)
write_xlsx(blood, "Blood oxygen store/Blood_oxygenstore.xlsx")

install.packages("openxlsx")
library(openxlsx)
blood_store <- read.xlsx("Blood oxygen store/Blood_oxygenstore.xlsx")
summary(blood_store)

blood_store$animal_field_id <- as.factor(blood_store$animal_field_id)
blood_store$sighting_id <- as.factor(blood_store$sighting_id)
blood_store$sex <- as.factor(blood_store$sex)
blood_store$age_class <- as.factor (blood_store$age_class)

## Hct (%) ##
hist(blood_store$Hct)

mean(blood_store$Hct)
sd(blood_store$Hct)

hist(blood_store$Hct[blood_store$sex=='Female'])
hist(blood_store$Hct[blood_store$sex=='Male'])

shapiro.test(blood_store$Hct[blood_store$sex=='Female'])
shapiro.test(blood_store$Hct[blood_store$sex=='Male'])

par(mfrow = c(1, 2))

qqnorm(blood_store$Hct[blood_store$sex == "Female"],
       main = "Q-Q Plot - Females")
qqline(blood_store$Hct[blood_store$sex == "Female"], col = "red")

qqnorm(blood_store$Hct[blood_store$sex == "Male"],
       main = "Q-Q Plot - Males")
qqline(blood_store$Hct[blood_store$sex == "Male"], col = "red")

boxplot(blood_store$Hct[blood_store$sex=='Female'])

boxplot(blood_store$Hct[blood_store$sex=='Male'])

t.test(Hct~sex,data=blood_store,var.equal=FALSE)

mean(blood_store$Hct[blood_store$sex=='Female'])
sd(blood_store$Hct[blood_store$sex=='Female'])

mean(blood_store$Hct[blood_store$sex=='Male'])
sd(blood_store$Hct[blood_store$sex=='Male'])

model_hct <-lm(Hct~body_mass, data=blood_store)
par(mfrow=c(2,2))
plot(model_hct)

summary(model_hct)

par(mfrow=c(1,1))
plot(blood_store$body_mass, blood_store$Hct,
     xlab = "Body mass",
     ylab = "Haematocrit (Hct)",
     pch = 19)
abline(model_hct, lwd = 2)

## Hb (g/dL) ##
par(mfrow=c(1,1))
hist(blood_store$Hb)
mean(blood_store$Hb)
sd(blood_store$Hb)

hist(blood_store$Hb[blood_store$sex=='Female'])
hist(blood_store$Hb[blood_store$sex=='Male'])

shapiro.test(blood_store$Hb[blood_store$sex=='Female'])
shapiro.test(blood_store$Hb[blood_store$sex=='Male'])

par(mfrow = c(1, 2))

qqnorm(blood_store$Hb[blood_store$sex == "Female"],
       main = "Q-Q Plot - Females")
qqline(blood_store$Hb[blood_store$sex == "Female"], col = "red")

qqnorm(blood_store$Hb[blood_store$sex == "Male"],
       main = "Q-Q Plot - Males")
qqline(blood_store$Hb[blood_store$sex == "Male"], col = "red")

boxplot(blood_store$Hb[blood_store$sex=='Female'])

boxplot(blood_store$Hb[blood_store$sex=='Male'])

t.test(Hb~sex,data=blood_store,var.equal=FALSE)

mean(blood_store$Hb[blood_store$sex=='Female'])
sd(blood_store$Hb[blood_store$sex=='Female'])

mean(blood_store$Hb[blood_store$sex=='Male'])
sd(blood_store$Hb[blood_store$sex=='Male'])

model_hb <-lm(Hb~body_mass, data=blood_store)
par(mfrow=c(2,2))
plot(model_hb)

summary(model_hb)
par(mfrow=c(1,1))
plot(blood_store$body_mass, blood_store$Hb,
     xlab = "Body mass",
     ylab = "Haemoglobin (g/dL)",
     pch = 19)

abline(model_hb, lwd = 2)

## MCHC ##
mean(blood_store$MCHC)
sd(blood_store$MCHC)
hist(blood_store$MCHC)

hist(blood_store$MCHC[blood_store$sex=='Female'])
hist(blood_store$MCHC[blood_store$sex=='Male'])

shapiro.test(blood_store$MCHC[blood_store$sex=='Female'])
shapiro.test(blood_store$MCHC[blood_store$sex=='Male'])

par(mfrow = c(1, 2))

qqnorm(blood_store$MCHC[blood_store$sex == "Female"],
       main = "Q-Q Plot - Females")
qqline(blood_store$MCHC[blood_store$sex == "Female"], col = "red")

qqnorm(blood_store$MCHC[blood_store$sex == "Male"],
       main = "Q-Q Plot - Males")
qqline(blood_store$MCHC[blood_store$sex == "Male"], col = "red")

boxplot(blood_store$MCHC[blood_store$sex=='Female'])

boxplot(blood_store$MCHC[blood_store$sex=='Male'])

wilcox.test(MCHC ~ sex, data = blood_store)

median(blood_store$MCHC[blood_store$sex == "Female"])
quantile(blood_store$MCHC[blood_store$sex == "Female"])

median(blood_store$MCHC[blood_store$sex == "Male"])
quantile(blood_store$MCHC[blood_store$sex == "Male"])

model_MCHC <-lm(MCHC~body_mass, data=blood_store)
par(mfrow=c(2,2))
plot(model_MCHC)

summary(model_MCHC)
par(mfrow=c(1,1))
plot(blood_store$body_mass, blood_store$MCHC,
     xlab = "Body mass",
     ylab = "MCHC",
     pch = 19)
abline(model_MCHC, lwd = 2)


## Blood Volume (mL/kg) ##
mean(blood_store$Blood_Volume_mL.kg)
sd(blood_store$Blood_Volume_mL.kg)
hist(blood_store$Blood_Volume_mL.kg)

hist(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Female'])
hist(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Male'])

par(mfrow=c(1,1))

shapiro.test(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Female'])
shapiro.test(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Male'])

par(mfrow = c(1, 2))

qqnorm(blood_store$Blood_Volume_mL.kg[blood_store$sex == "Female"],
       main = "Q-Q Plot - Females")
qqline(blood_store$Blood_Volume_mL.kg[blood_store$sex == "Female"], col = "red")

qqnorm(blood_store$Blood_Volume_mL.kg[blood_store$sex == "Male"],
       main = "Q-Q Plot - Males")
qqline(blood_store$Blood_Volume_mL.kg[blood_store$sex == "Male"], col = "red")

boxplot(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Female'])

boxplot(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Male'])

t.test(Blood_Volume_mL.kg~sex,data=blood_store,var.equal=FALSE)

mean(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Female'])
sd(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Female'])

mean(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Male'])
sd(blood_store$Blood_Volume_mL.kg[blood_store$sex=='Male'])

par(mfrow=c(1,1))
plot(blood_store$body_mass, blood_store$Blood_Volume_mL.kg,
     xlab = "Body mass",
     ylab = "Mass-specific blood volume",
     pch = 19)

model_BV <-lm(Blood_Volume_mL.kg~body_mass, data=blood_store)
par(mfrow=c(2,2))
plot(model_BV)

summary(model_BV)


## Blood oxygen store ##
mean(blood_store$blood_O2_mL.kg)
sd(blood_store$blood_O2_mL.kg)

par(mfrow=c(1,1))

hist(blood_store$blood_O2_mL.kg)

hist(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'])
hist(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'])

shapiro.test(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'])
shapiro.test(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'])

par(mfrow = c(1, 2))

qqnorm(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'],
       main = "Q-Q Plot - Females")
qqline(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'], col = "red")

qqnorm(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'],
       main = "Q-Q Plot - Males")
qqline(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'], col = "red")

boxplot(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'])

boxplot(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'])

t.test(blood_O2_mL.kg~sex,data=blood_store,var.equal=FALSE)

mean(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'])
sd(blood_store$blood_O2_mL.kg[blood_store$sex=='Female'])

mean(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'])
sd(blood_store$blood_O2_mL.kg[blood_store$sex=='Male'])


