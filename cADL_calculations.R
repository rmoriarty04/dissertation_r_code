library(openxlsx)
library(dplyr)
library(lmerTest)

dives<- read.csv("Dive analysis/Dive_data.csv")

cADL <- read.xlsx("cADL/cADL.xlsx")

summary(dives)

summary(cADL)

merged <- dives %>%
  left_join(
    cADL %>% select(animal_field_id, cADL_Maresh),
    by = "animal_field_id"
  )

summary(merged)

# Calcualte cADL exceedance # 
merged$cADL_exceedance_freq <- ifelse(merged$cADL_Maresh < merged$dive_dur_min, 1, 0)

summary(merged)

# Overall exceedance #
table(merged$cADL_exceedance_freq, useNA = "ifany")

overall_exceedance <- merged %>%
  summarise(
    total_dives = n(),
    dives_exceeding_cADL = sum(cADL_exceedance_freq == 1, na.rm = TRUE),
    dives_not_exceeding_cADL = sum(cADL_exceedance_freq == 0, na.rm = TRUE),
    percentage_exceeding_cADL =
      (dives_exceeding_cADL / total_dives) * 100
  )
overall_exceedance

# Exceedance by individual #
individual_exceedance <- merged %>%
  group_by(sighting_id) %>%
  summarise(
    total_dives = n(),
    dives_exceeding = sum(cADL_exceedance_freq == 1, na.rm = TRUE),
    exceedance_frequency = dives_exceeding / total_dives,
    exceedance_percentage = exceedance_frequency * 100,
    .groups = "drop"
  )

## cADL exceedance frequency (%) ##
model_exceedance_freq <- glmer(cADL_exceedance_freq ~ Location + sex + (1 | sighting_id), data = merged,
  family = binomial(link = "logit"))

summary(model_exceedance_freq)
plot(model_exceedance_freq)

model_exceedance_freq_2 <- glmer(cADL_exceedance_freq ~ Location *sex + (1 | sighting_id), data = merged,
                                 family = binomial(link = "logit"))

anova(model_exceedance_freq, model_exceedance_freq_2,
      test = "Chisq")

summary(model_exceedance_freq_2) # chosen model 
plot(model_exceedance_freq_2)

# Model diagnositcs #
library(DHARMa)

# Simulate residuals
sim_res <- simulateResiduals(model_exceedance_freq_2)

# Plot diagnostic results
plot(sim_res)
testUniformity(sim_res)
testDispersion(sim_res)
testOutliers(sim_res)
testZeroInflation(sim_res)

library(car)
Anova(model_exceedance_freq_2, type = 3)

# cADL exceedance by Location
merged %>%
  group_by(Location) %>%
  summarise(
    total_dives = n(),
    dives_exceeding = sum(cADL_exceedance_freq),
    exceedance_percentage = mean(cADL_exceedance_freq) * 100
  ) %>%
  as.data.frame()

# cADL exceedance by sex and Location
merged %>%
  group_by(sex, Location) %>%
  summarise(
    total_dives = n(),
    dives_exceeding = sum(cADL_exceedance_freq),
    exceedance_percentage = mean(cADL_exceedance_freq) * 100,
    .groups = "drop"
  )%>%
  as.data.frame()

# cADL exceedance for seven seals with mixed strategy
paired_exceedance <- merged %>%
  filter(!is.na(cADL_exceedance_freq)) %>%
  group_by(sighting_id, Location) %>%
  summarise(
    total_dives = n(),
    dives_exceeding = sum(cADL_exceedance_freq),
    percentage_exceeding =
      mean(cADL_exceedance_freq) * 100,
    .groups = "drop"
  )

paired_seals <- paired_exceedance %>%
  group_by(sighting_id) %>%
  filter(n_distinct(Location) == 2) %>%
  ungroup()

paired_location_comparison <- paired_seals %>%
  select(sighting_id, Location, percentage_exceeding) %>%
  tidyr::pivot_wider(
    names_from = Location,
    values_from = percentage_exceeding
  )

paired_location_comparison <- paired_location_comparison %>%
  mutate(
    difference = OUTER - INNER
  )

wilcox.test(
  paired_location_comparison$OUTER,
  paired_location_comparison$INNER,
  paired = TRUE,
  exact = TRUE
)



## cADL exceedance magnitude ## 
exceeding <- merged %>%
  mutate(
    exceedance_min = ifelse(
      cADL_exceedance_freq == 1,
      dive_dur_min - cADL_Maresh,
      NA
    )
  ) %>%
  filter(!is.na(exceedance_min))

summary(exceeding)

exceeding$Location <- as.factor(exceeding$Location)
exceeding$sex <- as.factor(exceeding$sex)
exceeding$sighting_id <-as.factor(exceeding$sighting_id)

median(exceeding$exceedance_min,na.rm=TRUE)
quantile(exceeding$exceedance_min,na.rm=TRUE)

daily_exceeding_summary <- exceeding %>%
  group_by(sighting_id, de_date, Location,sex) %>%
  summarise(
    median_exceedance_min = median(exceedance_min, na.rm = TRUE),
    n_dives = n(),
    .groups = "drop"
  )

summary(daily_exceeding_summary)

## cADL Exceedance magnitude (mins) ##
model_exceedance_mag <- lmer(median_exceedance_min~Location+sex+(1 | sighting_id),data=daily_exceeding_summary)

summary(model_exceedance_mag)
plot(model_exceedance_mag)

res_2 <- residuals(model_exceedance_mag)
qqnorm(res_2)
qqline(res_2, col = "red", lwd = 2)

anova(model_exceedance_mag, type = 2)

daily_exceeding_summary %>%
  group_by(Location) %>%
  summarise(
    total_dives = n(),
    median_median_exceedance_min = median(median_exceedance_min, na.rm = TRUE),
    Q1 = quantile(median_exceedance_min, 0.25, na.rm = TRUE),
    Q3 = quantile(median_exceedance_min, 0.75, na.rm = TRUE)
  )%>% as.data.frame

daily_exceeding_summary %>%
  group_by(sex) %>%
  summarise(
    total_dives = n(),
    median_median_exceedance_min = median(median_exceedance_min, na.rm = TRUE),
    Q1 = quantile(median_exceedance_min, 0.25, na.rm = TRUE),
    Q3 = quantile(median_exceedance_min, 0.75, na.rm = TRUE)
  )%>% as.data.frame

# cADL exceedance mins for seven seals with mixed strategy
daily_exceedance_summary <- exceeding %>%
  filter(!is.na(exceedance_min)) %>%
  group_by(sighting_id, de_date, Location) %>%
  summarise(
    total_dives = n(),
    median_exceedance_min = median(exceedance_min, na.rm = TRUE),
    .groups = "drop"
  )

paired_exceedance_mag <- daily_exceedance_summary %>%
  group_by(sighting_id, Location) %>%
  summarise(
    n_days = n(),
    median_exceedance_min = median(median_exceedance_min, na.rm = TRUE),
    .groups = "drop"
  )

paired_seals_mag <- paired_exceedance_mag %>%
  group_by(sighting_id) %>%
  filter(n_distinct(Location) == 2) %>%
  ungroup()

paired_location_comparison_mag <- paired_seals_mag %>%
  select(sighting_id, Location, median_exceedance_min) %>%
  tidyr::pivot_wider(
    names_from = Location,
    values_from = median_exceedance_min
  ) %>%
  mutate(
    difference = OUTER - INNER
  )

wilcox.test(
  paired_location_comparison_mag$OUTER,
  paired_location_comparison_mag$INNER,
  paired = TRUE,
  exact = FALSE,
  correct = TRUE
)


## Post dive surface interval ## 
daily_surface_summary <- merged %>%
  group_by(sighting_id, de_date, cADL_exceedance_freq, Location,sex) %>%
  summarise(
    median_surface_duration = median(surf_dur_min, na.rm = TRUE),
    n_dives = n(),
    .groups = "drop"
  )

summary(daily_surface_summary)

model_surface <- lmer(median_surface_duration~ cADL_exceedance_freq*Location+sex+(1 | sighting_id),data=daily_surface_summary)
plot(model_surface)

res_4 <- residuals(model_surface)
qqnorm(res_4)
qqline(res_4, col = "red", lwd = 2)

summary(model_surface)
anova(model_surface, type = 2)

daily_surface_summary %>%
  group_by(cADL_exceedance_freq) %>%
  summarise(
    total_daily_observations = n(),
    median_median_surface_duration = median(median_surface_duration, na.rm = TRUE),
    Q1 = quantile(median_surface_duration, 0.25, na.rm = TRUE),
    Q3 = quantile(median_surface_duration, 0.75, na.rm = TRUE)
  )%>%as.data.frame

daily_surface_summary %>%
  group_by(Location) %>%
  summarise(
    total_daily_observations = n(),
    median_median_surface_duration = median(median_surface_duration, na.rm = TRUE),
    Q1 = quantile(median_surface_duration, 0.25, na.rm = TRUE),
    Q3 = quantile(median_surface_duration, 0.75, na.rm = TRUE)
  )%>%as.data.frame

daily_surface_summary %>%
  group_by(sex) %>%
  summarise(
    total_daily_observations = n(),
    median_median_surface_duration = median(median_surface_duration, na.rm = TRUE),
    Q1 = quantile(median_surface_duration, 0.25, na.rm = TRUE),
    Q3 = quantile(median_surface_duration, 0.75, na.rm = TRUE)
  )%>%as.data.frame

daily_surface_summary %>%
  group_by(Location, cADL_exceedance_freq) %>%
  summarise(
    Q1 = quantile(median_surface_duration, 0.25,na.rm =TRUE),
    median = median(median_surface_duration,na.rm=TRUE),
    Q3 = quantile(median_surface_duration, 0.75,na.rm=TRUE),
    .groups = "drop"
  )%>%as.data.frame


# surface duration for seven seals with mixed strategy

daily_surface_summary <- merged %>%
  filter(!is.na(surf_dur_min)) %>%
  group_by(sighting_id, de_date, Location, cADL_exceedance_freq) %>%
  summarise(
    total_dives = n(),
    median_surface_duration = median(surf_dur_min, na.rm = TRUE),
    .groups = "drop"
  )

paired_surface_duration <- daily_surface_summary %>%
  group_by(sighting_id, Location, cADL_exceedance_freq) %>%
  summarise(
    n_days = n(),
    median_surface_duration = median(median_surface_duration, na.rm = TRUE),
    .groups = "drop"
  )
  
paired_seals_surface <- paired_surface_duration %>%
  group_by(sighting_id) %>%
  filter(
    n_distinct(Location) == 2,
    n_distinct(cADL_exceedance_freq) == 2,
    n() == 4
  ) %>%
  ungroup()

# inner waters: cADL exceeded vs not exceeded 
paired_inner_surface <- paired_seals_surface %>%
  filter(Location == "INNER") %>%
  group_by(sighting_id) %>%
  filter(n_distinct(cADL_exceedance_freq) == 2) %>%
  ungroup()

paired_inner_comparison <- paired_inner_surface %>%
  select(sighting_id, cADL_exceedance_freq, median_surface_duration) %>%
  tidyr::pivot_wider(
    names_from = cADL_exceedance_freq,
    values_from = median_surface_duration
  )

paired_inner_comparison <- paired_inner_comparison %>%
  mutate(
    difference = `1` - `0`
  )

wilcox.test(
  paired_inner_comparison$`1`,
  paired_inner_comparison$`0`,
  paired = TRUE,
  exact = FALSE,
  correct = TRUE
)

paired_location_comparison_surface <- paired_location_comparison_surface %>%
  mutate(
    difference_inner = INNER_1 - INNER_0,
    difference_outer = OUTER_1 - OUTER_0
  )
median(paired_location_comparison_surface$difference_inner)*60


# outer waters: cADL exceeded vs not exceeded 
paired_outer_surface <- paired_seals_surface %>%
  filter(Location == "OUTER") %>%
  group_by(sighting_id) %>%
  filter(n_distinct(cADL_exceedance_freq) == 2) %>%
  ungroup()

paired_outer_comparison <- paired_outer_surface %>%
  select(sighting_id, cADL_exceedance_freq, median_surface_duration) %>%
  tidyr::pivot_wider(
    names_from = cADL_exceedance_freq,
    values_from = median_surface_duration
  )

paired_outer_comparison <- paired_outer_comparison %>%
  mutate(
    difference = `1` - `0`
  )

wilcox.test(
  paired_outer_comparison$`1`,
  paired_outer_comparison$`0`,
  paired = TRUE,
  exact = FALSE,
  correct = TRUE
)

# cADL-associated change between locations
paired_seals_surface <- paired_seals_surface %>%
  group_by(sighting_id) %>%
  filter(n_distinct(Location) == 2,
         n_distinct(cADL_exceedance_freq) == 2,
         n() == 4) %>%
  ungroup()

paired_location_comparison_surface <- paired_seals_surface %>%
  select(sighting_id, Location, cADL_exceedance_freq,
         median_surface_duration) %>%
  tidyr::pivot_wider(
    names_from = c(Location, cADL_exceedance_freq),
    values_from = median_surface_duration
  )

paired_location_comparison_surface <- paired_location_comparison_surface %>%
  mutate(
    difference_inner = INNER_1 - INNER_0,
    difference_outer = OUTER_1 - OUTER_0
  )

wilcox.test(
  paired_location_comparison_surface$difference_inner,
  paired_location_comparison_surface$difference_outer,
  paired = TRUE,
  exact = FALSE,
  correct = TRUE
)


## cADL ratio ## 
cADL_ratio <- merged %>%
  mutate(
    ratio = (dive_dur_min/cADL_Maresh)*100
  )

summary(cADL_ratio)

median(cADL_ratio$ratio)

daily_ratio_summary <- cADL_ratio %>%
  group_by(sighting_id, de_date, Location,sex) %>%
  summarise(
    median_ratio = median(ratio, na.rm = TRUE),
    n_dives = n(),
    .groups = "drop"
  )

cADL_ratio %>%
  summarise(
    median_ratio = median(ratio, na.rm = TRUE),
    Q1 = quantile(ratio, 0.25, na.rm = TRUE),
    Q3 = quantile(ratio, 0.75, na.rm = TRUE)
  )

seal_ratio_summary <- daily_ratio_summary %>%
  group_by(sighting_id, sex) %>%
  summarise(
    median_ratio = median(median_ratio, na.rm = TRUE),
    .groups = "drop"
  )

seal_ratio_summary %>%
  filter(median_ratio > 100)%>%as.data.frame()

## cADL ratio (%cADL) ##
model_ratio <- lmer(median_ratio~Location+sex+(1 | sighting_id),data=daily_ratio_summary)
plot(model_ratio)

summary(model_ratio)
anova(model_ratio,type=2)

daily_ratio_summary %>%
  group_by(Location) %>%
  summarise(
    median_median_ratio = median(median_ratio, na.rm = TRUE),
    Q1 = quantile(median_ratio, 0.25, na.rm = TRUE),
    Q3 = quantile(median_ratio, 0.75, na.rm = TRUE)
  )%>%as.data.frame

daily_ratio_summary %>%
  group_by(sex) %>%
  summarise(
    median_median_ratio = median(median_ratio, na.rm = TRUE),
    Q1 = quantile(median_ratio, 0.25, na.rm = TRUE),
    Q3 = quantile(median_ratio, 0.75, na.rm = TRUE)
  )%>%as.data.frame

# cADL ratio for seven seals with mixed strategy
daily_cadl_ratio <- cADL_ratio %>%
  filter(!is.na(ratio)) %>%
  group_by(sighting_id, de_date, Location) %>%
  summarise(
    total_dives = n(),
    median_cadl_ratio = median(ratio, na.rm = TRUE),
    .groups = "drop"
  )

paired_cadl_ratio <- daily_cadl_ratio %>%
  group_by(sighting_id, Location) %>%
  summarise(
    n_days = n(),
    median_cadl_ratio = median(median_cadl_ratio, na.rm = TRUE),
    .groups = "drop"
  )

paired_seals_cadl <- paired_cadl_ratio %>%
  group_by(sighting_id) %>%
  filter(n_distinct(Location) == 2) %>%
  ungroup()
  
paired_location_comparison_cadl <- paired_seals_cadl %>%
  select(sighting_id, Location, median_cadl_ratio) %>%
  tidyr::pivot_wider(
    names_from = Location,
    values_from = median_cadl_ratio
  ) %>%
  mutate(
    difference = OUTER - INNER
  )

wilcox.test(
  paired_location_comparison_cadl$OUTER,
  paired_location_comparison_cadl$INNER,
  paired = TRUE,
  exact = FALSE,
  correct = TRUE
)
