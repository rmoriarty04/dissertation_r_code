library(dplyr)
library(ggplot2)
library(patchwork)

## Figure 2 ##
absolute_stores <- read.xlsx("Total oxygen store/absolute_total_store.xlsx")
mass_specific_stores <- read.xlsx("Total oxygen store/massspecific_total_store.xlsx")

blood <- read.xlsx("Blood oxygen store/Blood_oxygenstore.xlsx")
respiratory <- read.xlsx("Lung oxygen store/Lung_oxygenstore.xlsx")
absolute_muscle <- read.xlsx("Muscle oxygen store/absolute_muscle_store.xlsx")
specific_muscle <- read.xlsx("Muscle oxygen store/specific_muscle_store.xlsx")

summary(blood)
summary(respiratory)
summary(absolute_muscle)
summary(specific_muscle)

# Total body oxygen stores # 
oxygen_stores <- blood %>%
  select(animal_field_id,sex,body_mass, blood_O2_mL) %>%
  left_join(
    respiratory %>%
      select(animal_field_id, lung_O2_mL),
    by = "animal_field_id"
  ) %>%
  left_join(
    absolute_muscle %>%
      select(animal_field_id, muscle_O2_mL),
    by = "animal_field_id"
  )

summary(oxygen_stores)

oxygen_summary <- oxygen_stores %>%
  group_by(sex) %>%
  summarise(
    Blood_mean = mean(blood_O2_mL/1000, na.rm = TRUE),
    Blood_sd = sd(blood_O2_mL/1000, na.rm = TRUE),
    
    Respiratory_mean = mean(lung_O2_mL/1000, na.rm = TRUE),
    Respiratory_sd = sd(lung_O2_mL/1000, na.rm = TRUE),
    
    Muscle_mean = mean(muscle_O2_mL/1000, na.rm = TRUE),
    Muscle_sd = sd(muscle_O2_mL/1000, na.rm = TRUE),
    .groups = "drop"
  )

individual_bars <- oxygen_summary %>%
  pivot_longer(
    cols = -sex,
    names_to = c("store", ".value"),
    names_pattern = "(.*)_(mean|sd)"
  ) %>%
  rename(oxygen = mean) %>%
  mutate(
    bar_type = "Individual",
    store = factor(
      store,
      levels = c("Blood", "Muscle", "Respiratory")
    ),
    x_position = as.character(store)
  )

stacked_bars <- oxygen_summary %>%
  select(
    sex,
    Blood = Blood_mean,
    Muscle = Muscle_mean,
    Respiratory = Respiratory_mean
  ) %>%
  pivot_longer(
    cols = c(Blood, Muscle, Respiratory),
    names_to = "store",
    values_to = "oxygen"
  ) %>%
  mutate(
    bar_type = "Total",
    sd = NA_real_,
    store = factor(
      store,
      levels = c("Blood", "Muscle", "Respiratory")
    ),
    x_position = "Total"
  )

plot_data <- bind_rows(individual_bars, stacked_bars) %>%
  mutate(
    x_position = factor(
      x_position,
      levels = c("Blood", "Muscle", "Respiratory", "Total")
    )
  )

p1 <- ggplot(
  plot_data,
  aes(x = x_position, y = oxygen, fill = store)
) +
  geom_col(width = 0.7,position = position_stack(reverse = TRUE)) +
  geom_errorbar(
    data = filter(plot_data, bar_type == "Individual"),
    aes(ymin = oxygen - sd, ymax = oxygen + sd),
    width = 0.2,
    linewidth = 0.7
  ) +
  scale_fill_manual(
    values = c(
      "Blood" = "grey25",
      "Muscle" = "grey55",
      "Respiratory" = "grey80"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 25),
    expand=c(0,0)
  ) +
  facet_grid(. ~ sex) +
  labs(
    x = "",
    y = expression("Total body oxygen stores (10"^3*" mL O"[2]*")"),
    fill = "Oxygen store"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(size = 16),
    axis.text.y = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    legend.text = element_text(size = 16),
    legend.title = element_text(size = 16),
    strip.text = element_text(size = 14),
    strip.background = element_blank(),
    legend.position = "right"
    )


# Mass-specific oxygen stores #
oxygen_stores_specific <- blood %>%
  select(animal_field_id,sex,body_mass, blood_O2_mL.kg) %>%
  left_join(
    respiratory %>%
      select(animal_field_id, lung_O2_mL.kg),
    by = "animal_field_id"
  ) %>%
  left_join(
    specific_muscle %>%
      select(animal_field_id, muscle_O2_mL.kg),
    by = "animal_field_id"
  )

summary(oxygen_stores_specific)

specific_oxygen_summary <- oxygen_stores_specific %>%
  group_by(sex) %>%
  summarise(
    Blood_mean = mean(blood_O2_mL.kg, na.rm = TRUE),
    Blood_sd = sd(blood_O2_mL.kg, na.rm = TRUE),
    
    Respiratory_mean = mean(lung_O2_mL.kg, na.rm = TRUE),
    Respiratory_sd = sd(lung_O2_mL.kg, na.rm = TRUE),
    
    Muscle_mean = mean(muscle_O2_mL.kg, na.rm = TRUE),
    Muscle_sd = sd(muscle_O2_mL.kg, na.rm = TRUE),
    .groups = "drop"
  )

individual_bars <- specific_oxygen_summary %>%
  pivot_longer(
    cols = -sex,
    names_to = c("store", ".value"),
    names_pattern = "(.*)_(mean|sd)"
  ) %>%
  rename(oxygen = mean) %>%
  mutate(
    bar_type = "Individual",
    store = factor(
      store,
      levels = c("Blood", "Muscle", "Respiratory")
    ),
    x_position = as.character(store)
  )

stacked_bars <- specific_oxygen_summary %>%
  select(
    sex,
    Blood = Blood_mean,
    Muscle = Muscle_mean,
    Respiratory = Respiratory_mean
  ) %>%
  pivot_longer(
    cols = c(Blood, Muscle, Respiratory),
    names_to = "store",
    values_to = "oxygen"
  ) %>%
  mutate(
    bar_type = "Total",
    sd = NA_real_,
    store = factor(
      store,
      levels = c("Blood", "Muscle", "Respiratory")
    ),
    x_position = "Total"
  )

plot_data <- bind_rows(individual_bars, stacked_bars) %>%
  mutate(
    x_position = factor(
      x_position,
      levels = c("Blood", "Muscle", "Respiratory", "Total")
    )
  )

p2 <- ggplot(
  plot_data,
  aes(x = x_position, y = oxygen, fill = store)
) +
  geom_col(width = 0.7,position = position_stack(reverse = TRUE)) +
  geom_errorbar(
    data = filter(plot_data, bar_type == "Individual"),
    aes(ymin = oxygen - sd, ymax = oxygen + sd),
    width = 0.2,
    linewidth = 0.7
  ) +
  scale_fill_manual(
    values = c(
      "Blood" = "grey25",
      "Muscle" = "grey55",
      "Respiratory" = "grey80"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 80),
    expand=c(0,0)
  ) +
  facet_grid(. ~ sex) +
  labs(
    x = "",
    y = expression("Total body oxygen stores (mL O"[2]*" kg"^{-1}*")"),
    fill = "Oxygen store"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(size = 16),
    axis.text.y = element_text(size = 16),
    axis.title.y = element_text(size = 16),
    legend.text = element_text(size = 16),
    legend.title = element_text(size = 16),
    strip.text = element_text(size = 14),
    strip.background = element_blank(),
    legend.position = "right"
  )

p1 <- p1 +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.title.x = element_blank())

p2 <- p2 +
  theme(
    strip.text = element_blank(),
    strip.background = element_blank())

# Combine plots, with one shared legend
(p1 / plot_spacer() / p2) +
  plot_layout(
    heights = c(1, 0.1, 1),
    guides = "collect"
  ) +
    plot_annotation(
    theme = theme(
      plot.caption = element_text(
        size = 16,
        hjust = 0.5,
        margin = margin(t = 10)
      ))) &
  theme(legend.position = "right")


## Figure 3 ##
# Total body oxygen stores against body mass
summary(absolute_stores)

p1 <- ggplot(absolute_stores,
             aes(x = body_mass,
                 y = total_O2_mL/1000)) +
  geom_point(aes(colour = sex, shape = sex), size = 3) +
  geom_smooth(aes(colour = sex, group = sex),
              method = "lm",
              se = FALSE) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c("Female" = "Adult female", "Male" = "Juvenile male")
  ) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c("Female" = "Adult female", "Male" = "Juvenile male")
  ) +
  scale_x_continuous(breaks = seq(150, 600, by = 50)) +
  scale_y_continuous(breaks = seq(10, 40, by = 5)) +
  labs(
    x = NULL,
    y = expression("Total body oxygen stores (10"^3*" mL O"[2]*")"),
    colour = "Sex",
    shape = "Sex"
  ) +
  coord_cartesian(
    xlim = c(150, 600),
    ylim = c(10, 40),
    expand = FALSE
  ) +
  theme_classic()+theme(
    legend.title = element_blank()
  )


# Mass-specific oxygen stores against body mass
summary(mass_specific_stores)

p2 <- ggplot(mass_specific_stores,
             aes(x = body_mass,
                 y = total_O2_mL.kg)) +
  geom_point(aes(colour = sex, shape = sex), size = 3) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c("Female" = "Adult female", "Male" = "Juvenile male")
  ) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c("Female" = "Adult female", "Male" = "Juvenile male")
  ) +
  scale_x_continuous(
    breaks = seq(150, 600, by = 50)
  ) +
  scale_y_continuous(
    breaks = seq(40, 100, by = 10)
  ) +
  labs(
    x = NULL,
    y = expression("Mass-specific oxygen stores (mL O"[2]*" kg"^{-1}*")"),
    colour = "Sex",
    shape = "Sex"
  ) +
  coord_cartesian(
    xlim = c(150, 600),
    ylim = c(40, 100),
    expand = FALSE
  ) +
  theme_classic()+theme(
    legend.title = element_blank()
  )

p1 <- p1 +
  theme(plot.margin = margin(5.5, 12, 5.5, 5.5))
p2 <- p2 +
  theme(plot.margin = margin(5.5, 12, 5.5, 5.5))

# Combine plots with one shared x-axis title
(p1 | plot_spacer() | p2) +
  plot_layout(
    widths = c(1, 0.05, 1),
    guides = "collect"
  ) +
  plot_annotation(
    caption = "Body mass (kg)",
    theme = theme(
      plot.caption = element_text(
        size = 18,
        hjust = 0.5,
        margin = margin(t = 12)
      ))) &
  theme(
    axis.text.x = element_text(size = 16, margin = margin(t = 10)),
    axis.text.y = element_text(size = 16, margin = margin(r = 10)),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    legend.title = element_blank(),
    legend.position = "none"
  )


## Figure 4 ## 
dives<- read.csv("Dive analysis/Dive_data.csv")

summary(dives)

dives$animal_field_id <- as.factor(dives$animal_field_id)
dives$sighting_id <- as.factor(dives$sighting_id)
dives$REF <- as.factor(dives$REF)
dives$PTT <- as.factor(dives$PTT)
dives$de_date <-as.factor(dives$de_date)
dives$ds_date <-as.factor(dives$ds_date)
dives$sex <- as.factor(dives$sex)
dives$Location <- as.factor(dives$Location)

# Median daily dive data for the boxplots
daily_summary <- dives %>%
  group_by(sighting_id, animal_field_id, de_date, Location, sex) %>%
  summarise(
    median_depth = median(max_dep_m, na.rm = TRUE),
    median_duration = median(dive_dur_min, na.rm = TRUE),
    n_dives = n(),
    .groups = "drop"
  )

# Calculate one overall median per seal per location for the points
seal_summary <- daily_summary %>%
  group_by(sighting_id, animal_field_id, Location, sex) %>%
  summarise(
    median_depth = median(median_depth, na.rm = TRUE),
    median_duration = median(median_duration, na.rm = TRUE),
    n_dives = n(),
    .groups = "drop"
  ) ### CHANGE SO THAT MEDIAN IS TAKEN FROM DAILY SUMMARY!!!

# Assign numeric positions to locations
set.seed(123)

seal_summary <- seal_summary %>%
  mutate(
    location_position = case_when(
      Location == "INNER" ~ 1,
      Location == "OUTER" ~ 2
    ),
    x_position = location_position + runif(n(), -0.08, 0.08)
  )

# Separate Moana's two field-season records
moana_data <- seal_summary %>%
  filter(animal_field_id == "Moana") %>%
  mutate(
    year = case_when(
      sighting_id == "MIL24001" ~ 2024,
      sighting_id == "MIL25010" ~ 2025
    ),
    x_position = location_position +
      case_when(
        year == 2024 ~ -0.04,
        year == 2025 ~ 0.04
      )
  ) %>%
  arrange(year)

other_data <- seal_summary %>%
  filter(animal_field_id != "Moana")

p1 <- ggplot() + 
# Boxplots: distribution of daily mediandurations
  geom_boxplot(
    data = daily_summary,
    aes(x = as.numeric(Location == "OUTER") + 1,
        y = median_duration,
        group = Location),
    width = 0.4,
    outlier.shape = NA
  ) +
  # Individual seal medians: other seals
  geom_point(
    data = other_data,
    aes(
      x = x_position,
      y = median_duration,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 0.8
  ) +
  geom_path(
    data = moana_data,
    aes(
      x = x_position,
      y = median_duration,  
      group = animal_field_id
    ),
    colour = "grey40",
    linewidth = 0.6,
    linetype = "solid"
  ) +
  # Individual seal medians: Moana's two field seasons
  geom_point(
    data = moana_data,
    aes(
      x = x_position,
      y = median_duration,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 0.8
  ) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) + 
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +  
  scale_x_continuous(
    breaks = c(1, 2),
    labels = c("Inner", "Outer"),
    limits = c(0.5, 2.5)
  ) +
  scale_y_continuous(
    breaks = seq(0, 70, by = 10),
    limits = c(0, 70),
    expand = c(0, 0)
  ) +
  labs(
    x = NULL,
    y = "Median dive duration (min)"
  ) +
  theme_classic() +
  theme(legend.title = element_blank())

p2 <- ggplot() +
# Boxplots: distribution of daily median depths
  geom_boxplot(
    data = daily_summary,
    aes(x = as.numeric(Location == "OUTER") + 1,
        y = median_depth,
        group = Location),
    width = 0.4,
    outlier.shape = NA
  ) +
  # Individual seal medians: other seals
  geom_point(
    data = other_data,
    aes(
      x = x_position,
      y = median_depth,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 0.8
  ) +
  geom_path(
    data = moana_data,
    aes(
      x = x_position,
      y = median_depth,
      group = animal_field_id
    ),
    colour = "grey40",
    linewidth = 0.6,
    linetype = "solid"
  ) +
  # Individual seal medians: Moana's two field seasons
  geom_point(
    data = moana_data,
    aes(
      x = x_position,
      y = median_depth,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 1
  ) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_x_continuous(
    breaks = c(1, 2),
    labels = c("Inner", "Outer"),
    limits = c(0.5, 2.5)
  ) +
  scale_y_continuous(
    breaks = seq(0, 1000, by = 100),
    limits = c(0, 1000),
    expand = c(0, 0)
  ) +
  labs(
    x = NULL,
    y = "Median dive depth (m)"
  ) +
  
  theme_classic() +
  theme(legend.title = element_blank())

(p1 | plot_spacer() | p2) +
  plot_layout(widths = c(1, 0.08, 1)) +
  plot_annotation(
    caption = "Location",
    theme = theme(
      plot.caption = element_text(
        size = 18,
        hjust = 0.5,
        margin = margin(t = 12)
      ))) &
  theme(
    axis.text.x = element_text(size = 16, margin = margin(t = 10)),
    axis.text.y = element_text(size = 16, margin = margin(r = 10)),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(
      size = 18,
      margin = margin(r = 15)
    ),
    legend.text = element_text(size = 16),
    legend.title = element_blank(),
    legend.position = "none"
  )


### Figure 5 ##
cADL <- read.xlsx("cADL/cADL.xlsx")

summary(dives)
summary(cADL)

merged <- dives %>%
  left_join(
    cADL %>% select(animal_field_id, cADL_Maresh),
    by = "animal_field_id")
    
summary(merged)

# Figure 5A - cADL exceedance #
# Calculate cADL exceedance (%) #
dive_frequency <- merged %>%
  filter(
    !is.na(dive_dur_min),
    !is.na(cADL_Maresh)
  ) %>%
  mutate(
    cadl_exceeded = ifelse(
      dive_dur_min > cADL_Maresh,
      100, 0))

p1_data <- dive_frequency %>%
  group_by(
    sighting_id,
    animal_field_id,
    Location,
    sex
  ) %>%
  summarise(
    total_dives = n(),
    dives_exceeding = sum(cadl_exceeded == 100),
    cadl_frequency = mean(cadl_exceeded),
    .groups = "drop")

summary(p1_data)

# Assign numeric positions to sex and location
p1_data <- p1_data %>%
  mutate(
    location_position = case_when(
      sex == "Female" & Location == "INNER" ~ 1,
      sex == "Female" & Location == "OUTER" ~ 2,
      sex == "Male" & Location == "INNER" ~ 3,
      sex == "Male" & Location == "OUTER" ~ 4),
    x_position = location_position + runif(n(), -0.08, 0.08))

# Separate Moana's observations
moana_data <- p1_data %>%
  filter(animal_field_id == "Moana") %>%
  mutate(
    year = case_when(
      sighting_id == "MIL24001" ~ 2024,
      sighting_id == "MIL25010" ~ 2025),
    x_position = location_position +
      case_when(
        year == 2024 ~ -0.04,
        year == 2025 ~ 0.04)) %>%
  arrange(year)

other_data <- p1_data %>%
  filter(animal_field_id != "Moana")

p1 <- ggplot() +
  # Boxplots
  geom_boxplot(
    data = p1_data,
    aes(
      x = location_position,
      y = cadl_frequency,
      group = location_position
    ),
    outlier.shape = NA,
    width = 0.8
  ) +
  # Individual seals: other seals
  geom_point(
    data = other_data,
    aes(
      x = x_position,
      y = cadl_frequency,
      shape = sex,
      colour = sex
    ),
    size = 2.5,
    alpha = 0.6
  ) +
  # Connect Moana's observations
  geom_path(
    data = moana_data,
    aes(
      x = x_position,
      y = cadl_frequency,
      group = animal_field_id
    ),
    colour = "grey40",
    linewidth = 0.6,
    linetype = "solid"
  ) +
  # Moana's individual points
  geom_point(
    data = moana_data,
    aes(
      x = x_position,
      y = cadl_frequency,
      shape = sex,
      colour = sex
    ),
    size = 2.5,
    alpha = 1
  ) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_x_continuous(
    breaks = 1:4,
    labels = c(
      "Female\nInner",
      "Female\nOuter",
      "Male\nInner",
      "Male\nOuter"
    ),
    limits = c(0.5, 4.5)
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 10),
    limits = c(0, 100),
    expand = c(0, 0)
  ) +
  labs(
    x = "Sex and location",
    y = "Dives exceeding cADL (%)"
  ) +
  theme_classic() +
  theme(legend.title = element_blank())
  
# Figure 5B: cADL exceedance magnitude (min) #
dive_magnitude<- merged %>%
  filter(
    !is.na(dive_dur_min),
    !is.na(cADL_Maresh),
    dive_dur_min > cADL_Maresh
  ) %>%
  mutate(
    exceedance_magnitude =
      dive_dur_min - cADL_Maresh)

summary(dive_magnitude$exceedance_magnitude)

p2_daily <- dive_magnitude %>%
  group_by(
    sighting_id,animal_field_id,de_date, Location, sex) %>%
  summarise(
    daily_median_exceedance = median(exceedance_magnitude,na.rm = TRUE),
    number_of_exceeding_dives = n(),
    .groups = "drop")

p2_data <- p2_daily %>%
  group_by(sighting_id,animal_field_id,Location,sex) %>%
  summarise(
    median_exceedance = median(
      daily_median_exceedance,
      na.rm = TRUE),
    n_days = n(),
    total_exceeding_dives = sum(number_of_exceeding_dives),
    .groups = "drop")

summary(p2_data)

p2_data <- p2_data %>%
  mutate(
    location_position = case_when(
      Location == "INNER" ~ 1,
      Location == "OUTER" ~ 2),
    x_position = location_position + runif(n(), -0.08, 0.08))

moana_data <- p2_data %>%
  filter(animal_field_id == "Moana") %>%
  mutate(
    year = case_when(
      sighting_id == "MIL24001" ~ 2024,
      sighting_id == "MIL25010" ~ 2025),
    x_position = location_position +
      case_when(
        year == 2024 ~ -0.04,
        year == 2025 ~ 0.04)) %>%
  arrange(year)

other_data <- p2_data %>%
  filter(animal_field_id != "Moana")

p2 <- ggplot() +
  # Boxplots
  geom_boxplot(
    data = p2_daily,
    aes(
      x = as.numeric(Location == 'OUTER')+1,
      y = daily_median_exceedance,
      group = Location
    ),
    outlier.shape = NA,
    width = 0.4
  ) +
  # Individual seals: other seals
  geom_point(
    data = other_data,
    aes(
      x = x_position,
      y = median_exceedance,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 0.8
  ) +
  # Connect Moana's observations
  geom_path(
    data = moana_data,
    aes(
      x = x_position,
      y = median_exceedance,
      group = animal_field_id
    ),
    colour = "grey40",
    linewidth = 0.6
  ) +
  # Moana's individual points
  geom_point(
    data = moana_data,
    aes(
      x = x_position,
      y = median_exceedance,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 1
  ) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_x_continuous(
    breaks = c(1,2),
    labels = c("Inner","Outer"),
    limits = c(0.5, 2.5)
  ) +
  scale_y_continuous(
    breaks = seq(0, 20, by = 5),
    limits = c(0, 20),
    expand = c(0, 0)
  ) +
  labs(
    x = "Location",
    y = "Median cADL exceedance magnitude (min)"
  ) +
  theme_classic() +
  theme(
    legend.title = element_blank())

##  Figure 5C %cADL
cadl_ratio <- merged %>%
  filter(
    !is.na(dive_dur_min),
    !is.na(cADL_Maresh),
    cADL_Maresh > 0) %>%
  mutate(
    cADL_ratio = (dive_dur_min / cADL_Maresh) *100)

p3_daily <- cadl_ratio %>%
  group_by(
    sighting_id, animal_field_id, de_date, Location, sex) %>%
  summarise(
    daily_median_ratio = median(cADL_ratio, na.rm = TRUE),
    number_of_dives = n(),
    .groups = "drop")

p3_data <- p3_daily %>%
  group_by(
    sighting_id, animal_field_id, Location, sex) %>%
  summarise(
    median_ratio = median(daily_median_ratio, na.rm = TRUE),
    n_days = n(),
    total_dives = sum(number_of_dives),
    .groups = "drop")

p3_data <- p3_data %>%
  mutate(
    location_position = case_when(
      Location == "INNER" ~ 1,
      Location == "OUTER" ~ 2),
    x_position = location_position + runif(n(), -0.08, 0.08))

moana_data <- p3_data %>%
  filter(animal_field_id == "Moana") %>%
  mutate(
    year = case_when(
      sighting_id == "MIL24001" ~ 2024,
      sighting_id == "MIL25010" ~ 2025),
    x_position = location_position +
      case_when(
        year == 2024 ~ -0.04,
        year == 2025 ~ 0.04)) %>%
  arrange(year)

other_data <- p3_data %>%
  filter(animal_field_id != "Moana")

p3 <- ggplot() +
  # Boxplots: daily median cADL ratios
  geom_boxplot(
    data = p3_daily,
    aes(
      x = as.numeric(Location == "OUTER") + 1,
      y = daily_median_ratio,
      group = Location
    ),
    outlier.shape = NA,
    width = 0.4
  ) +
  # Individual seals: other seals
  geom_point(
    data = other_data,
    aes(
      x = x_position,
      y = median_ratio,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 0.8
  ) +
  # Connect Moana's observations
  geom_path(
    data = moana_data,
    aes(
      x = x_position,
      y = median_ratio,
      group = animal_field_id
    ),
    colour = "grey40",
    linewidth = 0.6
  ) +
  # Moana's individual points
  geom_point(
    data = moana_data,
    aes(
      x = x_position,
      y = median_ratio,
      shape = sex,
      colour = sex
    ),
    size = 2,
    alpha = 1
  ) +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c(
      "Female" = "Adult female",
      "Male" = "Juvenile male"
    )
  ) +
  scale_x_continuous(
    breaks = c(1, 2),
    labels = c("Inner", "Outer"),
    limits = c(0.5, 2.5)
  ) +
  scale_y_continuous(
    breaks = seq(0, 160, by = 20),
    limits = c(0, 160),
    expand = c(0, 0)
  ) +
  labs(
    x = "Location",
    y = "Median cADL ratio (%cADL)"
  ) +
  theme_classic() +
  theme(
    legend.title = element_blank())

(p1 | plot_spacer() | p2 | plot_spacer() | p3) +
  plot_layout(widths = c(1, 0.08, 1, 0.08, 1)) +
  plot_annotation(
    theme = theme(
      plot.caption = element_text(
        size = 18,
        hjust = 0.5,
        margin = margin(t = 12)))) &
  theme(
    axis.text.x = element_text(
      size = 16,
      margin = margin(t = 10)),
    axis.text.y = element_text(
      size = 16,
      margin = margin(r = 10)),
    axis.title.x = element_text(size = 18,margin = margin(t = 15)),
    axis.title.y = element_text(
      size = 18,
      margin = margin(r = 15)),
    legend.title = element_blank(),
    legend.position = "none")


## Figure 6 ##
daily_seal_duration <- merged %>%
  group_by(sighting_id,animal_field_id, de_date) %>%
  summarise(
    daily_median_duration = median(dive_dur_min, na.rm = TRUE),
    cADL_Maresh = first(cADL_Maresh),
    sex = first(sex),
    .groups = "drop")

seal_duration <- daily_seal_duration %>%
  group_by(sighting_id,animal_field_id) %>%
  summarise(
    median_dive_duration = median(daily_median_duration, na.rm = TRUE),
    cADL_Maresh = median(cADL_Maresh, na.rm = TRUE),
    lower_q = quantile(daily_median_duration, 0.25, na.rm = TRUE),
    upper_q = quantile(daily_median_duration, 0.75, na.rm = TRUE),
    sex = first(sex),
    .groups = "drop")

seal_cadl_plot <- seal_duration %>%
  group_by(sighting_id,animal_field_id) %>%
  filter(
    animal_field_id == "Moana" | row_number() == 1) %>%
  ungroup()

moana_data <- seal_cadl_plot %>%
  filter(animal_field_id == "Moana") %>%
  arrange(cADL_Maresh)

ggplot(seal_cadl_plot,
       aes(x = cADL_Maresh,
           y = median_dive_duration)) +
  geom_errorbar(
    aes(ymin = lower_q, ymax = upper_q),
    width = 0.8,
    linewidth = 0.6,
    colour = "grey40") +
  geom_point(aes(colour = sex, shape = sex),
             size = 3) +
  # Connect Moana's two points
  geom_line(
    data = moana_data,
    aes(x = cADL_Maresh, y = median_dive_duration, group = 1),
    inherit.aes = FALSE,
    colour = "black",
    linewidth = 0.7) +
  # 1:1 reference line
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "black") +
  scale_colour_manual(
    values = c("Female" = "grey20", "Male" = "grey65"),
    labels = c("Female" = "Adult female",
               "Male" = "Juvenile male")) +
  scale_shape_manual(
    values = c("Female" = 16, "Male" = 17),
    labels = c("Female" = "Adult female",
               "Male" = "Juvenile male")) +
  scale_x_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, 5),
    expand = c(0, 0)) +
  scale_y_continuous(
    limits = c(0, 45),
    breaks = seq(0, 45, 5),
    expand = c(0, 0)) +
  coord_fixed(ratio = 1) +
  labs(
    x = "Estimated cADL (min)",
    y = "Median dive duration (min)",
    colour = "Sex",
    shape = "Sex") +
  theme_classic() +
  theme(
    axis.text = element_text(size = 16),
    axis.title.x = element_text(
      size = 16,
      margin = margin(t = 12)
    ),
    axis.title.y = element_text(
      size = 16,
      margin = margin(r = 12)
    ),
    legend.text = element_text(size = 16),
    legend.title = element_blank(),
    legend.position = "none"
    ))
