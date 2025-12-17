# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/data")

### SCRIPT 1 Lloyds data management ###

# load required packages #
library(dplyr)
library(readxl)
library(readr)
library(tidyr)
############################################################
#   STEP 1 — Load raw Lloyd’s datasets
############################################################

Lloyds_2021 <- read.csv("Lloyds_data_2021.csv", stringsAsFactors = FALSE)
Lloyds_2023 <- read.csv("Lloyds_data_2023.csv", stringsAsFactors = FALSE)


# Merge them together (row-wise)
Lloyds_merged_data <- bind_rows(Lloyds_2021, Lloyds_2023)

# Read the Excel file with country codes
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")
country_codes <- read_excel("Lloyds_country_codes.xlsx")

# Inspect column names
print(colnames(country_codes))  # Uncomment to check exact names

# Merge the datasets
merged_named_data <- Lloyds_merged_data %>%
  left_join(country_codes, by = "country_code")

###### Analysis with EU-27 countries ######
# Load the EU country names from the Excel file
eu_countries <- read_excel("EU_countries.xlsx")

# Inspect the EU country column
eu_country_list <- eu_countries$EU_Country

data <- merged_named_data

# Filter the main dataset for EU countries
eu_data <- data %>% filter(country_name %in% eu_country_list)

# Save to new CSV file
write.csv(eu_data, "eu_filtered_data.csv", row.names = FALSE)

# Load your filtered EU dataset
df <- eu_data

# Check that weight column exists
if(!"weight" %in% names(df)){
  stop("weight column not found — cannot transform Lloyds values.")
}

############# 1. Convert weighted values to correct Lloyd’s 0–100 scale #############

df <- df %>%
  mutate(
    individual_raw  = Individual  / weight,
    household_raw   = Household   / weight,
    community_raw   = Community   / weight,
    society_raw     = Society     / weight,
    resilience_raw  = resilience_index / weight
  )

############# 2. Clean impossible zeros (artefacts) #############

df <- df %>%
  mutate(
    individual_raw  = ifelse(individual_raw == 0 & household_raw > 0, NA, individual_raw),
    household_raw   = ifelse(household_raw == 0 & individual_raw > 0, NA, household_raw),
    community_raw   = ifelse(community_raw == 0 & society_raw > 0, NA, community_raw),
    society_raw     = ifelse(society_raw == 0 & community_raw > 0, NA, society_raw),
    resilience_raw  = ifelse(resilience_raw == 0 & individual_raw > 0, NA, resilience_raw)
  )

############# 3. Create log-transformed variables #############

df <- df %>%
  mutate(
    log_individual  = log1p(individual_raw),
    log_household   = log1p(household_raw),
    log_community   = log1p(community_raw),
    log_society     = log1p(society_raw),
    log_resilience  = log1p(resilience_raw)
  )

############# 4. Save the fully corrected dataset #############

write_csv(df, "eu_filtered_data_corrected_Lloyds.csv")

### SCRIPT 2 LRC B1 data management ###
# Load necessary libraries
library(readr)
library(dplyr)
library(tidyr)

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# Load Lloyds EU dataset
eu_data <- read_csv("eu_filtered_data_corrected_Lloyds.csv")

setwd("X:/Ioannis/JRC/E6/resilience/data")
# Load JRC B1 datasets
b1_data <- read_csv("B1_2021_2023.csv")

b1_data <- b1_data %>%
  mutate(country_name = ifelse(country_name == "Czechia", "Czech Republic", country_name))

# Standardize column names (make lowercase for consistency)
colnames(eu_data) <- tolower(colnames(eu_data))
colnames(b1_data) <- tolower(colnames(b1_data))

# Pivot B1 data so that each 'area' becomes a column with 'value_imputed' values
b1_wide <- b1_data %>%
  select(country_name, year, area, value_imputed) %>%
  group_by(country_name, year, area) %>%
  summarise(value_imputed = mean(value_imputed, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = area, values_from = value_imputed)

# Merge with the EU dataset with JRC B1 by country_name and year
Lloyds_B1_merged_data <- eu_data %>%
  left_join(b1_wide, by = c("country_name", "year"))

setwd("X:/Ioannis/JRC/E6/resilience/intermediate")
# Save the dataset
write_csv(Lloyds_B1_merged_data, "Lloyds_B1_data.csv")

### SCRIPT 3 V-Dem data management ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/data")

# load required packages #
library(dplyr)
library(readxl)
library(readr)
library(tidyr)

# Read the CSV file
V_dem <- read.csv("V-Dem-CY-Full+Others-v14.csv", stringsAsFactors = FALSE)

V_dem <- V_dem %>%
  mutate(country_name = ifelse(country_name == "Czechia", "Czech Republic", country_name))

# select columns 
V_dem_variables <- V_dem %>%
  select(country_name, year, v2x_rule, v2x_corr, v2x_accountability, v2x_civlib, v2xdd_i_ci, v2xcs_ccsi, v2x_freexp)

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# Load the EU country names from the Excel file
eu_countries <- read_excel("EU_countries.xlsx")

# Inspect the EU country column
eu_country_list <- eu_countries$EU_Country

# Filter the main dataset for EU countries
V_dem_EU <- V_dem_variables %>% filter(country_name %in% eu_country_list)

# Filter for years 2021 and 2023
V_Dem_2021_2023 <- V_dem_EU  %>% 
  filter(year %in% c(2021, 2023))  

write_csv(V_Dem_2021_2023, "V_Dem_2021_2023.csv")

# Load Lloyds Lloyds EU dataset with JRC B1 
Lloyds_B1_data <- read_csv("Lloyds_B1_data.csv")

# merge Lloyds B1 with V-dem data
Lloyds_B1_VDEM <- Lloyds_B1_data %>%
  left_join(V_Dem_2021_2023, by = c("country_name", "year"))

write_csv(Lloyds_B1_VDEM, "Lloyds_B1_VDEM_data.csv")

### SCRIPT 4 WGI data management ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/data")

# load required packages #
library(dplyr)
library(readxl)
library(readr)
library(tidyr)

# Read the CSV file
wgi <- read_excel("wgidataset.xlsx")

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# Load the EU country names from the Excel file
eu_countries <- read_excel("EU_countries.xlsx")

# Inspect the EU country column
eu_country_list <- eu_countries$EU_Country

# Filter the main dataset for EU countries
wgi_EU <- wgi %>% filter(country_name %in% eu_country_list)

# Filter for years 2021 and 2023
wgi_2021_2023 <- wgi_EU  %>% 
  filter(year %in% c(2021, 2023))  

wgi_20212023 <- wgi_2021_2023 %>%
  select(country_name, year, indicator, estimate)

write.csv(wgi_20212023, "wgi_2021_2023.csv")

filtered_wgi <- wgi_20212023 %>%
  filter(indicator %in% c("ge", "pv", "rq"))

# Step 4: (Optional) Save the filtered data
write_csv(filtered_wgi, "wgi_filtered_ge_pv_rq.csv")

# Pivot data so that each 'area' becomes a column with 'value_imputed' values
wgi_wide <- filtered_wgi %>%
  select(country_name, year, indicator, estimate) %>%
  group_by(country_name, year, indicator) %>%
  pivot_wider(names_from = indicator, values_from = estimate)

Lloyds_B1_VDEM <- read.csv("Lloyds_B1_VDEM_data.csv", stringsAsFactors = FALSE)

# Step 4: Merge with the EU dataset by country_name and year
Lloyds_B1_VDEM_wgi <- Lloyds_B1_VDEM %>%
  left_join(wgi_wide, by = c("country_name", "year"))

write_csv(Lloyds_B1_VDEM_wgi, "Lloyds_B1_VDEM_wgi_data.csv")

### SCRIPT 5 ACLED data management ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/data")

# load required packages #
library(dplyr)
library(readxl)
library(readr)
library(tidyr)

# Read the CSV file
ACLED <- read.csv("ACLED_2021-01-01-2023-12-31-Europe.csv", stringsAsFactors = FALSE)

# select columns 
ACLED_variables <- ACLED %>%
  select(country, year, event_type)

ACLED_variables <- ACLED_variables %>% 
  rename(country_name = country)

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# Load the EU country names from the Excel file
eu_countries <- read_excel("EU_countries.xlsx")

# Inspect the EU country column
eu_country_list <- eu_countries$EU_Country

# Filter the main dataset for EU countries
ACLED_EU <- ACLED_variables %>% filter(country_name %in% eu_country_list)

# Filter for years 2021 and 2023
ACLED_2021_2023 <- ACLED_EU  %>% 
  filter(year %in% c(2021, 2023))  

write_csv(ACLED_2021_2023, "ACLED_2021_2023.csv")

# Group by country, year, and event_type and count occurrences
event_counts <- ACLED_2021_2023 %>%
  group_by(country_name, year, event_type) %>%
  summarise(count = n(), .groups = "drop")

# Save to file
write_csv(event_counts, "acled_event_counts_per_country_year.csv")

# Step 4: Pivot wider — each event_type becomes a separate column
acled_wide <- event_counts %>%
  pivot_wider(names_from = event_type, values_from = count, values_fill = 0)

Lloyds_B1_VDEM_wgi <- read.csv("Lloyds_B1_VDEM_wgi_data.csv", stringsAsFactors = FALSE)

# Step 5: Merge with main matrix on country_name and year
final_matrix <- Lloyds_B1_VDEM_wgi %>%
  left_join(acled_wide, by = c("country_name", "year"))

# Step 6: Save the final dataset
write_csv(final_matrix, "final_model_matrix.csv")

### SCRIPT 6 individual-level variables transformations ###
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# ============================================================
# Load packages & data
# ============================================================
library(dplyr)
library(readr)

df <- read_csv("final_model_matrix.csv")

# ============================================================
# Preserve raw variables
# ============================================================
df <- df %>%
  mutate(
    urbanicity_raw           = urbanicity,
    income_5_raw             = income_5,
    education_raw            = education,
    emp_2010_raw             = emp_2010,
    householdsize_raw        = householdsize,
    gender_raw               = gender,
    age_raw                  = age,
    childreninhousehold_raw  = childreninhousehold,
    experienced_disaster_raw = experienced_disaster
  )

# ============================================================
# TRANSFORMED VARIABLES (clean, simple labels)
# ============================================================

# ---------------- urbanicity (ordered) ----------------
df <- df %>%
  mutate(
    urbanicity = na_if(urbanicity_raw, 9),
    urbanicity = factor(
      urbanicity,
      levels = c(1, 2, 3),
      labels = c("Rural",
                 "Small town",
                 "Large city"),
      ordered = TRUE
    )
  )

# ---------------- income_5 (quintiles) ----------------
df <- df %>%
  mutate(
    income_5 = factor(
      income_5_raw,
      levels = 1:5,
      labels = c("Q1 lowest",
                 "Q2",
                 "Q3",
                 "Q4",
                 "Q5 highest"),
      ordered = TRUE
    )
  )

# ---------------- education (ordered) ----------------
df <- df %>%
  mutate(
    education = na_if(education_raw, 9),
    education = factor(
      education,
      levels = c(1, 2, 3),
      labels = c("Primary",
                 "Secondary",
                 "Tertiary"),
      ordered = TRUE
    )
  )

# ---------------- employment_status ----------------
df <- df %>%
  mutate(
    employment_status = case_when(
      emp_2010_raw %in% c(1, 2) ~ "Full-time employed",
      emp_2010_raw %in% c(3, 5) ~ "Part-time employed",
      emp_2010_raw == 4         ~ "Unemployed",
      emp_2010_raw == 6         ~ "Out of workforce",
      TRUE                      ~ NA_character_
    ),
    employment_status = factor(
      employment_status,
      levels = c("Full-time employed",
                 "Part-time employed",
                 "Unemployed",
                 "Out of workforce")
    )
  )

# ---------------- householdsize (ordered) ----------------
df <- df %>%
  mutate(
    householdsize = na_if(householdsize_raw, 99),
    householdsize = factor(
      householdsize,
      levels = 1:4,
      labels = c("1-2 people",
                 "3-4 people",
                 "5-9 people",
                 "10+ people"),
      ordered = TRUE
    )
  )

# ---------------- gender (nominal) ----------------
df <- df %>%
  mutate(
    gender = case_when(
      gender_raw == 1 ~ "Male",
      gender_raw == 2 ~ "Female",
      TRUE            ~ NA_character_
    ),
    gender = factor(gender,
                    levels = c("Male", "Female"))
  )

# ---------------- age ----------------
df <- df %>%
  mutate(
    age = as.numeric(age_raw),
    age_c = age - mean(age, na.rm = TRUE)
  )

# ---------------- children count ----------------
df <- df %>%
  mutate(
    children_count = ifelse(childreninhousehold_raw == 99,
                            NA_real_,
                            childreninhousehold_raw),
    children_cat = factor(
      children_count,
      levels = 0:5,
      labels = c("0", "1", "2", "3", "4", "5+"),
      ordered = TRUE
    )
  )

# ---------------- experienced_disaster ----------------
df <- df %>%
  mutate(
    experienced_disaster = case_when(
      experienced_disaster_raw == 1 ~ 1,
      experienced_disaster_raw == 2 ~ 0,
      experienced_disaster_raw %in% c(98, 99) ~ NA_real_,
      TRUE ~ NA_real_
    ),
    experienced_disaster = as.numeric(experienced_disaster),
    experienced_disaster_factor = factor(
      experienced_disaster,
      levels = c(0, 1),
      labels = c("No", "Yes")
    )
  )


# ============================================================
# Eurostat population (wide -> long) & harmonise names
# ============================================================

pop <- read_excel("EU_population.xlsx", sheet = 1) %>%
  # TIME = country name in the Excel
  rename(country_name = TIME) %>%
  # Harmonise Czechia -> Czech Republic to match your df
  mutate(
    country_name = if_else(country_name == "Czechia", 
                           "Czech Republic", 
                           country_name)
  ) %>%
  # Turn 2021 / 2023 columns into long format
  tidyr::pivot_longer(
    cols = c(`2021`, `2023`),
    names_to = "year",
    values_to = "population_total"
  ) %>%
  mutate(
    year = as.integer(year),
    population_total = as.numeric(population_total)
  )

# Ensure year in df is integer (works whether it's numeric or character)
df <- df %>%
  mutate(year = as.integer(year))

# ============================================================
# Join population into main dataset
# ============================================================
df <- df %>%
  left_join(pop, by = c("country_name", "year"))

write.csv(df, "final_model_matrix_cleaned.csv")

### SCRIPT 7 country-level variables tranformation ###
########################################################
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)

# Step 1: Load and prepare data
df <- read_csv("final_model_matrix_cleaned.csv")

### create rule of law index from V-Dem variables ###
# Reverse corruption index
df <- df %>%
  mutate(
    v2x_corr_rev = 1 - v2x_corr
  )

# Compute clean rule-of-law index (excluding v2xdd_i_ci)
df <- df %>%
  mutate(
    ruleoflaw_index = rowMeans(
      select(., 
             v2x_rule,
             v2x_corr_rev,
             v2x_accountability,
             v2x_civlib,
             v2xcs_ccsi,
             v2x_freexp),
      na.rm = TRUE
    ),
    ruleoflaw_index = ifelse(is.nan(ruleoflaw_index), NA, ruleoflaw_index)
  )

### creating the ACLED index with severity weights ###
df <- df %>%
  mutate(
    acled_index_weighted =
      3 * (`Battles` +
             `Explosions/Remote violence` +
             `Violence against civilians`) +
      2 * (`Riots`) +
      1 * (`Protests` +
             `Strategic developments`)
  )

### creation of JRC B1 composite indicators for capacities ###
# DIGITAL capacity
df$Digital_Capacity <- rowMeans(
  df[, c("D1.C.", "D2.C.", "D3.C.", "D4.C.")],
  na.rm = TRUE
)

# GREEN capacity
df$Green_Capacity <- rowMeans(
  df[, c("G1.C.", "G2.C.", "G3.C.")],
  na.rm = TRUE
)

# GEOPOLITICAL capacity
df$Geopolitical_Capacity <- rowMeans(
  df[, c("GP1.C.", "GP2.C.", "GP3.C.", "GP4.C.")],
  na.rm = TRUE
)

# SOCIOECONOMIC capacity
df$Socioeconomic_Capacity <- rowMeans(
  df[, c("SE1.C.", "SE2.C.", "SE3.C.")],
  na.rm = TRUE
)

## Construct the Structural Capacity Index
##    (simple mean of the 5 macro indicators)
## -------------------------------------------------
capacity_vars <- c(
  "ruleoflaw_index",
  "Digital_Capacity",
  "Green_Capacity",
  "Geopolitical_Capacity",
  "Socioeconomic_Capacity"
)

df_capacity <- df %>%
  mutate(
    capacity_index = rowMeans(dplyr::select(., all_of(capacity_vars)),
                              na.rm = TRUE)
  )

## -------------------------------------------------
## Construct the Pure Violence Index
##    = Battles + Violence against civilians + Explosions/Remote violence
## -------------------------------------------------
df_violence <- df_capacity %>%
  mutate(
    pure_violence_raw =
      Battles +
      `Violence against civilians` +
      `Explosions/Remote violence`
  )

### create pure violence per population ###
df_violence_capita <- df_violence %>%
  mutate(
    pure_violence_per_million =
      pure_violence_raw / (population_total / 1e6)
  )

############################################################
# 7. Log-transform and standardize per-capita pure violence
############################################################
df_violence_log_z <- df_violence_capita %>%
  mutate(
    log_pure_viol_pc = log1p(pure_violence_per_million),
    z_pure_viol_pc   = as.numeric(scale(log_pure_viol_pc))
  )

write.csv(df_violence_log_z, "matrix_ready_fitting.csv")

### SCRIPT 8 LME random intercepts model ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)

df <- read_csv("matrix_ready_fitting.csv")

# Urbanicity
tmp <- addNA(as.factor(df$urbanicity))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$urbanicity <- tmp

# Household size
tmp <- addNA(as.factor(df$householdsize))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$householdsize <- tmp

# Education
tmp <- addNA(as.factor(df$education))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$education <- tmp

# Experienced disaster factor
tmp <- addNA(as.factor(df$experienced_disaster_factor))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$experienced_disaster_factor <- tmp

### model general resilience ###
df_resilience <- df %>%
  filter(!is.na(log_resilience))

mod_lme_resilience <- lme( 
  fixed = log_resilience ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ 1 | country_name,
  data   = df_resilience, 
  method = "REML"
)

summary(mod_lme_resilience)

### model individual resilience ###
df_individual <- df %>%
  filter(!is.na(log_individual))

mod_lme_individual <- lme( 
  fixed = log_individual ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ 1 | country_name,
  data   = df_individual, 
  method = "REML"
)

summary(mod_lme_individual)

### model household resilience ###
df_household <- df %>%
  filter(!is.na(log_household))

mod_lme_household <- lme( 
  fixed = log_household ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ 1 | country_name,
  data   = df_household, 
  method = "REML"
)

summary(mod_lme_household)

### model community resilience ###
df_community <- df %>%
  filter(!is.na(log_community))

mod_lme_community <- lme( 
  fixed = log_community ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ 1 | country_name,
  data   = df_community, 
  method = "REML"
)

summary(mod_lme_community)

### model society resilience ###
df_society <- df %>%
  filter(!is.na(log_society))

mod_lme_society <- lme( 
  fixed = log_society ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ 1 | country_name,
  data   = df_society, 
  method = "REML"
)

summary(mod_lme_society)

### SCRIPT 9 LME random slopes model ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)

df <- read_csv("matrix_ready_fitting.csv")

# Urbanicity
tmp <- addNA(as.factor(df$urbanicity))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$urbanicity <- tmp

# Household size
tmp <- addNA(as.factor(df$householdsize))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$householdsize <- tmp

# Education
tmp <- addNA(as.factor(df$education))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$education <- tmp

# Experienced disaster factor
tmp <- addNA(as.factor(df$experienced_disaster_factor))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$experienced_disaster_factor <- tmp

### model general resilience ###
df_resilience <- df %>%
  filter(!is.na(log_resilience))

mod_lme_resilience_rs <- lme(
  fixed = log_resilience ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ age + education + capacity_index | country_name,
  data = df_resilience,
  method = "REML",
  control = lmeControl(opt = "optim")
)

summary(mod_lme_resilience_rs)

### model individual resilience ###
df_individual <- df %>%
  filter(!is.na(log_individual))

mod_lme_individual_rs <- lme(
  fixed = log_individual ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ age + education + capacity_index | country_name,
  data = df_individual,
  method = "REML",
  control = lmeControl(opt = "optim")
)

summary(mod_lme_individual_rs)

### model household resilience ###
df_household <- df %>%
  filter(!is.na(log_household))

mod_lme_household_rs <- lme(
  fixed = log_household ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ age + education + capacity_index | country_name,
  data = df_household,
  method = "REML",
  control = lmeControl(opt = "optim")
)

summary(mod_lme_household_rs)

### model community resilience ###
df_community <- df %>%
  filter(!is.na(log_community))

mod_lme_community_rs <- lme(
  fixed = log_community ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ age + education + capacity_index | country_name,
  data = df_community,
  method = "REML",
  control = lmeControl(opt = "optim")
)

summary(mod_lme_community_rs)

### model society resilience ###
df_society <- df %>%
  filter(!is.na(log_society))

mod_lme_society_rs <- lme(
  fixed = log_society ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ age + education + capacity_index | country_name,
  data = df_society,
  method = "REML",
  control = lmeControl(opt = "optim")
)

summary(mod_lme_society_rs)

library(dplyr)
library(tibble)
library(ggplot2)
library(tidyr)

# Random effects (country-specific deviations)
re_res <- ranef(mod_lme_resilience_rs) %>%
  tibble::rownames_to_column("country_name")

# Fixed effects (global coefficients)
fe_res <- fixef(mod_lme_resilience_rs)
fe_res

# Build country-specific slope for age: fixed + random deviation
age_slopes <- re_res %>%
  select(country_name, age) %>%
  mutate(
    slope_age = fe_res["age"] + age
  ) %>%
  arrange(slope_age)

library(ggplot2)

# Plot: age slopes by country
ggplot(age_slopes,
       aes(x = reorder(country_name, slope_age),
           y = slope_age)) +
  geom_point(size = 3) +
  geom_hline(yintercept = fe_res["age"], linetype = "dashed") +
  coord_flip() +
  labs(
    title = "Country-specific age slopes (general resilience)",
    subtitle = "Fixed effect (dashed line) + country-level deviations",
    x = "Country",
    y = "Slope of age on log-resilience"
  ) +
  theme_minimal(base_size = 13)

### education random slopes ###
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Build long data with country-specific slopes
edu_slopes <- re_res %>%
  select(country_name, educationSecondary, educationTertiary) %>%
  mutate(
    slope_secondary = fe_res["educationSecondary"] + educationSecondary,
    slope_tertiary  = fe_res["educationTertiary"]  + educationTertiary
  ) %>%
  pivot_longer(
    cols = c(slope_secondary, slope_tertiary),
    names_to = "Level",
    values_to = "Slope"
  ) %>%
  mutate(
    Level = dplyr::recode(
      Level,
      "slope_secondary" = "Secondary vs baseline",
      "slope_tertiary"  = "Tertiary vs baseline"
    ),
    # make a facet-specific country id so each panel can have its own order
    country_facet = paste(country_name, Level, sep = "__")
  ) %>%
  group_by(Level) %>%
  arrange(Slope, .by_group = TRUE) %>%
  mutate(
    country_facet = factor(country_facet, levels = unique(country_facet))
  ) %>%
  ungroup()

# 2. Fixed-effect lines for each facet
fe_line <- tibble::tibble(
  Level = c("Secondary vs baseline", "Tertiary vs baseline"),
  fe    = c(fe_res["educationSecondary"], fe_res["educationTertiary"])
)

# 3. Plot with facet-specific ordering and cleaned labels
ggplot(
  edu_slopes,
  aes(x = country_facet, y = Slope)
) +
  geom_point(size = 2.5, colour = "grey40") +
  geom_hline(
    data = fe_line,
    aes(yintercept = fe),
    linetype = "dashed",
    colour  = "red",
    linewidth = 1
  ) +
  coord_flip() +
  facet_wrap(~ Level, scales = "free", ncol = 2) +
  scale_y_continuous(expand = expansion(mult = 0.05)) +
  # strip the "__Level" part from the axis labels
  scale_x_discrete(labels = function(x) sub("__.*$", "", x)) +
  labs(
    title    = "Country-specific education slopes (general resilience)",
    subtitle = "Fixed effect (red dashed line) + country-level deviations",
    x = "Country",
    y = "Slope (education effect on log-resilience)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank()
  )

### capacity random slopes ###
capacity_dev <- re_res %>%
  select(country_name, capacity_index) %>%
  rename(random_capacity = capacity_index) %>%
  arrange(random_capacity)

ggplot(capacity_dev,
       aes(x = reorder(country_name, random_capacity),
           y = random_capacity)) +
  geom_point(size = 2.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  coord_flip() +
  labs(
    title    = "Country-level random slopes for capacity index",
    subtitle = "Random deviations from global capacity–resilience slope",
    x = "Country",
    y = "Random effect (slope deviation)"
  ) +
  theme_minimal(base_size = 13)

### SCRIPT 10 GAMM model ###
# Install required packages
library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)
library(mgcv)

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# Step 1: Load and prepare data
df <- read_csv("matrix_ready_fitting.csv")

# Urbanicity
tmp <- addNA(as.factor(df$urbanicity))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$urbanicity <- tmp

# Household size
tmp <- addNA(as.factor(df$householdsize))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$householdsize <- tmp

# Education
tmp <- addNA(as.factor(df$education))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$education <- tmp

# Experienced disaster factor
tmp <- addNA(as.factor(df$experienced_disaster_factor))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$experienced_disaster_factor <- tmp

### model general resilience ###
df_resilience <- df %>%
  filter(!is.na(log_resilience))

### GAMM general resilience ###
mod_gamm_resilience <- gamm(
  log_resilience ~ 
    # smooth terms for continuous variables
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    # children: keep linear (can be s(childreninhousehold, k=6) if you prefer)
    childreninhousehold +
    
    # categorical / ordinal predictors as linear effects
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  
  random = list(country_name = ~ 1),
  data   = df_resilience,
  family = gaussian(),
  method = "REML"
)

summary(mod_gamm_resilience$gam)

# Extract AIC, BIC, logLik for the mixed-effects part
AIC(mod_gamm_resilience$lme)
BIC(mod_gamm_resilience$lme)
logLik(mod_gamm_resilience$lme)

AIC(mod_gamm_resilience$gam)
BIC(mod_gamm_resilience$gam)
logLik(mod_gamm_resilience$gam)

### model at the individual level ###
df_individual <- df %>%
  filter(!is.na(log_individual))

### GAMM individual resilience ###
mod_gamm_individual <- gamm(
  log_individual ~ 
    # smooth terms for continuous variables
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    # children: keep linear (can be s(childreninhousehold, k=6) if you prefer)
    childreninhousehold +
    
    # categorical / ordinal predictors as linear effects
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  
  random = list(country_name = ~ 1),
  data   = df_individual,
  family = gaussian(),
  method = "REML"
)

summary(mod_gamm_individual$gam)

### model at the household level ###
df_household <- df %>%
  filter(!is.na(log_household))

### GAMM household resilience ###
mod_gamm_household <- gamm(
  log_household ~ 
    # smooth terms for continuous variables
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    # children: keep linear (can be s(childreninhousehold, k=6) if you prefer)
    childreninhousehold +
    
    # categorical / ordinal predictors as linear effects
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  
  random = list(country_name = ~ 1),
  data   = df_household,
  family = gaussian(),
  method = "REML"
)

summary(mod_gamm_household$gam)

### model at community level ###
df_community <- df %>%
  filter(!is.na(log_community))

### GAMM community resilience ###
mod_gamm_community <- gamm(
  log_community ~ 
    # smooth terms for continuous variables
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    # children: keep linear (can be s(childreninhousehold, k=6) if you prefer)
    childreninhousehold +
    
    # categorical / ordinal predictors as linear effects
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  
  random = list(country_name = ~ 1),
  data   = df_community,
  family = gaussian(),
  method = "REML"
)

summary(mod_gamm_community$gam)

### model at society level ###
df_society <- df %>%
  filter(!is.na(log_society))

### model at the society level ###
mod_gamm_society <- gamm(
  log_society ~ 
    # smooth terms for continuous variables
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    # children: keep linear (can be s(childreninhousehold, k=6) if you prefer)
    childreninhousehold +
    
    # categorical / ordinal predictors as linear effects
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  
  random = list(country_name = ~ 1),
  data   = df_society,
  family = gaussian(),
  method = "REML"
)

summary(mod_gamm_society$gam)

#### plot smooth curves ####
############################################################
#   PLOT SMOOTH TERMS FROM GAMM (GENERAL RESILIENCE)
############################################################
library(mgcv)

# extract the GAM component from the gamm object
gam_res <- mod_gamm_resilience$gam

############################################################
## 0. Packages
############################################################

# Install once if needed:
# install.packages("mgcv")
# install.packages("gratia")
# install.packages("ggplot2")

library(mgcv)
library(gratia)
library(ggplot2)

############################################################
## 1. Fit the GAMM (your model)
##    - Skip this block if you already have mod_gamm_resilience
############################################################

# Example: assumes df_resilience already in memory
# and has variables:
#   log_resilience, age, pure_violence_per_million,
#   capacity_index, childreninhousehold,
#   urbanicity, income_5, education, employment_status,
#   householdsize, gender, experienced_disaster_factor, country_name

mod_gamm_resilience <- gamm(
  log_resilience ~ 
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    childreninhousehold +
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  random = list(country_name = ~ 1),
  data   = df_resilience,
  family = gaussian(),
  method = "REML"
)

############################################################
## 2. Extract the GAM part
############################################################

gam_res <- mod_gamm_resilience$gam

# Optional: check smooth names so we know what to select
print(smooths(gam_res))
# You should see something like:
# "s(age)", "s(pure_violence_per_million)", "s(capacity_index)"

############################################################
## 3. Draw smooths with gratia (ggplot-based)
############################################################

library(mgcv)
library(gratia)
library(ggplot2)
library(patchwork)   # install.packages("patchwork") if needed

############################################################
## Packages
############################################################
library(mgcv)
library(gratia)
library(ggplot2)
library(gridExtra)   # for grid.arrange()

############################################################
## Extract gam from your fitted GAMM
############################################################
gam_res <- mod_gamm_resilience$gam

# (Optional) check smooth names
print(smooths(gam_res))
# should list: "s(age)", "s(pure_violence_per_million)", "s(capacity_index)"

############################################################
## Draw each smooth separately and fix labels
############################################################

# 1. Age
p_age <- draw(
  gam_res,
  select    = "s(age)",
  residuals = FALSE,
  scales    = "free",
  n         = 200
) +
  labs(
    x = "age",
    y = "Partial effect"
  ) +
  theme_bw(base_size = 13)

# 2. Violence (rename x-axis)
p_violence <- draw(
  gam_res,
  select    = "s(pure_violence_per_million)",
  residuals = FALSE,
  scales    = "free",
  n         = 200
) +
  labs(
    x = "Violence",
    y = "Partial effect"
  ) +
  theme_bw(base_size = 13)

# 3. Capacity (harmonise y-axis label)
p_capacity <- draw(
  gam_res,
  select    = "s(capacity_index)",
  residuals = FALSE,
  scales    = "free",
  n         = 200
) +
  labs(
    x = "capacity_index",
    y = "Partial effect"
  ) +
  theme_bw(base_size = 13)

############################################################
## Combine plots: top row age & violence, bottom row capacity
############################################################

# Layout matrix:
# [1 2]
# [3 3]   -> capacity spans the full second row
layout_mat <- rbind(c(1, 2),
                    c(3, 3))
library(gridExtra)
combined <- grid.arrange(
  p_age, p_violence, p_capacity,
  layout_matrix = layout_mat
)

############################################################
## Save combined figure
############################################################

# Save to PNG
ggsave(
  filename = "gamm_resilience_smooths_custom.png",
  plot     = combined,
  width    = 9,
  height   = 5,
  dpi      = 300
)

# If you prefer PDF:
# ggsave("gamm_resilience_smooths_custom.pdf", combined, width = 9, height = 5)

############################################################
## SETUP
############################################################

# Install once if needed:
# install.packages("mgcv")
# install.packages("gratia")
# install.packages("ggplot2")
# install.packages("gridExtra")
# install.packages("patchwork")
# install.packages("nlme")
# install.packages("lattice")

library(mgcv)
library(gratia)
library(ggplot2)
library(gridExtra)
library(patchwork)
library(nlme)
library(lattice)

# If not already done:
# gam_res <- mod_gamm_resilience$gam

# Base profile: one real row from the data
base_row <- df_resilience %>%
  select(-log_resilience) %>%  # drop response
  slice(1)                     # you can change 1 to some other row if you prefer


# Sequences for age and capacity
age_seq <- seq(
  min(df_resilience$age, na.rm = TRUE),
  max(df_resilience$age, na.rm = TRUE),
  length.out = 80
)

cap_seq <- seq(
  min(df_resilience$capacity_index, na.rm = TRUE),
  max(df_resilience$capacity_index, na.rm = TRUE),
  length.out = 80
)

# Grid of (age, capacity)
grid_age_cap <- expand.grid(
  age            = age_seq,
  capacity_index = cap_seq
)

# Replicate base_row to match grid size
new_age_cap <- base_row[rep(1, nrow(grid_age_cap)), ]

# Overwrite age and capacity in the replicated base_row
new_age_cap$age            <- grid_age_cap$age
new_age_cap$capacity_index <- grid_age_cap$capacity_index

# Optionally set violence & children to typical values
new_age_cap$pure_violence_per_million <- median(df_resilience$pure_violence_per_million, na.rm = TRUE)
new_age_cap$childreninhousehold       <- 0

# Predict
new_age_cap$pred <- predict(gam_res, newdata = new_age_cap, type = "response")

# Plot
p_age_cap <- ggplot(new_age_cap, aes(x = age, y = capacity_index, fill = pred)) +
  geom_raster() +
  geom_contour(aes(z = pred), colour = "white", alpha = 0.6) +
  scale_fill_viridis_c(name = "Predicted\nlog-resilience") +
  labs(
    x = "Age",
    y = "Capacity index",
    title = "Response surface: Age × Capacity index"
  ) +
  theme_bw(base_size = 12)

p_age_cap

### violence capacity ###
viol_seq <- seq(
  min(df_resilience$pure_violence_per_million, na.rm = TRUE),
  max(df_resilience$pure_violence_per_million, na.rm = TRUE),
  length.out = 80
)

cap_seq <- seq(
  min(df_resilience$capacity_index, na.rm = TRUE),
  max(df_resilience$capacity_index, na.rm = TRUE),
  length.out = 80
)

grid_viol_cap <- expand.grid(
  pure_violence_per_million = viol_seq,
  capacity_index            = cap_seq
)

new_viol_cap <- base_row[rep(1, nrow(grid_viol_cap)), ]

new_viol_cap$pure_violence_per_million <- grid_viol_cap$pure_violence_per_million
new_viol_cap$capacity_index            <- grid_viol_cap$capacity_index

# Fix age & children to typical values if you like
new_viol_cap$age                  <- median(df_resilience$age, na.rm = TRUE)
new_viol_cap$childreninhousehold  <- 0

new_viol_cap$pred <- predict(gam_res, newdata = new_viol_cap, type = "response")

p_viol_cap <- ggplot(new_viol_cap, aes(x = pure_violence_per_million, y = capacity_index, fill = pred)) +
  geom_raster() +
  geom_contour(aes(z = pred), colour = "white", alpha = 0.6) +
  scale_fill_viridis_c(name = "Predicted\nlog-resilience") +
  labs(
    x = "Violence",
    y = "Capacity index",
    title = "Response surface: Violence × Capacity index"
  ) +
  theme_bw(base_size = 12)

p_viol_cap

### age violence ###
age_seq <- seq(
  min(df_resilience$age, na.rm = TRUE),
  max(df_resilience$age, na.rm = TRUE),
  length.out = 80
)

viol_seq <- seq(
  min(df_resilience$pure_violence_per_million, na.rm = TRUE),
  max(df_resilience$pure_violence_per_million, na.rm = TRUE),
  length.out = 80
)

grid_age_viol <- expand.grid(
  age                       = age_seq,
  pure_violence_per_million = viol_seq
)

new_age_viol <- base_row[rep(1, nrow(grid_age_viol)), ]

new_age_viol$age                       <- grid_age_viol$age
new_age_viol$pure_violence_per_million <- grid_age_viol$pure_violence_per_million

# Fix capacity & children to typical values if desired
new_age_viol$capacity_index      <- median(df_resilience$capacity_index, na.rm = TRUE)
new_age_viol$childreninhousehold <- 0

new_age_viol$pred <- predict(gam_res, newdata = new_age_viol, type = "response")

p_age_viol <- ggplot(new_age_viol, aes(x = age, y = pure_violence_per_million, fill = pred)) +
  geom_raster() +
  geom_contour(aes(z = pred), colour = "white", alpha = 0.6) +
  scale_fill_viridis_c(name = "Predicted\nlog-resilience") +
  labs(
    x = "Age",
    y = "Violence",
    title = "Response surface: Age × Violence"
  ) +
  theme_bw(base_size = 12)

p_age_viol

### SCRIPT 11 maps ###
### =========================================================
### EU Resilience Maps — 2021 & 2023 (using log_resilience)
### =========================================================

getwd()
dir.exists("X:/Ioannis/E6/resilience/intermediate")

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# -------------------------
# 0) Libraries
# -------------------------
library(tidyverse)
library(sf)
library(giscoR)
library(scales)
library(RColorBrewer)

# -------------------------
# 1) INPUT & BASIC CLEANING
# -------------------------
infile <- "matrix_ready_fitting.csv"

# You can also use readr::read_csv(infile) if you prefer
df <- read.csv(infile, check.names = FALSE)

library(dplyr)
library(stringr)

# Look for any rows that look like Luxembourg in ANY form
df_lux_raw <- df %>%
  mutate(country_raw = country_name) %>%
  filter(str_detect(country_raw, regex("lux", ignore_case = TRUE))) %>%
  group_by(country_raw, year) %>%
  summarise(
    n = n(),
    mean_log_res = mean(log_resilience, na.rm = TRUE),
    .groups = "drop"
  )

df_lux_raw


# --- Fix any NA / "" column names just in case ---
cn <- names(df)
bad <- is.na(cn) | cn == ""
if (any(bad)) {
  cn[bad] <- paste0("unnamed_", seq_len(sum(bad)))
  cn <- make.unique(cn)
  names(df) <- cn
}

# (Optional) drop pure index columns if you don't need them
# e.g. Unnamed: 0, ...1
df <- df %>%
  select(-matches("^Unnamed"), -matches("^\\.\\.\\d+"), everything())

# -------------------------
# 2) EU27 LIST & ISO3 MAPPING
# -------------------------
eu27 <- c(
  "Austria","Belgium","Bulgaria","Croatia","Cyprus","Czech Republic","Denmark","Estonia","Finland",
  "France","Germany","Greece","Hungary","Ireland","Italy","Latvia","Lithuania","Luxembourg",
  "Malta","Netherlands","Poland","Portugal","Romania","Slovakia","Slovenia","Spain","Sweden"
)

iso3_map <- c(
  Austria="AUT", Belgium="BEL", Bulgaria="BGR", Croatia="HRV", Cyprus="CYP",
  "Czech Republic"="CZE",
  Denmark="DNK", Estonia="EST", Finland="FIN", France="FRA", Germany="DEU", Greece="GRC",
  Hungary="HUN", Ireland="IRL", Italy="ITA", Latvia="LVA", Lithuania="LTU", Luxembourg="LUX",
  Malta="MLT", Netherlands="NLD", Poland="POL", Portugal="PRT", Romania="ROU", Slovakia="SVK",
  Slovenia="SVN", Spain="ESP", Sweden="SWE"
)

eu_iso3 <- unname(iso3_map)

# -------------------------
# 3) AGGREGATE TO COUNTRY–YEAR (using log_resilience)
#    with robust country-name cleaning (Luxembourg included)
# -------------------------

df_clean <- df %>%
  mutate(
    country_name = trimws(country_name),
    country_name = case_when(
      country_name %in% c("Czechia", "Czech Republic") ~ "Czech Republic",
      country_name %in% c("FR", "FRA", "France")       ~ "France",
      str_detect(country_name, regex("lux", ignore_case = TRUE)) ~ "Luxembourg",
      TRUE ~ country_name
    )
  )

# quick check: how is Luxembourg encoded in the raw data?
df_clean %>%
  filter(str_detect(country_name, "Lux")) %>%
  count(country_name, year)
# This will show you e.g. "Luxembourg  2023  n = ..."

agg <- df_clean %>%
  filter(country_name %in% eu27) %>%
  group_by(country_name, year) %>%
  summarise(
    log_resilience = mean(log_resilience, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    iso3 = trimws(as.character(iso3_map[country_name]))
  )

# extra check: does Luxembourg appear for 2023?
agg %>% filter(country_name == "Luxembourg")

# -------------------------
# 4) MAP DATA (EU ONLY)
# -------------------------
eu_map <- giscoR::gisco_get_countries(year = 2020, resolution = "1") %>%
  st_transform(4326) %>%
  select(ISO3_CODE, NAME_ENGL, geometry) %>%
  mutate(ISO3_CODE = trimws(as.character(ISO3_CODE))) %>%
  filter(ISO3_CODE %in% eu_iso3)

# -------------------------
# 5) JOINS: 2021 & 2023
# -------------------------
d2021 <- agg %>% filter(year == 2021)
d2023 <- agg %>% filter(year == 2023)

m2021 <- eu_map %>%
  left_join(d2021 %>% select(iso3, log_resilience),
            by = c("ISO3_CODE" = "iso3"))

m2023 <- eu_map %>%
  left_join(d2023 %>% select(iso3, log_resilience),
            by = c("ISO3_CODE" = "iso3"))

d2023 <- agg %>% filter(year == 2023)

m2023 <- eu_map %>%
  left_join(d2023 %>% select(iso3, log_resilience),
            by = c("ISO3_CODE" = "iso3"))

# ✅ Check Luxembourg in the map data
m2023 %>%
  st_drop_geometry() %>%
  filter(ISO3_CODE == "LUX")

p2023_lux <- ggplot(
  m2023 %>% filter(ISO3_CODE %in% c("LUX", "BEL", "DEU", "FRA"))
) +
  geom_sf(aes(fill = log_resilience), color = "white", linewidth = 0.4) +
  coord_sf(xlim = c(4.5, 7.5), ylim = c(48.5, 51.0), expand = FALSE) +
  scale_fill_distiller(
    palette   = "YlGnBu", direction = 1,
    name      = "log(resilience)",
    limits    = rng_shared, breaks = brks_shared,
    labels    = scales::number_format(accuracy = 0.01),
    na.value  = "grey90",
    oob       = scales::squish
  ) +
  labs(title = "log(Resilience) – zoom on Luxembourg (2023)") +
  theme_minimal(base_size = 12)

p2023_lux

# -------------------------
# 6) SHARED COLOR SCALE (2021 + 2023)
# -------------------------
rng_shared  <- range(c(m2021$log_resilience, m2023$log_resilience), na.rm = TRUE)
brks_shared <- pretty(rng_shared, n = 7)
geom_sf(aes(fill = log_resilience), color = "white", linewidth = 0.4)

# -------------------------
# 7) PLOTTING FUNCTION
# -------------------------
make_map <- function(sfobj, title_txt) {
  ggplot(sfobj) +
    geom_sf(aes(fill = log_resilience), color = "white", linewidth = 0.2) +
    coord_sf(xlim = c(-25, 45), ylim = c(34, 72), expand = FALSE) +
    scale_fill_distiller(
      palette   = "YlGnBu", direction = 1,
      name      = "log(resilience)",
      limits    = rng_shared, breaks = brks_shared,
      labels    = number_format(accuracy = 0.01),
      na.value  = "grey90",
      oob       = scales::squish
    ) +
    labs(title = title_txt) +
    theme_minimal(base_size = 12) +
    theme(
      panel.background = element_rect(fill = "white", colour = NA),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.grid.major = element_line(colour = "grey90"),
      axis.title = element_blank()
    )
}

p2021 <- make_map(m2021, "log(Resilience) across Europe in 2021")
p2023 <- make_map(m2023, "log(Resilience) across Europe in 2023")

# -------------------------
# 8) SAVE FIGURES
# -------------------------
ggsave("EU_resilience_2021_log.png", p2021, width = 10, height = 7, dpi = 300)
ggsave("EU_resilience_2021_log.pdf",  p2021, width = 10, height = 7)

ggsave("EU_resilience_2023_log_shared.png", p2023, width = 10, height = 7, dpi = 300)
ggsave("EU_resilience_2023_log_shared.pdf",  p2023, width = 10, height = 7)

# -------------------------
# 9) NA CHECK (REAL DATA GAPS)
# -------------------------
na_2021 <- m2021 %>% st_drop_geometry() %>%
  filter(is.na(log_resilience)) %>% pull(ISO3_CODE)
na_2023 <- m2023 %>% st_drop_geometry() %>%
  filter(is.na(log_resilience)) %>% pull(ISO3_CODE)

message("NA on 2021 map: ",
        ifelse(length(na_2021) == 0, "none", paste(na_2021, collapse = ", ")))
message("NA on 2023 map: ",
        ifelse(length(na_2023) == 0, "none", paste(na_2023, collapse = ", ")))

# ============================================
# 2023 – 2021 DIFFERENCE MAP (log_resilience)
# ============================================

library(dplyr)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(sf)

# 1) Compute country-level differences: 2023 - 2021
diff_df <- agg %>%
  filter(year %in% c(2021, 2023)) %>%
  select(country_name, iso3, year, log_resilience) %>%
  tidyr::pivot_wider(
    names_from  = year,
    values_from = log_resilience,
    names_prefix = "y"
  ) %>%
  mutate(
    diff_2023_2021 = y2023 - y2021   # will be NA if 2021 or 2023 missing (e.g. Luxembourg 2021)
  )

# 2) Join to map
m_diff <- eu_map %>%
  left_join(diff_df %>% select(iso3, diff_2023_2021),
            by = c("ISO3_CODE" = "iso3"))

# 3) Symmetric color scale around 0 (diverging palette)
max_abs <- max(abs(m_diff$diff_2023_2021), na.rm = TRUE)
rng_diff <- c(-max_abs, max_abs)
brks_diff <- pretty(rng_diff, n = 7)

# 4) Plot (NO labels inside countries)
p_diff <- ggplot(m_diff) +
  geom_sf(aes(fill = diff_2023_2021), color = "white", linewidth = 0.2) +
  coord_sf(xlim = c(-25, 45), ylim = c(34, 72), expand = FALSE) +
  scale_fill_gradient2(
    low       = "#deebf7",   # light blue (negative values)
    mid       = "#9ecae1",   # medium blue (zero)
    high      = "#08519c",   # dark blue (positive values)
    midpoint  = 0,
    name      = "Δ log(resilience)\n(2023 – 2021)",
    breaks    = brks_diff,
    labels    = scales::number_format(accuracy = 0.01),
    na.value  = "grey90",
    oob       = squish
  ) +
  labs(title = "Change in log(Resilience) across Europe (2023 – 2021)") +
  theme_minimal(base_size = 12) +
  theme(
    panel.background = element_rect(fill = "white", colour = NA),
    plot.background  = element_rect(fill = "white", colour = NA),
    panel.grid.major = element_line(colour = "grey90"),
    axis.title       = element_blank()
  )

# Save plots
ggsave("EU_resilience_change_2023_2021_blue_gradient.png", p_diff,
       width = 10, height = 7, dpi = 300)
ggsave("EU_resilience_change_2023_2021_blue_gradient.pdf", p_diff,
       width = 10, height = 7)

### SCRIPT 12 diagnostics for LME and GAMM ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)

### diagnostics for LME random intercept model ###
df <- read_csv("matrix_ready_fitting.csv")

# Urbanicity
tmp <- addNA(as.factor(df$urbanicity))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$urbanicity <- tmp

# Household size
tmp <- addNA(as.factor(df$householdsize))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$householdsize <- tmp

# Education
tmp <- addNA(as.factor(df$education))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$education <- tmp

# Experienced disaster factor
tmp <- addNA(as.factor(df$experienced_disaster_factor))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$experienced_disaster_factor <- tmp

### model general resilience ###
df_resilience <- df %>%
  filter(!is.na(log_resilience))

mod_lme_resilience <- lme( 
  fixed = log_resilience ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ 1 | country_name,
  data   = df_resilience, 
  method = "REML"
)

summary(mod_lme_resilience)

mod_lme_general <- mod_lme_resilience

# Extract residuals and fitted values
resid_vals  <- resid(mod_lme_general, type = "normalized")
fitted_vals <- fitted(mod_lme_general)

# Plot
plot(fitted_vals, resid_vals,
     xlab = "Fitted values",
     ylab = "Normalized residuals",
     main = "Residuals vs Fitted")
abline(h = 0)

### Normal Q–Q Plot of Residuals → Normality ###
qqnorm(resid_vals)
qqline(resid_vals)

### Formal Normality Test (Large N = interpret cautiously) ###
shapiro.test(sample(resid_vals, 5000))  # subsample due to large N


### Random Effects Distribution (Country Intercepts) ###
# Extract random intercepts
ranef_country <- ranef(mod_lme_general)$country_name[,1]

str(ranef(mod_lme_general))
# Extract the random intercepts as a numeric vector
re_df <- ranef(mod_lme_general)          # data.frame with 27 rows, 1 column
ranef_country <- as.numeric(re_df[,"(Intercept)"])
# or simply:
# ranef_country <- as.numeric(ranef(mod_lme_general)[,"(Intercept)"])

is.numeric(ranef_country)  # should be TRUE
length(ranef_country)      # should be 27

# Histogram
hist(ranef_country,
     breaks = 10,
     main = "Distribution of Country Random Intercepts",
     xlab = "Random intercept (country-level)")

# Q–Q plot
qqnorm(ranef_country,
       main = "Normal Q–Q Plot of Country Random Intercepts")
qqline(ranef_country, lty = 2)


### check for influential observations ###
install.packages("influence.ME")
library(influence.ME)

infl <- influence(mod_lme_general, group = "country_name")

# Cook’s distance by country
plot(infl, which = "cook")

### diagnostics for LME random slopes model ###
# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)

df <- read_csv("matrix_ready_fitting.csv")

# Urbanicity
tmp <- addNA(as.factor(df$urbanicity))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$urbanicity <- tmp

# Household size
tmp <- addNA(as.factor(df$householdsize))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$householdsize <- tmp

# Education
tmp <- addNA(as.factor(df$education))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$education <- tmp

# Experienced disaster factor
tmp <- addNA(as.factor(df$experienced_disaster_factor))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$experienced_disaster_factor <- tmp

### model general resilience ###
df_resilience <- df %>%
  filter(!is.na(log_resilience))

mod_lme_resilience_rs <- lme(
  fixed = log_resilience ~ urbanicity + income_5 + education +
    employment_status + householdsize + gender + age + childreninhousehold +
    experienced_disaster_factor + pure_violence_per_million + capacity_index,
  random = ~ age + education + capacity_index | country_name,
  data = df_resilience,
  method = "REML",
  control = lmeControl(opt = "optim")
)

summary(mod_lme_resilience_rs)

mod_lme_slopes <- mod_lme_resilience_rs

#####################################################
## 1. BASIC RESIDUAL DIAGNOSTICS (RANDOM-SLOPES LME)
#####################################################

# Normalised residuals and fitted values
resid_vals_rs  <- resid(mod_lme_slopes, type = "normalized")
fitted_vals_rs <- fitted(mod_lme_slopes)

## 1a. Residuals vs Fitted
png("RS_Fig_1_residuals_vs_fitted.png", width = 1600, height = 1200, res = 300)
plot(fitted_vals_rs, resid_vals_rs,
     xlab = "Fitted values (random-slopes LME)",
     ylab = "Normalised residuals",
     main = "Residuals vs Fitted – Random-slopes LME")
abline(h = 0, lty = 2)
dev.off()
# Close ALL open graphics devices
while (!is.null(dev.list())) dev.off()

# Make 100% sure residuals are numeric
resid_vals_rs <- as.numeric(resid(mod_lme_slopes, type = "normalized"))

png("RS_Fig_2_qq_residuals.png", width = 1600, height = 1200, res = 300)
plot.new()
qqnorm(resid_vals_rs, main = "Normal Q–Q Plot of Residuals – Random-slopes LME")
qqline(resid_vals_rs, lty = 2)
graphics::dev.off()

## 1b. Normal Q–Q plot of residuals
png("RS_Fig_2_qq_residuals.png", width = 1600, height = 1200, res = 300)
qqnorm(resid_vals_rs,
       main = "Normal Q–Q Plot of Residuals – Random-slopes LME")
qqline(resid_vals_rs, lty = 2)
dev.off()

## 1c. Shapiro–Wilk test on a subsample (diagnostic only)
set.seed(123)
sample_resid_rs <- sample(resid_vals_rs,
                          size = min(5000, length(resid_vals_rs)))
shapiro.test(sample_resid_rs)


#####################################################
## 2. RANDOM EFFECTS: VARIANCE–COVARIANCE SUMMARY
#####################################################

summary(mod_lme_slopes)  # check variances & correlations of random effects

#####################################################
## 3. RANDOM SLOPES DISTRIBUTIONS (per country)
#####################################################

# Extract random effects (data.frame: rows = countries)
re_rs <- ranef(mod_lme_slopes)   # class 'ranef.lme' + data.frame

str(re_rs)   # should show (Intercept), age, education..., capacity_index

# Helper function to make hist + QQ for each random effect
plot_re_effect <- function(vec, name_stub) {
  # Histogram
  png(paste0("RS_Fig_", name_stub, "_hist.png"),
      width = 1600, height = 1200, res = 300)
  hist(vec,
       breaks = 10,
       main = paste("Distribution of Country Random Effects –", name_stub),
       xlab  = paste("Random effect (", name_stub, ")", sep = ""))
  dev.off()
  
  # Q–Q plot
  png(paste0("RS_Fig_", name_stub, "_qq.png"),
      width = 1600, height = 1200, res = 300)
  qqnorm(vec,
         main = paste("Normal Q–Q Plot – Random Effects for", name_stub))
  qqline(vec, lty = 2)
  dev.off()
}

# Intercept
re_intercept <- as.numeric(re_rs[,"(Intercept)"])
plot_re_effect(re_intercept, "intercept")

### diagnostics for GAMM model ###
# Install required packages
library(readr)
library(dplyr)
library(nlme)
library(readxl)
library(tidyr)
library(mgcv)

# Set your working directory if needed
setwd("X:/Ioannis/JRC/E6/resilience/intermediate")

# Step 1: Load and prepare data
df <- read_csv("matrix_ready_fitting.csv")

# Urbanicity
tmp <- addNA(as.factor(df$urbanicity))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$urbanicity <- tmp

# Household size
tmp <- addNA(as.factor(df$householdsize))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$householdsize <- tmp

# Education
tmp <- addNA(as.factor(df$education))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$education <- tmp

# Experienced disaster factor
tmp <- addNA(as.factor(df$experienced_disaster_factor))
levels(tmp)[is.na(levels(tmp))] <- "Missing"
df$experienced_disaster_factor <- tmp

### model general resilience ###
df_resilience <- df %>%
  filter(!is.na(log_resilience))

### GAMM general resilience ###
mod_gamm_resilience <- gamm(
  log_resilience ~ 
    # smooth terms for continuous variables
    s(age, k = 10) +
    s(pure_violence_per_million, k = 10) +
    s(capacity_index, k = 10) +
    # children: keep linear (can be s(childreninhousehold, k=6) if you prefer)
    childreninhousehold +
    
    # categorical / ordinal predictors as linear effects
    urbanicity +
    income_5 +
    education +
    employment_status +
    householdsize +
    gender +
    experienced_disaster_factor,
  
  random = list(country_name = ~ 1),
  data   = df_resilience,
  family = gaussian(),
  method = "REML"
)

summary(mod_gamm_resilience$gam)

gam_resilience <- mod_gamm_resilience

# Pearson residuals
resid_gam  <- as.numeric(residuals(gam_resilience$gam, type = "pearson"))

# Fitted values on response scale
fitted_gam <- as.numeric(predict(gam_resilience$gam, type = "response"))

length(resid_gam); length(fitted_gam)   # should both be ~ 52467

## --- 1a. Residuals vs Fitted ---

png("GAMM_Fig_1_residuals_vs_fitted.png", width = 1600, height = 1200, res = 300)
plot(fitted_gam, resid_gam,
     xlab = "Fitted values (GAMM – gam component)",
     ylab = "Pearson residuals",
     main = "Residuals vs Fitted – GAMM")
abline(h = 0, lty = 2)
dev.off()

## --- 1b. Normal Q–Q plot of residuals ---

png("GAMM_Fig_2_qq_residuals.png", width = 1600, height = 1200, res = 300)
qqnorm(resid_gam,
       main = "Normal Q–Q Plot of Residuals – GAMM")
qqline(resid_gam, lty = 2)
dev.off()

## --- 1c. Shapiro–Wilk on subsample (same logic as before) ---

set.seed(123)
sample_resid_gam <- sample(resid_gam, size = min(5000, length(resid_gam)))
shapiro.test(sample_resid_gam)

### SCRIPT 13 smooth curves ###
# Load required libraries
library(mgcv)
library(gratia)
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)

# Define the continuous smooth terms used in your GAMM
smooth_vars <- c(
  "age", "ruleoflaw_index", "acled_index", "digital_capacity",
  "green_capacity", "geopolitical_capacity", "socioeconomic_capacity"
)

# Function to simulate predictions for one variable at a time
simulate_smooth_effect <- function(varname, model, data, n_points = 100) {
  new_data <- data[1, , drop = FALSE]
  new_data <- new_data[rep(1, n_points), ]
  
  # Vary the target variable across its observed range
  new_data[[varname]] <- seq(min(data[[varname]], na.rm = TRUE),
                             max(data[[varname]], na.rm = TRUE),
                             length.out = n_points)
  
  # Keep factors constant at first level
  factor_vars <- names(Filter(is.factor, data))
  for (f in factor_vars) {
    new_data[[f]] <- factor(levels(data[[f]])[1], levels = levels(data[[f]]))
  }
  
  # Predict and store results
  pred <- predict(model, newdata = new_data, se.fit = TRUE)
  
  tibble(
    variable = varname,
    x = new_data[[varname]],
    y = pred$fit,
    ymin = pred$fit - 2 * pred$se.fit,
    ymax = pred$fit + 2 * pred$se.fit
  )
}

# Run simulation for each variable
sim_results <- map_dfr(
  smooth_vars,
  ~simulate_smooth_effect(.x, model = mod_gamm$gam, data = df)
)

# Plot results in facets
ggplot(sim_results, aes(x = x, y = y)) +
  geom_line(color = "steelblue") +
  geom_ribbon(aes(ymin = ymin, ymax = ymax), alpha = 0.2) +
  facet_wrap(~variable, scales = "free_x") +
  labs(title = "Simulated Partial Effects of Smooth Terms",
       x = "Value", y = "Predicted Log-Resilience Index") +
  theme_minimal()

### SCRIPT 14 surface plots ###
library(tidyverse)
library(ggplot2)

# 1. List of smooth continuous variables from your GAMM
smooth_vars <- c(
  "age", "ruleoflaw_index", "acled_index", "digital_capacity",
  "green_capacity", "geopolitical_capacity", "socioeconomic_capacity"
)

# 2. Generate all unique variable pairs (combinations)
var_pairs <- combn(smooth_vars, 2, simplify = FALSE)

# 3. Select one complete row as a template (used for fixed values)
template <- df[which(complete.cases(df)), ][1, ]

# 4. Function to create and plot one response surface per variable pair
plot_response_surface <- function(var1, var2, model, template, data, grid_n = 50) {
  # Create sequences for both variables
  seq1 <- seq(min(data[[var1]], na.rm = TRUE), max(data[[var1]], na.rm = TRUE), length.out = grid_n)
  seq2 <- seq(min(data[[var2]], na.rm = TRUE), max(data[[var2]], na.rm = TRUE), length.out = grid_n)
  
  # Create a full grid
  grid <- expand.grid(x1 = seq1, x2 = seq2)
  
  # Copy template row across grid
  template_rows <- template[rep(1, nrow(grid)), ]
  
  # Inject varying values into correct columns
  template_rows[[var1]] <- grid$x1
  template_rows[[var2]] <- grid$x2
  
  # Predict
  pred <- predict(model, newdata = template_rows, type = "response")
  
  # Attach predictions for plotting
  grid$pred <- pred
  
  # Plot
  ggplot(grid, aes(x = x1, y = x2, fill = pred)) +
    geom_tile() +
    geom_contour(aes(z = pred), color = "white", alpha = 0.6) +
    scale_fill_viridis_c(option = "C") +
    labs(
      title = paste("Resilience Surface:", var1, "×", var2),
      x = var1,
      y = var2,
      fill = "Predicted\nResilience"
    ) +
    theme_minimal()
}

# 5. Loop through all variable pairs and create plots
plots <- map(var_pairs, ~plot_response_surface(.x[1], .x[2], mod_gamm$gam, template, df))

# Optional: Display first plot to check
print(plots[[1]])

# Optional: Save all plots to PDF
pdf("resilience_surfaces_all_pairs.pdf", width = 8, height = 6)
walk(plots, print)
dev.off()







