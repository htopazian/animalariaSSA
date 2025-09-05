# Tabulate study population and covariate frequency
source("./02_code/data_and_libraries.R")

# load data
dhs_clean_spatial <- readRDS(paste0(path, "01_data/dhs_clean_spatial.rds"))
ISO <- read_csv("01_data/DHS_surveys.csv") # A_select_surveys.R


# categorize animal ownership variables into binaries
categorize <- function(x) case_when(x == 0 ~ 0, x > 0 ~ 1, TRUE ~ x)

dhs_table <- dhs_clean_spatial |>
  mutate(across(34:47, categorize, .names = "{col}_f"))

# add variables for country, year, and survey type
dhs_table <- dhs_table |>
  separate(SurveyId, into = c("country", "year", "surveytype"),
           sep = "(?<=^[A-Z]{2})(?=\\d{4})|(?<=\\d{4})", remove = FALSE) |>
  mutate(year = as.numeric(year))

table(dhs_table$country, useNA = "always")
table(dhs_table$year, useNA = "always")
table(dhs_table$surveytype, useNA = "always")

# check how many surveys are included for each type of analysis
dhs_table |>
  group_by(SurveyId) |>
  summarize(n = n()) # 69

dhs_table |> # no lat / long
  filter(is.na(LONGNUM)) |>
  group_by(SurveyId) |>
  summarize(n = n()) # GM2013DHS, RW2017MIS

# are there any coordinates in these two surveys? No.
dhs_table |> filter(SurveyId %in% c("GM2013DHS", "RW2017MIS")) |>
  filter(!is.na(LATNUM))

dhs_table |> # no RDT strata
  group_by(SurveyId, RDT) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2)

dhs_table |> # no livestock strata
  group_by(SurveyId, livestock) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # MD2011MIS

dhs_table |> # no cattle strata
  group_by(SurveyId, cattle_f) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # MD2011MIS

dhs_table |> # no chickens / poultry strata
  group_by(SurveyId, chickens_poultry_f) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # MD2011MIS

dhs_table |> # no goats strata
  group_by(SurveyId, goats_f) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # MD2011MIS

dhs_table |> # no horses / donkeys / mules strata
  group_by(SurveyId, horses_donkeys_mules_f) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # AO2015DHS (only survey for Angola), BF2021DHS, LB2011MIS, LB2016MIS, LB2022MIS (all surveys for Liberia), MD2011MIS, MW2012MIS, MW2014MIS, RW2010DHS, UG2009MIS

dhs_table |> # no pigs strata
  group_by(SurveyId, pigs_f) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # BF2010DHS, BJ2012DHS, CI2021DHS, GN2021MIS, KE2015MIS, MD2011MIS, ML2012DHS, ML2018DHS, MR2020DHS (only survey for Mauritania), MW2012MIS, MW2014MIS, NG2015MIS, NG2018DHS, NG2021MIS, NI2021MIS, SN2010DHS, TZ2015DHS

dhs_table |> # no sheep strata
  group_by(SurveyId, sheep_f) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  filter(n < 2) # MD2011MIS

dhs_table |> # no vector strata
  group_by(SurveyId, vector) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  mutate(strata = n()) |>
  filter(strata < 2) # GM2013DHS, RW2017MIS (same that have no lat/long)

dhs_table |> # no land cover strata
  group_by(SurveyId, land) |>
  summarize(n = n()) |>
  group_by(SurveyId) |>
  mutate(strata = n()) |>
  filter(strata < 2) # GM2013DHS, RW2017MIS (same that have no lat/long)

dhs_table |> # coordinates close to c(0,0)
  group_by(SurveyId, CLUSTER, LATNUM, LONGNUM) |>
  filter(LONGNUM != 0 & LATNUM != 0) |>  # remove missings where lat and long == 0
  filter(!(SurveyId %in% c("GM2013DHS", "RW2017MIS", "BU2012MIS", "GA2019DHS", "MD2011MIS"))) |>
  summarize(n = n()) |>
  filter((round(LONGNUM, 3) == 0 & round(LATNUM, 3) == 0)) |>
  print(n = 22) # 22 values

# create dataset for modeling - remove entries with missing lat / long and missing
dhs_model <- dhs_table |>
  filter(LONGNUM != 0 & LATNUM != 0) |>  # remove values where lat and long == 0
  filter(!(round(LONGNUM, 3) == 0 & round(LATNUM, 3) == 0)) |> # remove values where lat and long ~ 0
  filter(!is.na(LONGNUM)) |>  # remove missings where lat and long are NA
  # no lat / long: GM2013DHS, RW2017MIS
  # no livestock strata: MD2011MIS
  filter(!(SurveyId %in% c("GM2013DHS", "RW2017MIS", "MD2011MIS"))) |>
  st_as_sf(coords = c("LONGNUM", "LATNUM"), crs = 4326)


# add in animal categories
dhs_model <- dhs_model |>
  mutate(cattle_c = case_when(cattle == 0 ~ "0",
                              cattle > 0 & cattle < 5 ~ "1-4",
                              cattle >= 5 ~ "5+"),
         chickens_poultry_c = case_when(chickens_poultry == 0 ~ "0",
                                        chickens_poultry > 0 & chickens_poultry < 5 ~ "1-4",
                                        chickens_poultry >= 5 & chickens_poultry < 10  ~ "5-9",
                                        chickens_poultry >= 10 & chickens_poultry < 15  ~ "10-14",
                                        chickens_poultry >= 15 ~ "15+"),
         chickens_poultry_c = factor(chickens_poultry_c, levels = c("0", "1-4", "5-9", "10-14", "15+")),
         goats_c = case_when(goats == 0 ~ "0",
                             goats > 0 & goats < 5 ~ "1-4",
                             goats >= 5 ~ "5+"),
         horses_donkeys_mules_c = case_when(horses_donkeys_mules == 0 ~ "0",
                                            horses_donkeys_mules == 1 ~ "1",
                                            horses_donkeys_mules >= 2 ~ "2+"),
         pigs_c = case_when(pigs == 0 ~ "0",
                            pigs == 1 ~ "1",
                            pigs >= 2 ~ "2+"),
         sheep_c = case_when(sheep == 0 ~ "0",
                             sheep > 0 & sheep < 5 ~ "1-4",
                             sheep >= 5 & sheep < 10  ~ "5-9",
                             sheep >= 10 ~ "10+"),
         sheep_c = factor(sheep_c, levels = c("0", "1-4", "5-9", "10+"))
  )


# save
saveRDS(dhs_model, "./01_data/dhs_model.rds")
saveRDS(dhs_model, paste0(HPCpath, "dhs_model.rds"))


# TABULATE ---------------------------------------------------------------------
# number of surveys
length(unique(dhs_model$SurveyId))

# number of countries
length(unique(dhs_model$country))

# years
summary(unique(dhs_model$year))

# number of clusters
dhs_model |> group_by(SurveyId, cluster) |>
  summarize(n = n()) |> nrow()

# number of observations
nrow(dhs_model)

# types of surveys
dhs_model |> st_drop_geometry() |>
  dplyr::select(SurveyId, surveytype) |>
  distinct() |>
  group_by(surveytype) |>
  summarize(n = n()) |>
  mutate(total = sum(n), p = n / total * 100)

# mean surveys per country
dhs_model |> st_drop_geometry() |>
  dplyr::select(country, SurveyId) |>
  distinct() |>
  group_by(country) |>
  summarize(n = n()) |>
  ungroup() |>
  summarize(mean = mean(n),
            sd = sd(n),
            median = median(n),
            q25 = quantile(n, probs = 0.25),
            q75 = quantile(n, probs = 0.75))

# mean number of clusters
dhs_model |> st_drop_geometry() |>
  dplyr::select(SurveyId, cluster) |>
  distinct() |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  ungroup() |>
  summarize(mean = mean(n),
            sd = sd(n),
            median = median(n),
            q25 = quantile(n, probs = 0.25),
            q75 = quantile(n, probs = 0.75))

# mean number of participants
dhs_model |> st_drop_geometry() |>
  group_by(SurveyId) |>
  summarize(n = n()) |>
  ungroup() |>
  summarize(mean = mean(n),
            sd = sd(n),
            median = median(n),
            q25 = quantile(n, probs = 0.25),
            q75 = quantile(n, probs = 0.75))



# set-up survey design for complete data
# hv023 used per: https://dhsprogram.com/data/Guide-to-DHS-Statistics/Analyzing_DHS_Data.htm

# all observations have a cluster and weight value
summary(dhs_model$cluster); summary(dhs_model$weight)

# some observations from two surveys are missing strata values
dhs_model |> st_drop_geometry() |> filter(is.na(strata)) |>
  group_by(SurveyId) |> summarize(n = n())

# all of the values in these surveys are missing strata values
# table(dhs_model[dhs_model$SurveyId == "BU2012MIS", ]$strata)
# table(dhs_model[dhs_model$SurveyId == "SN2010DHS", ]$strata)

# assign strata
dhs_model <- dhs_model |>
  mutate(strata = case_when(SurveyId %in% c("BU2012MIS", "SN2010DHS") ~ "strata",
                            TRUE ~ strata))

# summarize data by survey
# number of observations
T1 <- dhs_model |>
  st_drop_geometry() |>
  group_by(SurveyId, cluster) |>
  summarize(n = n()) |> # n in clusters
  group_by(SurveyId) |>
  summarize(t_obs = sum(n), # total N per survey
            n_clust = n()) |> # n clusters
  left_join(ISO, by = join_by(SurveyId)) |>
  dplyr::select(SurveyId, CountryName, DHS_CountryCode, SurveyType, SurveyYear, n_clust, t_obs)

# RDT and livestock obs
survmodel_strata <- function(SurveyId, var){ # glm function

  dhs_table <- dhs_model |>
    mutate(livestock = as.numeric(livestock),
           livestock = livestock - 1) |>
    mutate(slept_ITN = case_when(SurveyId == "UG2009MIS" ~ has_ITN,
                                 TRUE ~ slept_ITN)) |>
    mutate(residence2 = case_when(residence == "rural" ~ 1,
                                  residence == "urban" ~ 0,
                                  TRUE ~ NA_real_),
           residence = residence2,
           slept_ITN2 = case_when(slept_ITN == "yes" ~ 1,
                                  slept_ITN == "no" ~ 0,
                                  TRUE ~ NA_real_),
           slept_ITN = slept_ITN2) |>
    filter(SurveyId == {{SurveyId}})

  options(survey.lonely.psu = "average")

  DHSdesign <- svydesign(id = ~ cluster, strata = ~ strata,
                         weights = ~ weight, data = dhs_table |> filter(!is.na(dhs_table[[var]])),
                         nest = T) # to nest clusters within strata

  m <- svyglm(formula = as.formula(paste0({{var}}, "~ 1")),
              design = DHSdesign,
              family = gaussian("identity")) # to get risk differences

  cbind(SurveyId, tidy(m), confint(m), var)

}

vars <- dhs_model |>
  mutate(livestock = as.numeric(livestock),
         livestock = livestock - 1) |>
  mutate(residence2 = case_when(residence == "rural" ~ 1,
                                residence == "urban" ~ 0,
                                TRUE ~ NA_real_),
         residence = residence2,
         slept_ITN = case_when(slept_ITN == "yes" ~ 1,
                                slept_ITN == "no" ~ 0,
                                TRUE ~ NA_real_),
         slept_ITN = as.numeric(slept_ITN)) |>
  group_by(SurveyId) |>
  summarize(across(c(RDT, livestock, residence, slept_ITN), \(x) sum(x, na.rm = TRUE))) |>
  pivot_longer(cols = c(RDT, livestock, residence, slept_ITN), names_to = "var", values_to = "total")

bivariate_results <- map2_dfr(vars$SurveyId, vars$var, survmodel_strata)

T2 <- bivariate_results |>
  dplyr::select(SurveyId, estimate, std.error, var) |>
  pivot_wider(names_from = var, values_from = c(estimate, std.error))


# age range RDT
T3 <- dhs_model |>
  st_drop_geometry() |>
  group_by(SurveyId) |>
  summarize(minage = min(age, na.rm = TRUE),
            maxage = max(age, na.rm = TRUE)) |>
  mutate(range = paste0(minage, " - ", maxage)) |>
  dplyr::select(SurveyId, range)

# join into one dataframe
T_all <- full_join(T1, T2)|>
  full_join(T3)

# paste into ./03_output/tables.xlsx
# manually adjust survey year column to capture surveys that went over multiple years
# https://dhsprogram.com/data/available-datasets.cfm
T_all |> arrange(CountryName, SurveyYear) |>
  print(noSpaces = T) |> write.table("clipboard", sep = "\t")

# save table
saveRDS(T_all, "./03_output/t_survey_info.rds")


# pull values for text
T_all2 <- T_all |> dplyr::select(CountryName, SurveyYear, estimate_RDT, std.error_RDT, estimate_livestock, std.error_livestock, estimate_residence, std.error_residence, estimate_slept_ITN, std.error_slept_ITN)

T_all2 |> arrange(estimate_RDT) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_RDT, std.error_RDT)
T_all2 |> arrange(-estimate_RDT) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_RDT, std.error_RDT)

T_all2 |> arrange(estimate_livestock) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_livestock, std.error_livestock)
T_all2 |> arrange(-estimate_livestock) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_livestock, std.error_livestock)

T_all2 |> arrange(estimate_residence) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_residence, std.error_residence)
T_all2 |> arrange(-estimate_residence) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_residence, std.error_residence)

T_all2 |> arrange(estimate_slept_ITN) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_slept_ITN, std.error_slept_ITN)
T_all2 |> arrange(-estimate_slept_ITN) |> head(n = 1) |> dplyr::select(CountryName, SurveyYear, estimate_slept_ITN, std.error_slept_ITN)

# % surveys testing children for malaria
T_all |>
  group_by(range) |>
  summarize(n = n()) |>
  mutate(p = n / sum(n) * 100)

# slept_itn stats
vars2 <- dhs_model |>
  group_by(SurveyId) |>
  dplyr::select(SurveyId, slept_ITN) |>
  mutate(slept_ITN = as.numeric(slept_ITN)) |>
  summarize(across(c(slept_ITN), \(x) sum(x, na.rm = TRUE))) |>
  pivot_longer(cols = c(slept_ITN), names_to = "var", values_to = "total")

bivariate_results2 <- map2_dfr(vars2$SurveyId, vars2$var, survmodel_strata) |>
  dplyr::select(SurveyId, estimate, std.error, var) |>
  pivot_wider(names_from = var, values_from = c(estimate, std.error))

bivariate_results2 |> arrange(estimate_slept_ITN) |> head(n = 1)
bivariate_results2 |> arrange(-estimate_slept_ITN) |> head(n = 1)

# vector stats
dhs_model |>
  st_drop_geometry() |>
  dplyr::select(SurveyId, cluster, vector) |>
  distinct() |>
  group_by(vector) |>
  summarize(n = n()) |>
  mutate(total = sum(n), prop = round(n / total * 100, 1))

# vector values from malaria atlas project
# 30: An. arabiensis; An. funestus; An. gambiae
# 31: An. arabiensis, An. funestus
# 32: An. funestus, An. gambiae
# 33: An. gambiae
# 34: An. funestus
# 35: An. arabiensis

# land cover stats
dhs_model |>
  st_drop_geometry() |>
  dplyr::select(SurveyId, cluster, land) |>
  distinct() |>
  group_by(land) |>
  summarize(n = n()) |>
  mutate(total = sum(n), prop = round(n / total * 100, 1))

# landcover values from ESA
# 0: no data
# 1: trees cover areas
# 2: shrubs cover areas
# 3: grassland
# 4: cropland
# 5: vegetation aquatic or regularly flooded
# 6: lichen mosses / sparse vegetation
# 7: bare areas
# 8: built up areas
# 9: snow and/or ice
# 10: open water

# missing data
missing_animal <- function(animal){
  dhs_model |>
    st_drop_geometry() |>
    mutate(animal_cat = case_when(is.na({{animal}}) ~ "missing",
                                  !is.na({{animal}}) ~ "data")) |>
    group_by(animal_cat) |>
    summarize(n = n()) |>
    mutate(p = n / sum(n) * 100)
}

missing_animal(cattle_f)
missing_animal(chickens_poultry_f)
missing_animal(goats_f)
missing_animal(horses_donkeys_mules_f)
missing_animal(pigs_f)
missing_animal(sheep_f)

# median number of animals owned
med_animal <- function(animal){
  dhs_model |>
    st_drop_geometry() |>
    filter(!is.na(.data[[animal]]) & .data[[animal]] != 0) |>
    summarize(median = median(.data[[animal]], na.rm = TRUE),
              q25 = quantile(.data[[animal]], probs = 0.25, na.rm = TRUE),
              q75 = quantile(.data[[animal]], probs = 0.75, na.rm = TRUE))
}

med_animal("cattle")
med_animal("chickens_poultry")
med_animal("goats")
med_animal("horses_donkeys_mules")
med_animal("pigs")
med_animal("sheep")


# where are pockets of large numbers of owned animals located?
dhs_cluster <- dhs_model |>
  group_by(SurveyId, cluster) |>
  mutate(n = n()) |>
  summarize(across(c(cattle:grasscutter), \(x) median(x, na.rm = TRUE)))

dhs_cluster2 <- dhs_cluster |>
  mutate(across(c(cattle:grasscutter), \(x) round(x))) |> # round
  mutate(cattle_c = case_when(cattle == 0 ~ "0",
                              cattle > 0 & cattle < 5 ~ "1-4",
                              cattle >= 5 ~ "5+"),
         chickens_poultry_c = case_when(chickens_poultry == 0 ~ "0",
                                        chickens_poultry > 0 & chickens_poultry < 5 ~ "1-4",
                                        chickens_poultry >= 5 & chickens_poultry < 10  ~ "5-9",
                                        chickens_poultry >= 10 & chickens_poultry < 15  ~ "10-14",
                                        chickens_poultry >= 15 ~ "15+"),
         chickens_poultry_c = factor(chickens_poultry_c, levels = c("0", "1-4", "5-9", "10-14", "15+")),
         goats_c = case_when(goats == 0 ~ "0",
                             goats > 0 & goats < 5 ~ "1-4",
                             goats >= 5 ~ "5+"),
         horses_donkeys_mules_c = case_when(horses_donkeys_mules == 0 ~ "0",
                                            horses_donkeys_mules == 1 ~ "1",
                                            horses_donkeys_mules >= 2 ~ "2+"),
         pigs_c = case_when(pigs == 0 ~ "0",
                            pigs == 1 ~ "1",
                            pigs >= 2 ~ "2+"),
         sheep_c = case_when(sheep == 0 ~ "0",
                             sheep > 0 & sheep < 5 ~ "1-4",
                             sheep >= 5 & sheep < 10  ~ "5-9",
                             sheep >= 10 ~ "10+"),
         sheep_c = factor(sheep_c, levels = c("0", "1-4", "5-9", "10+"))
  )

dhs_cluster2 |> filter(pigs_c == "2+") |>
  left_join(ISO, by = join_by(SurveyId)) |>
  group_by(CountryName) |>
  summarize(n = n()) |>
  arrange(-n)

dhs_cluster2 |> filter(horses_donkeys_mules_c == "2+") |>
  left_join(ISO, by = join_by(SurveyId)) |>
  group_by(CountryName) |>
  summarize(n = n()) |>
  arrange(-n)

dhs_cluster2 |> filter(cattle_c == "5+") |>
  left_join(ISO, by = join_by(SurveyId)) |>
  group_by(CountryName) |>
  summarize(n = n()) |>
  arrange(-n)

dhs_cluster2 |> filter(goats_c == "5+") |>
  left_join(ISO, by = join_by(SurveyId)) |>
  group_by(CountryName) |>
  summarize(n = n()) |>
  arrange(-n)

dhs_cluster2 |> filter(sheep_c == "10+") |>
  left_join(ISO, by = join_by(SurveyId)) |>
  group_by(CountryName) |>
  summarize(n = n()) |>
  arrange(-n)
