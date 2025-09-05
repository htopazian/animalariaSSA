# Clean and recode DHS survey data
source("./02_code/data_and_libraries.R")

# read in raw data
dhs_raw <- readRDS(paste0(path, "01_data/dhs_raw.rds"))

# reverse function
`%!in%` = Negate(`%in%`)

# clean
dhs_clean <- dhs_raw |>

  mutate(

    # cluster
    hv001 = as.numeric(hv001),
    # weight
    hv005 = as.numeric(hv005),
    hv005 = hv005/ 1000000,
    # month
    hv006 = case_when(hv006 == "april" ~ "4",
                      hv006 == "december" ~ "12",
                      hv006 == "june" ~ "6",
                      hv006 == "march" ~ "3",
                      hv006 == "may" ~ "5",
                      hv006 == "november" ~ "11",
                      hv006 == "october" ~ "10",
                      TRUE ~ hv006),
    hv006 = as.numeric(hv006),
    # age
    hv105 = case_when(hv105 == "95+" ~ "95",
                      TRUE ~ hv105),
    hv105 = as.numeric(hv105),
    # gender
    hv104 = case_when(hv104 == "male" ~ "0",
                      hv104 == "female" ~ "1",
                      TRUE ~ hv104),
    hv104 = as.numeric(hv104),
    hv104 = factor(hv104, levels = c(0, 1), labels = c("male", "female")),
    # residence
    hv025 = case_when(hv025 == "urban" ~ "0",
                      hv025 == "rural" ~ "1",
                      hv025 == "refugee" ~ "1",
                      TRUE ~ hv025),
    hv025 = as.numeric(hv025),
    hv025 = factor(hv025, levels = c(0, 1), labels = c("urban", "rural")),
    # wealth
    hv270 = case_when(hv270 == "poorest" ~ "1",
                      hv270 == "poorer" ~ "2",
                      hv270 == "middle" ~ "3",
                      hv270 == "richer" ~ "4",
                      hv270 == "richest" ~ "5",
                      hv270 == "lowest" ~ "1",  # UG2016DHS
                      hv270 == "second" ~ "2",  # UG2016DHS
                      hv270 == "fourth" ~ "4",  # UG2016DHS
                      hv270 == "highest" ~ "5", # UG2016DHS
                      TRUE ~ hv270),
    hv270 = as.numeric(hv270),
    hv270 = factor(hv270, levels = c(1, 2, 3, 4, 5),
                   labels = c("poorest", "poorer", "middle", "richer", "richest")),
    # has ITN
    hv227 = case_when(hv227 == "missing" ~ NA_character_,
                      hv227 == "no" ~ "0",
                      hv227 == "yes" ~ "1",
                      TRUE ~ hv227),
    hv227 = as.numeric(hv227),
    hv227 = factor(hv227, levels = c(0, 1), labels = c("no", "yes")),
    # slept under ITN
    hml20 = case_when(hml20 == "missing" ~ NA_character_,
                      hml20 == "no" ~ "0",
                      hml20 == "yes" ~ "1",
                      TRUE ~ hml20),
    hml20 = as.numeric(hml20),
    hml20 = factor(hml20, levels = c(0, 1), labels = c("no", "yes")),
    # age of net (months)
    hml4 = case_when(hml4 == "don't know" ~ NA_character_,
                     hml4 == "less than 1 month ago" ~ "0",
                     hml4 == "less than one month" ~ "0",
                     hml4 == "missing" ~ NA_character_,
                     hml4 == "more than 3 years ago" ~ "36",
                     hml4 == "more than 36 months ago" ~ "36",
                     hml4 == "not sure" ~ NA_character_,
                     TRUE ~ hml4
                     ),
    hml4 = as.numeric(hml4),
    # IRS
    hv253 = case_when(hv253 == "don't know" ~ NA_character_,
                      hv253 == "missing" ~ NA_character_,
                      TRUE ~ hv253),
    # malaria
    hml35 = case_when(grepl("positive", hml35, ignore.case = TRUE) ~ "1",
                      grepl("absent|negative|no present|not present", hml35, ignore.case = TRUE) ~ "0",
                      grepl("missing|non-response|refuse", hml35, ignore.case = TRUE) ~ NA_character_,
                      hml35 == "other" ~ NA_character_,
                      hml35 == "other*" ~ NA_character_,
                      hml35 == "others" ~ NA_character_,
                      TRUE ~ hml35),
    hml35 = as.numeric(hml35),
    # livestock
    hv246 = case_when(hv246 == "missing" ~ NA_character_,
                      hv246 == "no" ~ "0",
                      hv246 == "yes" ~ "1",
                      TRUE ~ hv246),
    hv246 = as.numeric(hv246),
    hv246 = factor(hv246, levels = c(0, 1), labels = c("no", "yes")),
    # cattle
    hv246a = case_when(hv246a == "95 or more" ~ "95",
                       hv246a == "missing" ~ NA_character_,
                       hv246a == "noe" ~ "0",
                       hv246a == "none" ~ "0",
                       hv246a == "unknown" ~ NA_character_,
                       TRUE ~ hv246a),
    hv246a = as.numeric(hv246a),
    # cows / bulls
    hv246b = case_when(hv246b == "95 or more" ~ "95",
                       hv246b == "missing" ~ NA_character_,
                       hv246b == "more than 95" ~ "95",
                       hv246b == "noe" ~ "0",
                       hv246b == "none" ~ "0",
                       hv246b == "unknown" ~ NA_character_,
                       hv246b == "98" ~ NA_character_,
                       TRUE ~ hv246b),
    hv246b = as.numeric(hv246b),
    # horses/ donkeys/ mules
    hv246c = case_when(hv246c == "95 or more" ~ "95",
                       hv246c == "missing" ~ NA_character_,
                       hv246c == "noe" ~ "0",
                       hv246c == "none" ~ "0",
                       hv246c == "unknown" ~ NA_character_,
                       TRUE ~ hv246c),
    hv246c = as.numeric(hv246c),
    # goats
    hv246d = case_when(hv246d == "95 or more" ~ "95",
                       hv246d == "missing" ~ NA_character_,
                       hv246d == "more than 95" ~ "95",
                       hv246d == "noe" ~ "0",
                       hv246d == "none" ~ "0",
                       hv246d == "unknown" ~ NA_character_,
                       TRUE ~ hv246d),
    hv246d = as.numeric(hv246d),
    # sheep
    hv246e = case_when(hv246e == "95 or more" ~ "95",
                       hv246e == "missing" ~ NA_character_,
                       hv246e == "more than 95" ~ "95",
                       hv246e == "noe" ~ "0",
                       hv246e == "none" ~ "0",
                       hv246e == "unknown" ~ NA_character_,
                       TRUE ~ hv246e),
    hv246e = as.numeric(hv246e),
    # chickens/poultry
    hv246f = case_when(hv246f == "95 or more" ~ "95",
                       hv246f == "missing" ~ NA_character_,
                       hv246f == "more than 95" ~ "95",
                       hv246f == "noe" ~ "0",
                       hv246f == "none" ~ "0",
                       hv246f == "unknown" ~ NA_character_,
                       hv246f == "98" ~ NA_character_,
                       TRUE ~ hv246f),
    hv246f = as.numeric(hv246f),
    # pigs
    hv246g = case_when(hv246g == "95 or more" ~ "95",
                       hv246g == "missing" ~ NA_character_,
                       hv246g == "noe" ~ "0",
                       hv246g == "none" ~ "0",
                       hv246g == "unknown" ~ NA_character_,
                       hv246g == "98" ~ NA_character_,
                       TRUE ~ hv246g),
    hv246g = as.numeric(hv246g),
    # misc animals
    hv246h = case_when(hv246h == "95 or more" ~ "95",
                       hv246h == "missing" ~ NA_character_,
                       hv246h == "more than 95" ~ "95",
                       hv246h == "noe" ~ "0",
                       hv246h == "none" ~ "0",
                       hv246h == "unknown" ~ NA_character_,
                       TRUE ~ hv246h),
    hv246h = as.numeric(hv246h),
    hv246i = case_when(hv246i == "95 or more" ~ "95",
                       hv246i == "missing" ~ NA_character_,
                       hv246i == "none" ~ "0",
                       hv246i == "unknown" ~ NA_character_,
                       TRUE ~ hv246i),
    hv246i = as.numeric(hv246i),
    hv246j = case_when(hv246j == "95 or more" ~ "95",
                       hv246j == "missing" ~ NA_character_,
                       hv246j == "none" ~ "0",
                       hv246j == "unknown" ~ NA_character_,
                       TRUE ~ hv246j),
    hv246j = as.numeric(hv246j),
    hv246k = case_when(hv246k == "95 or more" ~ "95",
                       hv246k == "none" ~ "0",
                       TRUE ~ hv246k),
    hv246k = as.numeric(hv246k),
    # spatial
    CLUSTER = as.numeric(CLUSTER),
    ALT_DEM = as.numeric(ALT_DEM),
    LATNUM = as.numeric(LATNUM),
    LONGNUM = as.numeric(LONGNUM)

  ) |>

  rowwise() |>

  mutate(
    # recode animals: cross-reference animal_coding.csv and checked in animal_coding.xlsx
    cattle = case_when(SurveyId == "RW2019DHS" ~ sum(hv246a, hv246b, hv246i, na.rm = T),
                       SurveyId == "RW2015DHS" ~ sum(hv246a, hv246b, hv246i, hv246j, na.rm = T),
                       SurveyId == "RW2010DHS" ~ sum(hv246a, hv246b, hv246g, hv246h, na.rm = T),
                       SurveyId == "RW2017MIS" ~ sum(hv246a, hv246b, hv246g, na.rm = T),
                       SurveyId == "KE2015MIS" ~ sum(hv246a, hv246b, hv246g, na.rm = T),
                       SurveyId == "UG2016DHS" ~ sum(hv246a, hv246b, hv246g, hv246h, na.rm = T),
                       SurveyId == "UG2018MIS" ~ sum(hv246a, hv246b, hv246g, hv246h, na.rm = T),
                       TRUE ~ sum(hv246a, hv246b, na.rm = T)),
    horses_donkeys_mules = case_when(SurveyId == "KE2020MIS" ~ sum(hv246c, hv246g, hv246h, hv246i, na.rm = T),
                                     SurveyId == "GN2012DHS" ~ sum(hv246c, hv246i, na.rm = T),
                                     TRUE ~ hv246c),
    goats = hv246d,
    sheep = hv246e,
    chickens_poultry = case_when(SurveyId == "BF2021DHS" ~ sum(hv246f, hv246i, na.rm = T),
                                 SurveyId == "GH2014DHS" ~ sum(hv246f, hv246j, na.rm = T),
                                 SurveyId == "SN2020MIS" ~ sum(hv246g, na.rm = T),
                                 TRUE ~ hv246f),
    pigs = case_when(SurveyId == "BF2021DHS" ~ sum(hv246h, na.rm = T),
                     SurveyId == "GH2022DHS" ~ sum(hv246i, na.rm = T),
                     SurveyId == "KE2020MIS" ~ sum(hv246j, na.rm = T),
                     SurveyId == "MD2021DHS" ~ sum(hv246i, na.rm = T),
                     SurveyId == "RW2010DHS" ~ sum(hv246i, na.rm = T),
                     SurveyId == "RW2017MIS" ~ sum(hv246h, na.rm = T),
                     SurveyId == "SN2012DHS" ~ sum(hv246h, na.rm = T),
                     SurveyId == "SN2014DHS" ~ sum(hv246h, na.rm = T),
                     SurveyId == "SN2015DHS" ~ sum(hv246h, na.rm = T),
                     SurveyId == "SN2016DHS" ~ sum(hv246h, na.rm = T),
                     SurveyId == "SN2020MIS" ~ sum(hv246f, na.rm = T),
                     SurveyId == "UG2016DHS" ~ sum(hv246i, na.rm = T),
                     SurveyId == "UG2018MIS" ~ sum(hv246i, na.rm = T),
                     SurveyId %in% c("KE2015MIS", "NI2021MIS", "MR2020DHS", "NG2018DHS",
                                     "NG2021MIS") ~ NA_real_,
                     TRUE ~ hv246g),
    camels = case_when(SurveyId %in% c("NG2018DHS", "NG2021MIS", "SN2020MIS") ~ hv246h,
                       SurveyId %in% c("MR2020DHS", "BF2021DHS", "NI2021MIS",
                                       "SN2012DHS", "SN2014DHS", "SN2015DHS",
                                       "SN2016DHS") ~ hv246g,
                       TRUE ~ NA_real_),
    zebus = case_when(SurveyId == "MD2021DHS" ~ hv246g,
                      TRUE ~ NA_real_),
    rabbits = case_when(SurveyId %in% c("AO2015DHS", "BJ2017DHS", "BU2016DHS",
                                        "GA2019DHS", "GH2014DHS", "GH2016MIS",
                                        "GH2019MIS", "MW2017MIS", "RW2015DHS",
                                        "RW2019DHS") ~ hv246h,
                        SurveyId %in% c("BU2012MIS", "LB2022MIS", "NI2021MIS",
                                        "RW2017MIS", "SN2020MIS") ~ hv246i,
                        SurveyId %in% c("RW2010DHS") ~ hv246j,
                        SurveyId %in% c("GH2022DHS") ~ hv246g,
                        TRUE ~ NA_real_),
    ducks_geese_turkey = case_when(SurveyId %in% c("CD2013DHS", "GN2012DHS",
                                                   "MD2021DHS", "NI2021MIS") ~ hv246h,
                                   SurveyId == "BF2021DHS" ~ hv246j,
                                   SurveyId %in% c("TG2013DHS", "TG2017MIS") ~
                                     sum(hv246i, hv246j, na.rm = T),
                                   TRUE ~ NA_real_),
    guinea_fowl = case_when(SurveyId %in% c("TG2013DHS", "TG2017MIS") ~ hv246h,
                            TRUE ~ NA_real_),
    guinea_pig = case_when(SurveyId %in% c("BU2012MIS", "LB2022MIS") ~ hv246h,
                           SurveyId == "BU2016DHS" ~ hv246i,
                           TRUE ~ NA_real_),
    grasscutter = case_when(SurveyId %in% c("GH2014DHS", "GH2016MIS", "GH2019MIS") ~ hv246i,
                            SurveyId == "GH2022DHS" ~ hv246h,
                            TRUE ~ NA_real_),
    other = case_when(SurveyId == "GH2014DHS" ~ hv246k,
                      SurveyId == "SN2020MIS" ~ hv246j,
                      TRUE ~ NA_real_)
  ) |>

  ungroup() |>

  rename(case_ID = hhid,
         cluster = hv001,
         weight = hv005,
         month = hv006,
         strata = hv023,
         region = hv024,
         residence = hv025,
         gender = hv104,
         age = hv105,
         has_ITN = hv227,
         slept_ITN = hml20,
         wealth = hv270,
         livestock = hv246,
         month_net = hml4,
         IRS_12m = hv253,
         RDT = hml35
         ) |>

  dplyr::select(
    -hv246a, -hv246b, -hv246c, -hv246d, -hv246e,
    -hv246f, -hv246g, -hv246h, -hv246i, -hv246j)


# check variable types
str(dhs_clean)

# variables which haven't been classified yet
# 9      hml1                                    Number of mosquito bed nets
# 10    hml1a          Number of mosquito bed nets with specific information
# 11     hml2       Number of children under mosquito bed net previous night
# 15     hml7                                                   Brand of net
# 16    hv012                                      Number of de jure members
# 17    hv009                                    Number of household members
# 26    hv201                                       Source of drinking water
# 28    hml12      Type of Mosquito Bed Net(s) person slept under last night

# DHS codebook: https://dhsprogram.com/pubs/pdf/DHSG4/Recode7_DHS_10Sep2018_DHSG4.pdf

# remove those missing malaria test results
dhs_clean <- dhs_clean |> filter(!is.na(RDT))

# save clean data as .rds
saveRDS(dhs_clean, paste0(path, "01_data/dhs_clean.rds"))
