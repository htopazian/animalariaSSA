# Use rdhs to select DHS / MIS surveys with malaria and livestock data
source("./02_code/data_and_libraries.R")


# look at DHS malaria indicators
tags <- rdhs::dhs_tags()
tags[grepl("Malaria", tags$TagName), ]

rdhs::dhs_indicators(tagIds = 36, returnFields = c("ShortName", "IndicatorID"))

# grab surveys with malaria testing data
malaria_survs <- dhs_data(tagIds = 36) |>
  dplyr::select(CountryName, DHS_CountryCode, SurveyType, SurveyYear, SurveyId) |>
  distinct()

malaria_survs # 76 surveys

write_csv(malaria_survs, "01_data/DHS_surveys.csv")


# limit to most recent survey per country
# malaria_survs_recent <- malaria_survs |>
#   arrange(CountryName, -SurveyYear) |>
#   group_by(CountryName) |>
#   slice_head(n = 1)
#
# malaria_survs_recent


# download data from DHS
# to edit DHS username and password
# usethis::edit_r_environ() and set DHS_USERNAME and DHS_PASSWORD

# log-in
rdhs::set_rdhs_config(
  email = Sys.getenv("DHS_USERNAME"),
  project = "enter project name",
  config_path = "rdhs.json",
  global = FALSE,
  password_prompt = FALSE,
  timeout = 60)

# load surveys
# to re-download new version, manually delete files first
# see issue with cache: https://github.com/ropensci/rdhs/issues/128
datasets <- dhs_datasets(surveyIds = malaria_survs$SurveyId,
                         fileFormat = "flat",
                         fileType = "PR")

downloads <- get_datasets(datasets$FileName,
                          download_option = "rds",
                          reformat = TRUE,
                          output_dir_root = "enter path",
                          clear_cache = TRUE)


# grab questions of interest
preview <- search_variable_labels(datasets$FileName, search_terms = c("malaria")) |> dplyr::select(variable, description, -dataset_path) |> distinct()

preview <- search_variable_labels(datasets$FileName, search_terms = c("livestock")) |> dplyr::select(-dataset_path) |> distinct()

questions <- search_variables(datasets$FileName,
                              variables = c("hhid", "hv001", "hv005", "hv006", "hv023", "hv024", "hv025", "hv227",  "hml1", "hml1a", "hml2", "hv104", "hv105", "hml20",  "hml7", "hv012", "hv009", "hv270", "hv246", "hv246a","hv246b", "hv246c", "hv246d", "hv246e", "hv246f", "hv246g", "hv246h", "hv246i", "hv246j", "hv246k", "hv201", "hml4","hml12",  "hml35", "sh214r", "hv253"),
                              reformat = TRUE)

# glance
questions[,1:2] |> distinct()

# print out animal questions to look at coding
test <- questions[grep("hv246", questions$variable),]

# filter to look at non-standard animal coding
test <- test |>
  mutate(standardmatch =
           case_when(variable == "hv246" & description == "Owns livestock, herds or farm animals" ~ 1,
                     variable == "hv246a" & grepl("cattle|cow", description, ignore.case = TRUE) ~ 1,
                     variable == "hv246b" & grepl("cow", description, ignore.case = TRUE) ~ 1,
                     variable == "hv246c" & grepl("horse", description, ignore.case = TRUE) ~ 1,
                     variable == "hv246d" & grepl("goat", description, ignore.case = TRUE) ~ 1,
                     variable == "hv246e" & grepl("sheep", description, ignore.case = TRUE) ~ 1,
                     variable == "hv246f" & grepl("chicken", description, ignore.case = TRUE) ~ 1,
                     variable == "hv246g" & grepl("pig|pork", description, ignore.case = TRUE) ~ 1,
                     TRUE ~ 0)) |>
  filter(standardmatch == 0)

write_csv(test, "./01_data/animal_coding.csv") # save for B_clean_data.R

# which surveys have animal questions? 70 surveys
animal_survs <- questions[grep("hv246", questions$variable),] |>
  dplyr::select(survey_id) |>
  distinct()

# Some Angola, Liberia, Madagascar, Nigeria, and Tanzania surveys are missing animal questions
anti_join(malaria_survs, animal_survs, by = c("SurveyId" = "survey_id"))

# extract variables of interest and add geographic information
# re-run line if the process gets stuck
extract <- extract_dhs(questions, add_geo = TRUE)

saveRDS(extract, file = "./03_output/extract.rds")

# not all variables are in all surveys - check which ones are missing
rbindlist(lapply(c(1:length(extract)),
                 function(x){data.frame(names(extract[[x]]))})) |>
  group_by(names.extract..x...) |>
  summarize(n = n()) |>
  filter(n < length(extract))


# write function to change columns to characters for merge
get_tested <- function(x){ # x = data.frame

  print(unique(x$SurveyId))

  # remove surveys with no hml35 and no hv246
  if("hml35" %in% colnames(x) & "hv246" %in% colnames(x)){
    x |> mutate(across(everything(), as.character)) |>
      filter(!is.na(hml35)) # filter only those with a rdt result
  }

  else{return(NULL)}

}

extract <- lapply(extract, get_tested)
extract <- extract[lengths(extract) != 0] # remove NULL entries without hml35 result

length(extract) # 69 surveys remain

# merge data from surveys into one data.frame
dhs_raw <- extract |> reduce(full_join)

# save raw data as .rds
saveRDS(dhs_raw, paste0(path, "01_data/dhs_raw.rds"))
