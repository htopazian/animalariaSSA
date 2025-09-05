# Run models - associations between livestock and malaria, Bayesian approach
# https://becarioprecario.bitbucket.io/inla-gitbook/index.html
# .20
source("./02_code/data_and_libraries.R")

# load data
dhs_model <- readRDS("./01_data/dhs_model.rds")  # D_tabulate
# countries <- readRDS("./03_output/countries.rds") # MISC_country_shapefiles.R
# ISO <- read_csv("./01_data/DHS_surveys.csv") # A_select_surveys.R

# examine variables
table(dhs_model$RDT, useNA = "always")
table(dhs_model$livestock, useNA = "always") # missing
table(dhs_model$gender, useNA = "always")
table(dhs_model$residence, useNA = "always")
table(dhs_model$wealth, useNA = "always")
table(dhs_model$slept_ITN, useNA = "always") # missing

# check missing livestock vars: only a few observations from 5 different surveys
dhs_model |> filter(is.na(livestock)) |> group_by(SurveyId, livestock) |> summarize(n = n())

# check missing ITN vars: UG2009MIS
dhs_model |> filter(is.na(slept_ITN)) |> group_by(SurveyId) |> summarize(n = n())
table(dhs_model[dhs_model$SurveyId == "UG2009MIS",]$slept_ITN, useNA = "always")


# HPC set-up -------------------------------------------------------------------
setwd(HPCpath)

# set source function
hipercow_environment_create(sources = "function_INLA.R")

# install packages from provision.R
hipercow_provision(method = "script", driver = "windows")

# log-in to HPC if needed
# windows_authenticate()


# Set up your job --------------------------------------------------------------
# ALL
category <- c("all")
animal <- c("cattle_f", "chickens_poultry_f", "goats_f",
            "horses_donkeys_mules_f", "pigs_f", "sheep_f")
var <- c("all")
index1 <- crossing(category, animal, var)

# TIME
category <- c("time")
animal <- c("cattle_f", "chickens_poultry_f", "goats_f",
            "horses_donkeys_mules_f", "pigs_f", "sheep_f")
var <- c("2009-2013", "2014-2018", "2019-2022")
index2 <- crossing(category, animal, var)

# VECTOR
category <- c("vector")
animal <- c("cattle_f", "chickens_poultry_f", "goats_f",
            "horses_donkeys_mules_f", "pigs_f", "sheep_f")
var <- c("30", "31", "32", "33", "34", "35")
index3 <- crossing(category, animal, var)

# ANIMALCAT
category <- c("animalcat")
table <- dhs_model |> st_drop_geometry() |>
  dplyr::select(cattle_c:sheep_c) |>
  pivot_longer(cattle_c:sheep_c, names_to = "animal", values_to = "var") |>
  distinct() |>
  filter(!is.na(var) & var != 0) |>
  mutate(animal = gsub("_c$", "_f", animal))
animal <- table$animal
var <- table$var
index4 <- tibble(category, animal, var)

# LAND COVER
category <- c("land")
animal <- c("cattle_f", "chickens_poultry_f", "goats_f",
            "horses_donkeys_mules_f", "pigs_f", "sheep_f")
var <- c("1", "2", "3", "4", "7", "8")
index5 <- crossing(category, animal, var)

# combined
index <- bind_rows(index1, index2, index3, index4, index5)
saveRDS(index, paste0(path,"03_output/index.rds"))


# Run tasks --------------------------------------------------------------------
# # remove ones that have already been run
# index <- index |> mutate(f = paste0("./results/", cluster, "_", mix_type, "_", draw, "_", strategy, ".rds")) |>
#   mutate(exist = case_when(file.exists(f) ~ 1, !file.exists(f) ~ 0)) |>
#   filter(exist == 0) |>
#   dplyr::select(-f, -exist)

# submit jobs (one at a time)
id <- task_create_expr(runINLA("time", "cattle_f", "2009-2013"))
task_status(id)
task_log_show(id)

# in bulk
bundle1 <- task_create_bulk_expr(runINLA(category, animal, var), index1)
hipercow_bundle_status(bundle1) # check status

bundle2 <- task_create_bulk_expr(runINLA(category, animal, var), index2)
hipercow_bundle_status(bundle2) # check status

bundle3 <- task_create_bulk_expr(runINLA(category, animal, var), index3)
hipercow_bundle_status(bundle3) # check status

bundle4 <- task_create_bulk_expr(runINLA(category, animal, var), index4)
hipercow_bundle_status(bundle4) # check status

bundle5 <- task_create_bulk_expr(runINLA(category, animal, var), index5)
hipercow_bundle_status(bundle5) # check status


hipercow_bundle_log_value(bundle1) # check logs
# hipercow_bundle_log_value(hipercow_bundle_list()[1,1]) # check most recent log

#
# # Assess runs ------------------------------------------------------------------
# setwd(path)
#
# # function to load models and meshes for multiple time periods & animals
# load_models_and_meshes <- function(category_types, animal_types, var_types) {
#
#   # create combinations
#   params <- expand.grid(category = category_types,
#                         animal = animal_types,
#                         var = var_types, stringsAsFactors = FALSE)
#
#   # load models
#   models <- lapply(seq_len(nrow(params)), function(i) {
#     model <- readRDS(paste0(HPCpath, params$category[i],  "/", "IM3_",
#                    params$animal[i], "_", params$var[i], ".rds"))
#
#     print(paste0("Loaded model ", i))
#     return(model)
#   })
#
#   # load meshes
#   meshes <- lapply(seq_len(nrow(params)), function(i) {
#     mesh <- readRDS(paste0(HPCpath, params$category[i],  "/", "mesh_",
#                    params$animal[i], "_", params$var[i], ".rds"))
#
#     print(paste0("Loaded mesh ", i))
#     return(mesh)
#   })
#
#   # create labels
#   labels <- paste(params$category, params$animal, params$var)
#
#   return(list(models = models, meshes = meshes, labels = labels))
#
# }
#
#
# Pull table of model results and DIC
#
#
# # assess spde range and sigma
#
# # names(IM3$marginals.hyperpar)
#
# # range
# posterior_range <- as.data.frame(IM3$marginals.hyperpar[["Range for w_slope"]])
#
# prior_range <- data.frame(x = seq(0, 30, length.out = 1000),
#                           y = dgamma(seq(0, 30, length.out = 1000), shape = 1, rate = 0.5))
#
# print(ggplot() +
#         geom_line(data = posterior_range, aes(x = x, y = y), color = "blue", linetype = "solid") +
#         geom_line(data = prior_range, aes(x = x, y = y), color = "black", linetype = "dashed") +
#         labs(title = "Posterior vs. Prior for Spatial Range",
#              x = "Range", y = "Density") +
#         theme_minimal())
#
# # sigma
# sigma_posterior <- as.data.frame(IM3$marginals.hyperpar[["Stdev for w_slope"]])
# lambda <- -log(0.1) / 2
# sigma_prior <- data.frame(
#   x = seq(0, 10, length.out = 1000),  # Adjust range as needed
#   y = lambda * exp(-lambda * seq(0, 10, length.out = 1000)))
#
# print(ggplot() +
#         geom_line(data = sigma_posterior, aes(x = x, y = y), color = "blue", linetype = "solid", size = 1) +
#         geom_line(data = sigma_prior, aes(x = x, y = y), color = "red", linetype = "dashed", size = 1) +
#         labs(title = "Prior vs. Posterior for Spatial Standard Deviation (Sigma)",
#              x = "Sigma", y = "Density") +
#         theme_minimal())
#
# # IM3$summary.hyperpar
#
# # plot output
# print(ggplot() +
#         inlabru::gg(mesh, color = IM3$summary.random$w_slope$mean))
#
