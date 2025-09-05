# INLA function

runINLA <- function(category, # broad strata (all, time, vector, land)
                    animal,   # animal type
                    var){     # sub-setting (n animals, vector spp, land type, time period)

  start.time <- Sys.time()

  # libraries
  library(tidyverse)
  library(sf)
  library(INLA)

  # load data (D_tabulate.R)
  dhs_model <- readRDS("./dhs_model.rds")


  # for UG2009MIS, use has_net as a proxy for slept_net
  dhs_model <- dhs_model |>
    mutate(slept_ITN = case_when(SurveyId == "UG2009MIS" ~ has_ITN,
                                 TRUE ~ slept_ITN)) |>
    filter(!is.na(dhs_model[[animal]]))


  # subset dataset
  if(category == "all"){
    data <- dhs_model
  }

  if(category == "time"){
    data <- dhs_model |>
      mutate(period = case_when(year %in% seq(2009, 2013, 1) ~ "2009-2013",
                                year %in% seq(2014, 2018, 1) ~ "2014-2018",
                                year %in% seq(2019, 2022, 1) ~ "2019-2022")) |>
      filter(period == {{var}})
  }

  if(category == "vector"){
    data <- dhs_model |>
      filter(vector == {{var}})
  }

  if(category == "land"){
    data <- dhs_model |>
      filter(land == {{var}})
  }

  if(category == "animalcat"){

    if(animal == "cattle_f"){animal2 = "cattle_c"}
    if(animal == "chickens_poultry_f"){animal2 = "chickens_poultry_c"}
    if(animal == "goats_f"){animal2 = "goats_c"}
    if(animal == "horses_donkeys_mules_f"){animal2 = "horses_donkeys_mules_c"}
    if(animal == "pigs_f"){animal2 = "pigs_c"}
    if(animal == "sheep_f"){animal2 = "sheep_c"}

    data <- dhs_model |>
      filter(!!sym(animal2) == var | !!sym(animal2) == "0")
  }


  # run non-spatial model
  formula <- as.formula(paste("RDT ~", {{animal}}, "+ gender + residence + wealth + slept_ITN + f(CLUSTER, model = 'iid') + f(SurveyId, model = 'iid')"))

  set.seed(123)
  IM0  <- INLA::inla(formula = formula,
                     family = "binomial",
                     data = data,
                     control.compute = list(dic = TRUE))

  print("Ran IM0")

  # start spatial models
  # create matrix of survey coordinates
  coords <- as.matrix(cbind(st_coordinates(data)[,1], st_coordinates(data)[,2])) # longitude, latitude

  # create mesh with non-convex hull - this avoids adding many small triangles outside of the domain of interest
  # max edge: first value controls triangle size within boundary, second value is triangle size outside boundary

  # boundary
  set.seed(123)
  prdomain <- INLA::inla.nonconvex.hull(coords, convex = -0.03,
                                        concave = -0.05, resolution = c(50, 50))

  # mesh
  set.seed(123)
  mesh <- INLA::inla.mesh.2d(boundary = prdomain,
                             crs = st_crs(data),
                             max.edge = c(.95, 5 * 0.95),
                             cutoff = .06)

  # make the A matrix - translates spatial locations on the mesh into vectors in the model
  A <- INLA::inla.spde.make.A(mesh, loc = coords)

  # SPDE and weihttp://127.0.0.1:28245/graphics/plot_zoom_png?width=1407&height=706ghts for spatial random intercept
  # reference MISC_variogram.R for range and variance estimates
  set.seed(123)
  spde <-  INLA::inla.spde2.pcmatern(mesh = mesh,
                                     # range, 1° latitude ~ 111 km at equator
                                     prior.range = c(1.8, 0.5),
                                     # variance of spatial random field
                                     prior.sigma = c(sqrt(0.20), 0.1))

  w <- INLA::inla.spde.make.index('w', n.spde = spde$n.spde) # weights

  # SPDE and weights for spatially varying slope terms
  A_slope <- INLA::inla.spde.make.A(mesh, loc = coords, weights = data[[animal]])
  w_slope <- INLA::inla.spde.make.index('w_slope', n.spde = spde$n.spde)
  # n.spde stays the same for all spatial effects that use the same covariance structure

  # combine the A matrix with the model matrix and random effects and spatial slopes = stack
  # make the model matrix using the model formula without a response variable
  X0 <- model.matrix(as.formula(paste0("~ 0 + ", {{animal}},
                                       " + gender + residence + wealth + slept_ITN")),
                     data = data)

  X <- as.data.frame(X0[,]) # convert to a data frame

  # eliminate the base level of the first categorical variable if applicable
  # (intercept will be manually specified below)
  X <- X |> dplyr::select(-gendermale)

  N <- nrow(coords)

  # stack for estimation stk.e
  stk.e <- INLA::inla.stack(
    # specify the response variable
    data = list(y = data[, "RDT"]),
    tag = "est",
    # vector of multiplication factors for random and fixed effects
    # this is generally a series of 1’s (for the intercept, random effects, and fixed effects), followed by the spatial A matrix
    A = list(1, 1, 1, 1, A, A_slope),
    effects = list(
      X = X, # attach the model matrix
      Intercept = rep(1, N), # specify the manual intercept!
      cluster = data$cluster, # insert vectors of any random effects
      SurveyId = data$SurveyId, # insert vectors of any random effects
      w = w, # attach the weights for random effects
      w_slope = w_slope)) # attach the weights for slopes

  # run INLA models
  # fixed effects + random intercept
  f1 <- as.formula(paste0("RDT ~ ", paste0(colnames(X), collapse = " + "), " +  f(cluster, model = 'iid') + f(SurveyId, model = 'iid')"))

  # fixed effects + random intercept + spatial intercept
  f2 <- as.formula(paste0("RDT ~ ", paste0(colnames(X), collapse = " + "), " +  f(cluster, model = 'iid') + f(SurveyId, model = 'iid') + f(w, model = spde)"))

  # fixed effects + random intercept + spatial intercept + spatial slope
  f3 <- as.formula(paste0("RDT ~ ", paste0(colnames(X), collapse = " + "), " +  f(cluster, model = 'iid') + f(SurveyId, model = 'iid') + f(w, model = spde) + f(w_slope, model = spde)"))


  set.seed(123)
  IM1 <- inla(f1, # fixed effects + random intercept
              family = "binomial",
              data = inla.stack.data(stk.e),
              control.compute = list(dic = TRUE),
              control.predictor = list(compute = TRUE, A = inla.stack.A(stk.e)))

  print("Ran IM1")


  set.seed(123)
  IM2 <- inla(f2, # f1 + spatial intercept
              family = "binomial",
              data = inla.stack.data(stk.e),
              control.compute = list(dic = TRUE),
              control.predictor = list(compute = TRUE, A = inla.stack.A(stk.e)))

  print("Ran IM2")


  set.seed(123)
  IM3 <- inla(f3, # f2 + spatial slope
              family = "binomial",
              data = inla.stack.data(stk.e),
              control.compute = list(dic = TRUE),
              control.predictor = list(compute = TRUE, A = inla.stack.A(stk.e)))

  print("Ran IM3")


  # put models together
  SpatialList <- list(IM0, IM1, IM2, IM3)

  # compare DIC values
  DIC <- sapply(SpatialList, function(f) f$dic$dic)


  # calculate run time
  end.time <- Sys.time()

  run.time <- end.time - start.time


  # summarize coefficient
  plotdat <- bind_rows(
    as_tibble(summary(IM0)[["fixed"]], rownames = "var") |> mutate(model = "IM0"),
    as_tibble(summary(IM1)[["fixed"]], rownames = "var") |> mutate(model = "IM1"),
    as_tibble(summary(IM2)[["fixed"]], rownames = "var") |> mutate(model = "IM2"),
    as_tibble(summary(IM3)[["fixed"]], rownames = "var") |> mutate(model = "IM3")) |>
    filter(var == {{animal}}) |>
    cbind(DIC) |>
    mutate(labels = c("M + cluster r eff", "spatial M + cluster r eff",
                      " spatial M + cluster r eff + spatial intercept",
                      " spatial M + cluster r eff + spatial intercept + spatial slope")) |>
    dplyr::select(mean, sd, `0.025quant`, `0.5quant`, `0.975quant`, mode, model, DIC, labels) |>
    mutate(category = category,
           animal = animal,
           var = var,
           time = run.time)


  # output
  # save model output
  saveRDS(plotdat, paste0("./", category, "/dat_", animal, "_", var, ".rds"))

  # save IM3 output
  saveRDS(IM3, paste0("./", category, "/IM3_", animal, "_", var, ".rds"))

  # save mesh output
  saveRDS(mesh, paste0("./", category, "/mesh_", animal, "_", var, ".rds"))

}
