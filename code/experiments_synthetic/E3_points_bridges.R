source("code/functions/experiment.R")

# Experiment 3: points (= multivariate Gaussians) with bridges

dists <- seq(from = 4, to = 10, by = 0.25)
bridge <- seq(from = 0, to = 1.5, by = 0.05)
n_exp <- length(dists)*length(bridge)

set.seed(321)

params_df_E3 <- data.frame(
  ID = paste0("E3_", 1:n_exp),
  seed_data = sample(1:10000, size = n_exp),
  n1 = 500,
  n2 = 500,
  manif = "point",
  dist = NA, #
  cov_1 = 0.5^2, 
  cov_2 = 0.5^2, 
  dim_noise = 2,
  n_irrev_features = 0,
  modif_data = TRUE,
  seed_mod = sample(1:10000, size = n_exp),
  mod_choice = "bridge", 
  perc = NA, 
  dbscan_rawData = TRUE,
  eps_min = 0.01, 
  eps_max = 10,
  eps_by = 0.01,
  minPts = 5,
  comp_umap = TRUE,
  seed_umap = sample(1:10000, size = n_exp), 
  n_neighbors_umap = 15, 
  n_components_umap = 2, 
  stringsAsFactors = FALSE
)
params_df_E3$dist <- expand.grid(dists, bridge)$Var1
params_df_E3$perc <- expand.grid(dists, bridge)$Var2


saveRDS(params_df_E3, "results/experiments/params_E3.rds")

params_list_E3 <- split(params_df_E3, seq(nrow(params_df_E3)))


cores_to_use <- 10
parallel::mclapply(params_list_E3, 
                                 experiment,
                                 mc.cores = cores_to_use
                   )
