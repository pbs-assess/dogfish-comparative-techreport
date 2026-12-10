library(ggplot2)
library(tidyverse)
library(sdmTMB)
library(here)
source("analysis/sdmTMB combined models/utils-mesh.R")

# models to run; each is fit, saved, and indexed in turn
models <- c("hblldog", "hbll-n-s", "dog-j-circle")

bathy_file <- "data-raw/etopo-dogfish-hbll-bathy.rds"

aic_results <- data.frame()

#build a bathy file that covers the HBLL survey area
if (!file.exists(bathy_file)) {
  b <- marmap::getNOAA.bathy(-122, -128.0, 47,  51, resolution = 0.25, keep = FALSE)
  bathy <- marmap::as.xyz(b) |> setNames(c("lon", "lat", "z"))
  saveRDS(bathy, bathy_file)
}

bathy <- readRDS(bathy_file)
bathy_xy <- sf::st_as_sf(bathy, coords = c("lon", "lat"), crs = 4326) |>
  sf::st_transform(32609) |>
  sf::st_coordinates() / 1e3

dogfish_grid <- gfplot::dogfish_grid$grid |>
  mutate(UTM.lon = X / 1e3, UTM.lat = Y / 1e3) |>
  distinct()


hbll_ins_s <- gfplot::hbll_inside_s_grid
hbll_ins_s$grid$area <- "hbll_s"
hbll_ins_n <- gfplot::hbll_inside_n_grid
hbll_ins_n$grid$area <- "hbll_n"
grid_hbll <- rbind(hbll_ins_n$grid, hbll_ins_s$grid)
crs = 32609
grid_hbll <- add_utm_columns(
  grid_hbll,
  utm_crs = crs,
  ll_names = c("X", "Y"),
  utm_names = c("UTM.lon", "UTM.lat")
)

df <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |>
  drop_na(catch_count) |>
  drop_na(offset) |>
  drop_na(julian) |>
  filter(soak < 1000) #not sure what happened with this datapoint, but this is very high so removing

nn <- RANN::nn2(bathy_xy, df[, c("UTM.lon", "UTM.lat")], k = 1)
df$depth_m_bathy <- -bathy$z[nn$nn.idx[, 1]]
ggplot(df, aes(depth_m, depth_m_bathy)) + geom_point()

#a lot of points are negative meaning the bathy raster being too coarse and the nearest neighbour being on land. The depth_m column is from the survey data and should be more accurate.
test <- df |> filter(depth_m_bathy < 0) #lose too many points. in this case, keep the original depth_m instead of dropping points
dim(test)
test |> group_by(year) |> tally()
ggplot() +
  geom_point(data = test, aes(UTM.lon, UTM.lat, colour = "red"), size = 0.5)


df <- df |> mutate(depth_m_bathy = ifelse(depth_m_bathy < 0 , depth_m, depth_m_bathy))
df$log_botdepth <- log(df$depth_m_bathy)
df$log_botdepth2 <- log(df$depth_m_bathy) * log(df$depth_m_bathy)

ggplot(df, aes(UTM.lon, UTM.lat)) + geom_point() +
  geom_point(data = df, aes(UTM.lon, UTM.lat, colour = depth_m_bathy), size = 0.5)

# Likelihood: beta-binomial with hooks as trials, cloglog link and
# offset = log(soak), so exp(eta) is a catch rate per hook-minute and the
# cloglog builds in hook saturation (at most one fish per hook). The index sums
# that rate over the grid (derived_link = "log") at offset 0.
#
# Time structure: year intercept as a random walk with the first year fixed at
# the intercept ("rw0"), IID spatiotemporal fields, and a spatial field.
# survey_lumped enters as a factor alongside the intercept, which "rw0" allows.
df$catch_prop <- df$catch_count / df$lglsp_hook_count

# keeps the RW SD off zero: median 0.3, 95% interval about 0.11 to 0.8, mu and sigma
sigma_v_prior <- lognormal_prior(log(0.3), 0.5) #uncertainty about the magnitude of a one-standard-deviation positive change.


for (model in models) {
message("Running model: ", model)
if (model == "hblldog") { #hbll, dog circle, dog j hook, and comp work
  d <- df
  sort(unique(d$year))
  years <- seq(min(d$year), max(d$year), 1)

  #keep the 2023/2024 comp sets
  # id_remove <- d %>%
  #   filter(grepl("COMPARISON", activity_desc) & hooksize_desc == "12/0" & year %in% c(2023, 2024)) |>
  #   pull(fishing_event_id)

  d <- d |>
    #filter(!fishing_event_id %in% id_remove) |>
    drop_na(offset) |>
    drop_na(julian) |>
    drop_na(catch_count)

  meanj <- mean(d$julian)
  d$julian_c <- d$julian - meanj

  ggplot(d, aes(year, catch_prop)) +
    geom_point() +
    facet_wrap(~survey_sep)

  ggplot(d, aes(year, catch_prop)) +
    geom_point() +
    facet_wrap(~survey_lumped)

  grid <- grid_hbll
  nn <- RANN::nn2(bathy_xy, grid[, c("UTM.lon", "UTM.lat")], k = 1)
  grid$depth_m <- -bathy$z[nn$nn.idx[, 1]]
  grid <- filter(grid, depth_m > 0) # cells landing on land in the raster
  grid <- purrr::map_dfr(years, ~ tibble(grid, year = .x))
  grid$julian_c <- 0
  grid$survey_lumped <- "hbll"
  grid$log_botdepth <- log(grid$depth_m)
  grid$log_botdepth2 <- grid$log_botdepth * grid$log_botdepth
  range(grid$depth_m) #NOTE - way outside the depth range of the surveys

  formulabb <- catch_prop ~ 1 + as.factor(survey_lumped) + s(julian_c)
  formulabbd <- catch_prop ~ 1 + as.factor(survey_lumped) + s(julian_c) + (log_botdepth) + (log_botdepth2)
}

if (model == "hbll-n-s") {
  d <- df |>
    filter(survey_abbrev %in% c("HBLL INS S", "HBLL INS N")) |>
    filter(survey_abbrev != "OTHER") |> # no comparative work, therefore no need for julian but could try
    drop_na(offset) |>
    drop_na(julian) |>
    drop_na(catch_count)

  meanj <- mean(d$julian)
  d$julian_c <- d$julian - meanj

  years <- seq(min(d$year), max(d$year), 1)
  grid <- grid_hbll
  nn <- RANN::nn2(bathy_xy, grid[, c("UTM.lon", "UTM.lat")], k = 1)
  grid$depth_m <- -bathy$z[nn$nn.idx[, 1]]
  grid <- filter(grid, depth_m > 0) # cells landing on land in the raster
  grid <- purrr::map_dfr(years, ~ tibble(grid, year = .x))
  grid$julian_c <- 0
  grid$log_botdepth <- log(grid$depth_m)
  grid$log_botdepth2 <- grid$log_botdepth * grid$log_botdepth
  range(grid$depth_m) #NOTE - way outside the depth range of the surveys

  formulabb <- catch_prop ~ 1 + s(julian_c)
  formulabbd <- catch_prop ~ 1 + s(julian_c) + (log_botdepth) + (log_botdepth2)
}

if (model == "dog-j-circle") {
  d <- df |>
    filter(survey_sep %in% c("dog", "dog comp", "dog-jhook"))

  #keep comparative work, therefore j hook catch ratios calculated from 2004, 2023, 2024
  # id_remove <- d %>%
  #   filter(grepl("COMPARISON", activity_desc) & hooksize_desc == "12/0" & year %in% c(2023, 2024)) |>
  #   pull(fishing_event_id)

  d <- d |>
    #filter(!fishing_event_id %in% id_remove) |>
    drop_na(offset) |>
    drop_na(julian) |>
    drop_na(catch_count)

  meanj <- mean(d$julian)
  d$julian_c <- d$julian - meanj

  grid_dog <- gfplot::dogfish_grid$grid %>%
    mutate(UTM.lon = X / 1e3, UTM.lat = Y / 1e3) |>
    distinct()
  nn <- RANN::nn2(bathy_xy, grid_dog[, c("UTM.lon", "UTM.lat")], k = 1)
  grid_dog$depth_m <- -bathy$z[nn$nn.idx[, 1]]
  grid_dog <- filter(grid_dog, depth_m > 0) # cells landing on land in the raster
  years <- seq(min(d$year), max(d$year), 1)
  grid_dog <- replicate_df(grid_dog, "year", unique(years))
  grid_dog$julian_c <- 0
  grid_dog$survey_lumped <- "dog"
  grid <- grid_dog
  grid$log_botdepth <- log(grid$depth_m)
  grid$log_botdepth2 <- grid$log_botdepth * grid$log_botdepth
  range(grid$depth_m) #NOTE - way outside the depth range of the surveys

  #formulabb <- catch_prop ~ 1 + as.factor(survey_lumped)
  formulabb <- catch_prop ~ 1 + as.factor(survey_lumped) + poly(julian_c)
  formulabbd <- catch_prop ~ 1 + as.factor(survey_lumped) + poly(julian_c) + (log_botdepth) + (log_botdepth2)

}


# index generation--------


mesh <- make_survey_mesh(d, grid)
#mesh <- sdmTMB::make_mesh(d, c("UTM.lon", "UTM.lat"), cutoff = 10)
nrow(mesh$loc_xy) #NOTE <- did this for speed while I check the depth and julian models
plot(mesh)
mesh$mesh$n

g <-
  ggplot() +
  geom_point(
    data = d |> arrange(year), aes(UTM.lon, UTM.lat, colour = year),
    size = 1,
    # ), size = 0.25, alpha = 0.25,
    pch = 16
  ) +
  inlabru::gg(mesh$mesh,
    edge.color = "grey60",
    edge.linewidth = 0.15,
    # interior = TRUE,
    # int.color = "blue",
    int.linewidth = 0.25,
    exterior = FALSE,
    # ext.color = "black",
    ext.linewidth = 0.5
  ) +
  scale_colour_viridis_c(direction = -1) +
  labs(colour = "Year") +
  xlab("UTM (km)") +
  ylab("UTM (km)") +
  coord_fixed(expand = FALSE) +
  theme_classic() +
  theme(legend.position = "right")
# theme(legend.position = "inside", legend.position.inside = c(0.2, 0.25))
g
saveRDS(g, paste0("figures/sog-model-mesh-", model, ".rds"))


ggplot() +
  geom_point(
    data = d |> arrange(year), aes(UTM.lon, UTM.lat, colour = year),
    size = 1,
    # ), size = 0.25, alpha = 0.25,
    pch = 16
  ) +
  scale_colour_viridis_c(direction = -1) +
  facet_grid(~survey_lumped)

ggplot() +
  geom_point(
    data = d |> arrange(year), aes(year, catch_prop),
    size = 1,
    # ), size = 0.25, alpha = 0.25,
    pch = 16
  ) +
  scale_colour_viridis_c(direction = -1) +
  facet_grid(~survey_lumped)

ggplot() +
  geom_point(
    data = d |> arrange(year), aes(offset, catch_prop),
    size = 1,
    # ), size = 0.25, alpha = 0.25,
    pch = 16
  ) +
  scale_colour_viridis_c(direction = -1) +
  facet_grid(~survey_sep)

ggplot() +
  geom_point(
    data = d |> arrange(year), aes(month, catch_prop),
    size = 1,
    # ), size = 0.25, alpha = 0.25,
    pch = 16
  ) +
  scale_colour_viridis_c(direction = -1) +
  facet_grid(~survey_sep)


# fit <- sdmTMB(
#     formula = formulanb,
#     data = d,
#     time = "year",
#     mesh = mesh,
#     spatial = "on", #off for hbll
#     spatiotemporal = "rw",
#     family = nbinom2(),
#     offset = d$offset_hksoak,
#     silent = TRUE,
#     share_range = FALSE,
#     extra_time = extratime,
#     control = sdmTMBcontrol(newton_loops = 1L)
#   )
#
# fit$sd_report
# sanity(fit)

fitbb <- sdmTMB(
  formula = formulabb,
  data = d,
  time = "year",
  mesh = mesh,
  spatial = "on",
  spatiotemporal = "iid",
  time_varying = ~1, #overall probability of catching a species changes between years, independently of changes in its spatial distribution or the environmental relationships included in the model
  time_varying_type = "rw0", #prior on the random walk means the typical standard deviation of annual random walk increments is around 0.3, with a 95% interval of about 0.11 to 0.8, uncertainty around the the prior median
  weights = d$lglsp_hook_count, # trials = hooks
  offset = log(d$soak), # exposure per hook
  family = betabinomial(link = "cloglog"),
  silent = TRUE,
  share_range = TRUE, # weren't that different before; simpler model
  priors = sdmTMBpriors(
    # PC priors on the Matern fields: P(range < 10 km) = 0.05 keeps the range
    # off scales the mesh can't represent; P(SD > 2) = 0.05 is weakly informative
    matern_s = pc_matern(range_gt = 10, sigma_lt = 2),
    matern_st = pc_matern(range_gt = 10, sigma_lt = 2),
    sigma_V = sigma_v_prior
  ),
  extra_time = seq(min(d$year), max(d$year)), # sdmTMB skips years in the data
  control = sdmTMBcontrol(multiphase = FALSE, collapse_spatial_variance = TRUE)
)

#all 'model' have two formulas hbll is the only intercept only model
fitbbd <- update(fitbb, formula = formulabbd)
AIC(fitbbd)
sanity(fitbbd)

AIC(fitbb)
sanity(fitbb)


ok <- all(unlist(sanity(fitbb)))

type <- "int (HBLL) or julian"

if (!ok) {
  warning("sanity() checks failed for model ", model, type ,"; skipping save and index")
  next
}

fitbb |> strip_sdmTMB() |>
  saveRDS(file = paste0("data-generated/fit-intonly", model, ".rds"))

# get index
index <- get_index(fitbb, newdata = grid, offset = rep(0, nrow(grid)),
  derived_link = "log", bias_correct = TRUE)
index <- index |> mutate(model = ifelse(year %in% unique(d$year), "yrs_surved", "yrs_interp"))
index$modelloc <- model
index$type <- "int (HBLL) or julian"
saveRDS(index, file = paste0("data-generated/ind-sog-intonly", model, ".rds"))

aic_results <- rbind(
  aic_results,
  data.frame(
    Survey = models,
    Model = type,
    Formula = paste(deparse(formulabb), collapse = ""),
    AIC = AIC(fitbb)
  )
)

type <- "depth"
ok <- all(unlist(sanity(fitbbd)))
if (!ok) {
  warning("sanity() checks failed for model ", model, type, "; skipping save and index")
  next
}

indexd <- get_index(fitbbd, newdata = grid, offset = rep(0, nrow(grid)),
                    derived_link = "log", bias_correct = TRUE)
indexd <- indexd |> mutate(model = ifelse(year %in% unique(d$year), "yrs_surved", "yrs_interp"))
indexd$modelloc <- model
indexd$type <- "depth"
saveRDS(indexd, file = paste0("data-generated/ind-sog-depth", model, ".rds"))

aic_results <- rbind(
  aic_results,
  data.frame(
    Survey = models,
    Model = type,
    Formula = paste(deparse(formulabbd), collapse = ""),
    AIC = AIC(fitbbd)
  )
)


}

aic_results <- aic_results |> distinct()
