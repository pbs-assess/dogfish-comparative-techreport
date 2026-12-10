# Plot the indices saved by 01-index-generation.R, 01b-index-depths.R and
# 01e-index-depths-dog.R. Kept separate from the
# fitting loop so the plots are quick to tweak.
library(ggplot2)
library(tidyverse)
library(ggsidekick)
library(here)


models <- c("hblldog", "hbll-n-s", "dog-j-circle")

ind <- map_dfr(models, \(m) readRDS(paste0("data-generated/ind-sog-intonly", m, ".rds")))
ind$modelloc <- factor(ind$modelloc, levels = models)
ind <- ind |>
  group_by(modelloc) |>
  mutate(gmean = exp(mean(log_est))) |>
  ungroup()

indd <- map_dfr(models, \(m) readRDS(paste0("data-generated/ind-sog-depth", m, ".rds")))
indd$modelloc <- factor(indd$modelloc, levels = models)
indd <- indd |>
  group_by(modelloc) |>
  mutate(gmean = exp(mean(log_est))) |>
  ungroup()

ind <- rbind(ind, indd)

# all years, by model
# g1 <- ggplot(ind, aes(as.factor(year), est, ymin = lwr, ymax = upr)) +
#   geom_pointrange(position = position_dodge(width = 0.25)) +
#   facet_wrap(~modelloc, ncol = 1, scales = "free_y") +
#   theme_classic()
# g1
# ggsave("figures/index-all-years.pdf", g1, width = 5, height = 7)

g1 <- ggplot(ind, aes(as.factor(year), est, ymin = lwr, ymax = upr, group = type, colour = type)) +
  geom_pointrange(position = position_dodge(width = 0.25)) +
  facet_wrap(~modelloc, ncol = 1, scales = "free_y") +
  theme_classic()
g1
#ggsave("figures/index-all-years-all-models.pdf", g1, width = 5, height = 7)


# surveyed years only
g2 <- ind |>
  filter(model == "yrs_surved") |>
  ggplot(aes(as.factor(year), est, ymin = lwr, ymax = upr, group = type, colour = type)) +
  geom_pointrange(position = position_dodge(width = 0.25)) +
  facet_wrap(~modelloc, ncol = 1, scales = "free_y") +
  theme_classic()
g2
#ggsave("figures/index-surveyed-years.pdf", g2, width = 5, height = 7)


# drop interpolated (grey) years before the HBLL starts; they carry no data
first_hbll <- min(filter(ind, modelloc == "hbll-n-s", model == "yrs_surved")$year)
ind_panel <- ind |> filter(!(model == "yrs_interp" & year < first_hbll))
x <- palette.colors(palette = "Okabe-Ito")

gg2 <- ind_panel %>%
  ggplot(aes(year, est/gmean, ymin = lwr/gmean, ymax = upr/gmean, group = modelloc, colour = modelloc)) + geom_point(data = filter(ind_panel, model == "yrs_surved"), aes(group = modelloc, colour = modelloc), size = 2) +
  geom_point(data = filter(ind_panel, model == "yrs_interp"), aes(group = modelloc), colour = "grey80", size = 2) + geom_pointrange(data = filter(ind_panel, model == "yrs_interp"), position = position_dodge(width = 0.25), colour = "grey80") +
  geom_pointrange(data = filter(ind_panel, model == "yrs_surved"), position = position_dodge(width = 0.25)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  #scale_fill_manual(values = x[c(4,4,  2)]) +
  #scale_colour_manual(values = x[c(4,4, 2)]) +
  scale_fill_manual(name = "Survey",
                      values = x[c(1,4,6)],
                      labels = c(
                        "Dogfish J-hook and circle",
                        "HBLL",
                        "HBLL/Dogfish J-hook and circle"
                      )) +
  scale_colour_manual(values = x[c(1,4,6)]) +
  labs(x = "Year", y = "Relative abundance index") +
  facet_wrap(~modelloc, nrow = 3, ncol = 1,
             labeller = labeller(
               modelloc = c(
                 "hbll-n-s" = "HBLL",
                 "dog-j-circle" = "SoG dog circle/J-hook",
                 "hblldog" = "HBLL & SoG circle/J-hook"
               )
             )
  ) +
  guides(colour = "none") +
  ggsidekick::theme_sleek() +
  theme(panel.grid.major = element_line(colour = "grey90", linewidth = 0.3))

gg2

ggsave("figures/stitched_indexes_panel.pdf", gg2, width = 4, height = 8)



# depth-bin indices (01b-index-depths.R)--------------------------------
# each bin's index is divided by its geometric mean
ind_depth <- bind_rows(
  readRDS("output/ind-depth-bin-shallow.rds"),
  readRDS("output/ind-depth-bin-deep.rds")
) |>
  group_by(loc) |>
  mutate(gmean = exp(mean(log_est))) |>
  ungroup()

dodge <- position_dodge(width = 0.5)
depth_cols <- c(shallow = "#d8b365", deep = "#5ab4ac") # deep = darker
g_depth <- ind_depth |>
  mutate(est2 = est / gmean, lwrc = lwr / gmean, uprc = upr / gmean) |>
  ggplot(aes(year, est2, ymin = lwrc, ymax = uprc, colour = loc, fill = loc)) +
  geom_linerange(position = dodge) +
  geom_line(aes(group = loc), position = dodge) +
  geom_point(shape = 21, colour = "white", position = dodge, size = 2) +
  scale_colour_manual(values = depth_cols, breaks = c("shallow", "deep")) +
  scale_fill_manual(values = depth_cols, breaks = c("shallow", "deep")) +
  labs(x = "Year", y = "Standardized Abundance index", colour = "Depth bin", fill = "Depth bin") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  theme_sleek() +
  theme(panel.grid.major = element_line(colour = "grey90", linewidth = 0.3)) +
  scale_x_continuous(breaks = seq(2000, 2030, 5)) +
  theme(legend.position = "inside", legend.position.inside = c(0.85, 0.85))
g_depth
ggsave("figures/depth-bin-figure.pdf", g_depth, width = 5, height = 4)

# dogfish survey depth-bin indices (01e-index-depths-dog.R)----------------
# same style as above; surveyed years only, each bin divided by its
# geometric mean over those years
ind_depth_dog <- bind_rows(
  readRDS("output/ind-depth-bin-dog-shallow.rds"),
  readRDS("output/ind-depth-bin-dog-deep.rds")
) |>
  filter(surveyed) |>
  group_by(loc) |>
  mutate(gmean = exp(mean(log_est))) |>
  ungroup()

g_depth_dog <- ind_depth_dog |>
  mutate(est2 = est / gmean, lwrc = lwr / gmean, uprc = upr / gmean) |>
  ggplot(aes(year, est2, ymin = lwrc, ymax = uprc, colour = loc, fill = loc)) +
  geom_linerange(position = dodge) +
  geom_line(aes(group = loc), position = dodge, alpha = 0.4) +
  geom_point(shape = 21, colour = "white", position = dodge, size = 2) +
  scale_colour_manual(values = depth_cols, breaks = c("shallow", "deep")) +
  scale_fill_manual(values = depth_cols, breaks = c("shallow", "deep")) +
  labs(x = "Year", y = "Abundance index", colour = "Depth bin", fill = "Depth bin") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  theme_sleek() +
  theme(panel.grid.major = element_line(colour = "grey90", linewidth = 0.3)) +
  scale_x_continuous(breaks = seq(1985, 2025, 5)) +
  theme(legend.position = "inside", legend.position.inside = c(0.85, 0.85))
g_depth_dog
ggsave("figures/depth-bin-figure-dog.pdf", g_depth_dog, width = 5, height = 4)
ggsave("figures/depth-bin-figure-dog.png", g_depth_dog, width = 5, height = 4)



# indices plot one panel --------------------------------------------------

# combined indices and centered and scale indices figures
library(tidyverse)
library(ggplot2)

index1 <- readRDS(file = paste0("data-generated/ind-sog-intonly", "hblldog", ".rds")) |>
  mutate(gmean = exp(mean(log_est))) |> # geometric mean of the index
  mutate(est_c = est / gmean, lwr_c = lwr / gmean, upr_c = upr / gmean)

index2 <- readRDS(file = paste0("data-generated/ind-sog-intonly", "hbll-n-s", ".rds")) |>
  mutate(gmean = exp(mean(log_est))) |> # geometric mean of the index
  mutate(est_c = est / gmean, lwr_c = lwr / gmean, upr_c = upr / gmean)

index3 <- readRDS(file = paste0("data-generated/ind-sog-intonly", "dog-j-circle", ".rds")) |>
  mutate(gmean = exp(mean(log_est))) |> # geometric mean of the index
  mutate(est_c = est / gmean, lwr_c = lwr / gmean, upr_c = upr / gmean)

ind <- bind_rows(index1, index2, index3)
ind$group <- paste0(ind$modelloc, ind$type)
ind$modelloc <- factor(ind$modelloc, levels = c("dog-j-circle", "hbll-n-s", "hblldog"))

x <- palette.colors(palette = "Okabe-Ito")

first_hbll <- min(filter(ind, modelloc == "hbll-n-s", model == "yrs_surved")$year)
ind_panel <- ind |> filter(!(model == "yrs_interp" & year < first_hbll))


gg2 <- ind_panel %>%
  ggplot(aes(year, est/gmean, ymin = lwr/gmean, ymax = upr/gmean, group = modelloc, colour = modelloc)) +
  geom_point(data = filter(ind_panel, model == "yrs_surved"), aes(group = modelloc, colour = modelloc), size = 2) +
  geom_point(data = filter(ind_panel, model == "yrs_interp"), aes(group = modelloc), colour = "grey80", size = 2) +
  geom_line(data = ind_panel, aes(group = modelloc, colour = modelloc), size = 2) +
  geom_pointrange(data = filter(ind_panel, model == "yrs_interp"), position = position_dodge(width = 0.25), colour = "grey80") +
  geom_pointrange(data = filter(ind_panel, model == "yrs_surved"), position = position_dodge(width = 0.25)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  #scale_fill_manual(values = x[c(4,4,  2)]) +
  #scale_colour_manual(values = x[c(4,4, 2)]) +
  scale_fill_manual(name = "Survey",
                    values = x[c(1,4,6)],
                    labels = c(
                      "Dogfish J-hook and circle",
                      "HBLL",
                      "HBLL/Dogfish J-hook and circle"
                    )) +
  scale_colour_manual(name = "Survey",
                      values = x[c(1,4,6)],
                      labels = c(
                        "Dogfish J-hook and circle",
                        "HBLL",
                        "HBLL/Dogfish J-hook and circle"
                      )) +
  labs(x = "Year", y = "Standardized relative abundance index") +
  #guides(colour = "none") +
  ggsidekick::theme_sleek() +
  theme(panel.grid.major = element_line(colour = "grey90", linewidth = 0.3))

gg2

ggsave("figures/stitched_indexes.jpg", gg2, width = 6, height = 4)
