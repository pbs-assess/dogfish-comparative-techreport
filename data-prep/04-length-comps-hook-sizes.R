# length comps for 2004, 2005 onwards HBLL hooks
# trying to see if something is different with the 2004 year to account for the difference between the estimate catch

library(tidyverse)

samps <- readRDS("data-raw/dogfish_samples_cleaned.rds")
final <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") #<- no sex in the set data use sample data

# comp work summary and figures -------------------------------------------
comp <- samps |>
  filter(year %in% c(2004, 2023) & activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS" & hooksize_desc == "14/0" | year %in% c(2005, 2008, 2011, 2019 & !(survey_abbrev %in% c("HBLL INS S", "HBLL INS N")) & hooksize_desc == "14/0"))
jhook <- filter(comp, hooksize_desc %in%  c("12/0", "13/0"))
comp <- filter(comp, !fishing_event_id %in% c(jhook$fishing_event_id))

#keep j hook
jhook <- samps |>
  filter(year %in% c(2004) & activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS" & hooksize_desc == "12/0" | year %in% c(1986, 1989) & hooksize_desc == "12/0")
#jhook <- filter(comp, hooksize_desc %in%  c("12/0", "13/0"))
#comp <- filter(comp, !fishing_event_id %in% c(jhook$fishing_event_id))

# length comps across surveys
comp <- comp |>
  filter(sex %in% c(1, 2)) |>
  mutate(id = paste0(year, survey_timing, hooksize_desc)) |>
  mutate(label = paste(survey_timing, year, hooksize_desc))
unique(comp$label)

comp <- comp |> mutate(sex_text = ifelse(sex == 1, "male", ifelse(sex == 2, "female", "NA")))
comp <- comp |>
  mutate(survey_timing = forcats::fct_relevel(
    survey_timing,
    "hbll", "dog"
  ))
comp <- comp |>
  mutate(surveytimingyear = paste(survey_timing, year))

comp |> group_by(year) |> tally()
jhook |> group_by(year) |> tally()

fig <-
  comp |>
  #filter(sex_text == "female") |>
  filter(surveytimingyear != "hbll 2023") |>
  group_by(id) |>
  #filter(sex_text %in% c("male", "female")) |>
  # filter(id == "hbll 2023") |>
  ggplot(aes(as.factor(year), length, group = as.factor(id), fill = as.factor(sex_text))) +
  geom_jitter(alpha = 0.05) +
  geom_violin(
    alpha = 0.45,
    draw_quantiles = c(0.25, 0.5, 0.75),
    trim = TRUE
  ) +
  #geom_density() +
  facet_grid(rows = vars(survey_timing), cols = vars(sex_text), scales = "free") +
  theme_classic() +
  # theme(strip.text.x = element_blank()) +
  scale_fill_manual(values = c("grey20", "grey80"), guide = NULL) +
  #labs(fill = "Sex") +
  labs(x = "Year of SoG dogfish survey (circle hook)", y = "Length (TLext, cm)") +
  theme(
    axis.text = element_text(size = 15),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15)
  )
fig

jhook <- jhook |>
  filter(sex %in% c(1, 2)) |>
  mutate(id = paste0(year, survey_timing, hooksize_desc)) |>
  mutate(label = paste(survey_timing, year, hooksize_desc))

jhook <- jhook |> mutate(sex_text = ifelse(sex == 1, "male", ifelse(sex == 2, "female", "NA")))
# jhook <- jhook |>
#   mutate(survey_timing = forcats::fct_relevel(
#     survey_timing,
#     "hbll", "dog"
#   ))
jhook <- jhook |>
  mutate(surveytimingyear = paste(survey_timing, year))


fig2 <-
  jhook |>
  filter(sex_text %in% c("male", "female")) |>
  group_by(id) |>
  # filter(id == "hbll 2023") |>
  ggplot(aes(as.factor(year), length, group = as.factor(year), fill = as.factor(sex_text))) +
  geom_jitter(alpha = 0.05) +
  geom_violin(
    alpha = 0.45,
    draw_quantiles = c(0.25, 0.5, 0.75),
    trim = TRUE
  ) +
  facet_grid(rows = vars(survey_timing), cols = vars(sex_text), scales = "free") +
  theme_classic() +
  # theme(axis.text.x = element_blank(), axis.title.x = element_blank(), axis.ticks.x = element_blank()) +
  # theme(axis.text.x = element_blank()) +
  scale_fill_manual(values = c("grey30", "grey80"), guide = NULL) +
  scale_colour_manual(values = c("grey30", "grey80"), guide = NULL) +
  #labs(fill = "Sex") +
  labs(x = "Year of SoG dogfish survey (J-hook)", y = "Length (TLext, cm)") +
  theme(
    axis.text = element_text(size = 15),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15)
  )

fig2

cv <- cowplot::plot_grid(
  fig, fig2,
  ncol = 1,
  nrow = 2,
  labels = c("(a)", "(b)"), # Labels for each plot
  # align = "hv",
  rel_heights = c(1.5, 1),
  rel_widths = rep(0.75, 1)
)

cv

ggsave(paste0("figures/length-plots-dogfish-surveys.png"), cv, height = 9, width = 7, dpi = 200)



fig3 <-
  comp |>
  group_by(year, sex_text) |>
  summarize(sum = n()) |>
  #filter(surveytimingyear != "hbll 2023") |>
  #group_by(id) |>
  #filter(sex_text %in% c("male", "female")) |>
  # filter(id == "hbll 2023") |>
  ggplot(aes(as.factor(year), sum, group = as.factor(sex_text), colour = as.factor(sex_text))) +
  geom_jitter(alpha = 0.05) +
  geom_line() +
  #geom_density() +
  #facet_grid(rows = vars(survey_timing), cols = vars(sex_text), scales = "free") +
  theme_classic() +
  # theme(strip.text.x = element_blank()) +
  #scale_fill_manual(values = c("grey20", "grey80"), guide = NULL) +
  #labs(fill = "Sex") +
  #labs(x = "Year of SoG dogfish survey (circle hook)", y = "Length (TLext, cm)") +
  theme(
    axis.text = element_text(size = 15),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15)
  )
fig3


fig4 <-
  jhook |>
  group_by(year, sex_text) |>
  summarize(sum = n()) |>
  #filter(surveytimingyear != "hbll 2023") |>
  #group_by(id) |>
  #filter(sex_text %in% c("male", "female")) |>
  # filter(id == "hbll 2023") |>
  ggplot(aes(as.factor(year), sum, group = as.factor(sex_text), colour = as.factor(sex_text))) +
  geom_jitter(alpha = 0.05) +
  geom_line() +
  #geom_density() +
  #facet_grid(rows = vars(survey_timing), cols = vars(sex_text), scales = "free") +
  theme_classic() +
  # theme(strip.text.x = element_blank()) +
  #scale_fill_manual(values = c("grey20", "grey80"), guide = NULL) +
  #labs(fill = "Sex") +
  #labs(x = "Year of SoG dogfish survey (circle hook)", y = "Length (TLext, cm)") +
  theme(
    axis.text = element_text(size = 15),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15)
  )
fig4

