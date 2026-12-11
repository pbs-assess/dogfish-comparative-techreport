#heatmap figure of the structures collected per survey type
#for hbll inside n and s, and sog dogfish survey
#include the comp work seperately to not mix up regular


#library(tidyverse)
#library(scales)
library(gfplot)
library(gfdata)
library(dplyr)


samps <- readRDS("data-raw/dogfish_samples_cleaned.rds")

unique(samps$maturity_convention_desc)
glimpse(samps)
unique(samps$age_specimen_collected) #no ages in database need a different data pull I think...

# Extract biological sampling data
samps <- gfdata::get_survey_samples("north pacific spiny dogfish")
#need to join with with the sets data to get the dates and hooksize information.

sets <- gfdata::get_survey_sets("north pacific spiny dogfish", ssid = c(76, 48, 39, 40)) |>
 dplyr::select(year, fishing_event_id, hooksize_desc, date, survey_abbrev, month, day, time_deployed)

sampsj <- left_join(samps, sets)

sampsj <- filter(sampsj, survey_abbrev %in% c("HBLL INS N", "HBLL INS S", "OTHER", "DOG"))

# clean up survey abbrev names, move 2004 to dog and the 2023 survey to dog (half of it, the hbll circle hooks remain in the OTHER)
sampsj2 <- sampsj |>
  mutate(survey_lumped = ifelse(survey_abbrev %in% c("HBLL INS S", "HBLL INS N"), "HBLL INS",
                                ifelse(survey_abbrev == "DOG", "SoG Dogfish circle and J-hook",
                                       ifelse(survey_abbrev == "OTHER" & year == 2004, "SoG Dogfish circle and J-hook",
                                              ifelse(survey_abbrev == "OTHER" & year == 2023, "SoG Dogfish circle and J-hook", NA)))))



# Four survey names
surveys <- c(
  "HBLL INS N",
  "HBLL INS S"
#  "SoG dogfish circle",
#  "SoG dogfish J-hook"
)


# Create one plot for each survey
plots <- lapply(surveys, function(s) {

d <- samps |>
    filter(survey_abbrev == s)

d2 <- gfplot::tidy_sample_avail(
  d,
  year_range = c(1986, 2026)
)

col = c( #colours to match gfsynopsis
  "#18006B",
  "#5500A0",
  "#A0008B",
  "#E04B5A",
  "#F77B35"
)

p <- gfplot::plot_sample_avail(
  d2,
  year_range = c(1986, 2026),
  title = s,
  palette = "Greys") +
  #geom_tile(data = filter(ddog == 0), colour = "grey90", fill = "white") +
  #geom_tile(aes_string(fill = "n_plot")) +
  scale_fill_gradientn(
    colours = col,
    name = s,
    na.value = "white"
  )
})

names(plots) <- surveys


# Combine into a 2 x 2 panel
combined_plot <- cowplot::plot_grid(
  plotlist = plots,
  ncol = 1,
  #labels = c("A", "B", "C", "D"),
  labels = NULL,
  label_size = 14,
  align = "hv"
)

combined_plot

ggsave("figures/biological_data_heatmap.png", width = 9, height = 4)
