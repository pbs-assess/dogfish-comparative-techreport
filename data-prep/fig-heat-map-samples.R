# heatmap figure of the structures collected per survey type
# for hbll inside n and s, and sog dogfish survey
# include the comp work seperately to not mix up regular

library(gfplot)
library(gfdata)
library(dplyr)

samps <- readRDS("data-raw/dogfish_samples_getall.rds")
samps$ageing_method_code <-  NA #NOTE <- change the pull code for this, this column and age is needed for the gfplot code to work
samps$age <-  NA
sampsa  <- samps |> dplyr::select(year, fishing_event_id, survey_abbrev, specimen_id, ageing_method_code, age_specimen_collected, species_common_name, age, length, weight, maturity_code, hooksize_desc)

sets <- readRDS("data-raw/dogfish_sets_getall.rds") |>
  dplyr::select(year, fishing_event_id, activity_desc, hooksize_desc, time_deployed, survey_abbrev, month, day, time_deployed)

sampsj <- left_join(sampsa, sets) #need hook info and time deployed to parse out surveys

sampsj <- filter(sampsj, survey_abbrev %in% c("HBLL INS N", "HBLL INS S", "OTHER", "DOG"))

# clean up survey abbrev names, move 2004 to dog and the 2023 survey to dog (half of it, the hbll circle hooks remain in the OTHER)
sampsj2 <- sampsj |>
  mutate(survey_lumped = ifelse(survey_abbrev %in% c("HBLL INS S", "HBLL INS N"), "HBLL INS",
    ifelse(survey_abbrev == "DOG", "SoG dogfish circle and J-hook",
      ifelse(survey_abbrev == "OTHER" & year == 2004, "SoG dogfish circle and J-hook",
        ifelse(survey_abbrev == "OTHER" & year == 2023 & hooksize_desc == "14/0", "SoG dogfish circle and J-hook", survey_abbrev)
      )
    )
  ))

#move j hook comp sets to the sog dogfish circle and jhook
jhookid <- sets |>
   filter(grepl("COMPARISON", activity_desc) & hooksize_desc == "12/0" & year %in% c(2023, 2024)) |>
   pull(fishing_event_id)

sampsj2 <- sampsj2 |> mutate(survey_lumped = ifelse(fishing_event_id %in% c(jhookid),
                                             "SoG dogfish circle and J-hook",
                                             survey_lumped))
# Four survey names
surveys <- c(
"HBLL INS",
  "SoG dogfish circle and J-hook",
  "OTHER"
)


# Create one plot for each survey
plots <- lapply(surveys, function(s) {
  d <- sampsj2 |>
    filter(survey_lumped == s)

  d2 <- gfplot::tidy_sample_avail(
    d,
    year_range = c(1986, 2026)
  )

  col <- c( # colours to match gfsynopsis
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
    palette = "Greys"
  ) +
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
  # labels = c("A", "B", "C", "D"),
  labels = NULL,
  label_size = 14,
  align = "hv"
)

combined_plot

ggsave("figures/biological_data_heatmap.png", width = 7, height = 4)
