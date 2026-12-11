library(sf)
library(tidyverse)
library(sp)
library(lubridate)

spring <- seq(12, 25, 1)
summer <- seq(26, 38, 1)
winter <- c(seq(1, 11, 1), 52)
fall <- seq(39, 51, 1)

samps <- readRDS("data-raw/dogfish_samples_getall.rds")
sets <- readRDS("data-raw/dogfish_sets_getall.rds") |>
  dplyr::select(year, fishing_event_id) |>
  distinct()
samps <- left_join(samps, sets)

final <- sets |>
  mutate(
    survey_sep = case_when(
      # HBLL surveys
      survey_abbrev %in% c("HBLL INS S", "HBLL INS N") ~ survey_abbrev,

      # Historical dogfish surveys
      year %in% c(1986, 1989) ~ "dog-jhook",
      year %in% c(2005, 2008, 2011, 2014, 2019) & # dog surveys
        survey_abbrev == "DOG" ~ "dog",

      # 2024 surveys
      year == 2024 & hooksize_desc == "12/0" ~ "dog-jhook",
      year == 2024 & hooksize_desc == "14/0" ~ "dog comp",

      # HBLL comparative surveys (2019, 2022, 2023)
      year %in% c(2019, 2022, 2023) &
        activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS" &
        hooksize_desc == "13/0" ~ "hbll comp",
      year %in% c(2019, 2022, 2023) &
        activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS" &
        hooksize_desc == "14/0" ~ "dog comp",
      year == 2023 &
        activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS" &
        hooksize_desc == "12/0" ~ "dog-jhook",

      # 2004 comparative survey
      year == 2004 & survey_abbrev == "OTHER" &
        hooksize_desc == "14/0" ~ "dog comp",
      year == 2004 & survey_abbrev == "OTHER" &
        hooksize_desc == "12/0" ~ "dog-jhook",
      TRUE ~ NA_character_
    )
  )


samplesf <- samplesf |>
  mutate(
    is_comp = activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS",

    survey_timing = case_when(

      # 2004 comparative survey
      year == 2004 & survey_abbrev == "OTHER" &
        hooksize_desc == "12/0" ~ "dog-jhook",

      year == 2004 & survey_abbrev == "OTHER" &
        hooksize_desc == "14/0" ~ "dog",

      # 2019 and 2022 comparative surveys
      year %in% c(2019, 2022) & is_comp &
        hooksize_desc %in% c("13/0", "14/0") ~ "hbll",

      # 2023 comparative survey: J-hooks
      year == 2023 & is_comp &
        hooksize_desc == "12/0" ~ "dog-jhook",

      # 2023 comparative survey: HBLL timing
      year == 2023 & is_comp &
        hooksize_desc %in% c("13/0", "14/0") &
        (month == 8 | (month == 9 & day < 27)) ~ "hbll",

      # 2023 comparative survey: Dogfish timing
      year == 2023 & is_comp &
        (month == 10 |
           (month == 9 & day >= 27 &
              hooksize_desc %in% c("13/0", "14/0"))) ~ "dog",

      # 2024 comparative survey
      year == 2024 & is_comp &
        hooksize_desc == "12/0" ~ "dog-jhook",

      year == 2024 & is_comp &
        hooksize_desc == "14/0" ~ "dog",

      # Regular HBLL surveys
      survey_abbrev %in% c("HBLL INS S", "HBLL INS N") ~ survey_abbrev,

      # Historical dogfish surveys
      year %in% c(1986, 1989) ~ "dog-jhook",

      year %in% c(2005, 2008, 2010, 2011, 2014) &
        survey_abbrev == "DOG" ~ "dog",

      TRUE ~ NA_character_
    )
  ) |>
  select(-is_comp)


#add season based on week of survey and definitions above
samplesf <- samplesf |>
  mutate(
    retrieve = as.Date(time_begin_retrieval, format = "%Y-%m-%d h:m:s"),
    julian = lubridate::yday(retrieve),
    week = lubridate::week(retrieve)
  )

samplesf <- samplesf |>
  mutate(season = ifelse(week %in% spring, "2", ifelse(week %in% summer, "3", ifelse(week %in% fall, "4", "1"))))

# so I can put the different surveys into a model and account for julian date after (the seasonal component of the comparison work)
samplesf <- samplesf |>
  mutate(survey_lumped = case_when(
    hooksize_desc == "13/0" ~ "hbll",
    hooksize_desc == "14/0" ~ "dog",
    hooksize_desc == "12/0" ~ "dog-jhook"))

x <- filter(samplesf, is.na(survey_sep) == TRUE)
unique(x$survey_abbrev)
unique(x$fishing_event_id) # why does this fishing event not have a parent event id??, this is also not found in the sets dataframe

samplesf <-
  samplesf |>
  mutate(
    date = as.Date(sample_date, format = "%Y-%m-%d"),
    julian = lubridate::yday(date),
    month = lubridate::month(date)
  )

# remove for now
samples <- filter(samplesf, fishing_event_id != 5490376) #<- check this
saveRDS(samples, "data-raw/dogfish_samples_cleaned.rds")
