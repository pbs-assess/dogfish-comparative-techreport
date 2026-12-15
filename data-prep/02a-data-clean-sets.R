library(sf)
library(tidyverse)
library(sp)

spring <- seq(12, 25, 1)
summer <- seq(26, 38, 1)
winter <- c(seq(1, 11, 1), 52)
fall <- seq(39, 51, 1)

sets <- readRDS("data-raw/dogfish_sets_getall.rds")


# fix 2004 soak times  --------
# soak times are not in the this database but are in the 2005 tech report

sets1 <- sets |>
  mutate(erase = ifelse(year == 2004 & survey_abbrev == "OTHER", "erase", "keep")) |>
  filter(erase == "keep") |>
  dplyr::select(-erase)
comp2004 <- sets |> filter(year == 2004 & survey_abbrev == "OTHER")

test <- comp2004 |>
  dplyr::select(time_retrieved, grouping_desc, duration_min, latitude, longitude) |>
  distinct()
test <- test |>
  dplyr::select(time_retrieved) |>
  mutate(time_retrieved = as.POSIXct(time_retrieved, format("%H:%M:%S"), tz = "UTC"))
test <- test %>% arrange(time_retrieved)
time <- format(test$time_retrieved, "%H:%M:%S")

location <- c("Hornby Island", "Hornby Island", "Hornby Island", "Hornby Island", "Sinclair Bank", "Sinclair Bank", "Sinclair Bank", "Sinclair Bank", "Epsom Point", "Epsom Point", "Epsom Point", "Halibut Bank", "Halibut Bank", "Halibut Bank", "Halibut Bank", "Porlier Pass", "Porlier Pass", "Porlier Pass", "Porlier Pass", "Active Pass", "Active Pass", "Active Pass", "Northumberland Channel")
depth <- c(1, 2, 3, 4, 4, 3, 2, 1, 4, 2, 1, 3, 3, 4, 2, 4, 3, 1, 2, 5, 4, 5, NA)
duration_min <- c(124, 144, 167, 121, 128, 178, 129, 130, 132, 179, 107, 126, 136, 132, 143, 139, 135, 131, 122, 128, 128, 96, 84)
time <- time

comp <- data.frame(location, depth, duration_min, time)
depthd <- data.frame(depth = c(1, 2, 3, 4, 5), depthm = c("0 - 55 m", "56 - 110 m", "111 - 165 m", "166 - 220 m", "> 220 m"))
comp <- left_join(comp, depthd)
comp <- comp |> mutate(grouping_desc = paste0("SoG Dogfish Site ", location, ", Depth Stratum ", depth, ": ", depthm))
comp <- comp |> dplyr::select(grouping_desc, duration_min, time)

comp2004 <- comp2004 |>
  mutate(time = format(time_retrieved, "%H:%M:%S")) |>
  dplyr::select(-duration_min)
comp2004 <- left_join(comp2004, comp) |>
  dplyr::select(-time)


sets <- rbind(sets1, comp2004)

# QA/QC dates and depth--------------------------------
# create a consistent grouping depth id
# can use the depth_m column in the model however, may be useful to have a consistent grouping depth id if we change the grid prediction cells to shallow or deep

# check depths
unique(sets$grouping_desc) # NAs and a 'SOG Dogfish Site'
unique(sets$grouping_depth_id) # inconsistent

sets_nas <- sets |>
  filter(is.na(grouping_desc) == TRUE) |>
  mutate(grouping_desc = case_when(
    depth_m <= 55 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 0 - 55 m",
    depth_m > 55 & depth_m <= 110 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 56 - 110 m",
    depth_m > 110 & depth_m <= 165 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 111 - 165 m",
    depth_m > 165 & depth_m <= 220 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 166 - 220 m",
    depth_m > 220 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish > 220 m",
    depth_m <= 70 & survey_abbrev == "HBLL INS N" ~ "HBLL IN North, 40 - 70 m",
    depth_m > 70 & survey_abbrev == "HBLL INS N" ~ "HBLL IN North, 71 - 100 m",
    depth_m <= 70 & survey_abbrev == "HBLL INS S" ~ "HBLL IN South, 40 - 70 m",
    depth_m > 70 & survey_abbrev == "HBLL INS S" ~ "HBLL IN South, 71 - 100 m"
  ))

sets <- bind_rows(sets_nas, filter(sets, is.na(grouping_desc) != TRUE))

unique(sets$grouping_depth_id) # inconsistent

sets <- sets |>
  mutate(grouping_depth_id = case_when(
    grouping_desc == "SoG Dogfish 0 - 55 m" ~ 1,
    grouping_desc == "SoG Dogfish 56 - 110 m" ~ 2,
    grouping_desc == "SoG Dogfish 111 - 165 m" ~ 3,
    grouping_desc == "SoG Dogfish 166 - 220 m" ~ 4,
    grouping_desc == "SoG Dogfish > 220 m" ~ 5,
    grouping_desc == "HBLL IN North, 40 - 70 m" ~ 1,
    grouping_desc == "HBLL IN South, 40 - 70 m" ~ 1,
    grouping_desc == "HBLL IN North, 71 - 100 m" ~ 2,
    grouping_desc == "HBLL IN South, 71 - 100 m" ~ 2
  ))

# check
sets |>
  filter(is.na(grouping_depth_id)) |>
  count(survey_abbrev, grouping_desc, sort = TRUE)

sets |>
  filter(grouping_desc == "SoG Dogfish Site") # none, fixed now
unique(sets$grouping_depth_id) # good


# QA/QC soak time  -----------------------------------------------------

range(sets$duration_min, na.rm = TRUE)

sets <- sets |>
  mutate(
    retrieve = as.Date(time_begin_retrieval, format = "%Y-%m-%d h:m:s"),
    julian = lubridate::yday(retrieve),
    week = lubridate::week(retrieve)
  )

# some soaks are NA - fix this!
sets |>
  filter(is.na(duration_min)) |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  count(year)

sets |>
  filter(is.na(duration_min == TRUE)) |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  group_by(year) |>
  tally() # lots of 2005s missing too soak time should have been consistently 2 hours at this time, the time_end_deployment was not recorded in 2005

# 2005 was two hour soak, adding that in (120 min protocol), however, maybe worth investigating
sets <- sets |> #other years have missing soak times see above but not changing them incase that are NAs for a reason
  mutate(
    soak = case_when(
      year == 2005 & is.na(duration_min) ~ 120,
      TRUE ~ duration_min
    )
  )


# 2004 Northumberland Channel set: depth is NA in the typed vector above, so it
# misses the join; soak of 84 min from the 2005 tech report
sets <- sets |> mutate(soak = ifelse(fishing_event_id == 5490376, 84, soak))

# sets <- sets |>
#   mutate(
#     retrieve = as.Date(time_begin_retrieval, format = "%Y-%m-%d h:m:s"),
#     julian = lubridate::yday(retrieve),
#     week = lubridate::week(retrieve))

# Add grouping code for survey ---------------------------------------------

# this is so I can look at trends through time, design based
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


final <- final |>
  mutate(survey_lumped = case_when(
    hooksize_desc == "13/0" ~ "hbll",
    hooksize_desc == "14/0" ~ "dog",
    hooksize_desc == "12/0" ~ "dog-jhook"
  ))

# add season based on week of survey and definitions above
final <- final |>
  mutate(
    season = case_when(
      is.na(week) ~ NA_character_,
      week %in% spring ~ "2",
      week %in% summer ~ "3",
      week %in% fall ~ "4",
      TRUE ~ "1"
    )
  )


range(final$soak)
filter(final, is.na(soak) == TRUE) |> tally()

# keep usable sets (1, 17) and the comparison sets (0); drops FAIL (5),
# closed-area (28) and test (23) sets, including both overnight soaks
final <- filter(final, usability_code %in% c(0, 1, 17))
final <- filter(final, lglsp_hook_count != 0)

final$offset_hksoak <- log(final$lglsp_hook_count * final$soak) # nas created, thats ok
final$offset <- log(final$lglsp_hook_count)
final$log_botdepth <- log(final$depth_m)
saveRDS(final, "data-generated/dogfish_sets_cleaned_getall.rds")
