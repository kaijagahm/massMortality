# Script to examine individual behavior changes before/after mortalities
library(tidyverse)
library(sf)

source("R/functions.R")
source("R/getEdges_new_2026-02-01.R")
clusters_kept <- readRDS("data/created/clusters_kept.RDS")

deaths_clustered <- readRDS("data/created/mm_sub_recent.RDS")
cluster_dates <- deaths_clustered %>% 
  filter(cluster_eps5min2 != 0) %>%
  group_by(cluster_eps5min2) %>%
  summarize(mindate = min(date), maxdate = max(date)) %>%
  mutate(before_start_date = mindate-lubridate::days(5), before_end_date = mindate-lubridate::days(1),
         after_start_date = maxdate+lubridate::days(1),
         after_end_date = maxdate+lubridate::days(5))
nms <- cluster_dates$cluster_eps5min2

cluster_before_data <- readRDS("data/created/cluster_before_data.RDS")
cluster_after_data <- readRDS("data/created/cluster_after_data.RDS") # created by 04_beforeafter_realsimulated.R
tar_load(downsampled_masked) # full data, from which to pull the info about the comparisons

# Individual behavior before/after: observed ----------------------------------
# Behaviors to check  (picking simple ones that will be easy to calculate for now)
# daily space use (keep it simple--just the convex hull for now)
# daily max displacement
# % daylight points in flight

get_behaviors <- function(data){
  summs <- data %>%
    filter(daylight == "day") %>%
    arrange(individual_local_identifier, date_il, timestamp_il) %>%
    group_by(individual_local_identifier, date_il) %>%
    summarize(
      n_points   = n(),
      prop_flight = mean(ground_speed > 4),
      max_disp_m = max(as.numeric(st_distance(geometry, geometry[1]))),
      area_m2    = as.numeric(st_area(st_convex_hull(st_combine(geometry)))),
      do_union   = FALSE,
      .groups    = "drop"
    ) %>%
    st_drop_geometry()
  return(summs)
}

behaviors_before_obs <- map(cluster_before_data, get_behaviors, .progress = T)
behaviors_after_obs <- map(cluster_after_data, get_behaviors, .progress = T)

behaviors_before_obs_df <- purrr::list_rbind(behaviors_before_obs, names_to = "cluster") %>%
  mutate(period = "before", cluster = as.numeric(cluster)) 
behaviors_after_obs_df <- purrr::list_rbind(behaviors_after_obs, names_to = "cluster") %>%
  mutate(period = "after", cluster = as.numeric(cluster))
behaviors_obs_df <- bind_rows(behaviors_before_obs_df, behaviors_after_obs_df)

# Pull out other before-after pairs for comparison ------------------------
# pairs of 5-day periods separated by whatever the average death period length is
inter_period_length <- 3 # approximately the length of the average death cluster

set.seed(3)
earlies <- cluster_dates$mindate - lubridate::days(180)
lates <- cluster_dates$maxdate + lubridate::days(180)
intervals <- map2(earlies, lates, ~seq(from = .x, to = .y, by = "day"))
n <- 100
after_ends <- map(intervals, ~{sample(.x, size = n, replace = F)})
after_beginnings <- map(after_ends, ~{.x-days(4)})
before_ends <- map(after_ends, ~{.x-days(7)})
before_beginnings <- map(after_ends, ~{.x-days(11)})

# split the data by date so we can easily reference it
dates <- downsampled_masked %>% group_by(date_il) %>% group_split(.keep = T)
names(dates) <- map_chr(dates, ~as.character(.x$date_il[1]))
rm(downsampled_masked)

## define some helpers
### get dataset
get_dataset <- function(begin_date, end_date){
  sequence <- as.character(seq(from = begin_date, to = end_date, by = "day"))
  dat_subsets <- dates[names(dates) %in% sequence]
  dat <- purrr::list_rbind(dat_subsets)
  return(dat)
}

# I'm not sure yet whether it makes sense to use the same periods of time for all individuals, or whether it makes sense to select random time subsets anew for each individual. For now I'm going to do the former because it's computationally easier (calculating the behaviors is quite time-consuming!) and because I suspect it might actually make the comparisons more valid, but I'm far from certain.

# outs <- vector(mode = "list", length = length(before_beginnings))
# for(i in 1:length(before_beginnings)){
#   behavs <- vector(mode = "list", length = length(before_beginnings[[i]]))
#   for(j in 1:length(before_beginnings[[i]])){
#     before_beginning <- before_beginnings[[i]][[j]]
#     before_end <- before_ends[[i]][[j]]
#     after_beginning <- after_beginnings[[i]][[j]]
#     after_end <- after_ends[[i]][[j]]
#     before_dat <- get_dataset(before_beginning, before_end)
#     after_dat <- get_dataset(after_beginning, after_end)
# 
#     before_behav <- get_behaviors(before_dat)
#     after_behav <- get_behaviors(after_dat)
#     behavs[[j]] <- list(before_behav, after_behav)
#     cat("for death cluster", i, ", completed iteration", j, "\n")
#   }
#   outs[[i]] <- behavs
#   cat("completed death cluster", i, "\n")
# }
# write_rds(outs, file = "data/created/behaviors.RDS")
behaviors <- readRDS("data/created/behaviors.RDS")

# Compile the data into a more usable format:
behaviors_df <- map_dfr(seq_along(behaviors), function(cl) {
  map_dfr(seq_along(behaviors[[cl]]), function(it) {
    set_names(behaviors[[cl]][[it]], c("before", "after")) %>%
      bind_rows(.id = "period") %>%
      mutate(cluster = cl, iteration = it)
  })
}) %>%
  mutate(
    period    = factor(period, levels = c("before", "after")),
    cluster   = as.integer(cluster),
    iteration = as.integer(iteration)
  ) %>%
  relocate(cluster, iteration, period) %>%
  filter(cluster %in% clusters_kept) # only keep the clusters where we actually lose tagged individuals

# Compute per-individual before/after differences ------------------------
# `group_cols` = the columns that identify an independent before/after pair
# (cluster + iteration for randomized data, just cluster for observed).
# Individuals missing from either period get NA for every diff.

compute_diffs <- function(behav_df, group_cols) {
  
  # 1. Average each behavior over days within period x individual
  means <- behav_df %>%
    group_by(across(all_of(c(group_cols, "period", "individual_local_identifier")))) %>%
    summarize(
      mn_n_points    = mean(n_points,    na.rm = TRUE),
      mn_prop_flight = mean(prop_flight, na.rm = TRUE),
      mn_max_disp_m  = mean(max_disp_m,  na.rm = TRUE),
      mn_area_m2     = mean(area_m2,     na.rm = TRUE),
      .groups = "drop"
    )
  
  # 2. Make sure BOTH periods exist for every individual x pair,
  #    so a missing period shows up as NA rather than a missing row
  means_complete <- means %>%
    mutate(period = factor(period, levels = c("before", "after"))) %>%
    complete(
      nesting(!!!syms(c(group_cols, "individual_local_identifier"))),
      period
    )
  
  # 3. Pivot wide and take after - before
  means_complete %>%
    pivot_wider(
      names_from  = period,
      values_from = starts_with("mn_"),
      names_glue  = "{.value}_{period}"
    ) %>%
    transmute(
      across(all_of(c(group_cols, "individual_local_identifier"))),
      diff_mn_n_points    = mn_n_points_after    - mn_n_points_before,
      diff_mn_prop_flight = mn_prop_flight_after - mn_prop_flight_before,
      diff_mn_max_disp_m  = mn_max_disp_m_after  - mn_max_disp_m_before,
      diff_mn_area_m2     = mn_area_m2_after     - mn_area_m2_before
    )
}

# Randomized (null distribution): one diff per individual x cluster x iteration
diffs_null <- compute_diffs(behaviors_df, group_cols = c("cluster", "iteration"))

# Observed: one diff per individual x cluster
diffs_obs <- compute_diffs(behaviors_obs_df, group_cols = "cluster")

# Compare:
obs_vs_null <- diffs_obs %>%
  pivot_longer(starts_with("diff_"), names_to = "metric", values_to = "obs") %>%
  left_join(
    diffs_null %>%
      pivot_longer(starts_with("diff_"), names_to = "metric", values_to = "null"),
    by = c("cluster", "individual_local_identifier", "metric")
  ) %>%
  group_by(cluster, individual_local_identifier, metric) %>%
  summarize(
    obs       = first(obs),
    n_null    = sum(!is.na(null)),                       # usable null pairs
    n_extreme = sum(abs(null) >= abs(obs), na.rm = TRUE), # null as or more extreme
    # +1 correction: the observed value counts as one possible draw,
    # so p can never be exactly 0
    p_value   = if_else(is.na(obs) | n_null == 0,
                        NA_real_,
                        (n_extreme + 1) / (n_null + 1)),
    .groups = "drop"
  )

obs_vs_null %>%
  filter(n_null > 75)

plot_diffs <- function(null, obs, metr, clst){
  null %>% pivot_longer(cols = starts_with("diff_"), names_to = "metric", values_to = "value") %>%
    filter(cluster == clst, metric == metr) %>%
    ggplot(aes(x = individual_local_identifier, y = value))+
    geom_boxplot(outlier.size = 0.1)+
    coord_flip()+
    geom_point(data = filter(pivot_longer(obs, cols = starts_with("diff_"), names_to = "metric", values_to = "value"), metric == metr, cluster == clst), col = "red")
}

names(diffs_obs)
plot_diffs(diffs_null, diffs_obs, metr = "diff_mn_n_points", clst = 20)
plot_diffs(diffs_null, diffs_obs, metr = "diff_mn_prop_flight", clst = 20)
plot_diffs(diffs_null, diffs_obs, metr = "diff_mn_max_disp_m", clst = 20)
plot_diffs(diffs_null, diffs_obs, metr = "diff_mn_area_m2", clst = 20)

# Order by value of the red points and map on age, how long before the mortality event they were tagged, etc.
# Sample for each individual
# Do we see more of an effect for the ones where the boxplots are smaller--any artifacts from the statistical procedure.
# Is the quick and dirty affecting our ability to make these conclusions?

plot_diffs(diffs_null, diffs_obs, metr = "diff_mn_prop_flight", clst = 10)

#Expect degree and strength to go down a lot more if they lose a friend than if they didn't lose their friend.
# Rewiring is quick at a global scale--suggests can look at individual level.

# Why would you expect it to change, and given the reason, which measure would you expect to best address the why

# Start with roosting, then feeding, then flight
