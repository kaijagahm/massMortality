# Flack-style before and after
# For each mortality, get:
# A: real network before
# A': real network before, but with individuals that die "removed" in silico
# B: real network after

library(targets)
library(tidyverse)
library(sf)
library(vultureUtils)
library(tidygraph)
library(ggraph)
source("R/functions.R")
source("R/getEdges_new_2026-02-01.R")

# Let's give a 1-day buffer before and after each death cluster, and then take a 5-day window backwards and forwards
deaths_clustered <- readRDS("data/created/mm_sub_recent.RDS")

# 1. Read in death cluster data
# 2. Read in GPS data before/after deaths--make sure it's cleaned and downsampled.
tar_load(downsampled_masked)
range(downsampled_masked$date_il) # this is quite a big, long-term dataset.

# 3. Write a function that pulls gps data for before/after
cluster_dates <- deaths_clustered %>% 
  filter(cluster_eps5min2 != 0) %>%
  group_by(cluster_eps5min2) %>%
  summarize(mindate = min(date), maxdate = max(date)) %>%
  mutate(before_start_date = mindate-lubridate::days(5), before_end_date = mindate-lubridate::days(1),
         after_start_date = maxdate+lubridate::days(1),
         after_end_date = maxdate+lubridate::days(5))
nms <- cluster_dates$cluster_eps5min2

# 4. Obtain real before/after GPS data for each death cluster event
cluster_before_data <- map2(cluster_dates$before_start_date, cluster_dates$before_end_date, ~{
  downsampled_masked %>% filter(date_il >= .x & date_il <= .y)
})
names(cluster_before_data) <- nms

cluster_after_data <- map2(cluster_dates$after_start_date, cluster_dates$after_end_date, ~{
  downsampled_masked %>% filter(date_il >= .x & date_il <= .y)
})
names(cluster_after_data) <- nms
map_dbl(cluster_after_data, nrow) # we're going to need to download data from a greater length of time for this to work properly. For now, we just have a somewhat limited amount.

write_rds(cluster_before_data, "data/created/cluster_before_data.RDS")
write_rds(cluster_after_data, "data/created/cluster_after_data.RDS")

# 5. Artificially remove individuals from the before data
# Named list of who died, keyed by cluster ID
whodied <- deaths_clustered %>%
  filter(cluster_eps5min2 != 0) %>%
  split(.$cluster_eps5min2) %>%
  map(~ .x$id)

# Reorder explicitly to match cluster_dates, then verify
whodied <- whodied[as.character(nms)]
stopifnot(
  !anyNA(names(whodied)),
  identical(names(whodied), as.character(nms)),
  identical(names(cluster_before_data), as.character(nms))
)

cluster_before_removed <- map2(cluster_before_data, whodied, ~{
  removed <- .x %>% 
    filter(!(individual_local_identifier %in% .y)) %>%
    mutate(n_removed = sum(.y %in% .x$individual_local_identifier),
           n_died = length(.y),
           n_in_network_before = length(unique(.x$individual_local_identifier)),
           prop_removed = n_removed/n_in_network_before)
  return(removed)
})
names(cluster_before_removed) <- nms

# 6. Calculate social networks for before, before-removed, and after data (flight, feeding, roost)
## get roosts
roosts_all <- vultureUtils::get_roosts_df(downsampled_masked, id = "individual_local_identifier", timestamp = "timestamp_il")

## split roost data into the same subsets (but with the date range expanded backwards one day)
cluster_before_roosts <- map2(cluster_dates$before_start_date, cluster_dates$before_end_date, ~{
  roosts_all %>% filter(roost_date >= .x-lubridate::days(1) & roost_date <= .y)
})
names(cluster_before_roosts) <- nms

cluster_after_roosts <- map2(cluster_dates$after_start_date, cluster_dates$after_end_date, ~{
  roosts_all %>% filter(roost_date >= .x-lubridate::days(1) & roost_date <= .y)
})
names(cluster_after_roosts) <- nms

cluster_before_removed_roosts <- map2(cluster_before_roosts, whodied, ~{
  removed <- .x %>% 
    filter(!(individual_local_identifier %in% .y)) %>%
    mutate(n_removed = sum(.y %in% .x$individual_local_identifier),
           n_died = length(.y),
           n_in_network_before = length(unique(.x$individual_local_identifier)),
           prop_removed = n_removed/n_in_network_before)
  return(removed)
})
names(cluster_before_removed_roosts) <- nms

# flight & feeding & roosting edges
tar_load(ct)
tar_load(dt)
tar_load(stl)
tar_load(idc)
tar_load(r)
tar_load(tc)
tar_load(rp)
flight_sris_before <- purrr::map(cluster_before_data, ~{
  if(nrow(.x) > 0){
    getEdges_new(dataset = .x, consecThreshold = ct, distThreshold = dt, speedThreshLower = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp)
  }else{NULL}})

feeding_sris_before <- purrr::map(cluster_before_data, ~{
  if(nrow(.x) > 0){
    getEdges_new(dataset = .x, consecThreshold = ct, distThreshold = 50, speedThreshUpper = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp)
  }else{NULL}})

roost_sris_before <- purrr::map(cluster_before_roosts, ~{
  if(nrow(.x) > 0){
    getRoostEdges_new(dataset = .x, mode = "distance", roostPolygons = rp, distThreshold = 500, idCol = idc, dateCol = "roost_date", return = r)
  }
})

flight_graph_before <- map(flight_sris_before, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
feeding_graph_before <- map(feeding_sris_before, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
roost_graph_before <- map(roost_sris_before, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
flight_metrics_before <- map(flight_graph_before, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}})
feeding_metrics_before <- map(feeding_graph_before, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}})
roost_metrics_before <- map(roost_graph_before, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}})
names(flight_metrics_before) <- nms
names(feeding_metrics_before) <- nms
names(roost_metrics_before) <- nms

flight_sris_after <- purrr::map(cluster_after_data, ~{
  if(nrow(.x) > 0){
    getEdges_new(dataset = .x, consecThreshold = ct, distThreshold = dt, speedThreshLower = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp)
  }else{NULL}
})
feeding_sris_after <- purrr::map(cluster_after_data, ~{
  if(nrow(.x) > 0){
    getEdges_new(dataset = .x, consecThreshold = ct, distThreshold = 50, speedThreshUpper = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp)
  }else{NULL}
})
roost_sris_after <- purrr::map(cluster_after_roosts, ~{
  if(nrow(.x) > 0){
    getRoostEdges_new(dataset = .x, mode = "distance", roostPolygons = rp, distThreshold = 500, idCol = idc, dateCol = "roost_date", return = r)
  }
})
flight_graph_after <- map(flight_sris_after, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
feeding_graph_after <- map(feeding_sris_after, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
roost_graph_after <- map(roost_sris_after, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
flight_metrics_after <- map(flight_graph_after, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}
})
feeding_metrics_after <- map(feeding_graph_after, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}
})
roost_metrics_after <- map(roost_graph_after, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}
})
names(flight_metrics_after) <- nms
names(feeding_metrics_after) <- nms
names(roost_metrics_after) <- nms

flight_sris_before_removed <- purrr::map(cluster_before_removed, ~{
  if(nrow(.x) > 0){
    getEdges_new(dataset = .x, consecThreshold = ct, distThreshold = dt, speedThreshLower = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp)
  }else{NULL}
})
feeding_sris_before_removed <- purrr::map(cluster_before_removed, ~{
  if(nrow(.x) > 0){
    getEdges_new(dataset = .x, consecThreshold = ct, distThreshold = 50, speedThreshUpper = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp)
  }else{NULL}
})
roost_sris_before_removed <- purrr::map(cluster_before_removed_roosts, ~{
  if(nrow(.x) > 0){
    getRoostEdges_new(dataset = .x, mode = "distance", roostPolygons = rp, distThreshold = 500, idCol = idc, dateCol = "roost_date", return = r)
  }
})
flight_graph_before_removed <- map(flight_sris_before_removed, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
feeding_graph_before_removed <- map(feeding_sris_before_removed, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
roost_graph_before_removed <- map(roost_sris_before_removed, ~{
  if(!is.null(.x)){as_tbl_graph(filter(select(.x, ID1, ID2, sri), sri > 0), directed = F)}})
flight_metrics_before_removed <- map(flight_graph_before_removed, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}
})
feeding_metrics_before_removed <- map(feeding_graph_before_removed, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}
})
roost_metrics_before_removed <- map(roost_graph_before_removed, ~{
  if(!is.null(.x)){
    network_metrics(.x, weight = "sri")
  }else{NULL}
})
names(flight_metrics_before_removed) <- nms
names(feeding_metrics_before_removed) <- nms
names(roost_metrics_before_removed) <- nms

# 7. Compile data frame, which can be joined back to the death cluster data later: clusterID, cluster_early_date, cluster_late_date, cluster_drtn_days, n_died, before_start_date, before_end_date, after_start_date, after_end_date, n_in_network_before, prop_died, n_in_network_after, social_situation, measure_density, measure_degree_assortativity, measure_average_path_length

helper_network <- function(list, period, situ){
  out <- purrr::list_rbind(map(list, "network_metrics"), names_to = "cluster") %>%
    mutate(period = period, situ = situ)
  return(out)
}

helper_node <- function(list, period, situ){
  out <- purrr::list_rbind(map(list, "node_metrics"), names_to = "cluster") %>%
    mutate(period = period, situ = situ)
  return(out)
}

df_before_flight <- helper_network(flight_metrics_before, "before", "flight")
df_after_flight <- helper_network(flight_metrics_after, "after", "flight")
df_before_removed_flight <- helper_network(flight_metrics_before_removed, "before_removed", "flight")

df_before_feeding <- helper_network(feeding_metrics_before, "before", "feeding")
df_after_feeding <- helper_network(feeding_metrics_after, "after", "feeding")
df_before_removed_feeding <- helper_network(feeding_metrics_before_removed, "before_removed", "feeding")

df_before_roost <- helper_network(roost_metrics_before, "before", "roost")
df_after_roost <- helper_network(roost_metrics_after, "after", "roost")
df_before_removed_roost <- helper_network(roost_metrics_before_removed,  "before_removed", "roost")

df_before_flight_node <- helper_node(flight_metrics_before, "before", "flight")
df_after_flight_node <- helper_node(flight_metrics_after, "after", "flight")
df_before_removed_flight_node <- helper_node(flight_metrics_before_removed, "before_removed", "flight")

df_before_feeding_node <- helper_node(feeding_metrics_before, "before", "feeding")
df_after_feeding_node <- helper_node(feeding_metrics_after, "after", "feeding")
df_before_removed_feeding_node <- helper_node(feeding_metrics_before_removed, "before_removed", "feeding")

df_before_roost_node <- helper_node(roost_metrics_before, "before", "roost")
df_after_roost_node <- helper_node(roost_metrics_after, "after", "roost")
df_before_removed_roost_node <- helper_node(roost_metrics_before_removed,  "before_removed", "roost")

df_network <- bind_rows(df_before_flight, df_after_flight, df_before_removed_flight,
                        df_before_feeding, df_after_feeding, df_before_removed_feeding,
                        df_before_roost, df_after_roost, df_before_removed_roost) %>%
  mutate(cluster = as.numeric(cluster)) %>%
  left_join(cluster_dates, by = c("cluster" = "cluster_eps5min2")) %>%
  mutate(cluster_drtn_days = as.numeric(difftime(maxdate, mindate, units = "days"))+1)
write_rds(df_network, file = "data/created/df_network.RDS")
df_network <- readRDS("data/created/df_network.RDS")

df_node <- bind_rows(df_before_flight_node, df_after_flight_node, df_before_removed_flight_node,
                     df_before_feeding_node, df_after_feeding_node, df_before_removed_feeding_node,
                     df_before_roost_node, df_after_roost_node, df_before_removed_roost_node) %>%
  mutate(cluster = as.numeric(cluster)) %>%
  left_join(cluster_dates, by = c("cluster" = "cluster_eps5min2")) %>%
  mutate(cluster_drtn_days = as.numeric(difftime(maxdate, mindate, units = "days"))+1)
write_rds(df_node, file = "data/created/df_node.RDS")
df_node <- readRDS("data/created/df_node.RDS")

rem <- map(cluster_before_removed, ~{
  .x %>% sf::st_drop_geometry() %>% select(n_removed, n_died, n_in_network_before, prop_removed) %>%
    distinct()
})
names(rem) <- nms
rem <- purrr::list_rbind(rem, names_to = "cluster") %>% mutate(cluster = as.numeric(cluster))

df_network <- left_join(df_network, rem)
df_node <- left_join(df_node, rem)

# Some exploratory data analysis ------------------------------------------
## how will we deal with the number of individuals in the network?
df_network %>%
  ggplot(aes(x = n_died, y = n_removed))+
  geom_point()+
  geom_smooth(method = "lm") # we have a very small sample size because in a lot of these cases, the ones that died weren't tracked, so they didn't get removed from the data.

df_network %>%
  filter(n_removed > 0) %>%
  pivot_longer(cols = c("density", "avg_path_length", "assort_degree"), names_to = "measure", values_to = "value") %>%
  mutate(period = factor(period, levels = c("before", "before_removed", "after"))) %>%
  mutate(cluster = factor(cluster, levels = sort(unique(cluster)))) %>%    ggplot(aes(x = cluster, y = value, color = period))+
  geom_point(size = 5, pch  =1)+
  scale_color_manual(values = c("olivedrab2", "olivedrab4", "darkorange"))+
  theme_minimal()+
  facet_wrap(~measure, scales = "free_y")+
  labs(y = "Value", x = "Deaths cluster", )+
  theme(legend.position = "bottom")
clusters_kept <- df_network %>% filter(n_removed > 0) %>% pull(cluster) %>% unique() %>% sort()
write_rds(clusters_kept, file = "data/created/clusters_kept.RDS")

# Let's look at all of the individuals in a single event
df_node %>%
  filter(cluster == 10) %>%
  group_by(situ, name) %>%
  filter(length(unique(period)) == 3) %>%
  ggplot(aes(x = name, y = degree, color = period))+
  geom_point(size = 3, pch = 1)+
  scale_color_manual(values = c("olivedrab2", "olivedrab4", "darkorange"))+
  theme_minimal()+
  facet_wrap(~situ, scales = "free_x")+
  coord_flip()+
  ggtitle("Degree, cluster #10")

df_node %>%
  filter(cluster == 10) %>%
  group_by(situ, name) %>%
  filter(length(unique(period)) == 3) %>%
  ggplot(aes(x = name, y = strength, color = period))+
  geom_point(size = 3, pch = 1)+
  scale_color_manual(values = c("olivedrab2", "olivedrab4", "darkorange"))+
  theme_minimal()+
  facet_wrap(~situ, scales = "free_x")+
  coord_flip()+
  ggtitle("Strength, cluster #10")

# Okay, that's all well and good, but what about measuring each one in relation to the year around it?

#Next move is to take a random sampling of how different 5-day periods separated by a small amount of time are from each other, and then see if these differences are statistically significant?
# XXX also should come back to this later and look at roosts

## Get roosts for the entire period so we can just select from them later!

# pairs of 5-day periods separated by whatever the average death period length is
inter_period_length <- df_network %>% select(cluster, cluster_drtn_days) %>% distinct() %>% pull(cluster_drtn_days) %>% mean()
inter_period_length #2.61, so let's use three days
# draw pairs from the past 6 months before each of the deaths clusters.
## for each death, get 6mos before and 6mos after
## draw random dates from this period
## before period: date-12 through date-8 (5 days)
## 3 intervening days: date-7 through date-5
## after period: date-4 through date (5 days)
# after drawing each pair, check that no deaths occur: for entire period--before start through after end--cross-reference with complete known deaths table and see if any are present. If so, remove. [maybe skip this for now?]
# keep track of the individuals present in before/after, but don't remove any individuals for now
## grab list of unique individuals for before/after period and save them
# calculate networks for each and get the network measures
## Get SRIs for each period before/after
## Make networks for each period before/after
## Calculate network measures for each period before/after
## Save info and write out.

## Do all of this 1000 times or whatever. EDIT: has to be more like 100

earlies <- cluster_dates$mindate - lubridate::days(180)
lates <- cluster_dates$maxdate + lubridate::days(180)
intervals <- map2(earlies, lates, ~seq(from = .x, to = .y, by = "day"))
names(intervals) <- nms
n <- 100
set.seed(2026) # fixed so that separate runs per situation draw identical windows
# after_ends is the anchor date E for each random pair; the other lists inherit its names
after_ends <- map(intervals, ~{sample(.x, size = n, replace = F)})
after_beginnings <- map(after_ends, ~{.x-days(4)})    # after window:  E-4 .. E   (5 days)
before_ends <- map(after_ends, ~{.x-days(8)})         # before window: E-12 .. E-8 (5 days)
before_beginnings <- map(after_ends, ~{.x-days(12)})  # gap: E-7, E-6, E-5 (3 intervening days)
stopifnot(identical(names(before_beginnings), as.character(nms)))

# split the data by date so we can easily reference it
dates <- downsampled_masked %>% group_by(date_il) %>% group_split(.keep = T)
names(dates) <- map_chr(dates, ~as.character(.x$date_il[1]))
rm(downsampled_masked)

## define some helpers
### get dataset
get_dataset <- function(begin_date, end_date){
  # Convert POSIXct -> Date (in the object's own timezone) so the strings
  # match the "YYYY-MM-DD" names of `dates`, whatever the time of day
  sequence <- as.character(seq(from = lubridate::as_date(begin_date),
                               to = lubridate::as_date(end_date), by = "day"))
  dat_subsets <- dates[names(dates) %in% sequence]
  dat <- purrr::list_rbind(dat_subsets)
  return(dat)
}

### get roost dataset
# roosts_all is small, so we filter it directly. Roosts are computed from
# consecutive nights, so the window extends one day EARLIER than the start
# date (same as the observed roost windows). It does not extend later.
get_roost_dataset <- function(begin_date, end_date){
  roosts_all %>%
    filter(roost_date >= lubridate::as_date(begin_date) - lubridate::days(1),
           roost_date <= lubridate::as_date(end_date))
}

### pick the right input data for each social situation
get_situ_dataset <- function(situ, begin_date, end_date){
  if(situ == "roost"){
    get_roost_dataset(begin_date, end_date)
  }else{
    get_dataset(begin_date, end_date)
  }
}

### get SRIs, using exactly the same settings as the observed data
get_sris <- function(dataset, situ){
  switch(situ,
         flight  = getEdges_new(dataset = dataset, consecThreshold = ct, distThreshold = dt, speedThreshLower = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp),
         feeding = getEdges_new(dataset = dataset, consecThreshold = ct, distThreshold = 50, speedThreshUpper = stl, idCol = idc, return = r, timestampCol = tc, roostPolygons = rp),
         roost   = getRoostEdges_new(dataset = dataset, mode = "distance", roostPolygons = rp, distThreshold = 500, idCol = idc, dateCol = "roost_date", return = r),
         stop("Unknown situ: ", situ)
  )
}

### get network and metrics from that dataset
get_network_and_metrics <- function(dataset, situ){
  if(nrow(dataset) > 0){
    sris <- get_sris(dataset, situ)
    grph <- as_tbl_graph(filter(select(sris, ID1, ID2, sri), sri > 0), directed = F)
    metr <- network_metrics(grph, weight = "sri")
    return(metr)
  }else{
    NULL
  }
}

### run the full randomization for ONE social situation and save it
# Output structure: outs[[cluster]][[rep]] = list(before_metrics, after_metrics),
# saved to data/created/outs_<situ>.RDS. Every situation uses the same
# before/after windows (same seed above).
run_simulation <- function(situ, path = paste0("data/created/outs_", situ, ".RDS")){
  outs <- vector(mode = "list", length = length(before_beginnings))
  names(outs) <- nms
  for(i in seq_along(before_beginnings)){
    metrs <- vector(mode = "list", length = length(before_beginnings[[i]]))
    for(j in seq_along(before_beginnings[[i]])){
      before_dat <- get_situ_dataset(situ, before_beginnings[[i]][[j]], before_ends[[i]][[j]])
      after_dat  <- get_situ_dataset(situ, after_beginnings[[i]][[j]],  after_ends[[i]][[j]])
      
      before_metr <- suppressMessages(get_network_and_metrics(before_dat, situ))
      after_metr  <- suppressMessages(get_network_and_metrics(after_dat, situ))
      metrs[[j]] <- list(before_metr, after_metr)
      cat(situ, ": for death cluster", i, ", completed iteration", j, "\n")
    }
    outs[[i]] <- metrs
    cat(situ, ": completed death cluster", i, "\n")
  }
  write_rds(outs, file = path)
  invisible(outs)
}

# NOTE: the window geometry changed (3 intervening days), so everything must be
# regenerated. Run these one at a time (they are slow); each saves its own file.
# run_simulation("flight")
# run_simulation("feeding")
#run_simulation("roost")

situs <- c("flight", "feeding", "roost")
outs_list <- map(set_names(situs), ~{
  o <- readRDS(paste0("data/created/outs_", .x, ".RDS"))
  stopifnot(length(o) == length(nms))
  names(o) <- nms
  o
})

# Step 1: stack one element ("network_metrics" or "node_metrics") across
# clusters, reps, and periods into a single long data frame
compile_metrics <- function(outs, element, keep = clusters_kept) {
  imap(outs, function(reps, cluster_i) {
    reps |>
      imap(function(rep_list, rep_i) {
        bind_rows(
          before = rep_list[[1]][[element]],
          after  = rep_list[[2]][[element]],
          .id = "period"
        ) |>
          mutate(rep = rep_i, .before = 1)
      }) |>
      list_rbind() |>
      mutate(cluster = as.numeric(cluster_i), .before = 1)
  }) |>
    list_rbind() |>
    filter(cluster %in% keep)
}

# Step 2: after - before for every metric column.
# id_cols = the columns that identify one unit measured in both periods.
diff_metrics <- function(long, id_cols) {
  metric_cols <- setdiff(names(long), c(id_cols, "period"))
  
  wide <- long |>
    pivot_wider(
      id_cols     = all_of(id_cols),
      names_from  = period,
      values_from = all_of(metric_cols),
      names_glue  = "{.value}_{period}"
    )
  
  diffs <- metric_cols |>
    set_names(paste0(metric_cols, "_diff")) |>
    map(\(m) wide[[paste0(m, "_after")]] - wide[[paste0(m, "_before")]]) |>
    as_tibble()
  
  bind_cols(select(wide, all_of(id_cols)), diffs)
}

# Compile every situation, adding a `situ` column
compile_all <- function(element) {
  imap(outs_list, \(o, situ) compile_metrics(o, element) |> mutate(situ = situ, .before = 2)) |>
    list_rbind()
}

# ---- Randomized: network-level, one unit = a cluster x situ x rep ----
network_metrs_long  <- compile_all("network_metrics")
network_metrs_diffs <- diff_metrics(network_metrs_long, id_cols = c("cluster", "situ", "rep"))

# ---- Randomized: node-level, one unit = a node within a cluster x situ x rep ----
node_metrs_long  <- compile_all("node_metrics")
node_metrs_diffs <- diff_metrics(node_metrs_long, id_cols = c("cluster", "situ", "rep", "name")) |>
  group_by(cluster, situ, name) |>
  mutate(n_samples = sum(!is.na(degree_diff))) |>   # reps that contribute to this individual's box
  ungroup()

# ---- Observed: after - before, computed separately for each situation ----
# (flight, feeding, roost), matching the randomized diffs above.
event_cols <- c("mindate", "cluster_drtn_days", "n_removed", "n_died",
                "n_in_network_before", "prop_removed")

df_network_diffs <- df_network |>
  filter(period %in% c("before", "after"), cluster %in% clusters_kept) |>
  select(cluster, situ, period, density, assort_degree, avg_path_length,
         all_of(event_cols)) |>
  diff_metrics(id_cols = c("cluster", "situ", event_cols))

df_node_diffs <- df_node_diffs |>
  left_join(
    node_metrs_diffs |> distinct(cluster, situ, name, n_samples),
    by = c("cluster", "situ", "name")
  ) |>
  mutate(n_samples = coalesce(n_samples, 0L))   # observed individuals never seen in the random windows

glimpse(network_metrs_long)
glimpse(node_metrs_long)
glimpse(df_network_diffs)


# plots -------------------------------------------------------------------
cap_text <- "Boxplots derived from 100 randomly selected pairs of 5-day periods,\n separated by 3 days, within the 360 days surrounding the mortality event."

ggplot(data = network_metrs_diffs)+
  aes(x = factor(cluster), y = density_diff)+
  geom_boxplot(outlier.size = 0.5)+
  theme_minimal()+
  geom_point(data = df_network_diffs, color = "red", size = 2)+
  facet_wrap(~situ, scales = "free_y")+
  labs(title = "Density", x = "Death cluster",
       y = "Δ Density (after-before)",
       caption = cap_text)

ggplot(data = network_metrs_diffs)+
  aes(x = factor(cluster), y = avg_path_length_diff)+
  geom_boxplot(outlier.size = 0.5)+
  theme_minimal()+
  geom_point(data = df_network_diffs, color = "dodgerblue", size = 2)+
  facet_wrap(~situ, scales = "free_y")+
  labs(title = "Average path length", x = "Death cluster",
       y = "Δ Average path length (after-before)",
       caption = cap_text)

ggplot(data = network_metrs_diffs)+
  aes(x = factor(cluster), y = assort_degree_diff)+
  geom_boxplot(outlier.size = 0.5)+
  theme_minimal()+
  geom_point(data = df_network_diffs, color = "purple", size = 2)+
  facet_wrap(~situ, scales = "free_y")+
  labs(title = "Degree assortativity", x = "Death cluster",
       y = "Δ Degree assortativity (after-before)",
       caption = cap_text)

# Node-level measures
# degree_diff, degree_rel_diff, strength_diff, strength_rel_diff
plotnode <- function(rand = node_metrs_diffs, obs = df_node_diffs,
                     situation = "feeding", clst = 10,
                     include_missing = FALSE, measure = "degree_diff",
                     arrange_by = NULL, fill_transparency = 0.5) {
  
  rand_touse <- rand %>% filter(cluster %in% clst, situ == situation) %>%
    mutate(name = str_sub(name, 1, 10))
  obs_touse  <- obs  %>% filter(cluster %in% clst, situ == situation) %>% mutate(name = str_sub(name, 1, 10))
  
  if (!include_missing) {
    keep <- inner_join(distinct(rand_touse, cluster, name),
                       distinct(obs_touse,  cluster, name),
                       by = c("cluster", "name"))
    rand_touse <- semi_join(rand_touse, keep, by = c("cluster", "name"))
    obs_touse  <- semi_join(obs_touse,  keep, by = c("cluster", "name"))
  }
  
  # how extreme is each observed value relative to its own random distribution?
  # pct = proportion of random values the observed value exceeds (ties count half)
  # extreme = 0 at the middle of the distribution, 1 at either extreme
  rand_lookup <- split(rand_touse[[measure]], paste(rand_touse$cluster, rand_touse$name, sep = "___"))
  obs_touse$pct <- purrr::map2_dbl(
    obs_touse[[measure]], paste(obs_touse$cluster, obs_touse$name, sep = "___"),
    function(v, id) {
      r <- rand_lookup[[id]]
      r <- r[!is.na(r)]
      if (is.na(v) || length(r) == 0) return(NA_real_)
      mean(v > r) + 0.5 * mean(v == r)
    })
  obs_touse$extreme <- abs(obs_touse$pct - 0.5) * 2
  
  # per cluster x individual value used for ordering and fill
  if (!is.null(arrange_by)) {
    stopifnot(arrange_by %in% names(obs_touse))
    keys <- obs_touse %>% transmute(cluster, name, key = .data[[arrange_by]])
    rand_touse <- left_join(rand_touse, keys, by = c("cluster", "name"))
  } else {
    rand_touse$key <- NA
  }
  
  # one axis slot per cluster x individual, so each facet is ordered on its own
  lvls <- rand_touse %>%
    distinct(cluster, name, key) %>%
    arrange(key, name) %>%
    mutate(id = paste(name, cluster, sep = "___")) %>%
    pull(id)
  obs_ids <- paste(obs_touse$name, obs_touse$cluster, sep = "___")
  lvls <- c(lvls, setdiff(obs_ids, lvls))
  add_id <- function(d) mutate(d, name_id = factor(paste(name, cluster, sep = "___"), levels = lvls))
  rand_touse <- add_id(rand_touse)
  obs_touse  <- add_id(obs_touse)
  
  p <- ggplot(rand_touse, aes(x = name_id, y = .data[[measure]]))
  
  if (is.null(arrange_by)) {
    p <- p + geom_boxplot(outlier.size = 0.5, fill = "gray95", color = "gray30")
  } else {
    p <- p +
      geom_boxplot(aes(fill = key), alpha = fill_transparency, outlier.size = 0.5, color = "gray30") +
      (if (is.numeric(rand_touse$key)) scale_fill_viridis_c(name = arrange_by)
       else scale_fill_viridis_d(name = arrange_by))
  }
  
  p +
    # gray ring underneath so white (typical) points stay visible
    geom_point(data = obs_touse, color = "gray30", size = 3) +
    geom_point(data = obs_touse, aes(color = extreme), size = 2) +
    scale_color_gradient(low = "white", high = "red", limits = c(0, 1),
                         na.value = "gray70", name = "Observed vs.\nrandom") +
    scale_x_discrete(labels = \(x) sub("___.*$", "", x)) +
    facet_wrap(~cluster, scales = "free_y") +
    coord_flip() +
    theme_minimal() +
    labs(title = paste0(situation, ": ", measure), x = NULL)+
    guides(fill = guide_legend(override.aes = list(alpha = fill_transparency)))+
    NULL
}

plotnode(situation = "feeding", clst = c(10, 13, 14), measure = "degree_diff",
         arrange_by = "degree_diff")+theme(legend.position = "bottom")

plotnode(situation = "roost", clst = c(10, 13, 14), measure = "degree_diff",
         arrange_by = "n_samples")+theme(legend.position = "bottom")

# Proportion of randomized diffs that the observed diff exceeds.
# Ties count half (mid-rank), so ties neither inflate nor deflate the proportion.
# NAs are left as-is for now (result is NA if any random diff is NA).
prop_obs_greater <- function(obs, rand) {
  mean(obs > rand) + 0.5 * mean(obs == rand)
}

ps <- tidyr::expand_grid(cluster = clusters_kept, situ = situs) %>%
  purrr::pmap(function(cluster, situ) {
    obs  <- df_network_diffs[df_network_diffs$cluster == cluster & df_network_diffs$situ == situ, ]
    rand <- network_metrs_diffs[network_metrs_diffs$cluster == cluster & network_metrs_diffs$situ == situ, ]
    data.frame(
      cluster = cluster,
      situ = situ,
      obs_gr_rand_dens = prop_obs_greater(obs$density_diff,         rand$density_diff),
      obs_gr_rand_ad   = prop_obs_greater(obs$assort_degree_diff,   rand$assort_degree_diff),
      obs_gr_rand_apl  = prop_obs_greater(obs$avg_path_length_diff, rand$avg_path_length_diff)
    )
  }) %>%
  purrr::list_rbind()

ps_long <- ps %>%
  pivot_longer(cols = starts_with("obs"), names_to = "param", values_to = "value") %>%
  mutate(param = str_remove(param, "obs_gr_rand_")) %>%
  mutate(param = case_when(param == "ad" ~ "assort_degree",
                           param == "apl" ~ "avg_path_length",
                           param == "dens" ~ "density"))

ps_long %>%
  ggplot(aes(x = factor(cluster), y = value, color = param))+
  geom_point(aes(alpha = abs(value - 0.5) * 2), size = 2)+ # symmetrical alpha scaling
  scale_alpha_continuous(range = c(0.01, 1), limits = c(0, 1),
                         name = "Distance from 0.5")+
  theme_minimal()+
  labs(y = "Prop obs > rand", color = "Network measure", x = "Deaths cluster", title = "Obs vs. random (raw proportions)")+
  guides(alpha = "none")+
  facet_wrap(~situ, ncol = 1)+
  scale_color_manual(values = c("purple", "dodgerblue", "red"))+
  theme(panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank())+
  geom_hline(aes(yintercept = 0.975))+  # two-sided alpha = 0.05
  geom_hline(aes(yintercept = 0.025))
