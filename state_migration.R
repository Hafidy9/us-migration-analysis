# GEOG 456: state-level analysis excerpt from original rendered report.
# Inputs not bundled; see README. Run from project root.

library(ipumsr)
library(tidyverse)

library(gt)
library(here)

library(scales)

library(sf)

# wkdir is the root of the project
wkdir <- here::here()

# directories
dataDir <- file.path(wkdir, "data")
plotsDir <- file.path(wkdir, "plots")

options(scipen = 99, digits = 5)

# create plots folder if it does not exist
ifelse(
  !dir.exists(file.path(wkdir, "plots")),
  dir.create(file.path(wkdir, "plots")),
  FALSE
)

dataSet <- "usa_00002.xml"

ddi <- read_ipums_ddi(file.path(dataDir, dataSet))
data <- read_ipums_micro(ddi)

# Add state names
STATES <- ipums_val_labels(ddi, STATEFIP)

data <- data %>%
  left_join(select(STATES, STATEFIP = val, STATENAME = lbl))

# Remove people under age 1 and people who lived outside the U.S.
# Assign current state as previous state for people who did not move
data <- data %>%
  filter(AGE >= 1, MIGPLAC1 <= 56) %>%
  mutate(
    MIGPLAC1 = case_when(
      MIGPLAC1 == 0 ~ STATEFIP,
      TRUE ~ as.integer(MIGPLAC1)
    )
  )

# Add previous state names
MIGPLAC1 <- ipums_val_labels(ddi, MIGPLAC1)

data <- data %>%
  left_join(
    select(MIGPLAC1, MIGPLAC1 = val, PREV_STATENAME = lbl)
  )

# Read state shapefile
states_shp <- st_read(
  file.path(wkdir, "Shapefiles", "states_moveAKHI2"),
  "states_moveAKHI",
  quiet = TRUE
)

# Create interstate mover indicator
data <- data %>%
  mutate(
    mover = case_when(
      STATENAME != PREV_STATENAME ~ 1,
      TRUE ~ 0
    )
  )

# Create state-to-state flows
state_flows_acs <- data %>%
  filter(mover == 1) %>%
  group_by(PREV_STATENAME, STATENAME) %>%
  summarize(flow = sum(PERWT)) %>%
  ungroup() %>%
  complete(
    PREV_STATENAME,
    STATENAME,
    fill = list(flow = 0)
  )

# Calculate state inflow, outflow, and net migration
in_out_acs <- state_flows_acs %>%
  group_by(PREV_STATENAME) %>%
  mutate(outflow_acs = sum(flow)) %>%
  group_by(STATENAME) %>%
  mutate(inflow_acs = sum(flow)) %>%
  select(
    PREV_STATENAME,
    STATENAME,
    outflow_acs,
    inflow_acs
  ) %>%
  filter(PREV_STATENAME == STATENAME) %>%
  mutate(
    netmig_acs = inflow_acs - outflow_acs,
    efficiency_acs = 100 *
      (netmig_acs / (inflow_acs + outflow_acs))
  ) %>%
  select(-PREV_STATENAME)

ggplot(
  data = in_out_acs,
  aes(
    y = netmig_acs,
    x = reorder(STATENAME, desc(netmig_acs))
  )
) +
  geom_bar(stat = "identity") +
  labs(
    title = "State Net Migration, ACS 2022-23",
    x = "State",
    y = "Net Migration"
  ) +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.text.x = element_text(size = 7),
    axis.text.y = element_text(size = 7)
  ) +
  coord_flip()

ggplot(
  data = in_out_acs,
  aes(
    y = efficiency_acs,
    x = reorder(STATENAME, desc(efficiency_acs))
  )
) +
  geom_bar(stat = "identity") +
  labs(
    title = "State Migration Efficiency, ACS 2022-23",
    x = "State",
    y = "Migration Efficiency"
  ) +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.text.x = element_text(size = 7),
    axis.text.y = element_text(size = 7)
  ) +
  coord_flip()

states_netmig <- states_shp %>%
  left_join(
    in_out_acs,
    by = c("STATE_NAME" = "STATENAME")
  )

ggplot() +
  geom_sf(
    data = states_netmig,
    aes(fill = netmig_acs),
    linewidth = 0.1
  ) +
  coord_sf(crs = "epsg:5070") +
  scale_fill_gradient2(
    name = "Net Migration",
    low = "red",
    mid = "white",
    high = "blue",
    midpoint = 0
  ) +
  labs(
    title = "State Net Migration, ACS 2022-23"
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(size = 16, hjust = 0.5)
  )

states_eff <- states_shp %>%
  left_join(
    in_out_acs,
    by = c("STATE_NAME" = "STATENAME")
  )

ggplot() +
  geom_sf(
    data = states_eff,
    aes(fill = efficiency_acs),
    linewidth = 0.1
  ) +
  coord_sf(crs = "epsg:5070") +
  scale_fill_gradient2(
    name = "Migration Efficiency",
    low = "red",
    mid = "white",
    high = "blue",
    midpoint = 0
  ) +
  labs(
    title = "State Migration Efficiency, ACS 2022-23"
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(size = 16, hjust = 0.5)
  )

state_flows_educ_acs <- data %>%
  filter(AGE >= 25, mover == 1) %>%
  mutate(
    Education = case_when(
      EDUCD <= 64 ~ "HS or Less",
      EDUCD >= 65 & EDUCD <= 100 ~ "Some College",
      EDUCD >= 101 & EDUCD <= 113 ~ "BA degree",
      EDUCD >= 114 ~ "Advanced Degree"
    )
  ) %>%
  group_by(PREV_STATENAME, STATENAME, Education) %>%
  summarize(
    flow = sum(PERWT),
    .groups = "drop"
  ) %>%
  complete(
    PREV_STATENAME,
    STATENAME,
    Education,
    fill = list(flow = 0)
  )

in_out_educ_acs <- state_flows_educ_acs %>%
  group_by(PREV_STATENAME, Education) %>%
  mutate(outflow_acs = sum(flow)) %>%
  group_by(STATENAME, Education) %>%
  mutate(inflow_acs = sum(flow)) %>%
  select(
    PREV_STATENAME,
    STATENAME,
    Education,
    outflow_acs,
    inflow_acs
  ) %>%
  filter(PREV_STATENAME == STATENAME) %>%
  mutate(
    netmig_acs = inflow_acs - outflow_acs,
    efficiency_acs = 100 *
      (netmig_acs / (inflow_acs + outflow_acs))
  ) %>%
  select(-PREV_STATENAME)

ggplot(
  in_out_educ_acs,
  aes(
    y = netmig_acs,
    x = reorder(STATENAME, desc(netmig_acs))
  )
) +
  geom_bar(stat = "identity") +
  facet_wrap(~ Education, scales = "free_y") +
  labs(
    title = "State Net Migration by Education, ACS 2022-23",
    x = "State",
    y = "Net Migration"
  ) +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 7)
  ) +
  coord_flip()

ggplot(
  in_out_educ_acs,
  aes(
    y = efficiency_acs,
    x = reorder(STATENAME, desc(efficiency_acs))
  )
) +
  geom_bar(stat = "identity") +
  facet_wrap(~ Education, scales = "free_y") +
  labs(
    title = "State Migration Efficiency by Education, ACS 2022-23",
    x = "State",
    y = "Migration Efficiency"
  ) +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.text.x = element_text(size = 6),
    axis.text.y = element_text(size = 7)
  ) +
  coord_flip()

states_educ <- states_shp %>%
  left_join(
    in_out_educ_acs,
    by = c("STATE_NAME" = "STATENAME")
  )

ggplot() +
  geom_sf(
    data = states_educ,
    aes(fill = netmig_acs),
    linewidth = 0.1
  ) +
  coord_sf(crs = "epsg:5070") +
  scale_fill_gradient2(
    name = "Net Migration",
    low = "red",
    mid = "white",
    high = "blue",
    midpoint = 0
  ) +
  facet_wrap(~ Education) +
  labs(
    title = "State Net Migration by Education, ACS 2022-23"
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(size = 16, hjust = 0.5)
  )

ggplot() +
  geom_sf(
    data = states_educ,
    aes(fill = efficiency_acs),
    linewidth = 0.1
  ) +
  coord_sf(crs = "epsg:5070") +
  scale_fill_gradient2(
    name = "Migration Efficiency",
    low = "red",
    mid = "white",
    high = "blue",
    midpoint = 0
  ) +
  facet_wrap(~ Education) +
  labs(
    title = "State Migration Efficiency by Education, ACS 2022-23"
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(size = 16, hjust = 0.5)
  )
