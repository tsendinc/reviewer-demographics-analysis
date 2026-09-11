# load packages
library(tidyverse)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggplot2)
library(viridis)
library(scales)
library(readxl)
library(patchwork)

DATA_DIR <- "Datasets/"

# import the datasets
Submissions_Map_Data <- read_excel(file.path(DATA_DIR, "Submissions_Map_Data.xlsx"))
submissions_nodeskreject <- read_excel(file.path(DATA_DIR, "Submissions_Map_Data_nodeskrejects.xlsx"))
invited_reviewer <- read_excel(file.path(DATA_DIR, "invited_reviewer.xlsx"))
agreed_reviewer <- read_excel(file.path(DATA_DIR, "agreed_reviewer.xlsx"))
invited_reviewer_nodeskrejects <- read_excel(file.path(DATA_DIR, "invited_reviewer_nodeskrejects.xlsx"))
agreed_reviewer_nodeskrejects <- read_excel(file.path(DATA_DIR, "agreed_reviewer_nodeskrejects.xlsx"))

# download world map
world <- ne_countries(scale = "medium", returnclass = "sf")

# merge map and data
map_data <- world %>%
  left_join(invited_reviewer, by = c("name" = "country")) %>%
  left_join(Submissions_Map_Data, by = c("name" = "country")) %>%
  left_join(agreed_reviewer, by = c("name" = "country"))

# remove antartica from the map
map_data <- map_data %>% filter(name != "Antartica")

# create map for invited reviewers
map_data$plot_ratio <- pmin(map_data$invited_representation_ratio, 2)

p <- ggplot() +
  geom_sf(
    data = map_data,
    fill = "grey90",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, reviewer_status == "Invited reviewers, no submissions"),
    fill = "#f4a261",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, submission == "Has submission"),
    fill = "#6B8F71",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, reviewer_status == "Has representation ratio"),
    aes(fill = plot_ratio),
    color = "white",
    size = 0.12
  ) +
  scale_fill_gradientn(
    colours = c("#edf4fa", "#d7e6f2", "#8fb6d9", "#5f8fc1", "#5f8fc1", "#163d6b", "#001d3d"),
    values = scales::rescale(c(0, 0.5, 0.8, 1, 1.2, 1.5, 2)),
    na.value = c(0, 2),
    limits = c(0, 2),
    breaks = seq(0, 2, by = 0.5),
    labels = seq(0, 2, by = 0.5),
    name = "Reviewer Representation Ratio"
  ) +
  labs(
    title = "Invited Reviewer Representation by Country",
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 13, face = "bold", margin = margin(b = 1)),
    plot.subtitle = element_text(size = 9, margin = margin(b = 0)),
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 7),
    plot.caption = element_text(
      size = 8.5,
      color = "grey 40",
      hjust = 0
    ),
    legend.position = "bottom",
    legend.key.width = unit(1.6, "cm"),
    legend.key.height = unit(0.25, "cm"),
    legend.margin = margin(-5, 0, 0, 0),
    plot.margin = margin(-40, 5, -30, 5),
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = 7,
      barheight = 0.35
    )
  ) +
  coord_sf(
    ylim = c(-58, 85),
    expand = FALSE
  )
p
ggsave(
  filename = "invited_reviewer_rep.png",
  plot = p,
  width = 12,
  height = 6,
  dpi = 600,
  bg = "white"
)


# create map for active reviewers
map_data$plot_ratio2 <- pmin(map_data$agreed_representation_ratio, 2)

p2 <- ggplot() +
  geom_sf(
    data = map_data,
    fill = "grey90",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, activereviewer_status == "Active reviewers, no submissions"),
    fill = "#f4a261",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, submission == "Has submission"),
    fill = "#6B8F71",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, activereviewer_status == "Has representation ratio"),
    aes(fill = plot_ratio2),
    color = "white",
    size = 0.12
  ) +
  scale_fill_gradientn(
    colours = c("#edf4fa", "#d7e6f2", "#8fb6d9", "#5f8fc1", "#5f8fc1", "#163d6b", "#001d3d"),
    values = scales::rescale(c(0, 0.5, 0.8, 1, 1.2, 1.5, 2)),
    na.value = c(0, 2),
    limits = c(0, 2),
    breaks = seq(0, 2, by = 0.5),
    labels = seq(0, 2, by = 0.5),
    name = "Reviewer Representation Ratio"
  ) +
  labs(
    title = "Participating Reviewer Representation by Country",
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 13, face = "bold", margin = margin(b = 1)),
    plot.subtitle = element_text(size = 9, margin = margin(b = 0)),
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 7),
    plot.caption = element_text(
      size = 8.5,
      color = "grey 40",
      hjust = 0
    ),
    legend.position = "bottom",
    legend.key.width = unit(1.6, "cm"),
    legend.key.height = unit(0.25, "cm"),
    legend.margin = margin(-5, 0, 0, 0),
    plot.margin = margin(-40, 5, -30, 5)
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = 7,
      barheight = 0.35
    )
  ) +
  coord_sf(
    ylim = c(-58, 85),
    expand = FALSE
  )
p2
ggsave(
  filename = "active_reviewer_rep.png",
  plot = p2,
  width = 12,
  height = 6,
  dpi = 600,
  bg = "white"
)

combined_maps <- p / p2 +
  plot_layout(guides = "collect") &
  theme(
    plot.margin = margin(0, 0, 0, 0),
    legend.position = "bottom"
  )

ggsave(
  filename = "combined_maps.png",
  plot = combined_maps,
  width = 8,
  height = 8,
  units = "in",
  dpi = 600,
  bg = "white"
)

# creating maps that remove desk rejections from submissions

# download world map
world <- ne_countries(scale = "medium", returnclass = "sf")

# merge map and data
map_data <- world %>%
  left_join(invited_reviewer_nodeskrejects, by = c("name" = "country")) %>%
  left_join(submissions_nodeskreject, by = c("name" = "country")) %>%
  left_join(agreed_reviewer_nodeskrejects, by = c("name" = "country"))


# remove antartica from the map
map_data <- map_data %>% filter(name != "Antartica")

# create map for invited reviewers
map_data$plot_ratio <- pmin(map_data$invited_representation_ratio, 2)

p3 <- ggplot() +
  geom_sf(
    data = map_data,
    fill = "grey90",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, reviewer_status == "Invited reviewers, no submissions"),
    fill = "#f4a261",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, submission == "Has submission"),
    fill = "#6B8F71",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, reviewer_status == "Has representation ratio"),
    aes(fill = plot_ratio),
    color = "white",
    size = 0.12
  ) +
  scale_fill_gradientn(
    colours = c("#edf4fa", "#d7e6f2", "#8fb6d9", "#5f8fc1", "#5f8fc1", "#163d6b", "#001d3d"),
    values = scales::rescale(c(0, 0.5, 0.8, 1, 1.2, 1.5, 2)),
    na.value = c(0, 2),
    limits = c(0, 2),
    breaks = seq(0, 2, by = 0.5),
    labels = seq(0, 2, by = 0.5),
    name = "Reviewer Representation Ratio"
  ) +
  labs(
    title = "Invited Reviewer Representation by Country",
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 13, face = "bold", margin = margin(b = 1)),
    plot.subtitle = element_text(size = 9, margin = margin(b = 0)),
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 7),
    plot.caption = element_text(
      size = 8.5,
      color = "grey 40",
      hjust = 0
    ),
    legend.position = "bottom",
    legend.key.width = unit(1.6, "cm"),
    legend.key.height = unit(0.25, "cm"),
    legend.margin = margin(-5, 0, 0, 0),
    plot.margin = margin(-40, 5, -30, 5),
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = 7,
      barheight = 0.35
    )
  ) +
  coord_sf(
    ylim = c(-58, 85),
    expand = FALSE
  )
p3
ggsave(
  filename = "invited_reviewer_rep_nodeskrejects.png",
  plot = p3,
  width = 12,
  height = 6,
  dpi = 600,
  bg = "white"
)


# create map for active reviewers
map_data$plot_ratio2 <- pmin(map_data$agreed_representation_ratio, 2)

p4 <- ggplot() +
  geom_sf(
    data = map_data,
    fill = "grey90",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, activereviewer_status == "Active reviewers, no submissions"),
    fill = "#f4a261",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, submission == "Has submission"),
    fill = "#6B8F71",
    color = "white",
    size = 0.12
  ) +
  geom_sf(
    data = subset(map_data, activereviewer_status == "Has representation ratio"),
    aes(fill = plot_ratio2),
    color = "white",
    size = 0.12
  ) +
  scale_fill_gradientn(
    colours = c("#edf4fa", "#d7e6f2", "#8fb6d9", "#5f8fc1", "#5f8fc1", "#163d6b", "#001d3d"),
    values = scales::rescale(c(0, 0.5, 0.8, 1, 1.2, 1.5, 2)),
    na.value = c(0, 2),
    limits = c(0, 2),
    breaks = seq(0, 2, by = 0.5),
    labels = seq(0, 2, by = 0.5),
    name = "Reviewer Representation Ratio"
  ) +
  labs(
    title = "Participating Reviewer Representation by Country",
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 13, face = "bold", margin = margin(b = 1)),
    plot.subtitle = element_text(size = 9, margin = margin(b = 0)),
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 7),
    plot.caption = element_text(
      size = 8.5,
      color = "grey 40",
      hjust = 0
    ),
    legend.position = "bottom",
    legend.key.width = unit(1.6, "cm"),
    legend.key.height = unit(0.25, "cm"),
    legend.margin = margin(-5, 0, 0, 0),
    plot.margin = margin(-40, 5, -30, 5)
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = 7,
      barheight = 0.35
    )
  ) +
  coord_sf(
    ylim = c(-58, 85),
    expand = FALSE
  )
p4
ggsave(
  filename = "active_reviewer_rep_nodeskrejects.png",
  plot = p4,
  width = 12,
  height = 6,
  dpi = 600,
  bg = "white"
)

combined_maps2 <- p3 / p4 +
  plot_layout(guides = "collect") &
  theme(
    plot.margin = margin(0, 0, 0, 0),
    legend.position = "bottom"
  )

ggsave(
  filename = "combined_maps2.png",
  plot = combined_maps2,
  width = 8,
  height = 8,
  units = "in",
  dpi = 600,
  bg = "white"
)
