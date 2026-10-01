# load the packages
library(readxl)
library(stringr)
library(binom)
library(dplyr)
library(ggplot2)
library(scales)
library(tidyr)
library(gridExtra)

# Figures

DATA_DIR <- "Datasets/"

# Figure 1: Distribution of Reviewer Invitation Responses
message("Figure 1")
figure1_data <- read_excel(file.path(DATA_DIR, "Figure 1 Data.xlsx"))

figure1_data <- figure1_data %>%
  arrange(desc(n)) %>%
  mutate(
    invitation_response = factor(
      invitation_response,
      levels = c("Accepted", "Declined")
    ),
    invitation_label = paste0(
      str_wrap(invitation_response, width = 12),
      "\nN = ", scales::comma(n)
    ),
    invitation_label = factor(
      invitation_label,
      levels = invitation_label[order(invitation_response)]
    )
  )
fig1 <- ggplot(
  figure1_data,
  aes(x = invitation_label, y = n, fill = invitation_response)
) +
  geom_col(width = 0.6) +
  scale_fill_manual(
    values = c(
      "Declined" = "#D55E00",
      "Accepted" = "#009E73"
    )
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    x = NULL,
    y = "Number of Reviewer Invitations"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig1
ggsave(
  filename = "fig1.png",
  plot = fig1,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 3: Reviewer Invitation Acceptance Rate by Reviewer Region, 2020-2025
message("Figure 3")
figure3_data <- read_excel(file.path(DATA_DIR, "Figure 3 Data.xlsx"))

ci <- binom.confint(
  x = figure3_data$accepted,
  n = figure3_data$total,
  methods = "wilson"
)
figure3_data <- figure3_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure3_data <- figure3_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    region_label = paste0(
      str_wrap(reviewer_region, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig3 <- ggplot(
  figure3_data,
  aes(x = region_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig3
ggsave(
  filename = "fig3.png",
  plot = fig3,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 4: Reviewer Invitation Acceptance Rate by Author Region, 2020-2025
message("Figure 4")
figure4_data <- read_excel(file.path(DATA_DIR, "Figure 4 Data.xlsx"))

ci <- binom.confint(
  x = figure4_data$accepted,
  n = figure4_data$total,
  methods = "wilson"
)
figure4_data <- figure4_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure4_data <- figure4_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    region_label = paste0(
      str_wrap(author_region, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig4 <- ggplot(
  figure4_data,
  aes(x = region_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig4
ggsave(
  filename = "fig4.png",
  plot = fig4,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 5: Reviewer Invitation Acceptance Rate by Reviewer-Author Region Match, 2020-2025
message("Figure 5")
figure5_data <- read_excel(file.path(DATA_DIR, "Figure 5 Data.xlsx"))

ci <- binom.confint(
  x = figure5_data$accepted,
  n = figure5_data$total,
  methods = "wilson"
)
figure5_data <- figure5_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure5_data <- figure5_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    region_label = paste0(
      str_wrap(same_region, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig5 <- ggplot(
  figure5_data,
  aes(x = region_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig5
ggsave(
  filename = "fig5.png",
  plot = fig5,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 6: Reviewer Invitation Acceptance Rate by World Bank Income Level, 2020-2025
message("Figure 6")
figure6_data <- read_excel(file.path(DATA_DIR, "Figure 6 Data.xlsx"))

ci <- binom.confint(
  x = figure6_data$accepted,
  n = figure6_data$total,
  methods = "wilson"
)
figure6_data <- figure6_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure6_data <- figure6_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    incomelevel_label = paste0(
      str_wrap(income_level, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    incomelevel_label = factor(
      incomelevel_label,
      levels = incomelevel_label
    )
  )
fig6 <- ggplot(
  figure6_data,
  aes(x = incomelevel_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig6
ggsave(
  filename = "fig6.png",
  plot = fig6,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 7: Reviewer Invitation Acceptance Rate by Reviewer Race, 2020-2025
message("Figure 7")
figure7_data <- read_excel(file.path(DATA_DIR, "Figure 7 Data.xlsx"))

ci <- binom.confint(
  x = figure7_data$accepted,
  n = figure7_data$total,
  methods = "wilson"
)
figure7_data <- figure7_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure7_data <- figure7_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    race_label = paste0(
      str_wrap(reviewer_race, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    race_label = factor(
      race_label,
      levels = race_label
    )
  )
fig7 <- ggplot(
  figure7_data,
  aes(x = race_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 12.5,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig7
ggsave(
  filename = "fig7.png",
  plot = fig7,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 8: Reviewer Invitation Acceptance Rate by Reviewer Gender, 2020-2025
message("Figure 8")
figure8_data <- read_excel(file.path(DATA_DIR, "Figure 8 Data.xlsx"))

ci <- binom.confint(
  x = figure8_data$accepted,
  n = figure8_data$total,
  methods = "wilson"
)
figure8_data <- figure8_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure8_data <- figure8_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    gender_label = paste0(
      str_wrap(reviewer_gender, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    gender_label = factor(
      gender_label,
      levels = gender_label
    )
  )
fig8 <- ggplot(
  figure8_data,
  aes(x = gender_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig8
ggsave(
  filename = "fig8.png",
  plot = fig8,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 9: Reviewer Invitation Acceptance Rate by Author Suggested vs. Not Author Suggested, 2020-2025
message("Figure 9")
figure9_data <- read_excel(file.path(DATA_DIR, "Figure 9 Data.xlsx"))

ci <- binom.confint(
  x = figure9_data$accepted,
  n = figure9_data$total,
  methods = "wilson"
)
figure9_data <- figure9_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure9_data <- figure9_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    authorsuggested_label = paste0(
      str_wrap(author_suggested, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    authorsuggested_label = factor(
      authorsuggested_label,
      levels = authorsuggested_label
    )
  )
fig9 <- ggplot(
  figure9_data,
  aes(x = authorsuggested_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Invitation Acceptance Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig9
ggsave(
  filename = "fig9.png",
  plot = fig9,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 10: Reviewer Accept Recommendation Rate by Region (First Round; 95% Wilson CI)
message("Figure 10")
figure10_data <- read_excel(file.path(DATA_DIR, "Figure 10 Data.xlsx"))

ci <- binom.confint(
  x = figure10_data$accepted,
  n = figure10_data$total,
  methods = "wilson"
)
figure10_data <- figure10_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure10_data <- figure10_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    region_label = paste0(
      str_wrap(reviewer_region, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig10 <- ggplot(
  figure10_data,
  aes(x = region_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Accept Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig10

ggsave(
  filename = "fig10.png",
  plot = fig10,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 10b: Reviewer Minor Revision Recommendation Rate by Region (First Round; 95% Wilson CI)
message("Figure 10b")
figure10b_data <- read_excel(file.path(DATA_DIR, "Figure 10b Data.xlsx"))

ci <- binom.confint(
  x = figure10b_data$minor_revision,
  n = figure10b_data$total,
  methods = "wilson"
)
figure10b_data <- figure10b_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure10b_data <- figure10b_data %>%
  arrange(desc(minor_revision)) %>%
  mutate(
    region_label = paste0(
      str_wrap(reviewer_region, width = 12),
      "\nN = ", scales::comma(minor_revision)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig10b <- ggplot(
  figure10b_data,
  aes(x = region_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Minor Revision Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig10b

ggsave(
  filename = "fig10b.png",
  plot = fig10b,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 10c: Reviewer Major Revision Recommendation Rate by Region (First Round; 95% Wilson CI)
message("Figure 10c")
figure10c_data <- read_excel(file.path(DATA_DIR, "Figure 10c Data.xlsx"))

ci <- binom.confint(
  x = figure10c_data$major_revision,
  n = figure10c_data$total,
  methods = "wilson"
)
figure10c_data <- figure10c_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure10c_data <- figure10c_data %>%
  arrange(desc(major_revision)) %>%
  mutate(
    region_label = paste0(
      str_wrap(reviewer_region, width = 12),
      "\nN = ", scales::comma(major_revision)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig10c <- ggplot(
  figure10c_data,
  aes(x = region_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Major Revision Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig10c

ggsave(
  filename = "fig10c.png",
  plot = fig10c,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 10d: Reviewer Rejection Recommendation Rate by Region (First Round; 95% Wilson CI)
message("Figure 10d")
figure10d_data <- read_excel(file.path(DATA_DIR, "Figure 10d Data.xlsx"))

ci <- binom.confint(
  x = figure10d_data$rejected,
  n = figure10d_data$total,
  methods = "wilson"
)
figure10d_data <- figure10d_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure10d_data <- figure10d_data %>%
  arrange(desc(rejected)) %>%
  mutate(
    region_label = paste0(
      str_wrap(reviewer_region, width = 12),
      "\nN = ", scales::comma(rejected)
    ),
    region_label = factor(
      region_label,
      levels = region_label
    )
  )
fig10d <- ggplot(
  figure10d_data,
  aes(x = region_label, y = rejection_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(rejection_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Rejection Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig10d

ggsave(
  filename = "fig10d.png",
  plot = fig10d,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

common_y <- scale_y_continuous(
  limits = c(0, 0.80),
  breaks = seq(0, 0.80, by = .20),
  labels = percent_format(accuracy = 1),
  expand = expansion(mult = c(0, 0.08))
)
common_theme <- theme(
  plot.title = element_text(hjust = 0.5),
  axis.text.x = element_text(
    angle = 0,
    hjust = 0.5,
    vjust = 0.5,
    size = 9
  ),
  plot.margin = margin(10, 15, 15, 10)
)

fig10 <- fig10 + common_y + common_theme
fig10b <- fig10b + common_y + common_theme
fig10c <- fig10c + common_y + common_theme
fig10d <- fig10d + common_y + common_theme

combined_graph1 <- grid.arrange(fig10, fig10b, fig10c, fig10d, ncol = 2)

ggsave(
  filename = "combined_graph1.png",
  plot = combined_graph1,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 11: Reviewer Recommendation Rate by Author Reviewer Region Match (First Round; 95% Wilson CI)
message("Figure 11")
figure11_data <- read_excel(file.path(DATA_DIR, "Figure 11 Data.xlsx"))

figure11_data <- figure11_data %>%
  mutate(
    decision_type = factor(
      decision_type,
      levels = c(
        "Accept",
        "Minor Revision",
        "Major Revision",
        "Reject"
      )
    ),
    region_match = factor(
      region_match,
      levels = c("Different Region", "Same Region")
    )
  ) %>%
  arrange(decision_type, region_match)

wilson_ci <- binom.confint(
  x = figure11_data$decision_count,
  n = figure11_data$total,
  methods = "wilson"
)

figure11_data <- figure11_data %>%
  mutate(
    lower_ci = wilson_ci$lower,
    upper_ci = wilson_ci$upper,
    axis_label = paste0(
      stringr::str_wrap(
        as.character(region_match),
        width = 12
      ),
      "\nN = ",
      scales::comma(decision_count)
    )
  )

fig11 <- ggplot(
  figure11_data,
  aes(
    x = axis_label,
    y = decision_rate,
    fill = region_match
  )
) +
  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +
  geom_errorbar(
    aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = percent(decision_rate, accuracy = 0.1)
    ),
    vjust = -0.7,
    size = 4
  ) +
  facet_grid(
    . ~ decision_type,
    scales = "free_x",
    space = "free_x"
  ) +
  scale_fill_manual(values = c(
    "Different Region" = "#D55E00",
    "Same Region" = "#009E73"
  )) +
  scale_x_discrete(drop = TRUE) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.50),
    breaks = seq(0, 0.50, by = 0.10),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Recommendation Rate"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
    strip.background = element_rect(
      fill = "white",
      color = "grey50"
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    panel.border = element_rect(
      color = "grey60",
      fill = NA
    ),
    panel.spacing.x = grid::unit(0.4, "cm"),
    axis.text.x = element_text(
      size = 8,
      hjust = 0.5,
      lineheight = 0.9,
      margin = margin(t = 5, b = 8)
    ),
    plot.title = element_text(
      face = "bold"
    ),
    plot.subtitle = element_text(
      face = "bold"
    )
  )

fig11
ggsave(
  filename = "fig11.png",
  plot = fig11,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 12: Reviewer Rejection Recommendation Rate by Author Reviewer Country Match (First Round; 95% Wilson CI)
message("Figure 12")
figure12_data <- read_excel(file.path(DATA_DIR, "Figure 12 Data.xlsx"))

figure12_data <- figure12_data %>%
  mutate(
    decision_type = factor(
      decision_type,
      levels = c(
        "Accept",
        "Minor Revision",
        "Major Revision",
        "Reject"
      )
    ),
    country_match = factor(
      country_match,
      levels = c("Different Country", "Same Country")
    )
  ) %>%
  arrange(decision_type, country_match)

wilson_ci <- binom.confint(
  x = figure12_data$decision_count,
  n = figure12_data$total,
  methods = "wilson"
)

figure12_data <- figure12_data %>%
  mutate(
    lower_ci = wilson_ci$lower,
    upper_ci = wilson_ci$upper,
    axis_label = paste0(
      country_match,
      "\nN = ",
      comma(decision_count)
    )
  )

fig12 <- ggplot(
  figure12_data,
  aes(
    x = axis_label,
    y = decision_rate,
    fill = country_match
  )
) +
  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +
  geom_errorbar(
    aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = percent(decision_rate, accuracy = 0.1)
    ),
    vjust = -0.7,
    size = 4
  ) +
  facet_grid(
    . ~ decision_type,
    scales = "free_x",
    space = "free_x"
  ) +
  scale_fill_manual(values = c(
    "Different Country" = "#D55E00",
    "Same Country" = "#009E73"
  )) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.50),
    breaks = seq(0, 0.50, by = 0.10),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Recommendation Rate"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
    strip.background = element_rect(
      fill = "white",
      color = "grey50"
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    panel.border = element_rect(
      color = "grey60",
      fill = NA
    ),
    panel.spacing.x = grid::unit(0.4, "cm"),
    axis.text.x = element_text(
      size = 9,
      lineheight = 0.9
    ),
    plot.title = element_text(
      face = "bold"
    ),
    plot.subtitle = element_text(
      face = "bold"
    )
  )

fig12
ggsave(
  filename = "fig12.png",
  plot = fig12,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 13: Reviewer Rejection Recommendation Rate by Income Level (First Round; 95% Wilson CI)
message("Figure 13")
figure13_data <- read_excel(file.path(DATA_DIR, "Figure 13 Data.xlsx"))

figure13_data <- figure13_data %>%
  mutate(
    decision_type = factor(
      decision_type,
      levels = c(
        "Accept",
        "Minor Revision",
        "Major Revision",
        "Reject"
      )
    ),
    income_level = factor(
      income_level,
      levels = c("High Income", "Upper Middle Income", "Lower Middle Income")
    )
  ) %>%
  arrange(decision_type, income_level)
wilson_ci <- binom.confint(
  x = figure13_data$decision_count,
  n = figure13_data$total,
  methods = "wilson"
)
figure13_data <- figure13_data %>%
  mutate(
    lower_ci = wilson_ci$lower,
    upper_ci = wilson_ci$upper,
    axis_label = paste0(
      dplyr::case_when(
        income_level == "High Income" ~ "1_",
        income_level == "Upper Middle Income" ~ "2_",
        income_level == "Lower Middle Income" ~ "3_"
      ),
      stringr::str_wrap(as.character(income_level), width = 12),
      "\nN = ",
      scales::comma(decision_count)
    )
  )

fig13 <- ggplot(
  figure13_data,
  aes(
    x = axis_label,
    y = decision_rate,
    fill = income_level
  )
) +
  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +
  geom_errorbar(
    aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = percent(decision_rate, accuracy = 0.1)
    ),
    vjust = -0.7,
    size = 4
  ) +
  facet_grid(
    . ~ decision_type,
    scales = "free_x",
    space = "free_x"
  ) +
  scale_fill_manual(values = c(
    "High Income" = "#D55E00",
    "Upper Middle Income" = "#009E73",
    "Lower Middle Income" = "#0072B2"
  )) +
  theme(
    axis.text.x = element_text(
      size = 8,
      angle = 0,
      hjust = 0.5,
      vjust = 1,
      lineheight = 0.9
    ),
    panel.spacing.x = grid::unit(0.6, "cm")
  ) +
  scale_x_discrete(
    labels = function(x) sub("^[123]_", "", x)
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.55),
    breaks = seq(0, 0.55, by = 0.1),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Recommendation Rate"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
    strip.background = element_rect(
      fill = "white",
      color = "grey50"
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    panel.border = element_rect(
      color = "grey60",
      fill = NA
    ),
    panel.spacing.x = grid::unit(0.4, "cm"),
    axis.text.x = element_text(
      size = 9,
      lineheight = 0.9
    ),
    plot.title = element_text(
      face = "bold"
    ),
    plot.subtitle = element_text(
      face = "bold"
    )
  )

fig13
ggsave(
  filename = "fig13.png",
  plot = fig13,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 14: Reviewer Accept Recommendation Rate by Race (First Round; 95% Wilson CI)
message("Figure 14")
figure14_data <- read_excel(file.path(DATA_DIR, "Figure 14 Data.xlsx"))

ci <- binom.confint(
  x = figure14_data$accepted,
  n = figure14_data$total,
  methods = "wilson"
)
figure14_data <- figure14_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure14_data <- figure14_data %>%
  arrange(desc(accepted)) %>%
  mutate(
    race_label = paste0(
      str_wrap(race, width = 12),
      "\nN = ", scales::comma(accepted)
    ),
    race_label = factor(
      race_label,
      levels = race_label
    )
  )
fig14 <- ggplot(
  figure14_data,
  aes(x = race_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Accept Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig14

ggsave(
  filename = "fig14.png",
  plot = fig14,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 14b: Reviewer Minor Rev Recommendation Rate by Race (First Round; 95% Wilson CI)
message("Figure 14b")
figure14b_data <- read_excel(file.path(DATA_DIR, "Figure 14b Data.xlsx"))

ci <- binom.confint(
  x = figure14b_data$minor_revision,
  n = figure14b_data$total,
  methods = "wilson"
)
figure14b_data <- figure14b_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure14b_data <- figure14b_data %>%
  arrange(desc(total)) %>%
  mutate(
    race_label = paste0(
      str_wrap(race, width = 12),
      "\nN = ", scales::comma(minor_revision)
    ),
    race_label = factor(
      race_label,
      levels = race_label
    )
  )
fig14b <- ggplot(
  figure14b_data,
  aes(x = race_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Minor Revision Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig14b

ggsave(
  filename = "fig14b.png",
  plot = fig14b,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)
# Figure 14c: Reviewer Major Rev Recommendation Rate by Race (First Round; 95% Wilson CI)
message("Figure 14c")
figure14c_data <- read_excel(file.path(DATA_DIR, "Figure 14c Data.xlsx"))

ci <- binom.confint(
  x = figure14c_data$major_revision,
  n = figure14c_data$total,
  methods = "wilson"
)
figure14c_data <- figure14c_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure14c_data <- figure14c_data %>%
  arrange(desc(major_revision)) %>%
  mutate(
    race_label = paste0(
      str_wrap(race, width = 12),
      "\nN = ", scales::comma(major_revision)
    ),
    race_label = factor(
      race_label,
      levels = race_label
    )
  )
fig14c <- ggplot(
  figure14c_data,
  aes(x = race_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Major Revision Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig14c

ggsave(
  filename = "fig14c.png",
  plot = fig14c,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)
# Figure 14d: Reviewer Rejection Recommendation Rate by Race (First Round; 95% Wilson CI)
message("Figure 14d")
figure14d_data <- read_excel(file.path(DATA_DIR, "Figure 14d Data.xlsx"))

ci <- binom.confint(
  x = figure14d_data$rejected,
  n = figure14d_data$total,
  methods = "wilson"
)
figure14d_data <- figure14d_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figure14d_data <- figure14d_data %>%
  arrange(desc(rejected)) %>%
  mutate(
    race_label = paste0(
      str_wrap(race, width = 12),
      "\nN = ", scales::comma(rejected)
    ),
    race_label = factor(
      race_label,
      levels = race_label
    )
  )
fig14d <- ggplot(
  figure14d_data,
  aes(x = race_label, y = acceptance_rate)
) +
  geom_col(
    width = 0.65,
    fill = "#009E73"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.15,
    linewidth = 0.5
  ) +
  geom_text(
    aes(label = scales::percent(acceptance_rate, accuracy = 0.1)),
    vjust = -1.4,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Rejection Recommendation",
    x = NULL,
    y = "Recommendation Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      size = 14,
      lineheight = 0.9
    ),
    axis.title.y = element_text(size = 12)
  )

fig14d

ggsave(
  filename = "fig14d.png",
  plot = fig14d,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

common_y <- scale_y_continuous(
  limits = c(0, 1),
  breaks = seq(0, 1, by = .20),
  labels = percent_format(accuracy = 1),
  expand = expansion(mult = c(0, 1))
)
common_theme <- theme(
  plot.title = element_text(hjust = 0.5),
  axis.text.x = element_text(
    angle = 0,
    hjust = 0.5,
    vjust = 0.5,
    size = 7.7
  ),
  plot.margin = margin(10, 15, 15, 10)
)

fig14 <- fig14 + common_y + common_theme
fig14b <- fig14b + common_y + common_theme
fig14c <- fig14c + common_y + common_theme
fig14d <- fig14d + common_y + common_theme

combined_graph2 <- grid.arrange(fig14, fig14b, fig14c, fig14d, ncol = 2)

ggsave(
  filename = "combined_graph2.png",
  plot = combined_graph2,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 15: Reviewer Rejection Recommendation Rate by Gender (First Round; 95% Wilson CI)
message("Figure 15")
figure15_data <- read_excel(file.path(DATA_DIR, "Figure 15 Data.xlsx"))

figure15_data <- figure15_data %>%
  mutate(
    decision_type = factor(
      decision_type,
      levels = c(
        "Accept",
        "Minor Revision",
        "Major Revision",
        "Reject"
      )
    ),
    gender = factor(
      gender,
      levels = c("Man", "Woman", "Nonbinary or Genderqueer")
    )
  ) %>%
  droplevels() %>%
  arrange(decision_type, gender)

wilson_ci <- binom.confint(
  x = figure15_data$decision_count,
  n = figure15_data$total,
  methods = "wilson"
)

figure15_data <- figure15_data %>%
  mutate(
    lower_ci = wilson_ci$lower,
    upper_ci = wilson_ci$upper,
    axis_label = paste0(
      dplyr::case_when(
        gender == "Man" ~ "1_",
        gender == "Woman" ~ "2_",
        gender == "Nonbinary or Genderqueer" ~ "3_"
      ),
      stringr::str_wrap(as.character(gender), width = 12),
      "\nN = ",
      scales::comma(decision_count)
    )
  )

fig15 <- ggplot(
  figure15_data,
  aes(
    x = axis_label,
    y = decision_rate,
    fill = gender
  )
) +
  geom_col(
    width = .6,
    show.legend = FALSE
  ) +
  geom_errorbar(
    aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = percent(decision_rate, accuracy = 0.1)
    ),
    vjust = -0.7,
    size = 4
  ) +
  facet_grid(
    . ~ decision_type
  ) +
  scale_fill_manual(values = c(
    "Man" = "#D55E00",
    "Woman" = "#009E73",
    "Nonbinary or Genderqueer" = "#0072B2"
  )) +
  facet_grid(
    . ~ decision_type,
    scales = "free_x",
    space = "free_x"
  ) +
  scale_x_discrete(
    labels = function(x) sub("^[123]_", "", x)
  ) +
  theme(
    axis.text.x = element_text(
      size = 8,
      angle = 0,
      hjust = 0.5,
      vjust = 1,
      lineheight = 0.9
    ),
    panel.spacing.x = grid::unit(0.6, "cm")
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.91),
    breaks = seq(0, 0.91, by = 0.1),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Recommendation Rate"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
    strip.background = element_rect(
      fill = "white",
      color = "grey50"
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    panel.border = element_rect(
      color = "grey60",
      fill = NA
    ),
    panel.spacing.x = grid::unit(0.4, "cm"),
    axis.text.x = element_text(
      size = 9,
      lineheight = 0.9
    ),
    plot.title = element_text(
      face = "bold"
    ),
    plot.subtitle = element_text(
      face = "bold"
    )
  )

fig15

ggsave(
  filename = "fig15.png",
  plot = fig15,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)


# Figure 16: Reviewer Rejection Recommendation Rate by Author Suggested vs not (First Round; 95% Wilson CI)
message("Figure 16")
figure16_data <- read_excel(file.path(DATA_DIR, "Figure 16 Data.xlsx"))

figure16_data <- figure16_data %>%
  mutate(
    decision_type = factor(
      decision_type,
      levels = c(
        "Accept",
        "Minor Revision",
        "Major Revision",
        "Reject"
      )
    ),
    author_suggested = factor(
      author_suggested,
      levels = c("Author Suggested", "Not Author Suggested")
    )
  ) %>%
  arrange(decision_type, author_suggested)

wilson_ci <- binom.confint(
  x = figure16_data$decision_count,
  n = figure16_data$total,
  methods = "wilson"
)

figure16_data <- figure16_data %>%
  mutate(
    lower_ci = wilson_ci$lower,
    upper_ci = wilson_ci$upper,
    axis_label = paste0(
      stringr::str_wrap(
        as.character(author_suggested),
        width = 12
      ),
      "\nN = ",
      scales::comma(decision_count)
    )
  )

fig16 <- ggplot(
  figure16_data,
  aes(
    x = axis_label,
    y = decision_rate,
    fill = author_suggested
  )
) +
  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +
  geom_errorbar(
    aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    width = 0.15,
    linewidth = 0.6
  ) +
  geom_text(
    aes(
      label = percent(decision_rate, accuracy = 0.1)
    ),
    vjust = -0.7,
    size = 4
  ) +
  facet_grid(
    . ~ decision_type,
    scales = "free_x",
    space = "free_x"
  ) +
  scale_fill_manual(values = c(
    "Author Suggested" = "#D55E00",
    "Not Author Suggested" = "#009E73"
  )) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.50),
    breaks = seq(0, 0.50, by = 0.10),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(
    x = NULL,
    y = "Reviewer Recommendation Rate"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.y = element_line(color = "grey85", linewidth = 0.4),
    strip.background = element_rect(
      fill = "white",
      color = "grey50"
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    panel.border = element_rect(
      color = "grey60",
      fill = NA
    ),
    panel.spacing.x = grid::unit(0.4, "cm"),
    axis.text.x = element_text(
      size = 9,
      lineheight = 0.9
    ),
    plot.title = element_text(
      face = "bold"
    ),
    plot.subtitle = element_text(
      face = "bold"
    )
  )

fig16
ggsave(
  filename = "fig16.png",
  plot = fig16,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure 17: Reviewer Recommendation Rates by Author-Suggested Status and Regional Match (looking at interaction)
message("Figure 17")
figure17_data <- read_excel(file.path(DATA_DIR,"Figure 17 Data.xlsx"))

figure17_data <- figure17_data %>%
  mutate(
    decision_type = factor(
      decision_type,
      levels = c(
        "Accept",
        "Minor Revision",
        "Major Revision",
        "Reject"
      )
    ),
    
    reviewer_group = factor(
      reviewer_group,
      levels = c(
        "Not Author Suggested - Different Region",
        "Author Suggested - Different Region",
        "Author Suggested - Same Region",
        "Not Author Suggested - Same Region"
      )
    ),
    
    short_label = case_when(
      reviewer_group == "Not Author Suggested - Different Region" ~
        "No AS\nDiff Reg",
      
      reviewer_group == "Author Suggested - Different Region" ~
        "AS\nDiff Reg",
      
      reviewer_group == "Author Suggested - Same Region" ~
        "AS\nSame Reg",
      
      reviewer_group == "Not Author Suggested - Same Region" ~
        "No AS\nSame Reg"
    )
  ) %>%
  arrange(
    decision_type,
    reviewer_group
  )

wilson_ci <- binom.confint(
  x = figure17_data$decision_count,
  n = figure17_data$total,
  methods = "wilson"
)

figure17_data <- figure17_data %>%
  mutate(
    lower_ci = wilson_ci$lower,
    upper_ci = wilson_ci$upper,
    
    axis_label = paste0(
      short_label,
      "\nN = ",
      scales::comma(total)
    )
  )

fig17 <- ggplot(
  figure17_data,
  aes(
    x = axis_label,
    y = decision_rate,
    fill = reviewer_group
  )
) +
  
  geom_col(
    width = 0.65,
    show.legend = FALSE
  ) +
  
  geom_errorbar(
    aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    width = 0.15,
    linewidth = 0.6
  ) +
  
  geom_text(
    aes(
      label = percent(
        decision_rate,
        accuracy = 0.1
      )
    ),
    vjust = -0.7,
    size = 4
  ) +
  
  facet_grid(
    . ~ decision_type,
    scales = "free_x",
    space = "free_x"
  ) +
  
  scale_x_discrete(
    guide = guide_axis(
      n.dodge = 1
    )
  ) +
  
  scale_fill_manual(
    values = c(
      "Not Author Suggested - Different Region" = "#009E73",
      "Author Suggested - Different Region" = "#E69F00",
      "Author Suggested - Same Region" = "#D55E00",
      "Not Author Suggested - Same Region" = "#0072B2"
    )
  ) +
  
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.55),
    breaks = seq(
      0,
      0.50,
      by = 0.10
    ),
    expand = expansion(
      mult = c(0, 0.03)
    )
  ) +
  
  labs(
    x = NULL,
    y = "Reviewer Recommendation Rate"
  ) +
  
  theme_classic() +
  
  theme(
    panel.grid.major.y = element_line(
      color = "grey85",
      linewidth = 0.4
    ),
    
    strip.background = element_rect(
      fill = "white",
      color = "grey50"
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    
    panel.border = element_rect(
      color = "grey60",
      fill = NA
    ),
    
    panel.spacing.x = grid::unit(
      0.6,
      "cm"
    ),
    
    axis.text.x = element_text(
      size = 9,
      lineheight = 0.95,
      hjust = 0.5,
      vjust = 1,
      margin = margin(t = 8)
    )
  )

fig17
ggsave(
  filename = "fig17.png",
  plot = fig17,
  width = 15,
  height = 7,
  dpi = 600,
  bg = "white"
)
#Figure 18: breakdown of author suggested and same region
selected_reviewer_groups <- figure17_data %>%
  filter(
    reviewer_group %in% c(
      "Author Suggested - Same Region",
      "Author Suggested - Different Region",
      "Not Author Suggested - Same Region",
      "Not Author Suggested - Different Region"
    )
  ) %>%
  distinct(reviewer_group, total) %>%
  mutate(
    group_label = factor(
      reviewer_group,
      levels = c(
        "Author Suggested - Different Region",
        "Author Suggested - Same Region",
        "Not Author Suggested - Different Region",
        "Not Author Suggested - Same Region"
      )
    )
  )

fig18<-ggplot(selected_reviewer_groups,
              aes(x = group_label, y = total, fill = reviewer_group)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = scales::comma(total)),
    vjust = -0.4,
    size = 5
  ) +
  scale_fill_manual(
    values = c(
      "Not Author Suggested - Different Region" = "#009E73",
      "Author Suggested - Different Region" = "#E69F00",
      "Author Suggested - Same Region" = "#D55E00",
      "Not Author Suggested - Same Region" = "#0072B2"
    )
  ) +
  scale_x_discrete(
    labels = c(
      "Author Suggested - Different Region" = "Author Suggested\nDifferent Region",
      "Author Suggested - Same Region" = "Author Suggested\nSame Region",
      "Not Author Suggested - Different Region" = "Not Author Suggested\nDifferent Region",
      "Not Author Suggested - Same Region" = "Not Author Suggested\nSame Region"
    )
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Number of Reviewers"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
fig18
ggsave(
  filename = "fig18.png",
  plot = fig18,
  width = 15,
  height = 7,
  dpi = 600,
  bg = "white"
)

