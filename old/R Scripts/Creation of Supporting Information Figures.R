# load the packages
library(readxl)
library(stringr)
library(binom)
library(dplyr)
library(ggplot2)
library(scales)
library(tidyr)
library(gridExtra)

DATA_DIR <- "Datasets/"

# Figures

# Figure S1: Distribution of Reviewer Invitation Responses
message("Figure S1")
figureS1_data <- read_excel(file.path(DATA_DIR, "Figure S1 Data.xlsx"))

figureS1_data <- figureS1_data %>%
  arrange(desc(n)) %>%
  mutate(
    invitation_response_robustness = factor(
      invitation_response_robustness,
      levels = c("Accepted", "Declined")
    ),
    invitation_label = paste0(
      str_wrap(invitation_response_robustness, width = 12),
      "\nN = ", scales::comma(n)
    ),
    invitation_label = factor(
      invitation_label,
      levels = invitation_label[order(invitation_response_robustness)]
    )
  )
figS1 <- ggplot(
  figureS1_data,
  aes(x = invitation_label, y = n, fill = invitation_response_robustness)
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

figS1
ggsave(
  filename = "figS1.png",
  plot = figS1,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S3: Reviewer Invitation Acceptance Rate by Reviewer Region, 2020-2025
message("Figure S3")
figureS3_data <- read_excel(file.path(DATA_DIR, "Figure S3 Data.xlsx"))

ci <- binom.confint(
  x = figureS3_data$accepted,
  n = figureS3_data$total,
  methods = "wilson"
)
figureS3_data <- figureS3_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS3_data <- figureS3_data %>%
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
figS3 <- ggplot(
  figureS3_data,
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

figS3
ggsave(
  filename = "figS3.png",
  plot = figS3,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S4: Reviewer Invitation Acceptance Rate by Author Region, 2020-2025
message("Figure S4")
figureS4_data <- read_excel(file.path(DATA_DIR, "Figure S4 Data.xlsx"))

ci <- binom.confint(
  x = figureS4_data$accepted,
  n = figureS4_data$total,
  methods = "wilson"
)
figureS4_data <- figureS4_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS4_data <- figureS4_data %>%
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
figS4 <- ggplot(
  figureS4_data,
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

figS4
ggsave(
  filename = "figS4.png",
  plot = figS4,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S5: Reviewer Invitation Acceptance Rate by Reviewer-Author Region Match, 2020-2025
message("Figure S5")
figureS5_data <- read_excel(file.path(DATA_DIR, "Figure S5 Data.xlsx"))

ci <- binom.confint(
  x = figureS5_data$accepted,
  n = figureS5_data$total,
  methods = "wilson"
)
figureS5_data <- figureS5_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS5_data <- figureS5_data %>%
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
figS5 <- ggplot(
  figureS5_data,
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

figS5
ggsave(
  filename = "figS5.png",
  plot = figS5,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S6: Reviewer Invitation Acceptance Rate by World Bank Income Level, 2020-2025
message("Figure S6")
figureS6_data <- read_excel(file.path(DATA_DIR, "Figure S6 Data.xlsx"))

ci <- binom.confint(
  x = figureS6_data$accepted,
  n = figureS6_data$total,
  methods = "wilson"
)
figureS6_data <- figureS6_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS6_data <- figureS6_data %>%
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
figS6 <- ggplot(
  figureS6_data,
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

figS6
ggsave(
  filename = "figS6.png",
  plot = figS6,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S7: Reviewer Invitation Acceptance Rate by Reviewer Race, 2020-2025
message("Figure S7")
figureS7_data <- read_excel(file.path(DATA_DIR, "Figure S7 Data.xlsx"))

ci <- binom.confint(
  x = figureS7_data$accepted,
  n = figureS7_data$total,
  methods = "wilson"
)
figureS7_data <- figureS7_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS7_data <- figureS7_data %>%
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
figS7 <- ggplot(
  figureS7_data,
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

figS7
ggsave(
  filename = "figS7.png",
  plot = figS7,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S8: Reviewer Invitation Acceptance Rate by Reviewer Gender, 2020-2025
message("Figure S8")
figureS8_data <- read_excel(file.path(DATA_DIR, "Figure S8 Data.xlsx"))

ci <- binom.confint(
  x = figureS8_data$accepted,
  n = figureS8_data$total,
  methods = "wilson"
)
figureS8_data <- figureS8_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS8_data <- figureS8_data %>%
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
figS8 <- ggplot(
  figureS8_data,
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

figS8
ggsave(
  filename = "figS8.png",
  plot = figS8,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)

# Figure S9: Reviewer Invitation Acceptance Rate by Author Suggested vs. Not Author Suggested, 2020-2025
message("Figure S9")
figureS9_data <- read_excel(file.path(DATA_DIR, "Figure S9 Data.xlsx"))

ci <- binom.confint(
  x = figureS9_data$accepted,
  n = figureS9_data$total,
  methods = "wilson"
)
figureS9_data <- figureS9_data %>%
  mutate(
    lower = ci$lower,
    upper = ci$upper
  )
figureS9_data <- figureS9_data %>%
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
figS9 <- ggplot(
  figureS9_data,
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

figS9
ggsave(
  filename = "figS9.png",
  plot = figS9,
  width = 12,
  height = 7,
  dpi = 600,
  bg = "white"
)
