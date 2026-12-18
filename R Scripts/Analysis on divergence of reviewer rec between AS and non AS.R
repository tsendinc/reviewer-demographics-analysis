#DIVERGENCE BETWEEN AS AND NON-AS REVIEWERS IN TERMS OF REVIEWER RECOMMENDATIONS

ms_divergence <- read_excel("Datasets/agreedreviewers_SDanalysis_data.xlsx")

#group by manuscript
ms_divergence <- ms_divergence %>%
  group_by(manuscript_id)

#only keep manuscripts with both AS and non-AS reviewers
ms_divergence <- ms_divergence %>%
  filter(
    any(author_suggested == "Author Suggested"),
    any(author_suggested == "Not Suggested By Author"))

#calculate reviewer counts, SD and pairwise differences
ms_divergence <- ms_divergence %>%
  summarise(
    n_as = sum(author_suggested == "Author Suggested"),
    n_non_as = sum(author_suggested == "Not Suggested By Author"),
    sd_rec = sd(recommendation_num),
    pairwise_diff = list(
      as.vector(
        outer(
          recommendation_num[author_suggested == "Author Suggested"],
          recommendation_num[author_suggested == "Not Suggested By Author"],
          FUN = "-"))) )

#calculate mean absolute divergence
ms_divergence <- ms_divergence %>%
  rowwise() %>%
  mutate(mean_divergence = mean(abs(pairwise_diff)))

#calculate mean signed difference
ms_divergence <- ms_divergence %>%
  mutate(mean_signed_difference = mean(pairwise_diff))

#calculate disagreement rate
ms_divergence <- ms_divergence %>%
  mutate(disagreement_rate = mean(pairwise_diff != 0))

ms_divergence <- ms_divergence %>%
  ungroup()

#summary stats
ms_divergence %>%
  summarise(
    n_manuscripts = n(),
    mean_sd = mean(sd_rec),
    mean_divergence = mean(mean_divergence),
    mean_signed_difference = mean(mean_signed_difference),
    pct_disagreement = mean(disagreement_rate) * 100 )
# n_manuscripts  mean_sd  mean_divergence  mean_signed_difference  pct_disagreement
# 796            0.567    0.791            0.127                   62.8


#t test
t.test(
  ms_divergence$mean_signed_difference,
  mu = 0)

# Null hypothesis: Mean signed difference = 0
# Alternative hypothesis: Mean signed difference != 0
# Number of manuscripts: 796
# t-statistic: 3.4446
# Degrees of freedom: 795
# p-value: 0.0006018
# 95% confidence interval: [0.05475818, 0.19984819]
# Mean signed difference: 0.1273032
  
# AS reviewers provided slightly more favorable recommendations
# than non-AS reviewers evaluating the same manuscript.
# The difference is statistically significant (p < 0.001),
# although its magnitude is small.