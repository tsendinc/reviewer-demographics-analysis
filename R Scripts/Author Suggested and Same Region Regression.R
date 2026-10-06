
library(dplyr)
library(tibble)
library(ordinal)
library(flextable)
library(officer)
library(readxl)
library(tidyr)
library(ggplot2)
library(scales)

# Load Data 
DATA_DIR <- "Datasets/"

agreedreviewersregression_data <- read_excel(file.path(DATA_DIR,"agreedreviewersregression_data.xlsx"))

# Dependent Variable: Higher categories = more favorable recommendation
agreedreviewersregression_data <- agreedreviewersregression_data %>%
  mutate(
    reviewer_rec = factor(
      reviewer_rec,
      levels = c("Reject", "Major Revision", "Minor Revision", "Accept"),
      ordered = TRUE
    )
  )

# Fit Regression Models
# MODEL 1: Author Suggested only (Proportional odds)
model1 <- clm(
  reviewer_rec ~ author_suggested_num,
  data = agreedreviewersregression_data,
  link = "logit"
)

# MODEL 2: Same Region only
model2 <- clm(
  reviewer_rec ~ same_region_num,
  nominal = ~ same_region_num,
  data = agreedreviewersregression_data,
  link = "logit"
)

# MODEL 3: Additive model (Author Suggested and Same Region)
model3 <- clm(
  reviewer_rec ~ author_suggested_num + same_region_num,
  nominal = ~ same_region_num,
  data = agreedreviewersregression_data,
  link = "logit"
)

# MODEL 4: Interaction model 
model4 <- clm(
  reviewer_rec ~ author_suggested_num + author_suggested_num:same_region_num,
  nominal = ~ same_region_num,
  data = agreedreviewersregression_data,
  link = "logit"
)

# Summaries & Model Comparisons
summary(model1)
summary(model2)
summary(model3)
summary(model4)

anova(model3, model4)
AIC(model1, model2, model3, model4)

#REGRESSION TABLE
terms_to_keep <- c(
  "author_suggested_num",
  "Reject|Major Revision.same_region_num",
  "Major Revision|Minor Revision.same_region_num",
  "Minor Revision|Accept.same_region_num",
  "author_suggested_num:same_region_num"
)

same_region_terms <- c(
  "Reject|Major Revision.same_region_num",
  "Major Revision|Minor Revision.same_region_num",
  "Minor Revision|Accept.same_region_num"
)

variable_labels <- c(
  "author_suggested_num" =
    "Author Suggested",
  
  "Reject|Major Revision.same_region_num" =
    "Same Region: Reject vs. Higher Recommendation",
  
  "Major Revision|Minor Revision.same_region_num" =
    "Same Region: Major Rev. & Reject vs. Minor Rev. & Accept",
  
  "Minor Revision|Accept.same_region_num" =
    "Same Region: Accept vs. Lower Recommendation",
  
  "author_suggested_num:same_region_num" =
    "Author Suggested × Same Region"
)


get_model_results <- function(model, model_name) {
  
  x <- as.data.frame(coef(summary(model)))
  x$Variable <- rownames(x)
  rownames(x) <- NULL
  
  # Reverse Same Region coefficients so positive = more favorable
  x$Estimate[x$Variable %in% same_region_terms] <-
    -x$Estimate[x$Variable %in% same_region_terms]
  
  x %>%
    filter(Variable %in% terms_to_keep) %>%
    mutate(
      Stars = case_when(
        `Pr(>|z|)` < .001 ~ "***",
        `Pr(>|z|)` < .01  ~ "**",
        `Pr(>|z|)` < .05  ~ "*",
        TRUE ~ ""
      ),
      
      Odds_Ratio = exp(Estimate),
      
      Result = paste0(
        sprintf("%.3f", Estimate),
        Stars,
        "\n(",
        sprintf("%.3f", `Std. Error`),
        ")",
        "\n[",
        sprintf("%.2f", Odds_Ratio),
        "]"
      ),
      
      Variable = recode(Variable, !!!variable_labels),
      
      Model = model_name
    ) %>%
    select(Variable, Model, Result)
}

results <- dplyr::bind_rows(
  get_model_results(model1, "Model 1"),
  get_model_results(model2, "Model 2"),
  get_model_results(model3, "Model 3"),
  get_model_results(model4, "Model 4")
)

regression_table <- results %>%
  pivot_wider(
    names_from = Model,
    values_from = Result
  ) %>%
  mutate(
    Variable = factor(
      Variable,
      levels = unname(variable_labels)
    )
  ) %>%
  arrange(Variable) %>%
  mutate(Variable = as.character(Variable))

stats <- data.frame(
  Variable = c("N", "AIC"),
  
  `Model 1` = c(
    as.character(nobs(model1)),
    sprintf("%.2f", AIC(model1))
  ),
  
  `Model 2` = c(
    as.character(nobs(model2)),
    sprintf("%.2f", AIC(model2))
  ),
  
  `Model 3` = c(
    as.character(nobs(model3)),
    sprintf("%.2f", AIC(model3))
  ),
  
  `Model 4` = c(
    as.character(nobs(model4)),
    sprintf("%.2f", AIC(model4))
  ),
  
  check.names = FALSE
)

regression_table <- dplyr::bind_rows(
  regression_table,
  stats
)

ft <- flextable(regression_table) %>%
  autofit() %>%
  align(
    j = 2:5,
    align = "center",
    part = "all"
  ) %>%
  bold(part = "header") %>%
  add_footer_lines(
    values = paste0(
      "Coefficients are reported as log odds. ",
      "Standard errors are reported in parentheses and odds ratios in brackets. ",
      "Model 1 is a proportional-odds ordinal logistic regression. ",
      "In Models 2–4, the proportional-odds assumption is relaxed for Same Region, ",
      "allowing its effect to vary across recommendation thresholds. ",
      "Same Region coefficients are sign-reversed so that positive values and odds ratios above 1 ",
      "indicate a greater likelihood of a more favorable recommendation. ",
      "*** p < .001; ** p < .01; * p < .05."
    )
  )

save_as_docx(
  "Reviewer Recommendation Models_first_round" = ft,
  path = "Regression_Results.docx"
)
