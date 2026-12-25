# Analyzing-Household-Age-and-Income-as-Predictors-of-Landscaping-Expenditures
The objective is to identify demographic characteristics associated with landscaping spending and determine which combinations of age and income may represent promising customer segments.
Title 

Analyzing Household Age and Income as Predictors of Landscaping Expenditures: Evidence from the 2025 Consumer Expenditure Survey 

Abstract 

This study examines the relationship between household age, income, and landscaping-related expenditures using data from the U.S. Bureau of Labor Statistics Consumer Expenditure Survey. The objective is to identify demographic characteristics associated with landscaping spending and determine which combinations of age and income may represent promising customer segments. 

Using household demographic information and expenditure records, a multiple linear regression model was developed to evaluate the individual and combined effects of age and household income. An interaction term was included to investigate whether the relationship between income and landscaping expenditures changes across age groups. The interaction model was statistically significant (p < 0.001), with the age-by-income interaction also statistically significant (p = 0.000292). The model explained approximately 1.8% of the variation in reported expenditures. 

The findings suggest that the relationship between household income and landscaping expenditures varies with age. Demographic group comparisons also identified several age-and-income combinations with relatively high average spending. These results provide preliminary insight into potential landscaping customer segments while highlighting the limitations of using demographic characteristics alone to predict household spending. 

Conclusion 

The results indicate that household age and income have a statistically significant relationship with landscaping-related expenditures, particularly when their interaction is considered. The interaction regression model performed significantly better than the original model without an interaction term (p = 0.000292). This suggests that household income does not have a uniform relationship with landscaping spending across all age groups. 

The demographic analysis identified households aged 55–64 with incomes above $150,000 as a potentially attractive customer segment. This group contained 118 households, reported average spending of $89.70, and had an average expenditure of approximately $557 among households reporting positive spending. Households aged 75 and older with incomes above $150,000 had the highest observed average spending, although this result was based on a much smaller group of 15 households. 

Despite these statistically significant relationships, the model's R-squared value of 1.8% indicates that age and income explain only a small portion of the variation in landscaping expenditures. Other factors, such as homeownership, property size, geographic location, and household preferences, may play important roles. 

Overall, this analysis demonstrates how public economic data and statistical modeling can be used to investigate consumer spending patterns and identify potential target markets. Future research could improve predictive performance by incorporating additional household and geographic characteristics, accounting for the survey design, and examining expenditure patterns across multiple survey periods. 
Regression Model: Landscaping Spending = -3.694 + 0.2051(Age) - 0.0002113(Income) + 0.000006393(Age * Income) 
R Code  
# ============================================================ 
# LANDSCAPING SPENDING ANALYSIS 
# U.S. Consumer Expenditure Survey (CE) Public Use Microdata 
# 
# Research question: 
# How are household age and income associated with 
# landscaping-related expenditures? 
# 
# Current sample: 
# FMLI 251x + 2025 Home Services (HSV) file 
# 
# IMPORTANT: 
# Verify HSVCODE 170 against the official 2025 data dictionary 
# before interpreting the results as landscaping spending. 
# Do not describe spending as annual until its reference 
# period has been confirmed. 
# ============================================================ 
 
 
# 1. INSTALL AND LOAD PACKAGES 
# ============================================================ 
 
packages <- c( 
  "tidyverse", 
  "broom", 
  "scales" 
) 
 
installed <- rownames(installed.packages()) 
 
for (package in packages) { 
  if (!package %in% installed) { 
    install.packages(package) 
  } 
} 
 
library(tidyverse) 
library(broom) 
library(scales) 
 
 
# 2. PROJECT SETTINGS 
# ============================================================ 
 
# Update this path if your files are stored elsewhere. 
 
data_dir <- "C:/Users/DrSki/Downloads/intrvw25 (1)/intrvw25" 
 
output_dir <- "output" 
 
dir.create(output_dir, showWarnings = FALSE) 
dir.create(file.path(output_dir, "figures"), 
           recursive = TRUE, showWarnings = FALSE) 
dir.create(file.path(output_dir, "tables"), 
           recursive = TRUE, showWarnings = FALSE) 
 
# Expenditure code to investigate. 
# VERIFY THIS CODE IN THE OFFICIAL DATA DICTIONARY. 
 
landscaping_code <- "170" 
 
 
# 3. IMPORT DATA 
# ============================================================ 
 
fmli <- read_csv( 
  file.path(data_dir, "fmli251x.csv"), 
  show_col_types = FALSE 
) 
 
hsv <- read_csv( 
  file.path(data_dir, "expn25", "hsv25.csv"), 
  show_col_types = FALSE 
) 
 
# Check required columns. 
 
required_fmli <- c( 
  "NEWID", "AGE_REF", "FINCBTAX" 
) 
 
required_hsv <- c( 
  "NEWID", "HSVCODE", "HSVEXPX" 
) 
 
stopifnot(all(required_fmli %in% names(fmli))) 
stopifnot(all(required_hsv %in% names(hsv))) 
 
 
# 4. CLEAN HOUSEHOLD DATA 
# ============================================================ 
 
households <- fmli %>% 
  select( 
    NEWID, 
    AGE_REF, 
    FINCBTAX 
  ) %>% 
  distinct(NEWID, .keep_all = TRUE) %>% 
  mutate( 
    age = as.numeric(AGE_REF), 
    household_income = as.numeric(FINCBTAX) 
  ) %>% 
  filter( 
    !is.na(NEWID), 
    !is.na(age), 
    age > 0, 
    age <= 100, 
    !is.na(household_income), 
    is.finite(household_income), 
    household_income >= 0 
  ) 
 
 
# 5. IDENTIFY LANDSCAPING EXPENDITURES 
# ============================================================ 
 
# This section uses the configured HSVCODE. 
# Confirm that this code represents gardening/lawn-care 
# services in the 2025 dictionary before final publication. 
 
landscaping <- hsv %>% 
  mutate( 
    HSVCODE = as.character(HSVCODE), 
    HSVEXPX = as.numeric(HSVEXPX) 
  ) %>% 
  filter( 
    HSVCODE == landscaping_code 
  ) %>% 
  group_by(NEWID) %>% 
  summarise( 
    landscaping_spending = sum( 
      HSVEXPX, 
      na.rm = TRUE 
    ), 
    .groups = "drop" 
  ) 
 
 
# 6. COMBINE HOUSEHOLD AND EXPENDITURE DATA 
# ============================================================ 
 
research_data <- households %>% 
  left_join(landscaping, by = "NEWID") %>% 
  mutate( 
    landscaping_spending = replace_na( 
      landscaping_spending, 0 
    ) 
  ) %>% 
  select( 
    NEWID, 
    age, 
    household_income, 
    landscaping_spending 
  ) %>% 
  filter( 
    is.finite(landscaping_spending) 
  ) 
 
# Save cleaned analytical dataset. 
 
write_csv( 
  research_data, 
  file.path(output_dir, "tables", "cleaned_research_data.csv") 
) 
 
 
# 7. DESCRIPTIVE STATISTICS 
# ============================================================ 
 
descriptive_statistics <- research_data %>% 
  summarise( 
    households = n(), 
    zero_spending = sum(landscaping_spending == 0), 
    positive_spending = sum(landscaping_spending > 0), 
    percent_spending = mean(landscaping_spending > 0) * 100, 
    average_spending = mean(landscaping_spending), 
    median_spending = median(landscaping_spending), 
    average_positive_spending = ifelse( 
      any(landscaping_spending > 0), 
      mean(landscaping_spending[landscaping_spending > 0]), 
      NA_real_ 
    ), 
    median_positive_spending = ifelse( 
      any(landscaping_spending > 0), 
      median(landscaping_spending[landscaping_spending > 0]), 
      NA_real_ 
    ), 
    maximum_spending = max(landscaping_spending) 
  ) 
 
print(descriptive_statistics) 
 
write_csv( 
  descriptive_statistics, 
  file.path(output_dir, "tables", "descriptive_statistics.csv") 
) 
 
 
# 8. BASIC REGRESSION MODEL 
# ============================================================ 
 
model <- lm( 
  landscaping_spending ~ age + household_income, 
  data = research_data 
) 
 
summary(model) 
 
# Save regression coefficients. 
 
write_csv( 
  tidy(model), 
  file.path(output_dir, "tables", "basic_model_results.csv") 
) 
 
 
# 9. INTERACTION REGRESSION MODEL 
# ============================================================ 
 
model_interaction <- lm( 
  landscaping_spending ~ age * household_income, 
  data = research_data 
) 
 
summary(model_interaction) 
 
write_csv( 
  tidy(model_interaction), 
  file.path(output_dir, "tables", "interaction_model_results.csv") 
) 
 
 
# 10. COMPARE REGRESSION MODELS 
# ============================================================ 
 
model_comparison <- anova( 
  model, 
  model_interaction 
) 
 
print(model_comparison) 
 
write.csv( 
  as.data.frame(model_comparison), 
  file.path(output_dir, "tables", "model_comparison.csv") 
) 
 
# Compare model fit. 
 
model_fit <- bind_rows( 
  glance(model) %>% mutate(model_name = "Basic Model"), 
  glance(model_interaction) %>% 
    mutate(model_name = "Interaction Model") 
) %>% 
  select( 
    model_name, 
    r.squared, 
    adj.r.squared, 
    statistic, 
    p.value, 
    AIC, 
    BIC 
  ) 
 
print(model_fit) 
 
write_csv( 
  model_fit, 
  file.path(output_dir, "tables", "model_fit.csv") 
) 
 
 
# 11. CREATE AGE AND INCOME GROUPS 
# ============================================================ 
 
target_groups <- research_data %>% 
  mutate( 
    age_group = cut( 
      age, 
      breaks = c(0, 35, 45, 55, 65, 75, 100), 
      labels = c( 
        "Under 35", 
        "35-44", 
        "45-54", 
        "55-64", 
        "65-74", 
        "75+" 
      ), 
      include.lowest = TRUE 
    ), 
    income_group = cut( 
      household_income, 
      breaks = c( 
        -Inf, 30000, 60000, 100000, 150000, Inf 
      ), 
      labels = c( 
        "Under $30k", 
        "$30k-$60k", 
        "$60k-$100k", 
        "$100k-$150k", 
        "$150k+" 
      ) 
    ) 
  ) %>% 
  group_by(age_group, income_group) %>% 
  summarise( 
    households = n(), 
 
    average_spending = mean( 
      landscaping_spending, 
      na.rm = TRUE 
    ), 
 
    average_positive_spending = ifelse( 
      any(landscaping_spending > 0), 
      mean( 
        landscaping_spending[landscaping_spending > 0], 
        na.rm = TRUE 
      ), 
      NA_real_ 
    ), 
 
    percent_spending = mean( 
      landscaping_spending > 0 
    ) * 100, 
 
    .groups = "drop" 
  ) %>% 
  arrange(desc(average_spending)) 
 
print(target_groups, n = 30) 
 
write_csv( 
  target_groups, 
  file.path(output_dir, "tables", "target_demographics.csv") 
) 
 
 
# 12. GRAPH: TOP 10 SPENDING DEMOGRAPHICS 
# ============================================================ 
 
top_groups <- target_groups %>% 
  slice_max( 
    order_by = average_spending, 
    n = 10, 
    with_ties = FALSE 
  ) %>% 
  mutate( 
    target_group = paste( 
      age_group, 
      income_group, 
      sep = " | " 
    ), 
    target_group = reorder( 
      target_group, 
      average_spending 
    ) 
  ) 
 
graph_top_groups <- ggplot( 
  top_groups, 
  aes( 
    x = target_group, 
    y = average_spending 
  ) 
) + 
  geom_col(aes(fill = households)) + 
  geom_text( 
    aes( 
      label = paste0( 
        dollar(average_spending), 
        " (n=", households, ")" 
      ) 
    ), 
    hjust = -0.1, 
    size = 3.5 
  ) + 
  coord_flip() + 
  scale_y_continuous( 
    labels = dollar, 
    expand = expansion(mult = c(0, 0.3)) 
  ) + 
  scale_fill_viridis_c(option = "plasma") + 
  labs( 
    title = "Top 10 Landscaping Spending Demographics", 
    subtitle = "Ranked by average spending across all households", 
    x = "Age and Income Group", 
    y = "Average Landscaping Spending", 
    fill = "Households", 
    caption = "Labels show average spending and sample size." 
  ) + 
  theme_minimal(base_size = 12) 
 
print(graph_top_groups) 
 
ggsave( 
  file.path(output_dir, "figures", "top_spending_groups.png"), 
  graph_top_groups, 
  width = 11, 
  height = 7, 
  dpi = 300 
) 
 
 
# 13. GRAPH: SPENDING BY AGE AND INCOME 
# ============================================================ 
 
graph_bubble <- research_data %>% 
  filter(landscaping_spending > 0) %>% 
  ggplot( 
    aes( 
      x = age, 
      y = household_income, 
      size = landscaping_spending, 
      color = landscaping_spending 
    ) 
  ) + 
  geom_point(alpha = 0.75) + 
  scale_color_viridis_c( 
    option = "plasma", 
    labels = dollar 
  ) + 
  scale_size_continuous( 
    range = c(2, 12), 
    labels = dollar 
  ) + 
  scale_y_continuous(labels = dollar) + 
  labs( 
    title = "Who Spends the Most on Landscaping?", 
    subtitle = "Households reporting positive expenditures", 
    x = "Age of Household Reference Person", 
    y = "Household Income", 
    color = "Spending", 
    size = "Spending" 
  ) + 
  theme_minimal(base_size = 12) 
 
print(graph_bubble) 
 
ggsave( 
  file.path(output_dir, "figures", "spending_by_age_income.png"), 
  graph_bubble, 
  width = 10, 
  height = 7, 
  dpi = 300 
) 
 
 
# 14. GRAPH: INTERACTION MODEL PREDICTIONS 
# ============================================================ 
 
income_levels <- quantile( 
  research_data$household_income, 
  probs = c(0.25, 0.50, 0.75), 
  na.rm = TRUE 
) 
 
names(income_levels) <- c( 
  "Lower income (25th percentile)", 
  "Median income", 
  "Higher income (75th percentile)" 
) 
 
model_predictions <- expand_grid( 
  age = seq( 
    min(research_data$age), 
    max(research_data$age), 
    length.out = 100 
  ), 
  income_group = names(income_levels) 
) %>% 
  mutate( 
    household_income = unname( 
      income_levels[income_group] 
    ) 
  ) 
 
prediction_intervals <- predict( 
  model_interaction, 
  newdata = model_predictions, 
  interval = "confidence" 
) 
 
model_predictions <- bind_cols( 
  model_predictions, 
  as_tibble(prediction_intervals) 
) 
 
graph_interaction <- ggplot( 
  model_predictions, 
  aes( 
    x = age, 
    y = fit, 
    color = income_group, 
    fill = income_group 
  ) 
) + 
  geom_ribbon( 
    aes(ymin = lwr, ymax = upr), 
    alpha = 0.12, 
    color = NA 
  ) + 
  geom_line(linewidth = 1.2) + 
  scale_y_continuous(labels = dollar) + 
  labs( 
    title = "Predicted Landscaping Spending by Age and Income", 
    subtitle = "Interaction regression model with confidence bands", 
    x = "Age of Household Reference Person", 
    y = "Predicted Spending", 
    color = "Income Level", 
    fill = "Income Level" 
  ) + 
  theme_minimal(base_size = 12) 
 
print(graph_interaction) 
 
ggsave( 
  file.path(output_dir, "figures", "interaction_model.png"), 
  graph_interaction, 
  width = 10, 
  height = 7, 
  dpi = 300 
) 
 
 
# 15. MODEL DIAGNOSTICS 
# ============================================================ 
 
png( 
  file.path(output_dir, "figures", "model_diagnostics.png"), 
  width = 1200, 
  height = 1000, 
  res = 150 
) 
 
par(mfrow = c(2, 2)) 
plot(model_interaction) 
dev.off() 
 
 
# 16. EXPORT FINAL RESULTS 
# ============================================================ 
 
write_csv( 
  model_predictions, 
  file.path(output_dir, "tables", "model_predictions.csv") 
) 
 
cat("\nAnalysis complete!\n") 
cat("Results saved in the output folder.\n") 
