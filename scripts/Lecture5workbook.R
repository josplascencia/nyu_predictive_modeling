############################################################
# WORKBOOK: SPC, ITS, AND DIFFERENCE-IN-DIFFERENCES IN R
# Topic: Evaluating an intervention using pathway cost data
#
# This workbook covers:
# 1. SPC (xbar.one / xbar) charts
# 2. Interrupted time series (ITS)
# 3. Difference-in-differences (DiD)
#
# Before you begin:
# - Make sure pathwayCost is loaded into R
# - Check the dataset contains the variables used below
############################################################

############################################################
# SECTION 1: Load packages
############################################################

required <- c("qcc","readr", "dplyr","here", "lubridate","stringr","ggplot2","lmtest","nlme","did")
to_install <- required[!sapply(required, requireNamespace, quietly = TRUE)]
if (length(to_install)) install.packages(to_install)
lapply(required, library, character.only = TRUE)

#set up a reproductible data environment
data_dir <- here("data")

load(file.path(data_dir, "lecture5_data.RData"))

############################################################
# SECTION 2: SPC for the intervention group
############################################################

# From last week, recall that SPC charts can be used to monitor
# whether a process is stable over time. Recall that we created
# an xbar chart for monthly mean cost in the intervention group.

# Step 1: Keep only the treated/intervention group
interventionGroup <- pathwayCost %>%
  filter(treated == 1)

# Step 2: Group individual costs by month
# qcc.groups() creates a matrix with rows = months
# and columns = observations within each month
interventionGroupTransformed <- qcc.groups(
  interventionGroup$costs,
  interventionGroup$YearMonth
)

# Step 3: Group individual costs by month
xbar_cost_comparator <- qcc(
  data    = interventionGroupTransformed[1:24, ],
  newdata = interventionGroupTransformed[25:nrow(interventionGroupTransformed), ],
  type    = "xbar"
)


############################################################
# SECTION 3: Apply SPC to another variable
############################################################

# EXERCISE:
# Does ASA score remain constant over time in the intervention group?
# QUESTIONS:
# 1. Why might it be useful to look at ASA score over time?
# 2. If ASA changes over time, why could that matter when interpreting cost trends?
#
# Replace costs with asa and create another xbar chart.
# Use the same 24-month baseline period.

# HINT:
# 1. Create a grouped matrix using qcc.groups()
# 2. Fit qcc(..., type = "xbar")

# Your code here:
# asa_grouped <- ...
# xbar_asa_intervention <- qcc(...)


############################################################
# SECTION 4: What went wrong?
############################################################

# What is likely happening to the asa scores. 
# How can you fix it?

# Redo with corrected data


############################################################
# SECTION 5: Interrupted Time Series (ITS) - intervention group
############################################################

# ITS uses regression rather than control charts.
# It allows us to estimate:
# - baseline trend
# - immediate level change after intervention
# - change in slope after intervention

# Step 1: Create monthly summary data for treated group
treatedMonthSummary <- pathwayCost %>%
  filter(treated == 1) %>%
  group_by(YearMonth) %>%
  summarise(meanCost = mean(costs, na.rm = TRUE)) %>%
  ungroup()

# Step 2: Add time variables
treatedMonthSummary$t <- 1:nrow(treatedMonthSummary)

# Here we assume intervention starts after month 24
treatedMonthSummary$intervention <- c(
  rep(0, 24),
  rep(1, nrow(treatedMonthSummary) - 24)
)

treatedMonthSummary$timeAfterIntervention <-
  treatedMonthSummary$t * treatedMonthSummary$intervention

# View the result
treatedMonthSummary

# QUESTIONS:
# 1. What does t represent?
# 2. What does intervention represent?
# 3. What does timeAfterIntervention represent?

############################################################
# SECTION 6: Check autocorrelation
############################################################

# Time series data often show autocorrelation.
# This means nearby months may be more similar than expected.

# Visual check using ACF
acf(treatedMonthSummary$meanCost,
    main = "ACF of Monthly Mean Cost (Treated Group)")

# Simple Durbin-Watson test from an ordinary linear model
itsModel_treated_lm <- lm(
  meanCost ~ t + intervention + timeAfterIntervention,
  data = treatedMonthSummary
)

dwtest(itsModel_treated_lm)

# QUESTIONS:
# 1. Why is autocorrelation a problem for ITS?
# 2. What would a significant Durbin-Watson test suggest?
# 3. If autocorrelation is present, what happens to confidence intervals?

############################################################
# SECTION 7: Fit ITS model for treated group
############################################################

# Ordinary linear model
summary(itsModel_treated_lm)

# INTERPRETATION GUIDE:
# (Intercept)              = estimated starting level
# t                        = baseline monthly trend
# intervention             = immediate level change after intervention
# timeAfterIntervention    = change in slope after intervention

# QUESTIONS:
# 1. Is there evidence of an immediate level change?
# 2. Is there evidence of a slope change?
# 3. Which is more important here: the level change or the slope change?

############################################################
# SECTION 8: Fit ITS model allowing AR(1) errors
############################################################

# If autocorrelation is present, we can fit a GLS model with AR(1) errors
itsModel_treated_ar1 <- gls(
  meanCost ~ t + intervention + timeAfterIntervention,
  data = treatedMonthSummary,
  correlation = corAR1(form = ~ t)
)

summary(itsModel_treated_ar1)

# plot the model


# Fitted ITS predictions
treatedMonthSummary$its_pred <- predict(itsModel_treated_lm)

# Counterfactual dataset (assume intervention never happened)
counterfactual_data <- treatedMonthSummary

counterfactual_data$intervention <- 0
counterfactual_data$timeAfterIntervention <- 0

# Predict counterfactual trend
treatedMonthSummary$counterfactual <- predict(
  itsModel_treated_lm,
  newdata = counterfactual_data
)

library(ggplot2)

# Full ITS prediction
treatedMonthSummary$its_pred <- predict(itsModel_treated_lm)

# Pre-intervention model
preModel <- lm(meanCost ~ t,
               data = treatedMonthSummary %>% filter(intervention == 0))

# Pre-intervention trend across all months
treatedMonthSummary$preTrend <- predict(preModel,
                                        newdata = treatedMonthSummary)

# Counterfactual ONLY after intervention
treatedMonthSummary$counterfactual <-
  ifelse(treatedMonthSummary$intervention == 1,
         treatedMonthSummary$preTrend,
         NA)



treatedMonthSummary %>%
  ggplot(aes(x = t)) +
  
  # observed data
  geom_line(aes(y = meanCost), colour = "blue", linewidth = 1) +
  
  # pre-intervention trend
  geom_line(aes(y = preTrend),
            linetype = "dashed",
            colour = "black",
            linewidth = 1) +
  
  # post-intervention fitted ITS model
  geom_line(aes(y = its_pred),
            colour = "red",
            linewidth = 1.2) +
  
  # counterfactual continuation of pre-trend
  geom_line(aes(y = counterfactual),
            colour = "darkgreen",
            linetype = "dashed",
            linewidth = 1.2) +
  
  # intervention point
  geom_vline(xintercept = 24,
             linetype = "dotted",
             linewidth = 1) +
  
  scale_y_continuous(limits = c(0, 28000)) +
  
  labs(
    x = "Time (Months)",
    y = "Mean Cost",
    title = "Interrupted Time Series with Counterfactual",
    subtitle = "Blue = observed, Red = fitted ITS, Green = counterfactual"
  ) +
  
  theme_minimal()


# QUESTIONS:
# 1. Compare the coefficients with the ordinary lm() model.
# 2. Compare the standard errors / confidence intervals.
# 3. What happens to the confidence intervals after allowing for AR(1)?
# 4. Why might this matter in practice?


############################################################
# SECTION 9: ITS for comparator group
############################################################

# Create monthly summary for comparator group
# Modify the code above

############################################################
# SECTION 10: Patient-level ITS model
############################################################

# Now move from monthly means to patient-level data.
# This allows adjustment for patient characteristics.

# Create time variables at patient level
pathwayCost$t <- pathwayCost$YearMonthAsInteger
pathwayCost$intervention <- pathwayCost$postInt
pathwayCost$timeAfterIntervention <- pathwayCost$t * pathwayCost$intervention

# Convert sex to factor
pathwayCost$sex <- factor(pathwayCost$sex)

# Optional: check variables
str(pathwayCost)

# Example patient-level model for intervention group only
patient_its_treated <- lm(
  costs ~ t + intervention + timeAfterIntervention + asa + sex + bmi,
  data = pathwayCost %>% filter(treated == 1)
)
# the above equation  is somewhat naive - how could it be improved? 
summary(patient_its_treated)

# QUESTIONS:
# 1. Why might patient-level modelling be better than monthly means?
# 2. What extra assumptions does this model make?
# 3. Why might cost require a different model family (e.g. gamma)?
# 4. Are there better ways of handeling bmi and asa scores

############################################################
# SECTION 11: Difference-in-differences (DiD)
############################################################

# DiD compares:
# - change over time in treated group
# against
# - change over time in comparator group

# First inspect the 2 x 2 table
table(pathwayCost$treated, pathwayCost$postInt)

# Summarise average cost by group and period
pathwayCost %>%
  group_by(treated, postInt) %>%
  summarise(
    count = n(),
    meanCost = mean(costs, na.rm = TRUE),
    .groups = "drop"
  )

# Simple DiD model
didModel <- lm(
  costs ~ treated + postInt + treated:postInt,
  data = pathwayCost
)

summary(didModel)

# INTERPRETATION GUIDE:
# treated                 = baseline difference between groups
# postInt                 = overall post-period change in controls
# treated:postInt         = DiD estimate (the intervention effect)

# QUESTIONS:
# 1. Which coefficient is the main DiD estimate?
# 2. What does a positive interaction mean?
# 3. What does a negative interaction mean?
# 4. Why is the interaction term more important than the main effects?

############################################################
# SECTION 12: Placebo checks
############################################################

# A placebo analysis checks whether we find an "effect"
# where no true effect should exist.

# Example 1: sex as a placebo outcome or placebo subgroup
# EXERCISE:
# Can you think of a sensible placebo test using sex?

# Example 2: bmi as a placebo outcome

# QUESTIONS:
# 1. Why is BMI a useful placebo outcome?
# 2. If the intervention appears to affect BMI, what might that suggest?
# 3. What would reassure you in a placebo analysis?

############################################################
# SECTION 15: Advanced DiD (for those who enjoy a challenge)
############################################################

#For those who enjoy a challenge: 
# - Fit a DiD Semmelweis data that controls for both:
# - trend and Variable  number of births in each year

Semmelweis %>%
  mutate(mortRate = Deaths / Births * 100) %>%
  ggplot(aes(Year, mortRate, colour = Wing)) +
  geom_line() +
  geom_vline(xintercept = 1846, linetype = "dashed") +
  labs(
    y = "Maternal mortality (%)",
    title = "Semmelweis Handwashing Intervention"
  )

Semmelweis <- Semmelweis %>%
  mutate(
    t = Year - min(Year) + 1,
    post = if_else(Year >= 1846, 1, 0),
    arm = if_else(Wing == "Dr", 1, 0),
    timeAfter = if_else(Year >= 1846, Year - 1846 + 1, 0)
  )

did_its_pois <- glm(
  Deaths ~ arm + t + post + timeAfter +
    arm:post + arm:timeAfter +
    offset(log(Births)),
  family = poisson(link = "log"),
  data = Semmelweis
)

summary(did_its_pois)
exp(coef(did_its_pois))
exp(confint(did_its_pois))


############################################################
# SECTION 16: Final reflection
############################################################

# FINAL QUESTIONS:
# 1. What did the SPC charts suggest?
# 2. What did the ITS models suggest?
# 3. What did the DiD model suggest?
# 4. Were the conclusions consistent across methods?
# 5. Which method do you trust most here, and why?
# 6. What are the major limitations of this evaluation?

############################################################
# OPTIONAL EXTENSION TASKS
############################################################

# 1. Redo the ITS using median monthly cost instead of mean monthly cost.
# 2. Fit a gamma regression instead of lm() for patient-level costs.
# 3. Add ASA and BMI to the DiD model as covariates.
# 4. Plot monthly mean costs for treated and comparator groups on the same graph.
# 5. Repeat the analysis for another outcome variable.

############################################################
# END OF WORKBOOK
############################################################