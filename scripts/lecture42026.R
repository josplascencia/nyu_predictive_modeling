################################################################################
# SPC WORKSHEET (R SCRIPT)
# Audience: mixed group of clinicians + data scientists
#
# Instructions:
# - Run this file top-to-bottom.
# - Answer questions by typing your responses directly in the comments.
# - Fill in the blanks marked ____ where indicated.
#
# Data objects expected in your environment:
#   1) noshows           (Date, No_Shows, Number_apointments)
#   2) Influenza_alert   (date, fireings, patients)
#   3) pathwayCost       (treated, postInt, YearMonth, costs)
#
# NOTE:
# - Some parts require you to decide which observations correspond to baseline
#   vs post-intervention; do not assume the indices are correct unless you
#   confirm with dates.
################################################################################

# ==============================================================================
# SETUP
# ==============================================================================

library(ggplot2)
library(dplyr)
library(qcc)

# Q0 (Warm-up):
# 1) What is Statistical Process Control (SPC) trying to help us distinguish?
#    Write 1–2 sentences:
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________

# Q0b:
# In healthcare improvement work, why can "before vs after" plots be misleading?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ==============================================================================
# PART A — NO-SHOWS: TIME SERIES + P-CHART SPC
# ==============================================================================

# ------------------------------------------------------------------------------
# A1. Create the outcome (% no-shows)
# ------------------------------------------------------------------------------

# Task A1:
# Calculate % no-shows = No_Shows / Number_apointments * 100

noshows$NoShowPercetage <- noshows$No_Shows / noshows$Number_apointments * 100

# Checkpoint A1:
# 1) What type of outcome is NoShowPercetage?
#    ☐ count   ☐ proportion/rate   ☐ continuous
#    ANSWER: _________________________________________________________________
#
# 2) Why is it often better to analyse a rate (%) rather than raw counts?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# A2. Plot the series with an intervention line
# ------------------------------------------------------------------------------

# Task A2:
# Produce a time series plot of NoShowPercetage over Date.
# Add a vertical line at the intervention date: 2025-05-21.

noshows %>%
  ggplot(aes(x = Date, y = NoShowPercetage)) +
  geom_line(col = "red") +
  ylim(0, 80) +
  ylab("No shows (%)") +
  xlab("Date") +
  geom_vline(xintercept = as.Date("2025-05-21"), lty = 2, col = "blue")

# Interpretation A2:
# 1) Visually, do you suspect a change after 2025-05-21?
#    ☐ Yes ☐ No ☐ Unsure
#    ANSWER: _________________________________________________________________
#
# 2) Give TWO examples of "apparent change" that could be data artefacts
#    rather than real performance change.
#    Example ideas: denominator definition change, clinic closure, system go-live,
#    missing data, coding changes, altered appointment counting rules, etc.
#    ANSWER:
#    (1) _______________________________________________________________________
#    (2) _______________________________________________________________________


# ------------------------------------------------------------------------------
# A3. SPC: p-chart for pre-intervention baseline
# ------------------------------------------------------------------------------

# Background:
# A p-chart is used for proportions with varying denominators.
# Here: "No_Shows" is numerator; "Number_apointments" is denominator (sizes).

# Task A3:
# Build a p-chart for the baseline period.
# The template below uses observations 1:22 as baseline.
# IMPORTANT: confirm that 1:22 is truly pre-intervention by checking the dates.

# Optional quick check:
# head(noshows$Date)
# tail(noshows$Date)

qcc(
  data  = noshows$No_Shows[1:22],
  sizes = noshows$Number_apointments[1:22],
  type  = "p"
)

# Questions A3:
# 1) What does the center line represent in a p-chart?
#    ☐ baseline mean proportion   ☐ baseline median proportion   ☐ policy target
#    ANSWER: _________________________________________________________________
#
# 2) What happens to control limits when denominators (sizes) are smaller?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# A4. Add post-intervention data using newdata/newsizes
# ------------------------------------------------------------------------------

# Task A4:
# Use baseline 1:22, and then add post-intervention data 23:52.

qcc(
  data     = noshows$No_Shows[1:22],
  sizes    = noshows$Number_apointments[1:22],
  newdata  = noshows$No_Shows[23:52],
  newsizes = noshows$Number_apointments[23:52],
  type     = "p"
)

# Interpretation A4:
# 1) Do you see any points outside the control limits AFTER the intervention?
#    ☐ Yes ☐ No ☐ Unsure
#    ANSWER: _________________________________________________________________
#
# 2) Do you see evidence of run-rule violations (e.g. many points on one side)?
#    ☐ Yes ☐ No ☐ Unsure
#    ANSWER: _________________________________________________________________
#
# 3) If you see a “signal”, give one plausible real explanation and one artefact.
#    Real change explanation:
#    ___________________________________________________________________________
#    Artefact explanation:
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# A5. Data quality challenge: exclude points likely to be artefacts
# ------------------------------------------------------------------------------

# Task A5:
# Identify suspect observations that might be due to data collection artefacts.
# Examples:
# - denominator unexpectedly near zero
# - missing numerator/denominator
# - known transition to a new scheduling system
# - clinic closures / holidays not reflected consistently
#
# Create a flag and then filter out those rows before re-running A3–A4.

# --- STUDENT WORK AREA (fill in) ----------------------------------------------
# Example: flag a couple of suspect dates (replace with your own)
# noshows <- noshows %>%
#   mutate(flag_artifact = Date %in% as.Date(c("____-__-__", "____-__-__")))
#
# noshows_clean <- noshows %>% filter(!flag_artifact)
#
# Then re-run qcc() using noshows_clean with appropriate baseline/post indices.
# IMPORTANT: After filtering, indices change. You may want to define baseline/post
# by date rather than row number.
# -----------------------------------------------------------------------------

# Questions A5:
# 1) Why is excluding points risky if done carelessly?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 2) What documentation should you keep when excluding points?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ==============================================================================
# PART B — INFLUENZA BEST PRACTICE ALERT (BPA): XBAR.ONE SPC
# ==============================================================================

# ------------------------------------------------------------------------------
# B1. Create the outcome: firings per patient
# ------------------------------------------------------------------------------

Influenza_alert$firePerPatient <- Influenza_alert$fireings / Influenza_alert$patients

# Question B1:
# What does firePerPatient = 2.5 mean in plain language?
# ANSWER:
# _____________________________________________________________________________
# _____________________________________________________________________________


# ------------------------------------------------------------------------------
# B2. Exploratory xbar.one chart
# ------------------------------------------------------------------------------

# Task B2:
# Create an xbar.one chart (individual observations) for a chosen range.
# Fill in indices ____:____ OR use a date-based filter (preferred if available).

# qccOut <- qcc(
#   data = Influenza_alert$firePerPatient[____:____],
#   type = "xbar.one"
# )

# Questions B2:
# 1) Do you see evidence of "start-up noise" or early measurement instability?
#    ☐ Yes ☐ No ☐ Unsure
#    ANSWER: _________________________________________________________________
#
# 2) If yes, what would you do analytically (not just visually)?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# B3. Main analysis: baseline 20–131, post 132–163
# ------------------------------------------------------------------------------

# Given:
# - Pre-intervention = observations 20:131
# - Post-intervention = observations 132:163
#
# Task B3:
# Build the SPC using baseline and then add post period.

qccOut <- qcc(
  data    = Influenza_alert$firePerPatient[20:131],
  newdata = Influenza_alert$firePerPatient[132:163],
  type    = "xbar.one"
)

# Interpretation B3:
# 1) Are there special-cause signals during the BASELINE period?
#    If yes, why does that matter for interpreting intervention impact?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 2) Do you see a sustained change after the post period begins?
#    What type of SPC signal is it (outside limits? run? trend?)?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# B4 (Optional). Recreate SPC signals using ggplot
# ------------------------------------------------------------------------------

# Purpose:
# Mark points that violate out-of-control limits and run rules.

alertDaysPlot <- Influenza_alert[20:163, ]
alertDaysPlot$type <- "As expected"

# Note: qccOut$violations is a list; index meanings can depend on qcc settings.
# Here we assume:
# - violations[1] = beyond control limits
# - violations[2] = run-rule violations
run <- alertDaysPlot[unlist(qccOut$violations[2]), ]
run$type <- "Run violation"

outlimits <- alertDaysPlot[unlist(qccOut$violations[1]), ]
outlimits$type <- "Out of control limits"

alertDaysPlot <- bind_rows(alertDaysPlot, outlimits, run)

ggplot(alertDaysPlot, aes(x = date, y = firePerPatient, colour = type)) +
  geom_point() +
  scale_color_manual(values = c("#999999", "red", "orange")) +
  geom_hline(yintercept = qccOut$center, linetype = "dotted") +
  geom_hline(yintercept = qccOut$limits[1], linetype = "dotted") +
  geom_hline(yintercept = qccOut$limits[2], linetype = "dotted") +
  ylim(0, 20) +
  xlab("Date") + ylab("Firings per patient") +
  scale_x_date(date_labels = "%Y %b") +
  geom_vline(xintercept = alertDaysPlot$date[132], linetype = "dotted")

# Questions B4:
# 1) What is the advantage of the ggplot version over the base qcc plot?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 2) What is a risk of over-customising SPC plots?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# B5. Extension (To do): Intervention 2
# ------------------------------------------------------------------------------

# Task B5:
# Update the analysis to use:
# - Intervention 2: 2019-09-01 to 2020-01-31
# - Compare to Intervention 1 period: 2019-01-10 to 2019-02-13
#
# Write your plan (steps, not code):
# 1) __________________________________________________________________________
# 2) __________________________________________________________________________
# 3) __________________________________________________________________________
#
# OPTIONAL coding challenge:
# Do this by subsetting by date rather than row indices to reduce mistakes.


# ==============================================================================
# PART C — COLON PATHWAY PROJECT: COSTS (TREATED VS COMPARATOR)
# ==============================================================================

# ------------------------------------------------------------------------------
# C1. Describe the design
# ------------------------------------------------------------------------------

# Task C1:
# Using pathwayCost$treated and pathwayCost$postInt:
# 1) What is the comparison structure?
#    ☐ pre/post only   ☐ treated/control only   ☐ treated+control and pre+post (DiD-like)
#    ANSWER: _________________________________________________________________
#
# 2) What biases could still exist even with a comparator group?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# C2. Summarise treated group by month and run xbar.one SPC on mean cost
# ------------------------------------------------------------------------------

treatedMonthSummary <- pathwayCost %>%
  filter(treated == 1) %>%
  group_by(YearMonth) %>%
  summarise(meanCost = mean(costs)) %>%
  ungroup()

qcc(
  data    = treatedMonthSummary$meanCost[1:24],
  newdata = treatedMonthSummary$meanCost[25:42],
  type    = "xbar.one"
)

# Questions C2:
# 1) Why analyse monthly mean cost rather than patient-level costs for this SPC?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 2) What does xbar.one assume about the “observations” being plotted?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# C3. To do: comparator group analysis
# ------------------------------------------------------------------------------

# Task C3:
# Modify C2 for the comparator group (treated == 0).
# Fill in the blanks and run.

compMonthSummary <- pathwayCost %>%
  filter(treated == ____ ) %>%   # <-- replace ____ with 0
  group_by(YearMonth) %>%
  summarise(meanCost = mean(costs)) %>%
  ungroup()

qcc(
  data    = compMonthSummary$meanCost[1:24],
  newdata = compMonthSummary$meanCost[25:42],
  type    = "xbar.one"
)

# Interpretation C3:
# 1) If treated shows a shift but comparator does not, what strengthens your story?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 2) If both shift, what alternative explanation becomes more likely?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________


# ==============================================================================
# PART D — XBAR (SUBGROUPED) SPC VS XBAR.ONE
# ==============================================================================

# ------------------------------------------------------------------------------
# D1. Run subgrouped charts (xbar + S)
# ------------------------------------------------------------------------------

# Background:
# - xbar.one: individual observations in time order
# - xbar (subgrouped): subgroup means (e.g., per month) with within-subgroup variation
# - S chart: within-subgroup standard deviation (process variability)

# NOTE: Your original snippet labels this as comparator group but filters treated==1.
# Keep it as-is first, then correct it in D2.

compGroup <- pathwayCost %>% filter(treated == 1)

compGroupGroupTranformed <- qcc.groups(compGroup$costs, compGroup$YearMonth)

xbar.cost <- qcc(
  data    = compGroupGroupTranformed[1:24, ],
  newdata = compGroupGroupTranformed[25:42, ],
  type    = "xbar"
)

S.cost <- qcc(
  data    = compGroupGroupTranformed[1:24, ],
  newdata = compGroupGroupTranformed[25:42, ],
  type    = "S"
)

# Questions D1:
# 1) In one sentence: how does xbar differ from xbar.one?
#    ANSWER:
#    ___________________________________________________________________________
#
# 2) Why might the S chart matter when evaluating an intervention?
#    ANSWER:
#    ___________________________________________________________________________


# ------------------------------------------------------------------------------
# D2. To do: correct comparator vs intervention group subgrouped SPC
# ------------------------------------------------------------------------------

# Task D2:
# Re-run D1 for:
#  - comparator group (treated == 0)
#  - intervention group (treated == 1)
#
# Write the TWO filter lines you will use:
# Comparator:  filter(treated == ___)
# Intervention: filter(treated == ___)
#
# ANSWER:
# Comparator:  filter(treated == ___)
# Intervention: filter(treated == ___)
#
# OPTIONAL:
# Create a small function that takes treated_flag (0/1) and returns xbar + S charts.


# ==============================================================================
# WRAP-UP REFLECTION
# ==============================================================================

# Reflection:
# 1) Where did SPC add value beyond a simple pre/post comparison?
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 2) Give one clinical scenario where SPC could prevent a wrong conclusion.
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________
#
# 3) Give one data-science pitfall when applying SPC to EHR-derived data.
#    ANSWER:
#    ___________________________________________________________________________
#    ___________________________________________________________________________

################################################################################
# END OF WORKSHEET
################################################################################