##############################################################################
# ST211 Applied Statistics – Group Project
# Multiple Linear Regression: Predictors of Net Annual Pay at Age 25
# Dataset: net_annual_group.csv   Outcome: W8NETA (net take-home pay, Wave 8)
#
# This script follows the ST211 Guide to Model Building and Assessment exactly.
# Every section is labelled so you can navigate it easily.
# Read the walkthrough comments (##) before running each block.
##############################################################################


# ============================================================================
# 0. PACKAGES
# ============================================================================
# Install if missing (run once):
# install.packages(c("arm", "car", "ggplot2", "gridExtra"))

library(arm)        # display() – cleaner regression summaries
library(car)        # vif(), Anova(), avPlots()
library(ggplot2)    # plots
library(gridExtra)  # grid.arrange() for side-by-side plots


# ============================================================================
# 1. LOAD DATA & FIRST LOOK
# ============================================================================
# WALKTHROUGH:
# Always start by loading the data and doing a quick check of its structure.
# summary() reveals the range of each variable, which is crucial for spotting
# the negative-coded missing values (e.g. -99, -92, -1 etc.).

dat <- read.csv("net_annual_group.csv", header = TRUE)

dim(dat)          # how many rows and columns?
head(dat, 3)      # first 3 rows – check variable names
summary(dat)      # check ranges; negative numbers signal missing data


# ============================================================================
# 2. OUTCOME: W8NETA – NET TAKE-HOME PAY (Wave 8)
# ============================================================================
# WALKTHROUGH:
# The instructions specify W8NETA as the outcome (last take-home pay, net).
# Missing codes are -9 (refused), -8 (don't know), -1 (not applicable).
# We convert these to NA so R ignores them in regressions.

dat$W8NETA[dat$W8NETA < 0] <- NA
dat$W8NETA <- log(dat$W8NETA)

# Check the distribution of the outcome before any modelling.
summary(dat$W8NETA)
hist(dat$W8NETA, breaks = 60,
     main = "Distribution of net take-home pay (W8NETA)",
     xlab = "Net annual pay (£)", col = "steelblue")
# Note: income data are typically right-skewed. We will revisit this when
# considering a log transformation (Section 6).


# ============================================================================
# 3. CLEAN PREDICTORS – REPLACE MISSING CODES WITH NA
# ============================================================================
# WALKTHROUGH:
# The instructions require:
#   • All missing values (coded as negative numbers) → NA for continuous vars
#   • For categorical vars with <10% missing → remove those rows (optional)
#   • For categorical vars with >10% missing → keep as NA (complete-case
#     analysis will drop them automatically in lm())
# We apply this systematically below.
#
# VARIABLE GUIDE (from data dictionary):
# Wave 1 (age 14, baseline):
#   W1GrssyrMP   – parent's gross annual salary (continuous, £)
#   W1GrssyrHH   – household gross annual salary (continuous, £)
#   W1wrk1aMP    – parent's working status (categorical: 1=FT, 2=PT, ...)
#   W1condur5MP  – home computer in household (binary: 1=Yes, 2=No)
#   W1hea2MP     – parent has long-standing illness (binary: 1=Yes, 2=No)
#   W1NoldBroHS  – number of younger siblings (continuous count)
#   W1InCarHH    – private household indicator (categorical)
#   W1hous12HH   – tenure type (categorical: 1=owned outright, ...)
#   W1usevcHH    – household has motor vehicle (binary: 1=Yes, 2=No)
#   W1hiqualmum  – mother's highest qualification (ordinal 1-20)
#   W1hiqualdad  – father's highest qualification (ordinal 1-20)
#   W1wrkfulldad – father works full/part-time (categorical)
#   W1wrkfullmum – mother works full/part-time (categorical)
#   W1empsmum    – mother's employment status (categorical)
#   W1empsdad    – father's employment status (categorical)
#   W1ch0_2HH … W1ch16_17HH – counts of children by age group (continuous)
#   IndSchool    – independent vs maintained school (binary: 0=maintained, 1=indep)
#   W1marstatmum – mother's marital status (categorical)
#   W1depkids    – number of dependent children in household (continuous)
#   W1famtyp2    – single-parent household (binary)
#   W1nssecfam   – family NS-SEC class (ordinal 1-8; socio-economic status)
#   W1ethgrpYP   – young person's ethnic group (categorical 1-8)
#   W1heposs9YP  – likelihood of applying to university (ordinal 1-4)
#   W1hwndayYP   – evenings doing homework per week (continuous)
#   W1truantYP   – played truant in last 12 months (binary 1=Yes, 2=No)
#   W1alceverYP  – ever had alcohol (binary 1=Yes, 2=No)
#   W1bulrc      – bullied in last 12 months (binary 1=Yes, 2=No)
#   W1disabYP    – disability status (categorical 1=affected, 2=not affected, 3=none)
#   W1yschat1    – attitude to school score (continuous, 0-24)
# Wave 2 (age 15):
#   W2ghq12scr   – GHQ12 mental health score (continuous, 0-12)
#   W2disc1YP    – unfair treatment by teachers re ethnicity (binary 1=Yes, 2=No)
#   W2depressYP  – how depressed recently (ordinal 1-4)
# Wave 4 (age 17):
#   W4AlcFreqYP  – alcohol frequency (ordinal 1-6)
#   W4CannTryYP  – ever tried cannabis (binary 1=Yes, 2=No)
#   W4NamesYP    – bullied by name-calling (binary 1=Yes, 2=No)
#   W4RacismYP   – threatened due to ethnicity (binary 1=Yes, 2=No)
#   W4empsYP     – employment status at 17 (categorical)
#   W4schatYP    – attitude to school at 17 (continuous)
#   W4Childck1YP – has child by wave 4 (binary 1=Yes, 2=No)
# Wave 5 (age 18):
#   W5JobYP, W5EducYP, W5Apprent1YP – employment/education/apprenticeship
# Wave 6 (age 19-20):
#   W6JobYP, W6UnivYP, W6EducYP, W6Apprent1YP – status variables
#   W6acqno      – highest academic qualification at W6 (ordinal)
#   W6gcse       – number of GCSEs (continuous)
#   W6als        – A-levels studied (ordinal)
#   W6OwnchiDV, W6Childliv – own child indicators
#   W6DebtattYP  – attitude to debt (continuous)
#   W6NEETAct    – NEET activities (categorical)
# Wave 8 (age 25, outcome wave):
#   W8DDEGP      – achieved degree (binary: 0=No, 1=Yes)
#   W8DGHQSC     – GHQ12 mental health score at 25 (continuous)
#   W8DMARSTAT   – marital status at 25 (categorical)
#   W8CMSEX      – sex (binary: 1=Male, 2=Female)
#   W8TENURE     – housing tenure at 25 (categorical)
#   W8DACTIVITY  – current activity at 25 (categorical)
#   W8QDEB2      – total debt owed (continuous)
#   W8QMAFI      – financial management ease (ordinal 1-5)

# --- Replace all negative values with NA for every predictor ---
# Continuous variables: replace negatives with NA directly
cont_vars <- c("W1GrssyrMP", "W1GrssyrHH", "W1NoldBroHS",
               "W1depkids", "W1ch0_2HH", "W1ch3_11HH",
               "W1ch12_15HH", "W1ch16_17HH",
               "W1hwndayYP", "W1yschat1",
               "W2ghq12scr", "W4schatYP", "W6gcse",
               "W6DebtattYP", "W8DGHQSC", "W8QDEB2")

for (v in cont_vars) {
  dat[[v]][dat[[v]] < 0] <- NA
}

# Categorical / ordinal variables: replace negatives with NA, then as.factor
cat_vars <- c("W1wrk1aMP", "W1condur5MP", "W1hea2MP",
              "W1InCarHH", "W1hous12HH", "W1usevcHH",
              "W1hiqualmum", "W1hiqualdad",
              "W1wrkfulldad", "W1wrkfullmum",
              "W1empsmum", "W1empsdad",
              "IndSchool", "W1marstatmum",
              "W1famtyp2", "W1nssecfam",
              "W1ethgrpYP", "W1heposs9YP",
              "W1truantYP", "W1alceverYP", "W1bulrc", "W1disabYP",
              "W2disc1YP", "W2depressYP",
              "W4AlcFreqYP", "W4CannTryYP", "W4NamesYP",
              "W4RacismYP", "W4empsYP", "W4Childck1YP",
              "W5JobYP", "W5EducYP", "W5Apprent1YP",
              "W6JobYP", "W6UnivYP", "W6EducYP", "W6Apprent1YP",
              "W6acqno", "W6als", "W6OwnchiDV", "W6Childliv",
              "W6NEETAct",
              "W8DDEGP", "W8DMARSTAT", "W8CMSEX",
              "W8TENURE", "W8DACTIVITY", "W8QMAFI")

for (v in cat_vars) {
  dat[[v]][dat[[v]] < 0] <- NA
  dat[[v]] <- as.factor(dat[[v]])
}

# Check missing proportions – key decision point:
missing_pct <- sapply(dat, function(x) round(mean(is.na(x)) * 100, 1))
sort(missing_pct, decreasing = TRUE)
# WALKTHROUGH:
# Variables with >30% missing (often W1GrssyrMP, W1GrssyrHH) are candidates
# for exclusion from the final model. Note this in your report.
# Variables with <10% missing can have those rows removed.


# ============================================================================
# 4. FACTOR RECODING & LEVEL MERGING
# ============================================================================
# WALKTHROUGH:
# Many categorical variables have many levels. Some may have very few
# observations in certain levels. We merge sparse levels to avoid
# near-empty cells, which cause instability in regression.
# All merging decisions must be documented in the appendix.

# --- Sex (W8CMSEX): 1=Male, 2=Female ---
dat$sex <- factor(ifelse(dat$W8CMSEX == 1, "Male",
                         ifelse(dat$W8CMSEX == 2, "Female", NA)))
table(dat$sex, useNA = "always")

# --- Ethnicity (W1ethgrpYP): merge smaller groups if cells <30 ---
# 1=White, 2=Mixed, 3=Indian, 4=Pakistani, 5=Bangladeshi,
# 6=Black Caribbean, 7=Black African, 8=Other
dat$ethnicity <- factor(
  ifelse(dat$W1ethgrpYP == 1, "White",
         ifelse(dat$W1ethgrpYP %in% c(3, 4, 5), "South Asian",
                ifelse(dat$W1ethgrpYP %in% c(6, 7), "Black",
                       ifelse(dat$W1ethgrpYP %in% c(2, 8), "Mixed/Other", NA)))))
table(dat$ethnicity, useNA = "always")

# --- NS-SEC family class (W1nssecfam): socio-economic status ---
# 1=Higher Managerial, 2=Lower Managerial, 3=Intermediate,
# 4=Small employers, 5=Lower supervisory, 6=Semi-routine,
# 7=Routine, 8=Never worked
# Merge into 3 broad groups for interpretability:
dat$ses <- factor(
  ifelse(dat$W1nssecfam %in% c(1, 2), "High",
         ifelse(dat$W1nssecfam %in% c(3, 4, 5), "Middle",
                ifelse(dat$W1nssecfam %in% c(6, 7, 8), "Low", NA))))
dat$ses <- relevel(dat$ses, ref = "Low")  # reference = lowest SES
table(dat$ses, useNA = "always")

# --- Degree (W8DDEGP): 0=No degree, 1=Degree ---
dat$degree <- factor(ifelse(dat$W8DDEGP == 1, "Degree",
                            ifelse(dat$W8DDEGP == 0, "No degree", NA)))
dat$degree <- relevel(dat$degree, ref = "No degree")
table(dat$degree, useNA = "always")

# --- Disability at 14 (W1disabYP): 1=affected schooling, 2=not affected, 3=none ---
dat$disability <- factor(
  ifelse(dat$W1disabYP == 3, "None",
         ifelse(dat$W1disabYP %in% c(1, 2), "Disability", NA)))
dat$disability <- relevel(dat$disability, ref = "None")
table(dat$disability, useNA = "always")

# --- Tenure at 25 (W8TENURE) ---
# 1=Own outright, 2=Mortgage, 3=Part rent/mortgage,
# 4=Rent, 5=Rent-free, 6=Squatting, 7=Other
dat$tenure <- factor(
  ifelse(dat$W8TENURE %in% c(1, 2, 3), "Owner/Mortgage",
         ifelse(dat$W8TENURE == 4, "Renting",
                ifelse(dat$W8TENURE %in% c(5, 6, 7), "Other", NA))))
dat$tenure <- relevel(dat$tenure, ref = "Renting")
table(dat$tenure, useNA = "always")

# --- Parental working status (W1wrkfulldad, W1wrkfullmum) ---
# 1=Full-time, 2=Part-time, 3=Not working
dat$dadwork <- factor(
  ifelse(dat$W1wrkfulldad == 1, "Full-time",
         ifelse(dat$W1wrkfulldad == 2, "Part-time",
                ifelse(dat$W1wrkfulldad == 3, "Not working", NA))))
dat$mumwork <- factor(
  ifelse(dat$W1wrkfullmum == 1, "Full-time",
         ifelse(dat$W1wrkfullmum == 2, "Part-time",
                ifelse(dat$W1wrkfullmum == 3, "Not working", NA))))

# --- Home computer at 14 (W1condur5MP): 1=Yes, 2=No ---
dat$computer <- factor(ifelse(dat$W1condur5MP == 1, "Yes",
                              ifelse(dat$W1condur5MP == 2, "No", NA)))

# --- Independent school (IndSchool): 0=maintained, 1=independent ---
dat$indschool <- factor(ifelse(dat$IndSchool == 1, "Independent",
                               ifelse(dat$IndSchool == 0, "Maintained", NA)))

# --- Truancy at 14 (W1truantYP): 1=Yes, 2=No ---
dat$truant <- factor(ifelse(dat$W1truantYP == 1, "Yes",
                            ifelse(dat$W1truantYP == 2, "No", NA)))

# --- University (W6UnivYP): 1=Yes, 2=No ---
dat$university <- factor(ifelse(dat$W6UnivYP == 1, "Yes",
                                ifelse(dat$W6UnivYP == 2, "No", NA)))

# --- Alcohol ever at 14 (W1alceverYP): 1=Yes, 2=No ---
dat$alcohol14 <- factor(ifelse(dat$W1alceverYP == 1, "Yes",
                               ifelse(dat$W1alceverYP == 2, "No", NA)))

# --- Parent long-standing illness (W1hea2MP): 1=Yes, 2=No ---
dat$parent_ill <- factor(ifelse(dat$W1hea2MP == 1, "Yes",
                                ifelse(dat$W1hea2MP == 2, "No", NA)))

# --- Single parent household (W1famtyp2): 1=Yes, 0=No ---
dat$single_parent <- factor(
  ifelse(dat$W1famtyp2 == 1, "Single parent",
         ifelse(dat$W1famtyp2 %in% c(0, 2), "Two parent", NA)))

# --- Mental health at 15 (W2ghq12scr): continuous 0-12 (higher = worse) ---
# Already cleaned above (negatives → NA)

# --- Attitude to school at 14 (W1yschat1): continuous 0-24 ---
# Already cleaned above


# ============================================================================
# 5. EXPLORATORY DATA ANALYSIS (EDA)
# ============================================================================
# WALKTHROUGH:
# Before running any regressions, explore the data visually. This tells you:
# (a) the shape of the outcome (skewness → potential transformation needed)
# (b) the relationship between each key predictor and the outcome
# (c) potential outliers to keep in mind
# (d) whether signs of associations make sense substantively.
# These plots go in the EDA section of the report; you do NOT need to include
# all of them, just the most informative ones.

# Outcome histogram (already done in Section 2)
# Boxplot of W8NETA by sex
ggplot(dat, aes(x = sex, y = W8NETA, fill = sex)) +
  geom_boxplot() +
  labs(title = "Net pay by sex", x = "Sex", y = "Net take-home pay (£)") +
  theme_bw()

# Boxplot of W8NETA by ethnicity
ggplot(dat[!is.na(dat$ethnicity), ], aes(x = ethnicity, y = W8NETA, fill = ethnicity)) +
  geom_boxplot() +
  labs(title = "Net pay by ethnicity", x = "Ethnicity", y = "Net pay (£)") +
  theme_bw()

# Boxplot by degree status
ggplot(dat, aes(x = degree, y = W8NETA, fill = degree)) +
  geom_boxplot() +
  labs(title = "Net pay by degree attainment", x = "Degree", y = "Net pay (£)") +
  theme_bw()

# Boxplot by SES
ggplot(dat, aes(x = ses, y = W8NETA, fill = ses)) +
  geom_boxplot() +
  labs(title = "Net pay by family socio-economic status", x = "SES", y = "Net pay (£)") +
  theme_bw()

# Scatterplot: attitude to school vs pay
ggplot(dat, aes(x = W1yschat1, y = W8NETA)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess") +
  labs(title = "Attitude to school (age 14) vs net pay at 25",
       x = "School attitude score", y = "Net pay (£)") +
  theme_bw()

# Scatterplot: GHQ mental health vs pay
ggplot(dat, aes(x = W2ghq12scr, y = W8NETA)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess") +
  labs(title = "Mental health score (age 15) vs net pay at 25",
       x = "GHQ12 score (higher = worse)", y = "Net pay (£)") +
  theme_bw()

# Correlation between continuous predictors and outcome
cont_preds <- c("W1GrssyrMP", "W1GrssyrHH", "W1NoldBroHS",
                "W1hwndayYP", "W1yschat1", "W2ghq12scr",
                "W4schatYP", "W6gcse", "W6DebtattYP",
                "W8DGHQSC", "W8QDEB2")
cor(dat[, c("W8NETA", cont_preds)], use = "complete.obs")


# ============================================================================
# 6. LOG TRANSFORMATION OF OUTCOME
# ============================================================================
# WALKTHROUGH:
# Income is typically right-skewed (many low earners, few very high earners).
# A log transformation often improves:
#   • normality of residuals
#   • homoscedasticity (constant variance)
#   • interpretability (coefficients become % changes)
# Check the histogram of log(W8NETA) vs W8NETA.

# Only take log of positive values:
dat$logpay <- log(dat$W8NETA)

par(mfrow = c(1, 2))
hist(dat$W8NETA, main = "W8NETA (raw)", xlab = "Pay (£)", col = "steelblue", breaks = 50)
hist(dat$logpay, main = "log(W8NETA)", xlab = "log(Pay)", col = "coral", breaks = 50)
par(mfrow = c(1, 1))
# WALKTHROUGH: If log(W8NETA) is more symmetric → use it as the outcome.
# If the raw outcome looks approximately normal already, justify keeping it.
# We proceed with log(W8NETA) = logpay from here (revise if not appropriate).


# ============================================================================
# 7. INITIAL "FULL" MODEL (ALL PLAUSIBLE PREDICTORS)
# ============================================================================
# WALKTHROUGH:
# Start with ALL predictors that are theoretically sensible.
# The instructions say to start with non-statistical reasoning: what should
# predict income at 25?
# - Background/SES: ses, sex, ethnicity, disability, indschool, single_parent
# - Education/aspirations: degree, university, W1heposs9YP, W1yschat1, W6gcse
# - Family: dadwork, mumwork, parent_ill, computer, W1NoldBroHS
# - Behaviour: truant, alcohol14, W2ghq12scr, W2depressYP
# - Housing/context: tenure
#
# NOTE: Variables from Wave 8 that are consequences of income (e.g. W8QMAFI –
# how managing financially) should NOT be used as predictors of W8NETA.
# W8DACTIVITY can be included as it reflects employment status at 25.

# Convert any remaining categorical predictors not yet recoded:
dat$W2depressYP <- as.factor(dat$W2depressYP)   # ordinal depression score
dat$W1heposs9YP <- as.factor(dat$W1heposs9YP)   # uni likelihood ordinal

# Create a working subset with complete cases on our key variables
# (lm() will drop NAs automatically, but this helps us track sample size)

# FULL MODEL:
full.lm <- lm(logpay ~
                sex + ethnicity + disability + ses + indschool +
                single_parent + degree + university +
                W1heposs9YP + W1yschat1 + W6gcse +
                truant + alcohol14 + W2ghq12scr + W2depressYP +
                dadwork + mumwork + parent_ill + computer +
                W1NoldBroHS + tenure,
              data = dat)

display(full.lm)
# WALKTHROUGH:
# display() from the arm package gives coefficients, SEs, n and k (number of
# parameters), and residual SD and R². Use this as your primary summary.
# For each predictor:
#   1. Interpret the coefficient (for log outcome: exp(coef) ≈ multiplicative factor)
#   2. Check the sign makes substantive sense
#   3. Is it significant (|coef| > 2 × SE)?


# ============================================================================
# 8. RESIDUAL DIAGNOSTICS
# ============================================================================
# WALKTHROUGH:
# Check the 3 key residual assumptions:
#   (a) Residuals vs fitted: should be a random scatter (no funnel, no curve)
#       → funnel shape = heteroscedasticity; curve = non-linearity
#   (b) QQ plot: points should follow the diagonal
#       → heavy tails = non-normality
#   (c) Histogram of standardised residuals: should be bell-shaped

par(mfrow = c(2, 2))
plot(full.lm, which = c(1, 2))  # residuals vs fitted, QQ plot
hist(rstandard(full.lm),
     freq = FALSE,
     main = "Histogram of standardised residuals (full model)",
     xlab = "Standardised residuals",
     col = "lightblue",
     breaks = 40)
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
par(mfrow = c(1, 1))

# WALKTHROUGH:
# If (a) shows a fan shape even after log transformation → try square root or
# consider weighted regression (beyond scope here).
# If (b) shows severe departure → report it and note implications.


# ============================================================================
# 9. MODEL REDUCTION – BACKWARD ELIMINATION
# ============================================================================
# WALKTHROUGH:
# Remove predictors that are not significant (|coef| < 2*SE) one at a time,
# starting with the least significant. However, always keep predictors
# that are of substantive interest (sex, ethnicity, disability) even if
# they are not significant, because the instructions specifically ask about
# their effects.
# Use Anova() (Type II) to assess categorical predictors as a whole.

Anova(full.lm)
# WALKTHROUGH:
# Anova() tests each categorical predictor as a whole (all its dummy variables
# together). If a factor is not significant here, consider dropping it.
# If it IS significant, keep all its levels (even if individual levels aren't).

# After examining Anova() output, fit a reduced model removing non-significant
# predictors (except sex, ethnicity, disability which stay in for theory reasons):

reduced.lm <- lm(logpay ~
                   sex + ethnicity + disability + ses +
                   degree + university + W1yschat1 +
                   W2ghq12scr + W1NoldBroHS + tenure,
                 data = dat)
# NOTE: Adjust this model based on what Anova() tells you about your data.
# The model above is a template; your actual reduction may differ.

display(reduced.lm)
Anova(reduced.lm)

# Compare full vs reduced with a partial F-test:
anova(reduced.lm, full.lm)
# WALKTHROUGH:
# The partial F-test checks whether the variables dropped from the full model
# significantly improve fit. If p > 0.05, the simpler model is preferred.


# ============================================================================
# 10. MULTICOLLINEARITY CHECK (VIF)
# ============================================================================
# WALKTHROUGH:
# Multicollinearity means that two or more predictors are highly correlated,
# making coefficient estimates unstable. VIF > 10 is a concern; VIF > 5 is
# worth noting. For categorical predictors, R reports GVIF^(1/(2*Df)) –
# interpret this like VIF (values >> 2 suggest problems).

vif(reduced.lm)
# WALKTHROUGH:
# If any VIF > 10 (or GVIF^(1/2Df) >> 3), investigate which predictors are
# correlated and consider removing one of the collinear pair.
# e.g. degree and university are likely correlated – you may need to choose one.


# ============================================================================
# 11. OUTLIER ANALYSIS
# ============================================================================
# WALKTHROUGH:
# We check four criteria:
#   • Standardised residuals > 3 in absolute value
#   • Leverage > 2p/n (p = number of parameters, n = sample size)
#   • DFFITS > 2*sqrt(p/n) (for large datasets)
#   • Cook's distance > 1
# The function below comes directly from the course notes.
# IMPORTANT: Do NOT remove outliers just to improve diagnostics.
# Only remove if you can justify they are data errors.

show_outliers <- function(the.linear.model, topN) {
  n <- length(fitted(the.linear.model))
  p <- length(coef(the.linear.model))
  
  # Standardised residuals > 3
  res.out  <- which(abs(rstandard(the.linear.model)) > 3)
  res.top  <- head(rev(sort(abs(rstandard(the.linear.model)))), topN)
  
  # Leverage > 2p/n
  lev.out  <- which(lm.influence(the.linear.model)$hat > 2 * p / n)
  lev.top  <- head(rev(sort(lm.influence(the.linear.model)$hat)), topN)
  
  # DFFITS > 2*sqrt(p/n)
  dffits.out  <- which(abs(dffits(the.linear.model)) > 2 * sqrt(p / n))
  dffits.top  <- head(rev(sort(abs(dffits(the.linear.model)))), topN)
  
  # Cook's distance > 1
  cooks.out  <- which(cooks.distance(the.linear.model) > 1)
  cooks.top  <- head(rev(sort(cooks.distance(the.linear.model))), topN)
  
  list(Std.res      = res.out,   Std.res.top   = res.top,
       Leverage     = lev.out,   Leverage.top  = lev.top,
       DFFITS       = dffits.out, DFFITS.top   = dffits.top,
       Cooks        = cooks.out,  Cooks.top    = cooks.top)
}

out.stats <- show_outliers(reduced.lm, topN = 10)
out.stats

# Find points flagged by multiple criteria:
common.out <- Reduce(intersect,
                     list(out.stats$Std.res,
                          out.stats$DFFITS,
                          out.stats$Leverage))
common.out

# Inspect the common outliers:
dat[common.out, c("W8NETA", "logpay", "sex", "ethnicity", "degree",
                  "ses", "disability")]

# WALKTHROUGH:
# For large datasets, many points may exceed the thresholds (especially
# leverage, which is geometric and depends on n and p). Cook's distances
# near 0 suggest these points are NOT influential despite being flagged.
# Document what you found and whether removing them changed results.

# Added variable plots (helps visualise outlier influence per predictor):
avPlots(reduced.lm)

# If you remove outliers and refit, compare:
# dat.no.out <- dat[-common.out, ]
# reduced.no.out.lm <- lm(logpay ~ ..., data = dat.no.out)
# display(reduced.no.out.lm)


# ============================================================================
# 12. INTERACTIONS
# ============================================================================
# WALKTHROUGH:
# Test interactions that are theoretically motivated.
# Key questions from the instructions: does ethnicity/disability/sex
# *moderate* the effect of SES or education on income?
# If an interaction is not significant, remove it and document that you tried.

# Interaction 1: sex × degree (does the degree wage premium differ by sex?)
int.sex.degree.lm <- lm(logpay ~
                          sex * degree + ethnicity + disability + ses +
                          university + W1yschat1 + W2ghq12scr +
                          W1NoldBroHS + tenure,
                        data = dat)
display(int.sex.degree.lm)
Anova(int.sex.degree.lm)
# WALKTHROUGH:
# Look at the interaction term's significance in Anova().
# If significant: keep it and interpret using separate predicted values.
# If not: remove and note "we tested sex × degree interaction; not significant."

# Interaction 2: ethnicity × ses (does SES effect differ by ethnicity?)
int.eth.ses.lm <- lm(logpay ~
                       sex + ethnicity * ses + disability +
                       degree + university + W1yschat1 + W2ghq12scr +
                       W1NoldBroHS + tenure,
                     data = dat)
display(int.eth.ses.lm)
Anova(int.eth.ses.lm)

# Interaction 3: disability × degree (does education help equally?)
int.dis.degree.lm <- lm(logpay ~
                          sex + ethnicity + disability * degree + ses +
                          university + W1yschat1 + W2ghq12scr +
                          W1NoldBroHS + tenure,
                        data = dat)
display(int.dis.degree.lm)
Anova(int.dis.degree.lm)

# WALKTHROUGH:
# Keep whichever interactions are significant. If none are significant,
# state this clearly: "We tested sex × degree, ethnicity × SES, and
# disability × degree interactions. None were statistically significant
# (all F-test p > 0.05). We proceeded without interactions."


# ============================================================================
# 13. FINAL MODEL (after all decisions above)
# ============================================================================
# WALKTHROUGH:
# Assemble your final model incorporating:
#   • The predictor set after backward elimination
#   • Any significant interactions
#   • The log-transformed outcome (if justified)
#   • Outlier decisions
# The model below is a TEMPLATE – your model will depend on your data results.
# Update it to match your decisions.

final.lm <- lm(logpay ~
                 sex + ethnicity + disability + ses +
                 degree + university + W1yschat1 +
                 W2ghq12scr + W1NoldBroHS + tenure,
               data = dat)

display(final.lm)
Anova(final.lm)

# Re-check residuals on final model:
par(mfrow = c(2, 2))
plot(final.lm, which = c(1, 2))
hist(rstandard(final.lm), freq = FALSE,
     main = "Std residuals – final model",
     xlab = "Standardised residuals", col = "lightblue", breaks = 40)
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
par(mfrow = c(1, 1))

# Re-check VIF on final model:
vif(final.lm)

# Re-check outliers on final model:
final.out.stats <- show_outliers(final.lm, topN = 10)
final.out.stats


# ============================================================================
# 14. COEFFICIENT INTERPRETATION (on log scale)
# ============================================================================
# WALKTHROUGH:
# When the outcome is log(pay), coefficients are interpreted as follows:
#   • A coefficient β means that, holding all else constant,
#     a one-unit increase in the predictor is associated with a
#     multiplicative change of exp(β) in pay.
#   • For a binary predictor: exp(β) is the ratio of expected pay in the
#     "1" group vs the reference group, all else equal.
# Example: if coef(sex = Male) = 0.15, then males earn exp(0.15) ≈ 1.16
# times (≈ 16% more) than females on average, all else equal.

exp(coef(final.lm))           # multiplicative effects
exp(confint(final.lm))        # 95% confidence intervals (multiplicative)


# ============================================================================
# 15. CROSS-VALIDATION (optional but recommended)
# ============================================================================
# WALKTHROUGH:
# Cross-validation tests whether the model predicts well out-of-sample.
# We use a 70/30 split repeated 100 times and compute the Mean Square
# Predictive Error (MSPE) for both in-sample (training) and out-of-sample (test).
# A good model has similar in-sample and out-of-sample MSPE.
#
# We also compare the full and reduced model this way.

# Keep only complete cases for the cross-validation:
cv.dat <- dat[complete.cases(dat[, c("logpay", "sex", "ethnicity",
                                     "disability", "ses", "degree",
                                     "university", "W1yschat1",
                                     "W2ghq12scr", "W1NoldBroHS",
                                     "tenure")]), ]
cat("Sample size for cross-validation:", nrow(cv.dat), "\n")

set.seed(123)  # for reproducibility
in.sample.mse  <- rep(NA, 100)
out.sample.mse <- rep(NA, 100)

for (i in 1:100) {
  idx      <- sample(1:nrow(cv.dat), 0.7 * nrow(cv.dat), replace = FALSE)
  train    <- cv.dat[idx, ]
  test     <- cv.dat[-idx, ]
  
  cv.lm    <- lm(logpay ~
                   sex + ethnicity + disability + ses +
                   degree + university + W1yschat1 +
                   W2ghq12scr + W1NoldBroHS + tenure,
                 data = train)
  
  in.err   <- predict(cv.lm, train) - train$logpay
  out.err  <- predict(cv.lm, test)  - test$logpay
  
  in.sample.mse[i]  <- sum(in.err^2)  / length(in.err)
  out.sample.mse[i] <- sum(out.err^2) / length(out.err)
}

cat("Mean in-sample MSPE: ",  round(mean(in.sample.mse),  4), "\n")
cat("Mean out-of-sample MSPE:", round(mean(out.sample.mse), 4), "\n")

# WALKTHROUGH:
# If out-of-sample MSPE ≈ in-sample MSPE → model generalises well (no overfitting).
# If out-of-sample MSPE >> in-sample MSPE → overfitting; consider simplifying model.
# Also compare these values between the full and reduced model.

# Visual cross-validation check (3 iterations of 70/30 split):
set.seed(42)
colours <- c("black", "red", "green")
p1 <- NULL; p2 <- NULL

for (i in 1:3) {
  idx      <- sample(1:nrow(cv.dat), 0.7 * nrow(cv.dat), replace = FALSE)
  train    <- cv.dat[idx, ]
  test     <- cv.dat[-idx, ]
  
  cv.lm    <- lm(logpay ~
                   sex + ethnicity + disability + ses +
                   degree + university + W1yschat1 +
                   W2ghq12scr + W1NoldBroHS + tenure,
                 data = train)
  
  pred.df  <- data.frame(predicted = predict(cv.lm, test),
                         original  = test$logpay,
                         error     = predict(cv.lm, test) - test$logpay,
                         iter      = i)
  
  if (i == 1) {
    p1 <- ggplot(pred.df, aes(x = predicted, y = original)) +
      geom_point(alpha = 0.3, colour = colours[i]) +
      geom_smooth(method = "lm", se = FALSE, colour = colours[i]) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
      theme_bw() +
      labs(title = "Predicted vs Actual (3 × 70/30 splits)",
           x = "Predicted log(pay)", y = "Actual log(pay)")
    
    p2 <- ggplot(pred.df, aes(x = predicted, y = error)) +
      geom_point(alpha = 0.3, colour = colours[i]) +
      geom_hline(yintercept = 0) +
      theme_bw() +
      labs(title = "Predicted vs Error",
           x = "Predicted log(pay)", y = "Error")
  } else {
    p1 <- p1 + geom_point(data = pred.df, aes(x = predicted, y = original),
                          alpha = 0.3, colour = colours[i]) +
      geom_smooth(data = pred.df, aes(x = predicted, y = original),
                  method = "lm", se = FALSE, colour = colours[i])
    p2 <- p2 + geom_point(data = pred.df, aes(x = predicted, y = error),
                          alpha = 0.3, colour = colours[i])
  }
}

# Add error bands to p2:
p2 <- p2 +
  geom_hline(yintercept =  sd(pred.df$error), linetype = "dashed") +
  geom_hline(yintercept = -sd(pred.df$error), linetype = "dashed")

grid.arrange(p1, p2, nrow = 1)
# WALKTHROUGH:
# Left plot: the regression line should be close to the dashed diagonal.
# Wide scatter = model doesn't predict well.
# Right plot: errors should be random around 0. A trend = systematic bias.


# ============================================================================
# 16. AVERAGE PREDICTIVE COMPARISONS (APC) – for key predictors
# ============================================================================
# WALKTHROUGH:
# APCs are used to summarise the practical effect size of a predictor.
# For a continuous predictor x, the APC is the average predicted change
# in the outcome (on the original or log scale) when x moves from its
# 10th to 90th percentile, holding all other predictors at their observed values.
#
# For the log-transformed outcome, exp(APC) gives the average multiplicative
# change in pay over that range.

b <- coef(final.lm)

# APC for attitude to school (W1yschat1):
lo.att <- quantile(dat$W1yschat1, 0.10, na.rm = TRUE)
hi.att <- quantile(dat$W1yschat1, 0.90, na.rm = TRUE)

cv.dat2 <- cv.dat  # use complete-case data

delta.att <- with(cv.dat2,
                  predict(final.lm, data.frame(
                    W1yschat1 = hi.att, sex = sex, ethnicity = ethnicity,
                    disability = disability, ses = ses, degree = degree,
                    university = university, W2ghq12scr = W2ghq12scr,
                    W1NoldBroHS = W1NoldBroHS, tenure = tenure)) -
                    predict(final.lm, data.frame(
                      W1yschat1 = lo.att, sex = sex, ethnicity = ethnicity,
                      disability = disability, ses = ses, degree = degree,
                      university = university, W2ghq12scr = W2ghq12scr,
                      W1NoldBroHS = W1NoldBroHS, tenure = tenure)))

mean.apc.att <- mean(delta.att, na.rm = TRUE)
cat("APC (log scale) for school attitude (10th to 90th percentile):",
    round(mean.apc.att, 3), "\n")
cat("Multiplicative APC:", round(exp(mean.apc.att), 3), "\n")

# Repeat the APC template for other continuous predictors (W2ghq12scr, W1NoldBroHS):
# (Copy the block above, substituting the variable name and its lo/hi quantiles)


# ============================================================================
# 17. MISSING DATA SUMMARY (to include in the report)
# ============================================================================
# WALKTHROUGH:
# Report the percentage of missing values for each predictor in your final model.
# Explain that you used a complete-case analysis and discuss potential bias:
# If people with missing data systematically differ from those with complete data,
# complete-case analysis may be biased.

final.vars <- c("logpay", "sex", "ethnicity", "disability", "ses",
                "degree", "university", "W1yschat1",
                "W2ghq12scr", "W1NoldBroHS", "tenure")

miss.summary <- data.frame(
  Variable = final.vars,
  Missing_pct = round(sapply(dat[, final.vars], function(x) mean(is.na(x)) * 100), 1)
)
print(miss.summary)

# Check if missingness in a key variable predicts the outcome
# (a simple check: is the outcome different for those missing vs not missing W1GrssyrMP?)
dat$miss_parentsalary <- is.na(dat$W1GrssyrMP)
t.test(logpay ~ miss_parentsalary, data = dat)
# WALKTHROUGH:
# A significant difference here suggests that missingness is informative
# (i.e. missing at random assumption may be violated). Report this finding.


# ============================================================================
# 18. MODEL COMPARISON SUMMARY TABLE
# ============================================================================
# WALKTHROUGH:
# Present a clean comparison of models in your report.
# Key statistics to compare: n (sample size), R², residual SD, AIC.
# Include: full model, reduced model, model with interaction (if used),
# model without outliers (if relevant).

AIC(full.lm, reduced.lm, final.lm)

# R² comparison:
cat("Full model R²:    ", summary(full.lm)$r.squared,    "\n")
cat("Reduced model R²: ", summary(reduced.lm)$r.squared,  "\n")
cat("Final model R²:   ", summary(final.lm)$r.squared,    "\n")

# Residual SD comparison:
cat("Full model residual SD:    ", summary(full.lm)$sigma,    "\n")
cat("Reduced model residual SD: ", summary(reduced.lm)$sigma,  "\n")
cat("Final model residual SD:   ", summary(final.lm)$sigma,    "\n")


# ============================================================================
# END OF SCRIPT
# ============================================================================
# Summary of workflow:
#
# Section 1-3:  Load, inspect, clean missing data
# Section 4:    Recode factors and merge sparse levels
# Section 5:    Exploratory data analysis (plots)
# Section 6:    Log-transform the outcome
# Section 7:    Fit full model with all plausible predictors
# Section 8:    Residual diagnostics (residuals vs fitted, QQ, histogram)
# Section 9:    Backward elimination using Anova() and partial F-tests
# Section 10:   VIF / multicollinearity check
# Section 11:   Outlier analysis (std residuals, leverage, DFFITS, Cook's)
# Section 12:   Interaction testing (theory-motivated)
# Section 13:   Final model assembly
# Section 14:   Coefficient interpretation (exp(β) for log outcome)
# Section 15:   Cross-validation (70/30, 100 iterations, MSPE)
# Section 16:   Average predictive comparisons (APC)
# Section 17:   Missing data summary and bias check
# Section 18:   Model comparison table (R², residual SD, AIC)
