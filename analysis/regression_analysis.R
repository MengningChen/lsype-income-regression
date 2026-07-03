# =============================
# ST211 Group Project - Model Script
# =============================

# -----------------------------
# 1. Setup
# -----------------------------
rm(list = ls())

# Load packages
library(car)
library(ggplot2)

# Load data
data <- read.csv("net_annual_group.csv", stringsAsFactors = FALSE)

# Inspect
str(data)
names(data)
summary(data)

# -----------------------------
# 2. Recode negative numeric values as NA
# -----------------------------
num_cols <- sapply(data, is.numeric)

data[num_cols] <- lapply(data[num_cols], function(x) {
  x[x < 0] <- NA
  x
})

# -----------------------------
# 3. Create transformed outcome
# -----------------------------
# Keep only positive income values for log transform
summary(data$W8NETA)

data$logNETA <- ifelse(data$W8NETA > 0, log(data$W8NETA), NA)

summary(data$logNETA)

# -----------------------------
# 4. Convert key categorical predictors to factors
# -----------------------------
# Adjust these if needed based on your actual variable names
data$W1ethgrpYP <- as.factor(data$W1ethgrpYP)   # ethnicity
data$W8CMSEX   <- as.factor(data$W8CMSEX)       # sex
data$W1disabYP <- as.factor(data$W1disabYP)     # disability
data$W8DDEGP  <- as.factor(data$W8DDEGP)      # degree
data$W1nssecfam <- as.factor(data$W1nssecfam)   # family NS-SEC

# Check
summary(data$W1ethgrpYP) 
summary(data$W8CMSEX)
summary(data$W1disabYP)
summary(data$W8DDEGP)
summary(data$W1nssecfam)

# -----------------------------
# 5. Quick EDA
# -----------------------------
# Outcome histograms
hist(data$W8NETA, main = "W8NETA raw", xlab = "Net annual income")
hist(data$logNETA, main = "log(W8NETA)", xlab = "Log net annual income")

# Scatterplots for continuous predictors
plot(data$W1GrssyrHH, data$logNETA,
     xlab = "Household income at 14",
     ylab = "logNETA",
     main = "W1GrssyrHH vs logNETA")

plot(data$W1yschat1, data$logNETA,
     xlab = "Attitude to school score",
     ylab = "logNETA",
     main = "W1yschat1 vs logNETA")

plot(data$W2ghq12scr, data$logNETA,
     xlab = "Mental health score",
     ylab = "logNETA",
     main = "W2ghq12scr vs logNETA")

# Boxplots for categorical predictors
boxplot(logNETA ~ W1ethgrpYP, data = data,
        main = "Ethnicity vs logNETA", xlab = "Ethnicity", ylab = "logNETA")

boxplot(logNETA ~ W8CMSEX, data = data,
        main = "Sex vs logNETA", xlab = "Sex", ylab = "logNETA")

boxplot(logNETA ~ W1disabYP, data = data,
        main = "Disability vs logNETA", xlab = "Disability", ylab = "logNETA")

boxplot(logNETA ~ W8DDEGP, data = data,
        main = "Degree vs logNETA", xlab = "Degree", ylab = "logNETA")

boxplot(logNETA ~ W1nssecfam, data = data,
        main = "Family NS-SEC vs logNETA", xlab = "Family NS-SEC", ylab = "logNETA")

# -----------------------------
# 6. Missingness check for key variables
# -----------------------------
key_vars <- c("W8NETA", "logNETA", "W1ethgrpYP", "W8CMSEX", "W1disabYP",
              "W8DDEGP", "W1nssecfam", "W1GrssyrHH", "W1yschat1", "W2ghq12scr")

setdiff(key_vars, names(data))

sapply(data[key_vars], function(x) sum(is.na(x)))
sapply(data[key_vars], function(x) mean(is.na(x)))

# -----------------------------
# 7. Draft models
# -----------------------------

# Model 1: baseline inequality
model1 <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP, data = data)
summary(model1)

# Model 2: add education + family background
model2 <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
               W8DDEGP + W1nssecfam + W1GrssyrHH,
             data = data)
summary(model2)

# Model 3: add school attitude + mental health
model3 <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
               W8DDEGP + W1nssecfam + W1GrssyrHH +
               W1yschat1 + W2ghq12scr,
             data = data)
summary(model3)

# Optional interaction model
model4 <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
               W8DDEGP + W1nssecfam +
               W1ethgrpYP:W8DDEGP,
             data = data)
summary(model4)

# -----------------------------
# 8. Same-sample comparison models
# -----------------------------
# Important: compare models on same complete-case sample

vars_m3 <- c("logNETA", "W1ethgrpYP", "W8CMSEX", "W1disabYP",
             "W8DDEGP", "W1nssecfam", "W1GrssyrHH",
             "W1yschat1", "W2ghq12scr")

d_cc <- na.omit(data[vars_m3])

m1_cc <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP, data = d_cc)
m2_cc <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
              W8DDEGP + W1nssecfam + W1GrssyrHH,
            data = d_cc)
m3_cc <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
              W8DDEGP + W1nssecfam + W1GrssyrHH +
              W1yschat1 + W2ghq12scr,
            data = d_cc)

summary(m1_cc)
summary(m2_cc)
summary(m3_cc)

anova(m1_cc, m2_cc)
anova(m2_cc, m3_cc)

AIC(m1_cc, m2_cc, m3_cc)

# -----------------------------
# 9. Multicollinearity
# -----------------------------
vif(m3_cc)

# -----------------------------
# 10. Diagnostics for final draft model
# -----------------------------
par(mfrow = c(2, 2))
plot(m3_cc)

# Reset plotting
par(mfrow = c(1, 1))

# Extra residual histogram
hist(residuals(m3_cc),
     main = "Histogram of residuals",
     xlab = "Residuals")

# -----------------------------
# 11. Outlier diagnostics
# -----------------------------
std_res <- rstandard(m3_cc)
cook <- cooks.distance(m3_cc)
lev <- hatvalues(m3_cc)
dff <- dffits(m3_cc)

sum(abs(std_res) > 3, na.rm = TRUE)
sum(cook > (4 / nrow(d_cc)), na.rm = TRUE)
sum(abs(dff) > 2 * sqrt(length(coef(m3_cc)) / nrow(d_cc)), na.rm = TRUE)

# Identify potentially influential points
which(abs(std_res) > 3)
which(cook > (4 / nrow(d_cc)))
which(abs(dff) > 2 * sqrt(length(coef(m3_cc)) / nrow(d_cc)))

# -----------------------------
# 12. Optional model without possible outliers
# -----------------------------

# keep_rows <- abs(std_res) <= 3
# d_no_out <- d_cc[keep_rows, ]
#
# m3_no_out <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
#                   W8DDEGP + W1nssecfam + W1GrssyrHH +
#                   W1yschat1 + W2ghq12scr,
#                 data = d_no_out)
#
# summary(m3_no_out)
# anova(m3_cc, m3_no_out)
# AIC(m3_cc, m3_no_out)

# -----------------------------
# 13. Quick summary table
# -----------------------------
cat("\n--- SAMPLE SIZE FOR COMPLETE-CASE MODEL ---\n")
print(nrow(d_cc))

cat("\n--- MODEL COMPARISON ---\n")
print(anova(m1_cc, m2_cc))
print(anova(m2_cc, m3_cc))

cat("\n--- AIC ---\n")
print(AIC(m1_cc, m2_cc, m3_cc))

cat("\n--- VIF ---\n")
print(vif(m3_cc))

cat("\n--- OUTLIER COUNTS ---\n")
cat("Std residuals > 3:", sum(abs(std_res) > 3, na.rm = TRUE), "\n")
cat("Cook's distance > 4/n:", sum(cook > (4 / nrow(d_cc)), na.rm = TRUE), "\n")
cat("Large DFFITS:", sum(abs(dff) > 2 * sqrt(length(coef(m3_cc)) / nrow(d_cc)), na.rm = TRUE), "\n")

# -----------------------------
# 14. Models without high-missingness household income 
# -----------------------------

vars_alt <- c("logNETA", "W1ethgrpYP", "W8CMSEX", "W1disabYP",
              "W8DDEGP", "W1nssecfam", "W1yschat1", "W2ghq12scr")

d_alt <- na.omit(data[vars_alt])

m2_alt <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
               W8DDEGP + W1nssecfam,
             data = d_alt)

m3_alt <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
               W8DDEGP + W1nssecfam + W1yschat1 + W2ghq12scr,
             data = d_alt)

summary(m2_alt)
summary(m3_alt)
anova(m2_alt, m3_alt)
AIC(m2_alt, m3_alt)
nrow(d_alt)

# -----------------------------
# 15. Same-sample interaction for Model 3
# -----------------------------

vars_int <- c("logNETA", "W1ethgrpYP", "W8CMSEX", "W1disabYP",
              "W8DDEGP", "W1nssecfam", "W1GrssyrHH",
              "W1yschat1", "W2ghq12scr")

d_int <- na.omit(data[vars_int])

m3_int <- lm(logNETA ~ W1ethgrpYP + W8CMSEX + W1disabYP +
               W8DDEGP + W1nssecfam + W1GrssyrHH +
               W1yschat1 + W2ghq12scr +
               W1ethgrpYP:W8DDEGP,
             data = d_int)

summary(m3_int)
anova(m3_cc, m3_int)

