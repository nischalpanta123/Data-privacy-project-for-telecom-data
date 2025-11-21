# Risk assessment & privacy heuristics for telecom data
# NOTE: Replace 'data/telecom.csv' with your dataset path

library(dplyr)
source("src/helpers.R")

# Config
INPUT <- "data/telecom.csv"
THRESHOLD <- 0.33  # risk tolerance

# Load
df <- read.csv(INPUT, stringsAsFactors = FALSE)

# Remove explicit identifiers
df <- df %>% select(-CustomerID)

# Clean numeric columns (example: remove extreme outliers)
num_cols <- c("EducationYears","EmploymentLength","HouseholdIncome",
              "DebtToIncomeRatio","CreditDebt","OtherDebt")
for (c in num_cols) {
  df[[c]] <- as.numeric(gsub("[\\$,()\\-]", "", df[[c]]))
  df[[c]] <- remove_extreme_outliers(df[[c]])
}

# Bin quasi-identifiers
df$AgeBin <- bin_range(df$Age,
  breaks = c(-Inf,17,25,35,50,65,Inf),
  labels = c("<=17","18-25","26-35","36-50","51-65",">65")
)
df$EduBin <- bin_range(df$EducationYears,
  breaks = c(-Inf,8,12,16,20,Inf),
  labels = c("<=8","9-12","13-16","17-20",">20")
)

# Define quasi-identifiers
qids <- c("Region","TownSize","Gender","AgeBin","EduBin")

# Build equivalence classes
df <- equivalence_classes(df, qids)

# Risk metrics (max vs median at EC level)
risk_by_ec <- df %>% group_by(EC_ID) %>% summarise(n = n())
max_risk <- max(1 / risk_by_ec$n, na.rm = TRUE)
median_risk <- median(1 / risk_by_ec$n, na.rm = TRUE)

cat(sprintf("Max risk: %.4f | Median risk: %.4f | Threshold: %.2f\n",
            max_risk, median_risk, THRESHOLD))

# Scenario 1: Rogue employee
employees <- 200
rogue <- 25
rogue_rate <- rogue / employees
cat(sprintf("Scenario1 Rogue rate: %.2f (Safe=%s)\n",
            rogue_rate, rogue_rate < THRESHOLD))

# Scenario 2: Inadvertent identification
# P(person of trait known) = 1 - (1 - p)^m  where p ~ trait prevalence, m ~ acquaintances
p_trait <- 0.045  # prevalence example
acquaintances <- 75
pr_known <- 1 - (1 - p_trait)^acquaintances
cat(sprintf("Scenario2 Inadvertent identification: %.2f (Safe=%s)\n",
            pr_known, pr_known < THRESHOLD))

# Scenario 3: Breach likelihood (approximation based on external numbers)
# Replace with domain-specific rates if available
north_america_pop <- 272.536e6
breached_accounts <- 49e6
breach_rate <- breached_accounts / north_america_pop
cat(sprintf("Scenario3 Breach rate: %.2f (Safe=%s)\n",
            breach_rate, breach_rate < THRESHOLD))

# Scenario 4: Demonstration attack (no numeric; flag presence of risky QIDs)
high_risk_qids <- qids
cat(sprintf("Scenario4 Demo attack possible if QIDs remain: %s\n",
            paste(high_risk_qids, collapse = ", ")))

# Recommendations
recs <- c(
  "Drop direct identifiers; reindex rows.",
  "Bin age, education; remove/extreme outliers in continuous fields.",
  "Contractual controls for internal/third-party data handling.",
  "Assess EC sizes; enforce k-anonymity-like minimums (e.g., k>=5).",
  "Consider l-diversity or t-closeness for sensitive attributes."
)
writeLines(recs, "outputs/recommendations.txt")
