hr_raw <- read.csv("WA_Fn-UseC_-HR-Employee-Attrition.csv", stringsAsFactors = FALSE)
head(hr_raw[, c("Age","Attrition","Department","JobRole","MonthlyIncome","OverTime")])

dim(hr_raw)
names(hr_raw)
str(hr_raw)

numeric_cols <- names(hr_raw)[sapply(hr_raw, is.numeric)]
categorical_cols <- names(hr_raw)[sapply(hr_raw, is.character)]

length(numeric_cols)
length(categorical_cols)

numeric_cols
categorical_cols

ds_summary <- data.frame(
  Dataset = "IBM HR Analytics Employee Attrition",
  Rows = nrow(hr_raw),
  Columns = ncol(hr_raw),
  Numeric_Columns = length(numeric_cols),
  Categorical_Columns = length(categorical_cols),
  Target = "Attrition (Yes/No)",
  stringsAsFactors = FALSE
)
ds_summary

attr_table <- table(hr_raw$Attrition)
attr_percent <- round(prop.table(attr_table) * 100, 2)
attr_table
attr_percent

summary(hr_raw[, c("Age","MonthlyIncome","TotalWorkingYears","DistanceFromHome")])

na_col <- colSums(is.na(hr_raw))
na_col
sum(na_col)

hr_step <- hr_raw
for (col in categorical_cols) {
  hr_step[[col]][trimws(hr_step[[col]]) == ""] <- NA
}
na_col2 <- colSums(is.na(hr_step))
na_col2
sum(na_col2)

get_mode <- function(x) {
  ux <- unique(x[!is.na(x)])
  ux[which.max(tabulate(match(x, ux)))]
}

hr_imputed <- hr_step
na_before <- colSums(is.na(hr_imputed))

for (col in numeric_cols) {
  hr_imputed[[col]][is.na(hr_imputed[[col]])] <- median(hr_imputed[[col]], na.rm = TRUE)
}

for (col in categorical_cols) {
  hr_imputed[[col]][is.na(hr_imputed[[col]])] <- get_mode(hr_imputed[[col]])
}

na_before
na_after <- colSums(is.na(hr_imputed))
na_after

remove_tbl <- data.frame(
  Column = c("EmployeeCount","EmployeeNumber","Over18","StandardHours"),
  Reason = c("Constant column","Identifier-like column","Constant column","Constant column"),
  UniqueValues = c(
    length(unique(hr_imputed$EmployeeCount)),
    length(unique(hr_imputed$EmployeeNumber)),
    length(unique(hr_imputed$Over18)),
    length(unique(hr_imputed$StandardHours))
  ),
  stringsAsFactors = FALSE
)
remove_tbl

remove_cols <- c("EmployeeCount","EmployeeNumber","Over18","StandardHours")
hr <- hr_imputed[, !(names(hr_imputed) %in% remove_cols)]
dim(hr)
setdiff(remove_cols, names(hr))

dup_before <- sum(duplicated(hr))
rows_before <- nrow(hr)
hr <- hr[!duplicated(hr), ]
rows_after <- nrow(hr)
dup_before
c(Before = rows_before, After = rows_after)

char_cols <- names(hr)[sapply(hr, is.character)]
for (col in char_cols) {
  hr[[col]] <- as.factor(hr[[col]])
}
char_cols
sapply(hr[char_cols], class)
lapply(hr[, c("Attrition","OverTime","Department")], levels)

analysis_vars <- data.frame(
  Variable = c("Attrition","Age","Gender","Department","JobRole","OverTime",
               "MonthlyIncome","DailyRate","DistanceFromHome","TotalWorkingYears",
               "YearsAtCompany","JobLevel","JobSatisfaction","EnvironmentSatisfaction",
               "WorkLifeBalance","YearsSinceLastPromotion","TrainingTimesLastYear"),
  Role = c("Target","Demographic","Demographic","Work context","Work context","Workload",
           "Compensation","Compensation","Commute","Experience",
           "Tenure","Seniority","Satisfaction","Satisfaction",
           "Satisfaction","Career growth","Training"),
  stringsAsFactors = FALSE
)
analysis_vars

hr$AttritionNum <- ifelse(hr$Attrition == "Yes", 1, 0)
hr$OverTimeNum <- ifelse(hr$OverTime == "Yes", 1, 0)
head(hr[, c("Attrition","AttritionNum","OverTime","OverTimeNum")])
table(hr$AttritionNum)

num_cols2 <- names(hr)[sapply(hr, is.numeric)]
neg_tbl <- sapply(hr[num_cols2], function(x) sum(x < 0, na.rm = TRUE))
neg_tbl[neg_tbl > 0]
sum(neg_tbl)

range_rules <- list(
  Education = c(1,5),
  EnvironmentSatisfaction = c(1,4),
  JobSatisfaction = c(1,4),
  WorkLifeBalance = c(1,4),
  RelationshipSatisfaction = c(1,4),
  JobInvolvement = c(1,4),
  PerformanceRating = c(1,4),
  StockOptionLevel = c(0,3)
)

range_check <- data.frame(
  Variable = names(range_rules),
  MinAllowed = sapply(range_rules, function(v) v[1]),
  MaxAllowed = sapply(range_rules, function(v) v[2]),
  InvalidCount = sapply(names(range_rules), function(v) {
    sum(hr[[v]] < range_rules[[v]][1] | hr[[v]] > range_rules[[v]][2], na.rm = TRUE)
  }),
  stringsAsFactors = FALSE
)
range_check

subset_ot_age <- subset(hr, OverTime == "Yes" & Age > 40)
nrow(subset_ot_age)
head(subset_ot_age[, c("Age","Attrition","Department","JobRole","MonthlyIncome","OverTime")])

sales_df <- subset(hr, Department == "Sales")
sales_tab <- table(sales_df$Attrition)
sales_tab
round(prop.table(sales_tab) * 100, 2)

iqr_info <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  out <- sum(x < lower | x > upper, na.rm = TRUE)
  c(Q1 = q1, Q3 = q3, IQR = iqr, Lower = lower, Upper = upper, Outliers = out)
}

out_vars <- c("MonthlyIncome","TotalWorkingYears")
outlier_table <- t(sapply(hr[out_vars], iqr_info))
round(outlier_table, 2)

cap_iqr <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  x2 <- x
  x2[x2 < lower] <- lower
  x2[x2 > upper] <- upper
  list(Capped = x2, Lower = lower, Upper = upper, Changed = sum(x2 != x, na.rm = TRUE))
}

income_cap <- cap_iqr(hr$MonthlyIncome)
hr$MonthlyIncome_capped <- income_cap$Capped

twy_cap <- cap_iqr(hr$TotalWorkingYears)
hr$TotalWorkingYears_capped <- twy_cap$Capped

c(Lower = income_cap$Lower, Upper = income_cap$Upper, Changed = income_cap$Changed)
summary(hr$MonthlyIncome)
summary(hr$MonthlyIncome_capped)

c(Lower = twy_cap$Lower, Upper = twy_cap$Upper, Changed = twy_cap$Changed)
summary(hr$TotalWorkingYears)
summary(hr$TotalWorkingYears_capped)

par(mfrow = c(1,2))
boxplot(hr$MonthlyIncome, main = "MonthlyIncome Original", ylab = "Monthly Income")
boxplot(hr$MonthlyIncome_capped, main = "MonthlyIncome Capped", ylab = "Monthly Income")
par(mfrow = c(1,1))

minmax <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

hr$MonthlyIncome_norm <- minmax(hr$MonthlyIncome_capped)
hr$DistanceFromHome_norm <- minmax(hr$DistanceFromHome)

head(hr[, c("MonthlyIncome_capped","MonthlyIncome_norm","DistanceFromHome","DistanceFromHome_norm")])
summary(hr$MonthlyIncome_norm)

hr$AgeGroup <- cut(
  hr$Age,
  breaks = c(17,29,39,49,60),
  labels = c("18-29","30-39","40-49","50-60"),
  include.lowest = TRUE
)

hr$IncomeGroup <- cut(
  hr$MonthlyIncome_capped,
  breaks = quantile(hr$MonthlyIncome_capped, probs = c(0,0.33,0.66,1), na.rm = TRUE),
  labels = c("Low","Medium","High"),
  include.lowest = TRUE
)

table(hr$AgeGroup)
table(hr$IncomeGroup)
table(hr$AgeGroup, hr$Attrition)

calc_stats <- function(x) {
  c(
    Mean = mean(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    Variance = var(x, na.rm = TRUE),
    IQR = IQR(x, na.rm = TRUE),
    Min = min(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE),
    Range = max(x, na.rm = TRUE) - min(x, na.rm = TRUE)
  )
}

age_by_attr <- t(sapply(split(hr$Age, hr$Attrition), calc_stats))
round(age_by_attr, 2)

income_by_attr <- t(sapply(split(hr$MonthlyIncome_capped, hr$Attrition), calc_stats))
round(income_by_attr, 2)

mean_income <- aggregate(MonthlyIncome_capped ~ Attrition, data = hr, FUN = mean)
mean_income

aggregate(TotalWorkingYears ~ OverTime, data = hr, FUN = mean)

spread_twy <- aggregate(
  TotalWorkingYears_capped ~ Attrition,
  data = hr,
  FUN = function(x) c(
    Range = max(x) - min(x),
    IQR = IQR(x),
    Variance = var(x),
    SD = sd(x)
  )
)

spread_twy_df <- data.frame(
  Attrition = spread_twy$Attrition,
  spread_twy$TotalWorkingYears_capped
)

names(spread_twy_df) <- c("Attrition","Range","IQR","Variance","SD")


spread_twy_df[, -1] <- round(spread_twy_df[, -1], 2)

spread_twy_df

spread_income_dept <- aggregate(
  MonthlyIncome_capped ~ Department,
  data = hr,
  FUN = function(x) c(
    Range = max(x) - min(x),
    IQR = IQR(x),
    Variance = var(x),
    SD = sd(x)
  )
)

spread_income_df <- data.frame(
  Department = spread_income_dept$Department,
  spread_income_dept$MonthlyIncome_capped
)

names(spread_income_df) <- c("Department","Range","IQR","Variance","SD")


spread_income_df[, -1] <- round(spread_income_df[, -1], 2)

spread_income_df

cor_vars <- c("Age","MonthlyIncome_capped","TotalWorkingYears_capped",
              "DistanceFromHome","YearsAtCompany","JobLevel","PercentSalaryHike")
cor_mat <- cor(hr[, cor_vars])
round(cor_mat, 3)

t.test(MonthlyIncome_capped ~ Attrition, data = hr)

par(mfrow = c(1,2))
hist(hr$Age, breaks = 15, main = "Histogram of Age", xlab = "Age")
hist(hr$MonthlyIncome_capped, breaks = 20, main = "Histogram of Monthly Income", xlab = "Monthly Income")
par(mfrow = c(1,1))

par(mfrow = c(1,3))
barplot(table(hr$Attrition), main = "Attrition Counts", ylab = "Count")
barplot(table(hr$Gender), main = "Gender Counts", ylab = "Count")
barplot(table(hr$Department), main = "Department Counts", ylab = "Count", las = 2)
par(mfrow = c(1,1))

ot_tab <- table(hr$OverTime, hr$Attrition)
ot_tab
barplot(t(ot_tab), beside = TRUE, legend.text = TRUE,
        main = "Attrition by OverTime", xlab = "OverTime", ylab = "Count")

par(mfrow = c(1,2))
boxplot(MonthlyIncome_capped ~ Attrition, data = hr,
        main = "Monthly Income by Attrition",
        xlab = "Attrition", ylab = "Monthly Income")

plot(hr$Age, hr$MonthlyIncome_capped, pch = 19,
     col = ifelse(hr$Attrition == "Yes", 2, 4),
     main = "Age vs Monthly Income",
     xlab = "Age", ylab = "Monthly Income")

legend("topleft", legend = c("No","Yes"), col = c(4,2), pch = 19)
par(mfrow = c(1,1))

heatmap(cor_mat, symm = TRUE, margins = c(15,15))
title("Correlation Heatmap")

set.seed(42)
train_idx <- unlist(tapply(1:nrow(hr), hr$Attrition, function(idx) {
  sample(idx, size = round(0.7 * length(idx)))
}))

train <- hr[train_idx, ]
test <- hr[-train_idx, ]

c(TrainRows = nrow(train), TestRows = nrow(test))
table(train$Attrition)
table(test$Attrition)

majority_train <- train[train$Attrition == "No", ]
minority_train <- train[train$Attrition == "Yes", ]

set.seed(42)
minority_over <- minority_train[sample(1:nrow(minority_train), nrow(majority_train), replace = TRUE), ]
train_balanced <- rbind(majority_train, minority_over)

table(train_balanced$Attrition)
nrow(train_balanced)

