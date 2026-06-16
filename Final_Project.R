# Final Project R Script - All Phases
# A Data Analytics Approach to Predicting Mental Health Conditions Among University Students
# IT 030 - Data Analytics | TIP Quezon City

# Install required packages (run once)
required_packages <- c("tidyverse", "janitor", "naniar", "corrplot", "gridExtra",
                        "scales", "caret", "rpart", "rpart.plot", "randomForest",
                        "shiny", "shinydashboard", "plotly", "DT")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(janitor)
library(naniar)
library(corrplot)
library(gridExtra)
library(scales)
library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)


# PHASE 2 - KAGGLE DATA CLEANING

raw <- read_csv("Kaggle_Raw_data.csv")
dim(raw)
glimpse(raw)
sum(duplicated(raw))

df <- raw %>%
  clean_names() %>%
  rename(
    age = x1_age, gender = x2_gender, university = x3_university,
    department = x4_department, year_level = x5_academic_year,
    cgpa = x6_current_cgpa,
    scholarship = x7_did_you_receive_a_waiver_or_scholarship_at_your_university,
    anxiety_score = anxiety_value, anxiety_label = anxiety_label,
    stress_score = stress_value, stress_label = stress_label,
    depression_score = depression_value, depression_label = depression_label
  )

gad_cols <- grep("nervous|worrying|relaxing|annoyed|worried|restless|afraid",
                 names(df), value = TRUE)[1:7]
names(df)[match(gad_cols, names(df))] <- paste0("gad_", 1:7)

df <- df %>% distinct()

df <- df %>%
  mutate(year_level = na_if(year_level, "Other"),
         cgpa = na_if(cgpa, "Other"))

df <- df %>%
  mutate(
    age_num = recode(age, "Below 18" = 17, "18-22" = 20, "23-26" = 24.5,
                     "27-30" = 28.5, "Above 30" = 32),
    cgpa_num = recode(cgpa, "Below 2.50" = 2.25, "2.50 - 2.99" = 2.75,
                      "3.00 - 3.39" = 3.20, "3.40 - 3.79" = 3.60,
                      "3.80 - 4.00" = 3.90)
  )

df <- df %>%
  mutate(
    anxiety_label = factor(anxiety_label,
      levels = c("Minimal Anxiety","Mild Anxiety","Moderate Anxiety","Severe Anxiety"),
      ordered = TRUE),
    stress_label = factor(stress_label,
      levels = c("Low Stress","Moderate Stress","High Perceived Stress"),
      ordered = TRUE),
    depression_label = factor(depression_label,
      levels = c("No Depression","Mild Depression","Moderate Depression",
                 "Moderately Severe Depression","Severe Depression"),
      ordered = TRUE)
  )

write_csv(df, "Kaggle_clean_data.csv")
cat("Kaggle cleaned:", nrow(df), "rows x", ncol(df), "cols\n")


# PHASE 2 - MENDELEY DATA CLEANING

mendeley_raw <- read_csv("Mendeleycleaned_metnalhealth_data.csv")
dim(mendeley_raw)
sum(duplicated(mendeley_raw))

mendeley <- mendeley_raw %>%
  mutate(across(where(is.character), trimws))
mendeley$Gender <- tools::toTitleCase(tolower(mendeley$Gender))

write_csv(mendeley, "Mendeleycleaned_metnalhealth_data.csv")
cat("Mendeley cleaned:", nrow(mendeley), "rows x", ncol(mendeley), "cols\n")


# PHASE 3 - EXPLORATORY DATA ANALYSIS

kaggle <- read_csv("Kaggle_clean_data.csv")
kaggle <- kaggle %>%
  mutate(
    anxiety_label = factor(anxiety_label,
      levels = c("Minimal Anxiety","Mild Anxiety","Moderate Anxiety","Severe Anxiety"),
      ordered = TRUE),
    stress_label = factor(stress_label,
      levels = c("Low Stress","Moderate Stress","High Perceived Stress"),
      ordered = TRUE),
    depression_label = factor(depression_label,
      levels = c("No Depression","Mild Depression","Moderate Depression",
                 "Moderately Severe Depression","Severe Depression"),
      ordered = TRUE)
  )

# Figure 27 - Prevalence
anx_df <- kaggle %>% count(anxiety_label) %>%
  mutate(pct = n/sum(n)*100, condition = "Anxiety",
         level = as.character(anxiety_label)) %>% select(level,n,pct,condition)
str_df <- kaggle %>% count(stress_label) %>%
  mutate(pct = n/sum(n)*100, condition = "Stress",
         level = as.character(stress_label)) %>% select(level,n,pct,condition)
dep_df <- kaggle %>% filter(!is.na(depression_label)) %>%
  count(depression_label) %>%
  mutate(pct = n/sum(n)*100, condition = "Depression",
         level = as.character(depression_label)) %>% select(level,n,pct,condition)
prev_df <- bind_rows(anx_df, str_df, dep_df)

p1 <- ggplot(prev_df, aes(x = reorder(level,-pct), y = pct, fill = condition)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~condition, scales = "free_x", ncol = 1) +
  geom_text(aes(label = paste0(round(pct,1),"%")), vjust = -0.3, size = 3) +
  labs(title = "Figure 27. Prevalence of Anxiety, Stress, and Depression",
       x = "Severity Level", y = "Percentage (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
        strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"))
print(p1)
ggsave("Figure_27_Prevalence.png", p1, width = 10, height = 10, dpi = 300)

# Figure 28 - Gender
gender_anx <- kaggle %>% filter(gender %in% c("Male","Female")) %>%
  count(gender, anxiety_label) %>% group_by(gender) %>% mutate(pct = n/sum(n)*100)
p2a <- ggplot(gender_anx, aes(x = anxiety_label, y = pct, fill = gender)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = paste0(round(pct,1),"%")),
            position = position_dodge(0.9), vjust = -0.3, size = 2.5) +
  labs(title = "A. Anxiety by Gender", x = "", y = "%") + theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1, size = 7))

gender_dep <- kaggle %>% filter(gender %in% c("Male","Female"), !is.na(depression_label)) %>%
  count(gender, depression_label) %>% group_by(gender) %>% mutate(pct = n/sum(n)*100)
p2b <- ggplot(gender_dep, aes(x = depression_label, y = pct, fill = gender)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = paste0(round(pct,1),"%")),
            position = position_dodge(0.9), vjust = -0.3, size = 2.5) +
  labs(title = "B. Depression by Gender", x = "", y = "%") + theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1, size = 7))

p2 <- grid.arrange(p2a, p2b, ncol = 1,
  top = grid::textGrob("Figure 28. Mental Health Outcomes by Gender",
                       gp = grid::gpar(fontface = "bold", fontsize = 11)))
ggsave("Figure_28_Gender.png", p2, width = 10, height = 8, dpi = 300)

# Figure 29 - Year Level
year_means <- kaggle %>% filter(!is.na(year_level)) %>%
  group_by(year_level) %>%
  summarise(Anxiety = mean(anxiety_score, na.rm=T), Stress = mean(stress_score, na.rm=T),
            Depression = mean(depression_score, na.rm=T), .groups = "drop") %>%
  pivot_longer(-year_level, names_to = "Condition", values_to = "Mean_Score")
year_means$year_level <- factor(year_means$year_level,
  levels = c("First Year or Equivalent","Second Year or Equivalent",
             "Third Year or Equivalent","Fourth Year or Equivalent"))

p3 <- ggplot(year_means, aes(x = year_level, y = Mean_Score, color = Condition, group = Condition)) +
  geom_line(linewidth = 1) + geom_point(size = 3) +
  geom_text(aes(label = round(Mean_Score,1)), vjust = -0.8, size = 3) +
  labs(title = "Figure 29. Mean Scores by Academic Year", x = "Academic Year", y = "Mean Score") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 15, hjust = 1),
                          plot.title = element_text(face = "bold"))
print(p3)
ggsave("Figure_29_YearLevel.png", p3, width = 10, height = 6, dpi = 300)

# Figure 30 - Correlation Heatmap Kaggle
num_vars <- kaggle %>% select(anxiety_score, stress_score, depression_score, age_num, cgpa_num) %>% drop_na()
cor_mat <- cor(num_vars)
colnames(cor_mat) <- c("Anxiety","Stress","Depression","Age","CGPA")
rownames(cor_mat) <- colnames(cor_mat)

corrplot(cor_mat, method = "color", type = "lower", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.9,
         title = "Figure 30. Correlation Heatmap (Kaggle)", mar = c(0,0,2,0))
png("Figure_30_Correlation.png", width = 8, height = 6, units = "in", res = 300)
corrplot(cor_mat, method = "color", type = "lower", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.9,
         title = "Figure 30. Correlation Heatmap (Kaggle)", mar = c(0,0,2,0))
dev.off()

# Figure 31 - CGPA
cgpa_scores <- kaggle %>% filter(!is.na(cgpa)) %>%
  mutate(cgpa = factor(cgpa, levels = c("Below 2.50","2.50 - 2.99","3.00 - 3.39","3.40 - 3.79","3.80 - 4.00"))) %>%
  group_by(cgpa) %>%
  summarise(Anxiety = mean(anxiety_score, na.rm=T), Stress = mean(stress_score, na.rm=T),
            Depression = mean(depression_score, na.rm=T), .groups = "drop") %>%
  pivot_longer(-cgpa, names_to = "Condition", values_to = "Mean_Score")

p5 <- ggplot(cgpa_scores, aes(x = cgpa, y = Mean_Score, fill = Condition)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = round(Mean_Score,1)), position = position_dodge(0.9), vjust = -0.3, size = 3) +
  labs(title = "Figure 31. Mean Scores by CGPA Group", x = "CGPA Range", y = "Mean Score") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p5)
ggsave("Figure_31_CGPA.png", p5, width = 10, height = 6, dpi = 300)

# Figure 32 - Scholarship
schol_scores <- kaggle %>% group_by(scholarship) %>%
  summarise(Anxiety = mean(anxiety_score, na.rm=T), Stress = mean(stress_score, na.rm=T),
            Depression = mean(depression_score, na.rm=T), .groups = "drop") %>%
  pivot_longer(-scholarship, names_to = "Condition", values_to = "Mean_Score")

p6 <- ggplot(schol_scores, aes(x = scholarship, y = Mean_Score, fill = Condition)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = round(Mean_Score,1)), position = position_dodge(0.9), vjust = -0.3, size = 3) +
  labs(title = "Figure 32. Mean Scores by Scholarship Status", x = "Scholarship", y = "Mean Score") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p6)
ggsave("Figure_32_Scholarship.png", p6, width = 8, height = 6, dpi = 300)

# Figure 33 - Mendeley Distribution
mendeley <- read_csv("Mendeleycleaned_metnalhealth_data.csv")
m_long <- mendeley %>%
  select(Anxiety.Level, Depression.Level, Stress.Level) %>%
  pivot_longer(everything(), names_to = "Condition", values_to = "Score") %>%
  mutate(Condition = recode(Condition, "Anxiety.Level"="Anxiety",
                            "Depression.Level"="Depression", "Stress.Level"="Stress"))

p7 <- ggplot(m_long, aes(x = Score, fill = Condition)) +
  geom_histogram(binwidth = 1, color = "white", alpha = 0.8) +
  facet_wrap(~Condition, ncol = 1) +
  labs(title = "Figure 33. Distribution of Scores (Mendeley)", x = "Score (0-10)", y = "Frequency") +
  theme_minimal() + theme(legend.position = "none", plot.title = element_text(face = "bold"))
print(p7)
ggsave("Figure_33_Mendeley_Distribution.png", p7, width = 9, height = 8, dpi = 300)

# Figure 34 - Mendeley Correlation
m_num <- mendeley %>%
  select(Anxiety.Level, Depression.Level, Stress.Level, Sleep.Quality,
         Academic.Performance, Self.esteem, Physical.Activity.Level,
         Emotional.Stability, Work.Life.Balance, Motivation.Level,
         Loneliness, Academic.Engagement, Time.Spent.on.Social.Media,
         Academic.Stress) %>% drop_na()
m_cor <- cor(m_num)
short_names <- c("Anxiety","Depression","Stress","Sleep","AcadPerf","SelfEsteem",
                  "PhysAct","EmotStab","WorkLife","Motivation","Loneliness",
                  "AcadEngage","SocialMedia","AcadStress")
colnames(m_cor) <- short_names
rownames(m_cor) <- short_names

corrplot(m_cor, method = "color", type = "lower", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.55,
         title = "Figure 34. Correlation Heatmap (Mendeley)", mar = c(0,0,2,0))
png("Figure_34_Mendeley_Correlation.png", width = 10, height = 8, units = "in", res = 300)
corrplot(m_cor, method = "color", type = "lower", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.55,
         title = "Figure 34. Correlation Heatmap (Mendeley)", mar = c(0,0,2,0))
dev.off()

# Summary Tables
cat("\n--- Kaggle: Anxiety ---\n")
print(table(kaggle$anxiety_label, useNA = "ifany"))
cat("\n--- Kaggle: Stress ---\n")
print(table(kaggle$stress_label, useNA = "ifany"))
cat("\n--- Kaggle: Depression ---\n")
print(table(kaggle$depression_label, useNA = "ifany"))

cat("\nPhase 3 complete. Figures 27-34 saved.\n")


# PHASE 4 - MODEL DEVELOPMENT

kaggle <- read_csv("Kaggle_clean_data.csv")
names(kaggle)[17:26] <- paste0("pss_", 1:10)
names(kaggle)[29:37] <- paste0("phq_", 1:9)

model_data <- kaggle %>%
  filter(gender %in% c("Male","Female"), !is.na(year_level), !is.na(cgpa_num)) %>%
  mutate(
    anxiety_risk = factor(ifelse(anxiety_label %in% c("Moderate Anxiety","Severe Anxiety"),
                                  "At Risk","Not At Risk")),
    depression_risk = factor(ifelse(depression_label %in% c("Moderate Depression",
                                    "Moderately Severe Depression","Severe Depression"),
                                    "At Risk","Not At Risk")),
    gender = as.factor(gender), year_level = as.factor(year_level),
    scholarship = as.factor(scholarship)
  ) %>% drop_na()

# Anxiety features
anx_features <- model_data %>%
  select(anxiety_risk, age_num, cgpa_num, gender, year_level, scholarship,
         gad_1:gad_7, pss_1:pss_10, phq_1:phq_9, stress_score, depression_score)

set.seed(123)
train_idx <- createDataPartition(anx_features$anxiety_risk, p = 0.7, list = FALSE)
train_anx <- anx_features[train_idx, ]
test_anx <- anx_features[-train_idx, ]

# Figure 36 - Decision Tree
dt_model <- rpart(anxiety_risk ~ ., data = train_anx, method = "class",
                  control = rpart.control(cp = 0.01, maxdepth = 5))
rpart.plot(dt_model, type = 2, extra = 101, under = TRUE, fallen.leaves = TRUE,
           main = "Figure 36. Decision Tree for Anxiety Risk Classification",
           cex = 0.85, tweak = 1.2, box.palette = "BuRd")
png("Figure_36_DecisionTree.png", width = 14, height = 9, units = "in", res = 300)
rpart.plot(dt_model, type = 2, extra = 101, under = TRUE, fallen.leaves = TRUE,
           main = "Figure 36. Decision Tree for Anxiety Risk Classification",
           cex = 0.85, tweak = 1.2, box.palette = "BuRd")
dev.off()

# Figure 37 - Decision Tree Confusion Matrix
dt_pred <- predict(dt_model, test_anx, type = "class")
dt_cm <- confusionMatrix(dt_pred, test_anx$anxiety_risk, positive = "At Risk")
print(dt_cm)
dt_acc <- round(dt_cm$overall["Accuracy"] * 100, 1)

dt_cm_df <- as.data.frame(dt_cm$table)
p37 <- ggplot(dt_cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(color = "white") + geom_text(aes(label = Freq), size = 6) +
  scale_fill_gradient(low = "white", high = "#2166AC") +
  labs(title = paste0("Figure 37. Decision Tree Confusion Matrix (Accuracy: ",dt_acc,"%)"),
       x = "Actual", y = "Predicted") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p37)
ggsave("Figure_37_DT_ConfusionMatrix.png", p37, width = 8, height = 6, dpi = 300)

# Figure 38 - Random Forest Confusion Matrix
set.seed(123)
rf_model <- randomForest(anxiety_risk ~ ., data = train_anx, ntree = 500, importance = TRUE)
rf_pred <- predict(rf_model, test_anx)
rf_cm <- confusionMatrix(rf_pred, test_anx$anxiety_risk, positive = "At Risk")
print(rf_cm)
rf_acc <- round(rf_cm$overall["Accuracy"] * 100, 1)

rf_cm_df <- as.data.frame(rf_cm$table)
p38 <- ggplot(rf_cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(color = "white") + geom_text(aes(label = Freq), size = 6) +
  scale_fill_gradient(low = "white", high = "#B2182B") +
  labs(title = paste0("Figure 38. Random Forest Confusion Matrix (Accuracy: ",rf_acc,"%)"),
       x = "Actual", y = "Predicted") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p38)
ggsave("Figure_38_RF_ConfusionMatrix.png", p38, width = 8, height = 6, dpi = 300)

# Figure 39 - Variable Importance Anxiety
imp_df <- as.data.frame(importance(rf_model)) %>%
  rownames_to_column("Variable") %>% arrange(desc(MeanDecreaseGini)) %>% head(10)
p39 <- ggplot(imp_df, aes(x = reorder(Variable, MeanDecreaseGini), y = MeanDecreaseGini)) +
  geom_col(fill = "#B2182B", alpha = 0.8) + coord_flip() +
  labs(title = "Figure 39. Top 10 Variable Importance - Random Forest (Anxiety)",
       x = "Variable", y = "Mean Decrease in Gini") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p39)
ggsave("Figure_39_RF_Importance.png", p39, width = 8, height = 6, dpi = 300)

# Figure 40 - Model Comparison
comp_df <- data.frame(Model = c("Decision Tree","Random Forest"), Accuracy = c(dt_acc, rf_acc))
p40 <- ggplot(comp_df, aes(x = reorder(Model, Accuracy), y = Accuracy, fill = Model)) +
  geom_col(show.legend = FALSE, width = 0.5) +
  geom_text(aes(label = paste0(Accuracy,"%")), vjust = -0.3, size = 4.5) +
  ylim(0, 100) + scale_fill_manual(values = c("#2166AC","#B2182B")) +
  labs(title = "Figure 40. Model Accuracy Comparison", x = "Model", y = "Accuracy (%)") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p40)
ggsave("Figure_40_ModelComparison.png", p40, width = 8, height = 6, dpi = 300)

# Figure 41 - Depression Random Forest
dep_features <- model_data %>%
  select(depression_risk, age_num, cgpa_num, gender, year_level, scholarship,
         gad_1:gad_7, pss_1:pss_10, phq_1:phq_9, anxiety_score, stress_score)
set.seed(123)
dep_idx <- createDataPartition(dep_features$depression_risk, p = 0.7, list = FALSE)
train_dep <- dep_features[dep_idx, ]
test_dep <- dep_features[-dep_idx, ]

rf_dep <- randomForest(depression_risk ~ ., data = train_dep, ntree = 500, importance = TRUE)
dep_pred <- predict(rf_dep, test_dep)
dep_cm <- confusionMatrix(dep_pred, test_dep$depression_risk, positive = "At Risk")
print(dep_cm)
dep_acc <- round(dep_cm$overall["Accuracy"] * 100, 1)

dep_cm_df <- as.data.frame(dep_cm$table)
p41 <- ggplot(dep_cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(color = "white") + geom_text(aes(label = Freq), size = 6) +
  scale_fill_gradient(low = "white", high = "#762A83") +
  labs(title = paste0("Figure 41. Depression RF Confusion Matrix (Accuracy: ",dep_acc,"%)"),
       x = "Actual", y = "Predicted") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p41)
ggsave("Figure_41_Depression_RF.png", p41, width = 9, height = 6, dpi = 300)

# Figure 42 - Variable Importance Depression
dep_imp <- as.data.frame(importance(rf_dep)) %>%
  rownames_to_column("Variable") %>% arrange(desc(MeanDecreaseGini)) %>% head(10)
p42 <- ggplot(dep_imp, aes(x = reorder(Variable, MeanDecreaseGini), y = MeanDecreaseGini)) +
  geom_col(fill = "#762A83", alpha = 0.8) + coord_flip() +
  labs(title = "Figure 42. Top 10 Variable Importance - Random Forest (Depression)",
       x = "Variable", y = "Mean Decrease in Gini") +
  theme_minimal() + theme(plot.title = element_text(face = "bold"))
print(p42)
ggsave("Figure_42_Depression_Importance.png", p42, width = 8, height = 6, dpi = 300)

# Save model results for dashboard
write_csv(comp_df, "model_accuracy.csv")
write_csv(imp_df, "var_importance_anxiety.csv")
write_csv(dep_imp, "var_importance_depression.csv")

cat("\nPhase 4 complete. Figures 36-42 saved.\n")
cat("Model results saved to CSV for dashboard.\n")
cat("\nTo launch dashboard: shiny::runApp('app.R')\n")
