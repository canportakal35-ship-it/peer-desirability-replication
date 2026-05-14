#  EXPLORATORY ANALYSIS 



library(readxl)   
library(ggplot2)  




main_data <- read_excel("jae-data.xlsx", sheet=1)


nrow(main_data)

ncol(main_data)    

names(main_data)

#### Summary Statistics For Main Data#####

summary(main_data)

length(which(main_data$Gender == "1"))
length(which(main_data$Gender == "0"))
length(which(main_data$Gender == "na"))

sum_stdbeauty_stdincome <- (main_data$stdBeauty + main_data$stdIncome)/2
sum_stdbeauty_stdincome

standardized_sum <- scale(sum_stdbeauty_stdincome)

standardized_sum
main_data$Superficial1


### Introductory Analysis ####

install.packages("readxl")
install.packages("ggplot2")
library(readxl)
library(ggplot2)

grades <- list(main_data$Bet1, main_data$Bet2, main_data$Bet3, main_data$Bet4,
               main_data$Bet5, main_data$Bet6, main_data$Bet7, main_data$Bet8,
               main_data$Bet9, main_data$Bet10, main_data$Bet11, main_data$Bet12,
               main_data$Bet13, main_data$Bet14, main_data$Bet15)

#### Basic Summary Statistics ####

mean(unlist(grades), na.rm = TRUE)

sd(unlist(grades), na.rm = TRUE)

min(unlist(grades), na.rm = TRUE)

max(unlist(grades), na.rm = TRUE)

mean(main_data$Beauty, na.rm =TRUE)

sd(main_data$Beauty, na.rm =TRUE)

min(main_data$Beauty, na.rm =TRUE)

max(main_data$Beauty, na.rm =TRUE)

mean(main_data$Age, na.rm = TRUE)

sd(main_data$Age, na.rm =TRUE)

min(main_data$Age, na.rm = TRUE)

max(main_data$Age, na.rm = TRUE)

mean(main_data$Gender, na.rm = TRUE)

sd(main_data$Gender, na.rm = TRUE)

min(main_data$Gender, na.rm = TRUE)

max(main_data$Gender, na.rm = TRUE)



# ============================================================
# FIGURE 1A: Distribution of Raw Beauty Scores
# ============================================================


ggplot(data = main_data, aes(x = Beauty)) +
  
  geom_histogram(bins = 25, fill = "#2C5F8A", color = "white") +
  
 
  geom_vline(xintercept = mean(main_data$Beauty, na.rm = TRUE),
             color = "orange", linetype = "dashed", linewidth = 1) +
  
  labs(
    title    = "Figure 1A: Distribution of Raw Beauty Ratings",
    subtitle = "Dashed line = average score (≈ 4.72 out of 10)",
    x        = "Beauty Score (1 = very unattractive, 10 = very attractive)",
    y        = "Number of Students"
  ) +
    theme_minimal()


# ============================================================
# FIGURE 1B: Distribution of Standardized Parental Income
# ============================================================


ggplot(data = main_data, aes(x = stdIncome)) +
  
  geom_histogram(bins = 25, fill = "#3A8A5C", color = "white") +
  
  geom_vline(xintercept = 0, color = "orange",
             linetype = "dashed", linewidth = 1) +
  
  labs(
    title    = "Figure 1B: Distribution of Standardized Parental Income",
    subtitle = "Mean = 0 by construction. Notice the right skew (a few very rich families)",
    x        = "Standardized Parental Income (in standard deviations)",
    y        = "Number of Students"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 1C: Distribution of Own Desirability Index
# ============================================================



ggplot(data = main_data, aes(x = Superficial1)) +
  
  geom_histogram(bins = 25, fill = "#7B5EA7", color = "white") +
  
  geom_vline(xintercept = mean(main_data$Superficial1, na.rm = TRUE),
             color = "orange", linetype = "dashed", linewidth = 1) +
  
  labs(
    title    = "Figure 1C: Distribution of Own Desirability Index",
    subtitle = "Combines standardized beauty + standardized income equally",
    x        = "Desirability Score (standardized)",
    y        = "Number of Students"
  ) +
  
  theme_minimal()


# ============================================================
# STEP 3: Prepare grade data for Figures 2 and 5
# ============================================================


main_data_long <- data.frame(
  id          = numeric(0),   # student ID
  Cohort      = numeric(0),   # cohort year
  Gender      = numeric(0),   # 0=male, 1=female
  Group2      = numeric(0),   # peer group (1 to 32 across all cohorts)
  Size        = numeric(0),   # peer group size
  Age         = numeric(0),   # student age
  Superficial = numeric(0),   # own desirability
  Course      = character(0), # course name e.g. "Bet1"
  Grade       = numeric(0)    # grade in that course
)

course_cols <- c("Bet1","Bet2","Bet3","Bet4","Bet5",
                 "Bet6","Bet7","Bet8","Bet9","Bet10",
                 "Bet11","Bet12","Bet13","Bet14","Bet15")

for (course in course_cols) {
  
  temp <- data.frame(
    id          = main_data$id,
    Cohort      = main_data$Cohort,
    Gender      = main_data$Gender,
    Group2      = main_data$Group2,
    Size        = main_data$Size,
    Age         = main_data$Age,
    Superficial = main_data$Superficial1,   # same for all courses
    Course      = course,             # the course name as text
    Grade       = main_data[[course]]        # main_data[[course]] extracts the column named course
  )
  
  main_data_long <- rbind(main_data_long, temp)
}


main_data_long <- main_data_long[!is.na(main_data_long$Grade) & 
                                   main_data_long$Grade != 0, ]

nrow(main_data_long)


# ============================================================
# FIGURE 2A: Overall Grade Distribution
# ============================================================


grade_counts <- as.data.frame(table(main_data_long$Grade))


colnames(grade_counts) <- c("Grade", "Count")

grade_counts$Grade <- as.numeric(as.character(grade_counts$Grade))

ggplot(data = grade_counts, aes(x = factor(Grade), y = Count)) +
  
 
  geom_col(fill = "#2C5F8A", color = "white", width = 0.6) +
  

  geom_text(aes(label = Count), vjust = -0.5, size = 4) +
  
  labs(
    title    = "Figure 2A: Overall Grade Distribution (All Courses, All Students)",
    subtitle = "Grade 1 = Fail. Grades 3,4,5 = Pass (5 is top). Most students score 4 or 5.",
    x        = "Grade",
    y        = "Number of Observations (student × course)"
  ) +
  
  
  scale_x_discrete(labels = c("1\n(Fail)", "3", "4", "5\n(Top)")) +
  
  theme_minimal()


# ============================================================
# FIGURE 2B: Grade Distribution by Gender
# ============================================================


males   <- main_data_long[main_data_long$Gender == 0, ]   # rows where Gender is 0
females <- main_data_long[main_data_long$Gender == 1, ]   # rows where Gender is 1

male_counts   <- as.data.frame(table(males$Grade))
female_counts <- as.data.frame(table(females$Grade))

colnames(male_counts)   <- c("Grade", "Count")
colnames(female_counts) <- c("Grade", "Count")

male_counts$Gender   <- "Male"
female_counts$Gender <- "Female"

both <- rbind(male_counts, female_counts)
both$Grade <- as.numeric(as.character(both$Grade))

ggplot(data = both, aes(x = factor(Grade), y = Count, fill = Gender)) +
  
  geom_col(position = "dodge", color = "white") +
  
  scale_fill_manual(values = c("Male" = "#2C5F8A", "Female" = "#E07B39")) +
  
  scale_x_discrete(labels = c("1\n(Fail)", "3", "4", "5\n(Top)")) +
  
  labs(
    title = "Figure 2B: Grade Distribution by Gender",
    x     = "Grade",
    y     = "Frequency",
    fill  = "Gender"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 2C: Mean Grade by Course
# ============================================================


course_means <- tapply(main_data_long$Grade, main_data_long$Course, mean,  na.rm = TRUE)
course_sds   <- tapply(main_data_long$Grade, main_data_long$Course, sd,    na.rm = TRUE)

course_summary <- data.frame(
  Course     = names(course_means),
  MeanGrade  = as.numeric(course_means),
  SD         = as.numeric(course_sds)
)

ggplot(data = course_summary, aes(x = Course, y = MeanGrade)) +
  
  geom_col(fill = "#3A8A5C", color = "white") +
  
  
  geom_errorbar(aes(ymin = MeanGrade - SD, ymax = MeanGrade + SD),
                width = 0.3, color = "black") +
  
  labs(
    title    = "Figure 2C: Mean Grade by Course (± 1 Standard Deviation)",
    subtitle = "Courses differ a lot in difficulty — this is why course fixed effects are needed",
    x        = "Course",
    y        = "Mean Grade"
  ) +
  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ============================================================
# FIGURE 3A: Beauty vs. Parental Income (Randomization check helper)
# ============================================================


ggplot(data = main_data, aes(x = stdIncome, y = stdBeauty)) +
  
  
  geom_point(alpha = 0.5, color = "#2C5F8A", size = 2) +
  
  
  geom_smooth(method = "lm", color = "red",
              linetype = "dashed", se = TRUE) +
  
  labs(
    title    = "Figure 3A: Standardized Beauty vs. Standardized Parental Income",
    subtitle = "Positive but insignificant correlation — the two traits are largely independent",
    x        = "Standardized Parental Income",
    y        = "Standardized Beauty"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 3B: Desirability by Cohort (Boxplot)
# ============================================================




main_data$CohortLabel <- paste0("I-", main_data$Cohort)

ggplot(data = main_data, aes(x = CohortLabel, y = Superficial1)) +
  

  geom_boxplot(fill = "#2C5F8A", alpha = 0.5, color = "gray30") +
  

  geom_jitter(width = 0.15, alpha = 0.3, color = "#2C5F8A", size = 1.5) +
  

  geom_hline(yintercept = 0, linetype = "dashed", color = "orange") +
  
  labs(
    title    = "Figure 3B: Desirability Distribution by Cohort",
    subtitle = "If cohorts look similar, no systematic cohort-level bias exists",
    x        = "Cohort",
    y        = "Own Desirability Score"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 4A: Peer Group Size Distribution
# ============================================================


ggplot(data = main_data, aes(x = Size)) +
  
  geom_histogram(bins = 12, fill = "#2C5F8A", color = "white") +
  
  geom_vline(xintercept = mean(main_data$Size, na.rm = TRUE),
             color = "orange", linetype = "dashed", linewidth = 1) +
  
  labs(
    title    = "Figure 4A: Distribution of Peer Group Sizes",
    subtitle = paste0("Average group size = ", round(mean(main_data$Size), 1), " students"),
    x        = "Number of Students in the Peer Group",
    y        = "Number of Students"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 4B: Randomization Check
#    Own desirability vs. leave-out mean peer beauty
# ============================================================



ggplot(data = main_data, aes(x = Superficial1, y = MinusMeanBeauty1)) +
  
  geom_point(alpha = 0.4, color = "#2C5F8A", size = 2) +
  
  geom_smooth(method = "lm", color = "red",
              linetype = "dashed", se = TRUE) +
  
  labs(
    title    = "Figure 4B: Randomization Check",
    subtitle = "If the line is flat (slope ≈ 0), peer assignment was random w.r.t. desirability",
    x        = "Own Desirability Score",
    y        = "Leave-out Mean Beauty of Peers (raw)"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 5A: Own Desirability vs. Mean Grade (student level)
# ============================================================


student_avg_grade <- tapply(main_data_long$Grade, main_data_long$id, mean, na.rm = TRUE)


avg_grade_main_data <- data.frame(
  id        = as.numeric(names(student_avg_grade)),
  MeanGrade = as.numeric(student_avg_grade)
)


main_data_with_avg <- merge(main_data, avg_grade_main_data, by = "id")


ggplot(data = main_data_with_avg, aes(x = Superficial1, y = MeanGrade)) +
  
  geom_point(alpha = 0.4, color = "#2C5F8A", size = 2) +
  

  geom_smooth(method = "lm", color = "#E07B39", se = TRUE) +
  
  labs(
    title    = "Figure 5A: Own Desirability vs. Mean Grade",
    subtitle = "Positive slope = more desirable students tend to get better grades (Model 1 intuition)",
    x        = "Own Desirability Score",
    y        = "Mean Grade Across All Courses"
  ) +
  
  theme_minimal()


# ============================================================
# FIGURE 5B: Mean Grade by Desirability Quartile
# ============================================================

cutoffs <- quantile(main_data_with_avg$Superficial1, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

main_data_with_avg$Quartile <- NA   

main_data_with_avg$Quartile[main_data_with_avg$Superficial1 <= cutoffs[1]] <- "Q1 (Lowest)"
main_data_with_avg$Quartile[main_data_with_avg$Superficial1 >  cutoffs[1] &
                       main_data_with_avg$Superficial1 <= cutoffs[2]] <- "Q2"
main_data_with_avg$Quartile[main_data_with_avg$Superficial1 >  cutoffs[2] &
                       main_data_with_avg$Superficial1 <= cutoffs[3]] <- "Q3"
main_data_with_avg$Quartile[main_data_with_avg$Superficial1 >  cutoffs[3]] <- "Q4 (Highest)"


main_data_with_avg$Quartile <- factor(main_data_with_avg$Quartile,
                               levels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"))


quartile_means <- tapply(main_data_with_avg$MeanGrade, main_data_with_avg$Quartile, mean,   na.rm = TRUE)
quartile_ns    <- tapply(main_data_with_avg$MeanGrade, main_data_with_avg$Quartile, length)
quartile_sds   <- tapply(main_data_with_avg$MeanGrade, main_data_with_avg$Quartile, sd,     na.rm = TRUE)


quartile_se    <- quartile_sds / sqrt(quartile_ns)

quartile_main_data <- data.frame(
  Quartile  = factor(names(quartile_means),
                     levels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)")),
  MeanGrade = as.numeric(quartile_means),
  SE        = as.numeric(quartile_se)
)

ggplot(data = quartile_main_data, aes(x = Quartile, y = MeanGrade, fill = Quartile)) +
  
  geom_col(color = "white", width = 0.6) +
  
  geom_errorbar(aes(ymin = MeanGrade - 1.96 * SE,
                    ymax = MeanGrade + 1.96 * SE),
                width = 0.2, color = "black") +
  
  geom_text(aes(label = round(MeanGrade, 2)),
            vjust = -0.8, size = 4) +
  
  scale_fill_manual(values = c("#AECBDE", "#5A9EC9", "#2C5F8A", "#1A3D5C")) +
  
  labs(
    title    = "Figure 5B: Mean Grade by Desirability Quartile (± 95% CI)",
    subtitle = "More desirable students consistently earn higher grades",
    x        = "Desirability Quartile",
    y        = "Mean Grade"
  ) +
  
  theme_minimal() +
  theme(legend.position = "none")


# ============================================================
# FIGURE 5C: Grade Persistence — does last grade predict next grade?
# ============================================================

main_data_long$CourseNum <- as.numeric(gsub("Bet", "", main_data_long$Course))
# gsub("Bet", "", "Bet3") replaces "Bet" with "" (nothing), leaving "3"

main_data_sorted <- main_data_long[order(main_data_long$id, main_data_long$CourseNum), ]

main_data_sorted$Grade_lag <- NA   # start with missing values

student_ids <- unique(main_data_sorted$id)

for (student in student_ids) {
  rows <- which(main_data_sorted$id == student)
 
  if (length(rows) > 1) {
    main_data_sorted$Grade_lag[rows[2:length(rows)]] <- main_data_sorted$Grade[rows[1:(length(rows)-1)]]
  }
}

main_data_lag_clean <- main_data_sorted[!is.na(main_data_sorted$Grade_lag), ]

ggplot(data = main_data_lag_clean, aes(x = factor(Grade_lag), y = Grade)) +
  
  geom_jitter(width = 0.25, height = 0.25, alpha = 0.15,
              color = "#2C5F8A", size = 1.5) +
  
  geom_smooth(aes(x = Grade_lag), method = "lm",
              color = "#E07B39", se = TRUE) +
  
  labs(
    title    = "Figure 5C: Grade Persistence — Grade at t vs. Grade at t-1",
    subtitle = "Strong positive trend = students who scored high last time tend to score high again (justifies AR terms)",
    x        = "Grade in Previous Course (t-1)",
    y        = "Grade in Current Course (t)"
  ) +
  
  scale_x_discrete(labels = c("1\n(Fail)", "3", "4", "5\n(Top)")) +
  
  theme_minimal()
# ============================================================
main_data_sorted$Grade_lag2 <- NA

for (student in student_ids) {
  rows <- which(main_data_sorted$id == student)
  
  if (length(rows) > 2) {
    main_data_sorted$Grade_lag2[rows[3:length(rows)]] <- main_data_sorted$Grade[rows[1:(length(rows)-2)]]
  }
}

main_data_lag2_clean <- main_data_sorted[!is.na(main_data_sorted$Grade_lag2), ]

ggplot(data = main_data_lag2_clean, aes(x = factor(Grade_lag2), y = Grade)) +
  geom_jitter(width = 0.25, height = 0.25, alpha = 0.15,
              color = "#5D8A2C", size = 1.5) + # Changed color to green to distinguish it
  geom_smooth(aes(x = Grade_lag2), method = "lm",
              color = "#E07B39", se = TRUE) +
  labs(
    title    = "Figure 5D: Grade Persistence (t vs. t-2)",
    subtitle = "Examines if performance two courses ago still predicts current performance",
    x        = "Grade in Course (t-2)",
    y        = "Grade in Current Course (t)"
  ) +
  scale_x_discrete(labels = c("1\n(Fail)", "3", "4", "5\n(Top)")) +
  theme_minimal()








cat("\n========== SUMMARY STATISTICS ==========\n")

cat("\nBeauty score:\n")
cat("  Mean:", round(mean(main_data$Beauty, na.rm=TRUE), 3), "\n")
cat("  SD:  ", round(sd(main_data$Beauty,   na.rm=TRUE), 3), "\n")
cat("  Min: ", min(main_data$Beauty, na.rm=TRUE), "\n")
cat("  Max: ", max(main_data$Beauty, na.rm=TRUE), "\n")

cat("\nStandardized Income:\n")
cat("  Mean:", round(mean(main_data$stdIncome, na.rm=TRUE), 3), "  (should be ~0)\n")
cat("  SD:  ", round(sd(main_data$stdIncome,   na.rm=TRUE), 3), "  (should be ~1)\n")

cat("\nOwn Desirability:\n")
cat("  Mean:", round(mean(main_data$Superficial1, na.rm=TRUE), 3), "\n")
cat("  SD:  ", round(sd(main_data$Superficial1,   na.rm=TRUE), 3), "\n")

cat("\nOverall grade distribution:\n")
print(table(main_data_long$Grade))

cat("\nShare female students:", round(mean(main_data$Gender), 3), "\n")
cat("Number of peer groups:", length(unique(main_data$Group2)), "\n")
cat("Mean peer group size: ", round(mean(main_data$Size), 1), "\n")


