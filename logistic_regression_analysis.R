# setwd("...")  # set your working directory to the folder containing companydataset.csv

library(ggplot2)
library(gridExtra)
library(patchwork)

comp_data <- read.csv("companydataset.csv", header= T)

str(comp_data)
ncol(comp_data)
# check for missing values
colSums(is.na(comp_data))
names(comp_data) 
# delete empty column X
comp_data['X'] <- NULL

str(comp_data)

# column Left to be binary
unique(comp_data['Left'])
comp_data$Left <- as.factor(ifelse(comp_data$Left == "Yes", 1, 0))
comp_data$Left <- factor(comp_data$Left, levels = 0:1, labels = c('No', 'Yes'))

# convert to factors 
comp_data$Left <- factor(comp_data$Left, levels = c("No", "Yes"))
comp_data$BusinessTravel <- factor(comp_data$BusinessTravel)
comp_data$Department <- factor(comp_data$Department)
comp_data$EducationField <- factor(comp_data$EducationField)

comp_data$EnvironmentSatisfaction <- factor(comp_data$EnvironmentSatisfaction)
comp_data$JobInvolvement <- factor(comp_data$JobInvolvement)
comp_data$JobLevel <- factor(comp_data$JobLevel)
comp_data$JobSatisfaction <- factor(comp_data$JobSatisfaction)
comp_data$StockOptionLevel <- factor(comp_data$StockOptionLevel)
comp_data$Education <- factor(comp_data$Education)
comp_data$WorkLifeBalance  <- factor(comp_data$WorkLifeBalance)
comp_data$PerformanceRating <- factor(comp_data$PerformanceRating)


report_theme <- theme_minimal() +
  theme(panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(), axis.title = element_text(face = "bold"))

# Response varibale Left
table_left <- table(comp_data$Left)
table_left

prop_table_left <- round(prop.table(table(comp_data$Left)) * 100, 2)
prop_table_left

left_summary <- data.frame(
  left = names(table_left),
  n_employees = as.integer(table_left),
  percentage = as.numeric(prop_table_left)
)

# yes to the left, no to the right
left_summary$Left <- factor(left_summary$left, levels = c("Yes", "No"))
# barplot for response variable left

barplot_left <- ggplot(data = left_summary, aes(x = left, y = n_employees)) +
  geom_col(fill = "grey70") +
  geom_text(aes(label = paste0('n = ', n_employees,' (', percentage, "%)")), vjust = -0.5) +
  labs(x = "Employee Left", y = "Number of Employees") +
  scale_y_continuous(limits = c(0, 1350), breaks = seq(0, 1250, by = 250)) +
  theme_minimal() + 
  theme(axis.title = element_text(face = "bold")) +
  theme(panel.grid = element_blank())
barplot_left
barplot_left
#ggsave("images/barplot_left.pdf", width = 7.1, height = 2.3, units = 'in', plot = barplot_left)


# Age 
p1 <- ggplot(comp_data, aes(x = Age)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 2,
                 fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_density(linewidth = 0.6) +
  labs(x = "Age (years)", y = "Density", title = "(a)") +
  report_theme

p2 <- ggplot(comp_data, aes(y = Age)) +
  geom_boxplot(fill = "grey70") +
  labs(y = "Age (years)", title = "(b)") +
  report_theme +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
grid.arrange(p1, p2, nrow = 1)
#ggsave("images/age.pdf", width = 7.1, height = 2, units = 'in', plot = grid.arrange(p1, p2, nrow = 1))

# Compensation 
# monthly income density 
p1 <- ggplot(comp_data, aes(x = MonthlyIncome)) +
  geom_density(fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_rug(alpha = 0.3, linewidth = 0.2) +
  labs(x = "Monthly Income", y = "Density", title = "(a)") +
  report_theme

# income boxplot
p2 <- ggplot(comp_data, aes(x = MonthlyIncome)) +
  geom_boxplot(fill = "grey70") +
  labs(x = "Monthly Income", title = "(b)") +
  report_theme +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())

# hourly rate histogram density
p3 <- ggplot(comp_data, aes(x = HourlyRate)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 3,
                 fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_density(linewidth = 0.6, colour = "black") +
  labs(x = "Hourly Rate", y = "Density", title = "(c)") +
  report_theme

# annual salary increase bar chart
p4 <- ggplot(comp_data, aes(x = factor(AnnualSalaryIncrease))) +
  geom_bar(fill = "grey70", colour = "black", linewidth = 0.3) +
  labs(x = "Annual Salary Increase (%)", y = "Frequency", title = "(d)") +
  report_theme

grid.arrange(p1, p2, p3, p4, ncol = 2)
#ggsave("images/compensation.pdf", width = 7.1, height = 3,
#       units = 'in', plot = grid.arrange(p1, p2, p3, p4, ncol = 2))

# Experience
# total Years histogram with density
p1 <- ggplot(comp_data, aes(x = TotalWorkingYears)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 2,
                 fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_density(linewidth = 0.6, colour = "black") +
  labs(x = "Total Working Years", y = "Density", title = "(a)") +
  report_theme

# years at comp histogram with density
p2 <- ggplot(comp_data, aes(x = YearsAtCompany)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 2,
                 fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_density(linewidth = 0.6, colour = "black") +
  labs(x = "Years at Company", y = "Density", title = "(b)") +
  report_theme

# years curr role bar chart
p3 <- ggplot(comp_data, aes(x = factor(YearsInCurrentRole))) +
  geom_bar(fill = "grey70", colour = "black", linewidth = 0.3) +
  labs(x = "Years in Current Role", y = "Frequency", title = "(c)") +
  report_theme

#  Years current manager bar chart
p4 <- ggplot(comp_data, aes(x = factor(YearsWithCurrManager))) +
  geom_bar(fill = "grey70", colour = "black", linewidth = 0.3) +
  labs(x = "Years with Current Manager", y = "Frequency", title = "(d)") +
  report_theme

grid.arrange(p1, p2, p3, p4, ncol = 2)
#ggsave("images/experience.pdf", width = 7.1, height = 4,
#       units = 'in', plot = grid.arrange(p1, p2, p3, p4, ncol = 2))


# career Progression
# No companies
p1 <- ggplot(comp_data, aes(x = factor(NumCompaniesWorked))) +
  geom_bar(fill = "grey70", colour = "black", linewidth = 0.3) +
  labs(x = "Companies Worked", y = "Frequency", title = "(a)") +
  report_theme

# last promotion
p2 <- ggplot(comp_data, aes(x = factor(YearsSinceLastPromotion))) +
  geom_bar(fill = "grey70", colour = "black", linewidth = 0.3) +
  labs(x = "Years Since Promotion", y = "Frequency", title = "(b)") +
  report_theme +
  theme(axis.text.x = element_text(size = 6))

# traings last year
p3 <- ggplot(comp_data, aes(x = factor(TrainingTimesLastYear))) +
  geom_bar(fill = "grey70", colour = "black", linewidth = 0.3) +
  labs(x = "Training Times", y = "Frequency", title = "(c)") +
  report_theme

grid.arrange(p1, p2, p3, ncol = 3)
#ggsave("images/career_progression.pdf", width = 7.1, height = 2.5,
#       units = 'in', plot = grid.arrange(p1, p2, p3, ncol = 3))

# distance from home
p1 <- ggplot(comp_data, aes(x = DistanceFromHome)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1,
                 fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_density(linewidth = 0.6, colour = "black") +
  labs(x = "Distance from Home", y = "Density", title = "(a)") +
  report_theme

p2 <- ggplot(comp_data, aes(y = DistanceFromHome)) +
  geom_boxplot(fill = "grey70") +
  labs(y = "Distance from Home", title = "(b)") +
  report_theme +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())

grid.arrange(p1, p2, ncol = 2)
#ggsave("images/distance_from_home.pdf", width = 7.1, height = 2.5, units = 'in', plot = grid.arrange(p1, p2, ncol = 2))

# categorical variables

# demograpfic and edu
# gender
gender_summary <- as.data.frame(table(comp_data$Gender))
names(gender_summary) <- c("Level", "Count")
gender_summary$Pct <- round(gender_summary$Count / nrow(comp_data) * 100, 1)

p1 <- ggplot(gender_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Gender", y = "Frequency", title = "(a)") +
  report_theme

# Marital Status
marital_summary <- as.data.frame(table(comp_data$MaritalStatus))
names(marital_summary) <- c("Level", "Count")
marital_summary$Pct <- round(marital_summary$Count / nrow(comp_data) * 100, 1)
marital_summary$Level <- factor(marital_summary$Level, 
                                levels = marital_summary$Level[order(-marital_summary$Count)])

p2 <- ggplot(marital_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Marital Status", y = "Frequency", title = "(b)") +
  report_theme

# education Level
edu_summary <- as.data.frame(table(comp_data$Education))
names(edu_summary) <- c("Level", "Count")
edu_summary$Pct <- round(edu_summary$Count / nrow(comp_data) * 100, 1)

p3 <- ggplot(edu_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 3) +
  scale_x_discrete(labels = c("1" = "Below College", "2" = "College",
                              "3" = "Bachelor", "4" = "Master", "5" = "Doctor"), ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Education Level", y = "Frequency", title = "(c)") +
  report_theme +
  theme(axis.text.x = element_text(size = 7))

# education Field
ed_field_summary <- as.data.frame(table(comp_data$EducationField))
names(ed_field_summary) <- c("Field", "Count")
ed_field_summary$Pct <- round(ed_field_summary$Count / nrow(comp_data) * 100, 1)

p4 <- ggplot(ed_field_summary, aes(x = reorder(Field, Count), y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), hjust = -0.1, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +
  coord_flip() +
  labs(x = "Education Field", y = "Frequency", title = "(d)") +
  report_theme

grid.arrange(p1, p2, p3, p4, ncol = 2)
#ggsave("images/demographics_education.pdf", width = 7.1, height = 3.7,
#       units = 'in', plot = grid.arrange(p1, p2, p3, p4, ncol = 2))



# deepartment 
dept_summary <- as.data.frame(table(comp_data$Department))
names(dept_summary) <- c("Level", "Count")
dept_summary$Pct <- round(dept_summary$Count / nrow(comp_data) * 100, 1)
dept_summary$Label <- c("HR", "R&D", "Sales")

p1 <- ggplot(dept_summary, aes(x = reorder(Label, Count), y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Department", y = "Frequency", title = "(a)") +
  report_theme

role_summary <- as.data.frame(table(comp_data$JobRole))
names(role_summary) <- c("Level", "Count")
role_summary$Pct <- round(role_summary$Count / nrow(comp_data) * 100, 1)

p2 <- ggplot(role_summary, aes(x = reorder(Level, Count), y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), hjust = -0.2, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  coord_flip() +
  labs(x = "Job Role", y = "Frequency", title = "(c)") +
  report_theme

# job Level 
level_summary <- as.data.frame(table(comp_data$JobLevel))
names(level_summary) <- c("Level", "Count")
level_summary$Pct <- round(level_summary$Count / nrow(comp_data) * 100, 1)

p3 <- ggplot(level_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Job Level", y = "Frequency", title = "(b)") +
  report_theme

grid.arrange(p1, p3, p2, ncol = 2, layout_matrix = rbind(c(1, 2), c(3, 3)))
#ggsave("images/job_profile.pdf", width = 7.1, height = 3.7,
#       units = 'in', plot = grid.arrange(p1, p3, p2, ncol = 2, layout_matrix = rbind(c(1, 2), c(3, 3)))


# environment sat
env_summary <- as.data.frame(table(comp_data$EnvironmentSatisfaction))
names(env_summary) <- c("Level", "Count")
env_summary$Pct <- round(env_summary$Count / nrow(comp_data) * 100, 1)

p1 <- ggplot(env_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 2.5) +
  scale_x_discrete(labels = c("1" = "Low", "2" = "Medium", "3" = "High", "4" = "Very High")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(x = "Environment Satisfaction", y = "Frequency", title = "(a)") +
  report_theme

# job satisfction
job_summary <- as.data.frame(table(comp_data$JobSatisfaction))
names(job_summary) <- c("Level", "Count")
job_summary$Pct <- round(job_summary$Count / nrow(comp_data) * 100, 1)

p2 <- ggplot(job_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 2.5) +
  scale_x_discrete(labels = c("1" = "Low", "2" = "Medium", "3" = "High", "4" = "Very High")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(x = "Job Satisfaction", y = "Frequency", title = "(b)") +
  report_theme

# job inv
inv_summary <- as.data.frame(table(comp_data$JobInvolvement))
names(inv_summary) <- c("Level", "Count")
inv_summary$Pct <- round(inv_summary$Count / nrow(comp_data) * 100, 1)

p3 <- ggplot(inv_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 2.5) +
  scale_x_discrete(labels = c("1" = "Low", "2" = "Medium", "3" = "High", "4" = "Very High")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Job Involvement", y = "Frequency", title = "(c)") +
  report_theme

# wlb
wlb_summary <- as.data.frame(table(comp_data$WorkLifeBalance))
names(wlb_summary) <- c("Level", "Count")
wlb_summary$Pct <- round(wlb_summary$Count / nrow(comp_data) * 100, 1)

p4 <- ggplot(wlb_summary, aes(x = Level, y = Count)) +
  geom_bar(stat = "identity", fill = "grey70", colour = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), vjust = -0.5, size = 2.5) +
  scale_x_discrete(labels = c("1" = "Bad", "2" = "Good", "3" = "Better", "4" = "Best")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Work-Life Balance", y = "Frequency", title = "(d)") +
  report_theme

grid.arrange(p1, p2, p3, p4, ncol = 2)
#ggsave("images/satisfaction_engagement.pdf", width = 7.1, height = 3.2,
#       units = 'in', plot = grid.arrange(p1, p2, p3, p4, ncol = 2))

# stock level 
prop.table(table(comp_data$StockOptionLevel))
table(comp_data$StockOptionLevel)
# performance rating 
prop.table(table(comp_data$PerformanceRating))
table(comp_data$PerformanceRating)


# bivariate analysis

bi_fill <- scale_fill_manual(values = c("grey70", "steelblue"))

# montly income vs left
wilcox.test(MonthlyIncome ~ Left, data = comp_data)

p1 <- ggplot(comp_data, aes(MonthlyIncome, fill = Left)) + 
  geom_density(alpha = 0.6, colour = 'white') + bi_fill + 
  labs(x = "Monthly Income", y = "Density", title = "(a)") + 
  report_theme + theme(legend.position = c(0.85, 0.85))

p2 <- ggplot(comp_data, aes(Left, MonthlyIncome, fill = Left)) + 
  geom_boxplot(show.legend = FALSE) + bi_fill + 
  labs(x = "Left", y = "Monthly Income", title = "(b)") + 
  report_theme

grid.arrange(p1, p2, ncol = 2)
#ggsave("images/bivariate_income.pdf", width = 7.1, height = 2.6, units = 'in',
#       plot = grid.arrange(p1, p2, ncol = 2))

# age and carrer vs left
# age vs left
wilcox.test(Age ~ Left, data = comp_data)

p1 <- ggplot(comp_data, aes(Age, fill = Left)) + 
  geom_density(alpha = 0.6, colour = 'white') + bi_fill + 
  labs(x = "Age", y = "Density", title = "(a)") + 
  report_theme + theme(legend.position = "none",
                       axis.title.y = element_text(size = 8))

p2 <- ggplot(comp_data, aes(Left, NumCompaniesWorked, fill = Left)) + 
  geom_boxplot(show.legend = FALSE) + bi_fill + 
  labs(x = "Left", y = "No. of Previous Companies", title = "(b)") + 
  report_theme + theme(axis.title.y = element_text(size = 8))

p3 <- ggplot(comp_data, aes(Left, YearsInCurrentRole, fill = Left)) + 
  geom_boxplot(show.legend = FALSE) + bi_fill + 
  labs(x = "Left", y = "Years in Current Role", title = "(c)") + 
  report_theme + theme(axis.title.y = element_text(size = 8))

p4 <- ggplot(comp_data, aes(Left, YearsSinceLastPromotion, fill = Left)) + 
  geom_boxplot(show.legend = FALSE) + bi_fill + 
  labs(x = "Left", y = "Years Since Last Promotion", title = "(d)") + 
  report_theme + theme(axis.title.y = element_text(size = 8))

grid.arrange(p1, p2, p3, p4, ncol = 2)
#ggsave("images/bivariate_career.pdf", width = 7.1, height = 3.5, units = 'in',
#       plot = grid.arrange(p1, p2, p3, p4, ncol = 2))

# overtime and travel vs left
# expected values 
ct_ot <- table(comp_data$OverTime, comp_data$Left)
chisq.test(ct_ot, correct = FALSE)$expected

# travel expected values 
ct_bt <- table(comp_data$BusinessTravel, comp_data$Left)
chisq.test(ct_bt, correct = FALSE)$expected

# tests
chisq.test(ct_ot, correct = FALSE)
chisq.test(ct_bt, correct = FALSE)
p1 <- ggplot(as.data.frame(prop.table(table(comp_data$OverTime, comp_data$Left), 1)*100), 
             aes(Var1, Freq, fill = Var2)) + 
  geom_bar(stat = "identity", position = "dodge", colour = "white", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Freq)), 
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  bi_fill + 
  scale_fill_manual(values = c("grey70", "steelblue"), name = "Employee Left") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Overtime", y = "Percentage (%)", title = "(a)") + report_theme

p2 <- ggplot(as.data.frame(prop.table(table(comp_data$BusinessTravel, comp_data$Left), 1)*100), 
             aes(Var1, Freq, fill = Var2)) + 
  geom_bar(stat = "identity", position = "dodge", colour = "white", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Freq)), 
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  bi_fill + 
  scale_fill_manual(values = c("grey70", "steelblue"), name = "Employee Left") +
  scale_x_discrete(limits = c("Non-Travel", "Travel_Rarely", "Travel_Frequently"), 
                   labels = c("Non-Travel", "Travel Rarely", "Travel Frequently")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Business Travel", y = "Percentage (%)", title = "(b)") + report_theme

(p1 + p2) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
#ggsave("images/bivariate_working_conditions.pdf", width = 7.1, height = 2.5, units = 'in',
#       plot = (p1 + p2) + plot_layout(guides = "collect") & theme(legend.position = "bottom"))

# distance from home vs left
wilcox.test(DistanceFromHome ~ Left, data = comp_data)
p1 <- ggplot(comp_data, aes(DistanceFromHome, fill = Left)) + 
  geom_density(alpha = 0.6, colour = 'white') + bi_fill + 
  labs(x = "Distance from Home", y = "Density", title = "(a)") + 
  report_theme + theme(legend.position = c(0.85, 0.85))

p2 <- ggplot(comp_data, aes(Left, DistanceFromHome, fill = Left)) + 
  geom_boxplot(show.legend = FALSE) + bi_fill + 
  labs(x = "Left", y = "Distance from Home", title = "(b)") + 
  report_theme

#ggsave("images/bivariate_distance.pdf", width = 7.1, height = 2, units = 'in',
#       plot = grid.arrange(p1, p2, ncol = 2))

# job level
prop.table(table(comp_data$JobLevel, comp_data$Left), 1) * 100
# expected values
chisq.test(table(comp_data$JobLevel, comp_data$Left), correct = FALSE)$expected
chisq.test(table(comp_data$JobLevel, comp_data$Left), correct = FALSE)

# stock level
prop.table(table(comp_data$StockOptionLevel, comp_data$Left), 1) * 100

chisq.test(table(comp_data$StockOptionLevel, comp_data$Left), correct = FALSE)$expected
chisq.test(table(comp_data$StockOptionLevel, comp_data$Left), correct = FALSE)

# gob involvement and job satisfaction
p1 <- ggplot(as.data.frame(prop.table(table(comp_data$JobInvolvement, comp_data$Left), 1)*100), 
             aes(Var1, Freq, fill = Var2)) + 
  geom_bar(stat = "identity", position = "dodge", colour = "white", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Freq)), 
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  bi_fill + 
  scale_fill_manual(values = c("grey70", "steelblue"), name = "Employee Left") +
  scale_x_discrete(labels = c("1" = "Low", "2" = "Medium", "3" = "High", "4" = "Very High")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Job Involvement", y = "Percentage (%)", title = "(a)") + report_theme

p2 <- ggplot(as.data.frame(prop.table(table(comp_data$JobSatisfaction, comp_data$Left), 1)*100), 
             aes(Var1, Freq, fill = Var2)) + 
  geom_bar(stat = "identity", position = "dodge", colour = "white", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f%%", Freq)), 
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  bi_fill + 
  scale_fill_manual(values = c("grey70", "steelblue"), name = "Employee Left") +
  scale_x_discrete(labels = c("1" = "Low", "2" = "Medium", "3" = "High", "4" = "Very High")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Job Satisfaction", y = "Percentage (%)", title = "(b)") + report_theme

#ggsave("images/bivariate_satisfaction.pdf", width = 7.1, height = 2.5, units = 'in',
#       plot = (p1 + p2) + plot_layout(guides = "collect") & theme(legend.position = "bottom"))

chisq.test(table(comp_data$JobInvolvement, comp_data$Left), correct = FALSE)$expected
chisq.test(table(comp_data$JobInvolvement, comp_data$Left), correct = FALSE)


chisq.test(table(comp_data$JobSatisfaction, comp_data$Left), correct = FALSE)$expected
chisq.test(table(comp_data$JobSatisfaction, comp_data$Left), correct = FALSE)


# numeric vs numeric 

library(corrplot)

num_vars <- comp_data[, c("Age", "DistanceFromHome", "NumCompaniesWorked", 
                          "YearsInCurrentRole", "YearsSinceLastPromotion",
                          "MonthlyIncome", "TotalWorkingYears", 
                          "YearsAtCompany", "YearsWithCurrManager")]

cor_matrix <- cor(num_vars, method = "spearman")

corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black", 
         tl.srt = 45, tl.cex = 0.8, addCoef.col = "black",number.cex = 0.7, diag = F)

p1 <- ggplot(comp_data, aes(x = factor(JobLevel), y = MonthlyIncome)) +
  geom_boxplot(fill = "grey70") +
  labs(x = "Job Level", y = "Monthly Income") +
  report_theme
p1
#ggsave("images/joblevel_income.pdf", width = 7.1, height = 3, units = 'in',
#       plot = p1)

# Lasso screening

library(glmnet)

X <- model.matrix(Left ~ ., data = comp_data)[, -1]
y <- as.numeric(comp_data$Left) - 1

counts <- rep(0, ncol(X))
names(counts) <- colnames(X)

# we run lasso 10 times in for variable screening 
# lasso might be sentitive to a specific run
# we will use lamda.1se and 10 runs for a more regularized model
for (i in 1:10) {
  set.seed(i)
  cv_fit <- cv.glmnet(X, y, family = "binomial", alpha = 1)
  coefs <- coef(cv_fit, s = "lambda.1se")[-1, ]
  counts <- counts + (coefs != 0)
}

names(counts[counts == 0])
# we see that variables HourlyRate, YearsAtCompany, AnnualSalaryIncrease, PerformanceRating were not selected
# we also see some dummies variables, but we will check the whole categorical variable below
# and if removing some levels helps

# full model without the the variables from above

m_full <- glm(Left ~ . - HourlyRate - YearsAtCompany - AnnualSalaryIncrease - PerformanceRating,
              data = comp_data, family = binomial(link = "logit"))
summary(m_full)
BIC(m_full)
# bic in the full model with the lasso selected variables is 1198

# Stepwise selection with bic
# bic gives us a more parsimonious model, so we select bic, since we care about inference

n <- nrow(comp_data)
m_bic <- step(m_full, direction = "both", k = log(n), trace = 0)

summary(m_bic)
BIC(m_bic)
# bic reduced to 1078

# we check all variables with Wald tests to confirm significance
library(aod)
# Check coefficient positions
names(coef(m_bic))

# Wald test for each variable
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 2:3) # BusinessTravel
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 4:5) # Department
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 6) # DistanceFromHome
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 7:9) # EnvironmentSatisfaction
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 10:12) # JobInvolvement
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 13:16) # JobLevel
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 17) # Age
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 18:20) # JobSatisfaction
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 21) # NumCompaniesWorked
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 22) # OverTime
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 23) # YearsInCurrentRole
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 24) # YearsSinceLastPromotion
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), Terms = 25:27)  # StockOptionLevel

# all variables are significant 

summary(m_bic)

# we will try to remove some levels from the categorical variables in the model

# StockOptionLevel 1 vs 2
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,-1,0)
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), L = L)

# StockOptionLevel 1 vs 3
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,0,-1)
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), L = L)

# StockOptionLevel 2 vs 3
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,-1)
wald.test(b = coef(m_bic), Sigma = vcov(m_bic), L = L)

# all wald tests are not significant so we keep only the two levels betwenn level 0 and levels 1, 2, 3
comp_data$SO_binary <- factor(ifelse(comp_data$StockOptionLevel == "0",
                                     "Level 0", "Level 1+"))
comp_data$SO_binary <- relevel(factor(comp_data$SO_binary), ref = "Level 1+")

m_step1 <- glm(Left ~ BusinessTravel + Department + DistanceFromHome +
                 EnvironmentSatisfaction + JobInvolvement + JobLevel + Age +
                 JobSatisfaction + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

summary(m_step1)
BIC(m_step1)

names(coef(m_step1))

# JobSatisfaction 2 vs 3 (medium vs high)
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,-1,0,0,0,0,0,0)
wald.test(b = coef(m_step1), Sigma = vcov(m_step1), L = L)

# JobSatisfaction 2 vs 4 (medium vs very High)
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,0,-1,0,0,0,0,0)
wald.test(b = coef(m_step1), Sigma = vcov(m_step1), L = L)

# JobSatisfaction 3 vs 4 (high vs very high)
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1,-1,0,0,0,0,0)
wald.test(b = coef(m_step1), Sigma = vcov(m_step1), L = L)

comp_data$JobSat_collapsed <- comp_data$JobSatisfaction
levels(comp_data$JobSat_collapsed) <- c("Low", "Medium-High", "Medium-High", "Very High")

m_step2 <- glm(Left ~ BusinessTravel + Department + DistanceFromHome +
                 EnvironmentSatisfaction + JobInvolvement + JobLevel + Age +
                 JobSat_collapsed + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

summary(m_step2)
BIC(m_step2)


# r&d vs sales
L <- cbind(0,0,0,1,-1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0)
wald.test(b = coef(m_step2), Sigma = vcov(m_step2), L = L)

comp_data$Department <- relevel(comp_data$Department, ref = "Research & Development")

m_step3 <- glm(Left ~ BusinessTravel + Department + DistanceFromHome +
                 EnvironmentSatisfaction + JobInvolvement + JobLevel + Age +
                 JobSat_collapsed + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

names(coef(m_step3))

# hr vs sales
L <- cbind(0,0,0,1,-1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0)
wald.test(b = coef(m_step3), Sigma = vcov(m_step3), L = L)

# we collapse the levels of sales and hr to non-r&d
comp_data$Depart <- factor(ifelse(comp_data$Department == "Research & Development",
                                  "R&D", "Non-R&D"))

m_step4 <- glm(Left ~ BusinessTravel + Depart + DistanceFromHome +
                 EnvironmentSatisfaction + JobInvolvement + JobLevel + Age +
                 JobSat_collapsed + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

summary(m_step4)
BIC(m_step4)

names(coef(m_step4))

# EnvironmentSatisfaction 2 vs 3 (medium vs high)
L <- cbind(0,0,0,0,0,1,-1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0)
wald.test(b = coef(m_step4), Sigma = vcov(m_step4), L = L)

# EnvironmentSatisfaction 3 vs 4 (high vs very high)
L <- cbind(0,0,0,0,0,0,1,-1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0)
wald.test(b = coef(m_step4), Sigma = vcov(m_step4), L = L)

# environmentsatisfaction: 2 vs 4 (medium vs veery high)
L <- cbind(0,0,0,0,0,1,0,-1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0)
wald.test(b = coef(m_step4), Sigma = vcov(m_step4), L = L)

# collapse to two levels low and medium or higher
comp_data$EnvSat_bin <- factor(ifelse(comp_data$EnvironmentSatisfaction == "1",
                                      "Low", "Medium or Higher"))

m_step5 <- glm(Left ~ BusinessTravel + Depart + DistanceFromHome +
                 EnvSat_bin + JobInvolvement + JobLevel + Age +
                 JobSat_collapsed + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

summary(m_step5)
BIC(m_step5)

names(coef(m_step5))


# JobLevel 4 vs 5
L <- cbind(0,0,0,0,0,0,0,0,0,0,0,1,-1,0,0,0,0,0,0,0,0)
wald.test(b = coef(m_step5), Sigma = vcov(m_step5), L = L)

comp_data$JobLevel_collapsed <- comp_data$JobLevel
levels(comp_data$JobLevel_collapsed) <- c("1", "2", "3", "4-5", "4-5")

m_step6 <- glm(Left ~ BusinessTravel + Depart + DistanceFromHome +
                 EnvSat_bin + JobInvolvement + JobLevel_collapsed + Age +
                 JobSat_collapsed + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

summary(m_step6)
BIC(m_step6)
names(coef(m_step6))


comp_data$JobInv_collapsed <- comp_data$JobInvolvement
levels(comp_data$JobInv_collapsed) <- c("Low", "Medium", "High-Very High", "High-Very High")

m_step7 <- glm(Left ~ BusinessTravel + Depart + DistanceFromHome +
                 EnvSat_bin + JobInv_collapsed + JobLevel_collapsed + Age +
                 JobSat_collapsed + NumCompaniesWorked + OverTime +
                 YearsInCurrentRole + YearsSinceLastPromotion + SO_binary,
               family = binomial(link = "logit"), data = comp_data)

summary(m_step7)
BIC(m_step7)

with(m_step7, pchisq(null.deviance - deviance, df.null - df.residual, lower.tail = FALSE))

# hosmer-Lemeshow
hoslem.test(m_step7$y, fitted(m_step7), g = 10)

# Odds ratios
exp(cbind(OR = coef(m_step7), confint(m_step7)))

ggplot(comp_data, aes(x = Age, y = as.numeric(Left)-1)) +
  geom_smooth(method = "loess", color = "blue") +
  labs(y = "Probability of Leaving")
# we see that the rate of change of the probability of leaving chnage at 40, so for a more basic model
# we will discretise the variable age at 40 

ggplot(comp_data, aes(x = YearsInCurrentRole, y = as.numeric(Left)-1)) +
  geom_smooth(method = "loess", color = "blue") +
  labs(y = "Probability of Leaving")

# split age at 40
comp_data$Age_cat <- factor(ifelse(comp_data$Age < 40, "Under 40", "40+"), 
                            levels = c("40+", "Under 40"))

# binary variable for years in current role
comp_data$YearsRole_cat <- factor(ifelse(comp_data$YearsInCurrentRole < 3, "Under 3 Years", "3 or more Years"),
                                  levels = c("3 or more Years", "Under 3 Years"))

# we will create a employee who is satisfied and more likely he will not leave in order to be able to
# interpreter the intercept

# no - travel
comp_data$BusinessTravel <- relevel(factor(comp_data$BusinessTravel), ref = "Non-Travel")

# non-r&d 
comp_data$Depart <- relevel(factor(comp_data$Depart), ref = "R&D")

# environment medium or higher
comp_data$EnvSat_bin <- relevel(factor(comp_data$EnvSat_bin), ref = "Medium or Higher")

# job involvement High-Very High 
comp_data$JobInv_collapsed <- relevel(factor(comp_data$JobInv_collapsed), ref = "High-Very High")

# level 3 in joblevel
comp_data$JobLevel_collapsed <- relevel(factor(comp_data$JobLevel_collapsed), ref = "3")

# age 40+
comp_data$Age_cat <- relevel(factor(comp_data$Age_cat), ref = "40+")

comp_data$JobSat_collapsed <- relevel(factor(comp_data$JobSat_collapsed), ref = "Very High")

# employee to have stock options
comp_data$SO_binary <- relevel(factor(comp_data$SO_binary), ref = "Level 1+")

m_final <- glm(Left ~ BusinessTravel + Depart + DistanceFromHome + 
                 EnvSat_bin + JobInv_collapsed + JobLevel_collapsed + 
                 Age_cat + JobSat_collapsed + NumCompaniesWorked + 
                 OverTime + YearsRole_cat + YearsSinceLastPromotion + SO_binary, 
               family = binomial(link = "logit"), data = comp_data)

summary(m_final)

m_final$deviance / m_final$df.residual
hoslem.test(m_final$y, fitted(m_final), g = 10)
BIC(m_final)

exp(cbind(OR = coef(m_final), confint(m_final)))

# intercept 
plogis(coef(m_final)["(Intercept)"])

# intercept odds and condident intervals
or_table <- exp(cbind(OR = coef(m_final), confint(m_final)))
intercept_odds <- or_table["(Intercept)", ]

# convert odds to probabilities
intercept_odds / (1 + intercept_odds)

# typical employee profile
typical_employee <- data.frame( BusinessTravel = "Travel_Rarely", Depart = "Non-R&D",
                                DistanceFromHome = 7, EnvSat_bin = "Medium or Higher", 
                                JobInv_collapsed = "High-Very High", JobLevel_collapsed = "1",
                                Age_cat = "Under 40", JobSat_collapsed = "Medium-High", 
                                NumCompaniesWorked = 3, OverTime = "No", YearsRole_cat = "3 or more Years",
                                YearsSinceLastPromotion = 2, SO_binary <- "Level 1+")


# overtime
typical_yes_ot <- typical_employee
typical_yes_ot$OverTime <- "Yes"

pred_no  <- predict(m_final, newdata = typical_employee, type = "link", se.fit = TRUE)
pred_yes <- predict(m_final, newdata = typical_yes_ot, type = "link", se.fit = TRUE)

plot_data <- data.frame(
  OverTime = c("No", "Yes"),
  Prob = c(plogis(pred_no$fit), plogis(pred_yes$fit)),
  Lower = c(plogis(pred_no$fit - 1.96 * pred_no$se.fit),
            plogis(pred_yes$fit - 1.96 * pred_yes$se.fit)),
  Upper = c(plogis(pred_no$fit + 1.96 * pred_no$se.fit),
            plogis(pred_yes$fit + 1.96 * pred_yes$se.fit))
)

plot_data

p1 <- ggplot(plot_data, aes(x = OverTime, y = Prob)) + geom_point(size = 4, color = "steelblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.1, color = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.6)) +
  labs(x = "Overtime", y = "Probability of Leaving") +
  theme_minimal()

ggsave("images/overtime_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# stock option level
typical_level1 <- typical_employee
typical_level0 <- typical_employee
typical_level0$SO_binary <- "Level 0"

pred_l1 <- predict(m_final, newdata = typical_level1, type = "link", se.fit = TRUE)
pred_l0 <- predict(m_final, newdata = typical_level0, type = "link", se.fit = TRUE)

plot_data <- data.frame(StockOptions = c("Level 1+", "Level 0"),
                        Prob  = c(plogis(pred_l1$fit), plogis(pred_l0$fit)),
                        Lower = c(plogis(pred_l1$fit - 1.96 * pred_l1$se.fit),
                                  plogis(pred_l0$fit - 1.96 * pred_l0$se.fit)),
                        Upper = c(plogis(pred_l1$fit + 1.96 * pred_l1$se.fit),
                                  plogis(pred_l0$fit + 1.96 * pred_l0$se.fit))
)

plot_data

p1 <- ggplot(plot_data, aes(x = StockOptions, y = Prob)) +
  geom_point(size = 4, color = "steelblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.1, color = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.4)) +
  labs(x = "Stock Option Level", y = "Probability of Leaving") +
  theme_minimal()
p1
#ggsave("images/stock_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# r&d not r&d

typical_rd <- typical_employee
typical_nonrd <- typical_employee
typical_nonrd$Depart <- "Non-R&D" 
typical_rd$Depart <- "R&D"

pred_rd <- predict(m_final, newdata = typical_rd, type = "link", se.fit = TRUE)
pred_nonrd <- predict(m_final, newdata = typical_nonrd, type = "link", se.fit = TRUE)

data.frame(
  Department = c("R&D", "Non-R&D"),
  Prob  = c(plogis(pred_rd$fit), plogis(pred_nonrd$fit)),
  Lower = c(plogis(pred_rd$fit - 1.96 * pred_rd$se.fit),
            plogis(pred_nonrd$fit - 1.96 * pred_nonrd$se.fit)),
  Upper = c(plogis(pred_rd$fit + 1.96 * pred_rd$se.fit),
            plogis(pred_nonrd$fit + 1.96 * pred_nonrd$se.fit))
)
ggsave("images/depart_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# environment satisfication
typical_med <- typical_employee
typical_low <- typical_employee
typical_low$EnvSat_bin <- "Low"

pred_med <- predict(m_final, newdata = typical_med, type = "link", se.fit = TRUE)
pred_low <- predict(m_final, newdata = typical_low, type = "link", se.fit = TRUE)

plot_data_env <- data.frame(
  EnvSatisfaction = c("Medium or Higher", "Low"),
  Prob  = c(plogis(pred_med$fit), plogis(pred_low$fit)),
  Lower = c(plogis(pred_med$fit - 1.96 * pred_med$se.fit),
            plogis(pred_low$fit - 1.96 * pred_low$se.fit)),
  Upper = c(plogis(pred_med$fit + 1.96 * pred_med$se.fit),
            plogis(pred_low$fit + 1.96 * pred_low$se.fit))
)

plot_data_env

p1 <- ggplot(plot_data_env, aes(x = EnvSatisfaction, y = Prob)) + 
  geom_point(size = 4, color = "steelblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.1, color = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.4)) +
  labs(x = "Environment Satisfaction", y = "Probability of Leaving") +
  theme_minimal()

p1
#ggsave("images/env_sat_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# job inv
typical_high <- typical_employee
typical_med_inv <- typical_employee
typical_med_inv$JobInv_collapsed <- "Medium"
typical_low_inv <- typical_employee
typical_low_inv$JobInv_collapsed <- "Low"

pred_high <- predict(m_final, newdata = typical_high, type = "link", se.fit = TRUE)
pred_med_inv <- predict(m_final, newdata = typical_med_inv, type = "link", se.fit = TRUE)
pred_low_inv <- predict(m_final, newdata = typical_low_inv, type = "link", se.fit = TRUE)

plot_data_inv <- data.frame(
  JobInvolvement = c("High-Very High", "Medium", "Low"),
  Prob  = c(plogis(pred_high$fit), plogis(pred_med_inv$fit), plogis(pred_low_inv$fit)),
  Lower = c(plogis(pred_high$fit - 1.96 * pred_high$se.fit),
            plogis(pred_med_inv$fit - 1.96 * pred_med_inv$se.fit),
            plogis(pred_low_inv$fit - 1.96 * pred_low_inv$se.fit)),
  Upper = c(plogis(pred_high$fit + 1.96 * pred_high$se.fit),
            plogis(pred_med_inv$fit + 1.96 * pred_med_inv$se.fit),
            plogis(pred_low_inv$fit + 1.96 * pred_low_inv$se.fit))
)

plot_data_inv

# order the x axis 
plot_data_inv$JobInvolvement <- factor(plot_data_inv$JobInvolvement, 
                                       levels = c("Low", "Medium", "High-Very High"))

p1 <- ggplot(plot_data_inv, aes(x = JobInvolvement, y = Prob)) +
  geom_point(size = 4, color = "steelblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.1, color = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.6)) +
  labs(x = "Job Involvement", y = "Probability of Leaving") +
  theme_minimal()
p1
#ggsave("images/job_inv_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)


# travel
typical_non   <- typical_employee
typical_non$BusinessTravel <- "Non-Travel"
typical_rare  <- typical_employee
typical_freq  <- typical_employee
typical_freq$BusinessTravel <- "Travel_Frequently"

pred_non  <- predict(m_final, newdata = typical_non, type = "link", se.fit = TRUE)
pred_rare <- predict(m_final, newdata = typical_rare, type = "link", se.fit = TRUE)
pred_freq <- predict(m_final, newdata = typical_freq, type = "link", se.fit = TRUE)

plot_data_travel <- data.frame(
  BusinessTravel = c("Non-Travel", "Travel Rarely", "Travel Frequently"),
  Prob  = c(plogis(pred_non$fit), plogis(pred_rare$fit), plogis(pred_freq$fit)),
  Lower = c(plogis(pred_non$fit - 1.96 * pred_non$se.fit),
            plogis(pred_rare$fit - 1.96 * pred_rare$se.fit),
            plogis(pred_freq$fit - 1.96 * pred_freq$se.fit)),
  Upper = c(plogis(pred_non$fit + 1.96 * pred_non$se.fit),
            plogis(pred_rare$fit + 1.96 * pred_rare$se.fit),
            plogis(pred_freq$fit + 1.96 * pred_freq$se.fit))
)

plot_data_travel

plot_data_travel$BusinessTravel <- factor(plot_data_travel$BusinessTravel,
                                          levels = c("Non-Travel", "Travel Rarely", "Travel Frequently"))

p1<- ggplot(plot_data_travel, aes(x = BusinessTravel, y = Prob)) +
  geom_point(size = 4, color = "steelblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.1, color = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.35)) +
  labs(x = "Business Travel", y = "Probability of Leaving") +
  theme_minimal()
p1
#ggsave("images/travel_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# distance from home
dist_seq <- seq(1, 29, by = 1)

plot_data_dist <- data.frame()

for (d in dist_seq) {
  nd <- typical_employee
  nd$DistanceFromHome <- d
  pred <- predict(m_final, newdata = nd, type = "link", se.fit = TRUE)
  plot_data_dist <- rbind(plot_data_dist, data.frame(
    Distance = d,
    Prob  = plogis(pred$fit),
    Lower = plogis(pred$fit - 1.96 * pred$se.fit),
    Upper = plogis(pred$fit + 1.96 * pred$se.fit)
  ))
}

p1<- ggplot(plot_data_dist, aes(x = Distance, y = Prob)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper), alpha = 0.2, fill = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.4)) +
  labs(x = "Distance From Home", y = "Probability of Leaving") +
  theme_minimal()
p1
#ggsave("images/distance_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)


# Job Level
typical_jl1 <- typical_employee; typical_jl1$JobLevel_collapsed <- "1"
typical_jl2 <- typical_employee; typical_jl2$JobLevel_collapsed <- "2"
typical_jl3 <- typical_employee; typical_jl3$JobLevel_collapsed <- "3"
typical_jl45 <- typical_employee; typical_jl45$JobLevel_collapsed <- "4-5"

pred_jl1 <- predict(m_final, newdata = typical_jl1,  type = "link", se.fit = TRUE)
pred_jl2 <- predict(m_final, newdata = typical_jl2,  type = "link", se.fit = TRUE)
pred_jl3 <- predict(m_final, newdata = typical_jl3,  type = "link", se.fit = TRUE)
pred_jl45 <- predict(m_final, newdata = typical_jl45, type = "link", se.fit = TRUE)

plot_data_jl <- data.frame(
  JobLevel = c("Level 1", "Level 2", "Level 3", "Level 4-5"),
  Prob  = c(plogis(pred_jl1$fit),  plogis(pred_jl2$fit),
            plogis(pred_jl3$fit),  plogis(pred_jl45$fit)),
  Lower = c(plogis(pred_jl1$fit  - 1.96 * pred_jl1$se.fit),
            plogis(pred_jl2$fit  - 1.96 * pred_jl2$se.fit),
            plogis(pred_jl3$fit  - 1.96 * pred_jl3$se.fit),
            plogis(pred_jl45$fit - 1.96 * pred_jl45$se.fit)),
  Upper = c(plogis(pred_jl1$fit  + 1.96 * pred_jl1$se.fit),
            plogis(pred_jl2$fit  + 1.96 * pred_jl2$se.fit),
            plogis(pred_jl3$fit  + 1.96 * pred_jl3$se.fit),
            plogis(pred_jl45$fit + 1.96 * pred_jl45$se.fit))
)

plot_data_jl$JobLevel <- factor(plot_data_jl$JobLevel,
                                levels = c("Level 1","Level 2","Level 3","Level 4-5"))

p1 <- ggplot(plot_data_jl, aes(x = JobLevel, y = Prob)) +
  geom_point(size = 4, color = "steelblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.1, color = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.2)) +
  labs(x = "Job Level", y = "Probability of Leaving") +
  theme_minimal()
p1
#ggsave("images/job_level_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# years in the same role
promo_seq <- 0:15

plot_data_promo <- data.frame()
for (yp in promo_seq) {
  nd <- typical_employee
  nd$YearsSinceLastPromotion <- yp
  pred <- predict(m_final, newdata = nd, type = "link", se.fit = TRUE)
  plot_data_promo <- rbind(plot_data_promo, data.frame(
    YearsSincePromotion = yp,
    Prob  = plogis(pred$fit),
    Lower = plogis(pred$fit - 1.96 * pred$se.fit),
    Upper = plogis(pred$fit + 1.96 * pred$se.fit)
  ))
}

print(plot_data_promo)

p1 <- ggplot(plot_data_promo, aes(x = YearsSincePromotion, y = Prob)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper), alpha = 0.2, fill = "steelblue") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.5)) +
  labs(x = "Years Since Last Promotion", y = "Probability of Leaving") +
  theme_minimal()
p1
#ggsave("images/promotion_effect.pdf", width = 7.1, height = 2.6, units = 'in', plot = p1)

# number of companies already worked
num_seq <- 0:9

table_ncw <- data.frame()
for (n in num_seq) {
  nd <- typical_employee
  nd$NumCompaniesWorked <- n
  pred <- predict(m_final, newdata = nd, type = "link", se.fit = TRUE)
  table_ncw <- rbind(table_ncw, data.frame(
    `Number of Previous Companies` = n,
    `Predicted Probability (%)` = round(plogis(pred$fit) * 100, 1),
    `Lower 95% CI (%)` = round(plogis(pred$fit - 1.96 * pred$se.fit) * 100, 1),
    `Upper 95% CI (%)` = round(plogis(pred$fit + 1.96 * pred$se.fit) * 100, 1)
  ))
}

print(table_ncw)


# goodness of fit 
# diagnostics


with(m_final, pchisq(deviance, df.residual, lower.tail = FALSE))
with(m_final, pchisq(null.deviance - deviance, df.null - df.residual, lower.tail = FALSE))
m_final$deviance
m_final$df.residual
m_final$null.deviance
m_final$df.null

# mcfadden R2
1 - (m_final$deviance / m_final$null.deviance)

# cox & snell R2
1 - exp((m_final$deviance - m_final$null.deviance) / nrow(comp_data))

# nagelkerke R2
(1 - exp((m_final$deviance - m_final$null.deviance) / nrow(comp_data))) / 
  (1 - exp(-m_final$null.deviance / nrow(comp_data)))

library(car)
vif(m_final)
library(ResourceSelection)
hoslem.test(m_final$y, fitted(m_final), g = 10)

# pearson residuals
p1 <- ggplot(data.frame(fitted = fitted(m_final), 
                        residuals = resid(m_final, type = "pearson")),
             aes(x = fitted, y = residuals)) +
  geom_point(col = "steelblue", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Fitted Values", y = "Pearson Residuals") +
  theme_classic()
p1
#ggsave("images/pearson_resid.pdf", plot = p1, width = 7, height = 3)

# deviance residuals
p2 <- ggplot(data.frame(fitted = fitted(m_final), 
                        residuals = resid(m_final, type = "deviance")),
             aes(x = fitted, y = residuals)) +
  geom_point(col = "steelblue", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Fitted Values", y = "Deviance Residuals") +
  theme_classic()
p2
#ggsave("images/deviance_resid.pdf", plot = p2, width = 7, height = 3)
