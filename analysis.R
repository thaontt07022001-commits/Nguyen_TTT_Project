students <- read.csv("data/studentInfo_FFF.csv")
students <- students[, c("id_student", "gender", "age_band", "num_of_prev_attempts", "studied_credits", "final_result")]

vle_clicks <- read.csv("data/studentVle_FFF.csv")
vle_info <- read.csv("data/vle_FFF.csv")
student_scores <- read.csv("data/studentAssessment_FFF.csv")
assessments <- read.csv("data/assessments_FFF.csv")

vle_data <- merge(vle_clicks, vle_info[, c("id_site", "activity_type")], by = "id_site", all.x = TRUE)
gamified_types <- c("quiz", "forumng", "oucollaborate", "questionnaire")
vle_data$group <- ifelse(vle_data$activity_type %in% gamified_types, "Gamified", "Passive")
vle_data$week <- floor(vle_data$date / 7)

tab_total <- aggregate(sum_click ~ id_student, data = vle_data, sum)
colnames(tab_total) <- c("id_student", "total_clicks")
students <- merge(students, tab_total, by = "id_student", all.x = TRUE)
students$total_clicks[is.na(students$total_clicks)] <- 0

vle_gam <- vle_data[vle_data$group == "Gamified", ]
tab_gam <- aggregate(sum_click ~ id_student, data = vle_gam, sum)
colnames(tab_gam) <- c("id_student", "gamified_clicks")
students <- merge(students, tab_gam, by = "id_student", all.x = TRUE)
students$gamified_clicks[is.na(students$gamified_clicks)] <- 0

vle_pas <- vle_data[vle_data$group == "Passive", ]
tab_pas <- aggregate(sum_click ~ id_student, data = vle_pas, sum)
colnames(tab_pas) <- c("id_student", "passive_clicks")
students <- merge(students, tab_pas, by = "id_student", all.x = TRUE)
students$passive_clicks[is.na(students$passive_clicks)] <- 0

vle_unique_days <- unique(vle_data[, c("id_student", "date")])
tab_days <- aggregate(date ~ id_student, data = vle_unique_days, length)
colnames(tab_days) <- c("id_student", "active_days")
students <- merge(students, tab_days, by = "id_student", all.x = TRUE)
students$active_days[is.na(students$active_days)] <- 0

score_data <- merge(student_scores, assessments, by = "id_assessment")
tab_score <- aggregate(score ~ id_student, data = score_data, mean, na.rm = TRUE)
colnames(tab_score) <- c("id_student", "mean_score")
students <- merge(students, tab_score, by = "id_student", all.x = TRUE)

students$gam_share <- ifelse(students$total_clicks > 0, (students$gamified_clicks / students$total_clicks) * 100, 0)
students$outcome <- ifelse(students$final_result %in% c("Pass", "Distinction"), "Success", "At_Risk")
students$dropout <- ifelse(students$outcome == "At_Risk", 1, 0)

active_only <- students[students$total_clicks > 0, ]
med_gam <- median(active_only$gam_share)
students$gam_level <- ifelse(students$gam_share >= med_gam, "High_Gamification", "Low_Gamification")

dim(students)
str(students)
summary(students)

t_gender <- table(students$gender)
t_gender
prop.table(t_gender) * 100

t_age <- table(students$age_band)
t_age
prop.table(t_age) * 100

t_result <- table(students$final_result)
t_result
prop.table(t_result) * 100

t_outcome <- table(students$outcome)
t_outcome
prop.table(t_outcome) * 100

mean(students$total_clicks)
sd(students$total_clicks)
median(students$total_clicks)
IQR(students$total_clicks)

mean(students$gamified_clicks)
sd(students$gamified_clicks)
median(students$gamified_clicks)
IQR(students$gamified_clicks)

mean(students$mean_score, na.rm = TRUE)
sd(students$mean_score, na.rm = TRUE)
median(students$mean_score, na.rm = TRUE)
IQR(students$mean_score, na.rm = TRUE)

group_success <- students[students$outcome == "Success", ]
group_risk <- students[students$outcome == "At_Risk", ]

median(group_success$total_clicks)
median(group_risk$total_clicks)

median(group_success$gamified_clicks)
median(group_risk$gamified_clicks)

median(group_success$gam_share)
median(group_risk$gam_share)

mean(group_success$mean_score, na.rm = TRUE)
mean(group_risk$mean_score, na.rm = TRUE)

ks.test(students$total_clicks, "pnorm", mean(students$total_clicks), sd(students$total_clicks))
ks.test(students$gamified_clicks, "pnorm", mean(students$gamified_clicks), sd(students$gamified_clicks))

wilcox.test(total_clicks ~ outcome, data = students)
wilcox.test(gamified_clicks ~ outcome, data = students)

active_students <- students[students$total_clicks > 0, ]
wilcox.test(mean_score ~ gam_level, data = active_students)

table_gam <- table(active_students$gam_level, active_students$outcome)
table_gam
chisq.test(table_gam)

scored_students <- students[!is.na(students$mean_score), ]
cor.test(scored_students$total_clicks, scored_students$mean_score, method = "spearman")
cor.test(scored_students$gamified_clicks, scored_students$mean_score, method = "spearman")
cor.test(scored_students$passive_clicks, scored_students$mean_score, method = "spearman")
cor.test(scored_students$gam_share, scored_students$mean_score, method = "spearman")

lm_model <- lm(mean_score ~ log(total_clicks + 1) + gam_share + active_days + num_of_prev_attempts, data = scored_students)
summary(lm_model)

logit_model <- glm(dropout ~ log(total_clicks + 1) + gam_share + active_days + studied_credits, data = students, family = binomial)
summary(logit_model)

exp(coef(logit_model))
exp(confint(logit_model))

pred_prob <- predict(logit_model, type = "response")
pred_class <- ifelse(pred_prob > 0.5, 1, 0)
conf_matrix <- table(Actual = students$dropout, Predicted = pred_class)
conf_matrix
sum(diag(conf_matrix)) / sum(conf_matrix)

if (!dir.exists("figures")) {
  dir.create("figures")
}

png("figures/hist_clicks.png", width = 800, height = 500)
hist(students$total_clicks, breaks = 40, col = "skyblue", border = "white",
     main = "Distribution of Total Student Clicks",
     xlab = "Total Clicks",
     ylab = "Number of Students")
dev.off()

png("figures/boxplot_gam.png", width = 800, height = 500)
boxplot((gamified_clicks + 1) ~ final_result, data = students, log = "y",
        col = c("lightblue", "lightgreen", "pink", "lightyellow"),
        main = "Engagement in Gamified Elements by Course Outcome",
        xlab = "Final Course Result",
        ylab = "Gamified Clicks (log10)")
dev.off()

png("figures/scatter_score.png", width = 800, height = 500)
plot(scored_students$gam_share, scored_students$mean_score, pch = 16, col = "steelblue",
     main = "Impact of Gamification Share on Student Mean Score",
     xlab = "Gamified Activity Share (%)",
     ylab = "Mean Assessment Score")
abline(lm(mean_score ~ gam_share, data = scored_students), col = "red", lwd = 2)
dev.off()

vle_week <- merge(vle_data, students[, c("id_student", "final_result")], by = "id_student")
vle_week <- vle_week[vle_week$week >= 0 & vle_week$week <= 38, ]

sum_week <- aggregate(sum_click ~ final_result + week, data = vle_week, sum)
unique_week_students <- unique(vle_week[, c("final_result", "week", "id_student")])
count_week <- aggregate(id_student ~ final_result + week, data = unique_week_students, length)

weekly_data <- merge(sum_week, count_week, by = c("final_result", "week"))
weekly_data$avg_clicks <- weekly_data$sum_click / weekly_data$id_student

png("figures/weekly_clicks.png", width = 900, height = 500)
d_pass <- weekly_data[weekly_data$final_result == "Pass", ]
d_pass <- d_pass[order(d_pass$week), ]

d_dist <- weekly_data[weekly_data$final_result == "Distinction", ]
d_dist <- d_dist[order(d_dist$week), ]

d_fail <- weekly_data[weekly_data$final_result == "Fail", ]
d_fail <- d_fail[order(d_fail$week), ]

d_with <- weekly_data[weekly_data$final_result == "Withdrawn", ]
d_with <- d_with[order(d_with$week), ]

plot(d_pass$week, d_pass$avg_clicks, type = "l", col = "blue", lwd = 2,
     xlim = c(0, 38), ylim = c(0, max(weekly_data$avg_clicks)),
     main = "Weekly Student Engagement Dynamics in LMS",
     xlab = "Semester Week",
     ylab = "Average Clicks per Active Student")
lines(d_dist$week, d_dist$avg_clicks, col = "darkgreen", lwd = 2)
lines(d_fail$week, d_fail$avg_clicks, col = "red", lwd = 2)
lines(d_with$week, d_with$avg_clicks, col = "orange", lwd = 2)
legend("topright",
       legend = c("Pass", "Distinction", "Fail", "Withdrawn"),
       col = c("blue", "darkgreen", "red", "orange"),
       lwd = 2)
dev.off()
