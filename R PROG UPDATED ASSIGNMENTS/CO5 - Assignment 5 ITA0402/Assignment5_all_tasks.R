# ============================================================================
# ITA04 Statistics with R Programming - Assignment 5 (CO5)
# Analytical visualization, regression modelling and decision-tree evaluation
# Run from the folder that contains data/ and student_lib.R:  source("Assignment5_all_tasks.R")
# Packages: rpart, lattice (shipped with R), ggplot2 (install.packages("ggplot2")).
# Optional: plotly + htmlwidgets (interactive graph). Everything else is base R.
# ============================================================================
options(width = 100, digits = 4)
source("student_lib.R")
library(rpart); library(lattice)
has_gg <- requireNamespace("ggplot2", quietly = TRUE)
if (has_gg) library(ggplot2)
dir.create("figures", showWarnings = FALSE); dir.create("results", showWarnings = FALSE)

# ============================ B1.1  IMPORT, INSPECT, CLEAN ============================
raw   <- read.csv("data/student_raw.csv", stringsAsFactors = FALSE)
split_tbl <- read.csv("data/split_assignment.csv", stringsAsFactors = FALSE)
cat("Raw file:", nrow(raw), "rows x", ncol(raw), "columns\n"); str(raw); print(summary(raw))
cat("Missing values per column:\n"); print(colSums(is.na(raw)))
cat("Department spellings in the raw file:", length(unique(raw$Department)), "\n"); print(table(raw$Department))
cat("Exact duplicate rows:", sum(duplicated(raw)), "\n")
cat("Attendance > 100:", sum(raw$Attendance_Percentage > 100, na.rm = TRUE),
    "| Study_Hours <= 0:", sum(raw$Study_Hours <= 0, na.rm = TRUE),
    "| Final_Marks outside 0-100:", sum(raw$Final_Marks < 0 | raw$Final_Marks > 100, na.rm = TRUE), "\n")
cl <- clean_students(raw, split_tbl); df <- cl$data; print(cl$log)
write.csv(df, "data/student_clean.csv", row.names = FALSE)
train <- df[df$Split == "train", ]; test <- df[df$Split == "test", ]
cat("Training rows:", nrow(train), "| Test rows:", nrow(test), "\n")
cat("Numerical:", paste(c(predictor_cols, "Number_of_Submissions", "Final_Marks"), collapse = ", "), "\n")
cat("Categorical: Department (nominal), Semester (ordinal), Pass_Status (binary)\n")
print(round(sapply(df[, c(predictor_cols, "Number_of_Submissions", "Final_Marks")],
                   function(x) c(n = length(x), mean = mean(x), sd = sd(x), min = min(x), median = median(x), max = max(x))), 2))
for (v in c(predictor_cols, "Number_of_Submissions", "Final_Marks")) {   # IQR rule outlier counts
  q <- quantile(df[[v]], c(.25, .75)); f <- 1.5 * diff(q)
  cat(sprintf("%-22s IQR-rule outliers: %d\n", v, sum(df[[v]] < q[1] - f | df[[v]] > q[2] + f)))
}

# ============================ B1.2  VISUALIZATION SET (base R) ============================
dcol <- c(CSE = "#1b9e77", ECE = "#d95f02", Civil = "#66a61e", IT = "#7570b3", Mechanical = "#e7298a")
pcol <- c(Pass = "#2f6fb5", Fail = "#d1495b")

png("figures/b1_hist.png", 1200, 700, res = 150)                                   # distribution
hist(df$Final_Marks, breaks = 22, freq = FALSE, col = "#2f6fb5", border = "white",
     main = "Distribution of Final_Marks", xlab = "Final_Marks (out of 100)")
lines(density(df$Final_Marks), col = "#d1495b", lwd = 2); abline(v = 50, lty = 2)
dev.off()

png("figures/b1_box.png", 1200, 720, res = 150)                                    # comparison across groups
boxplot(Final_Marks ~ Department, data = df, col = dcol[levels(df$Department)],
        main = "Final_Marks by department", ylab = "Final_Marks"); abline(h = 50, lty = 2)
dev.off()

dm <- tapply(df$Final_Marks, df$Department, mean); dse <- tapply(df$Final_Marks, df$Department, function(x) sd(x) / sqrt(length(x)))
png("figures/b1_bar.png", 1200, 700, res = 150)                                    # mean +/- 95% CI
bp <- barplot(dm, col = dcol[names(dm)], ylim = c(0, 80), ylab = "Mean Final_Marks", main = "Mean Final_Marks by department")
arrows(bp, dm - 1.96 * dse, bp, dm + 1.96 * dse, angle = 90, code = 3, length = 0.05)
dev.off()

png("figures/b1_scatter.png", 1200, 760, res = 150)                                # relationship
plot(df$Attendance_Percentage, df$Final_Marks, pch = 19, col = adjustcolor(pcol[as.character(df$Pass_Status)], 0.6),
     xlab = "Attendance_Percentage", ylab = "Final_Marks", main = "Attendance versus Final_Marks")
abline(lm(Final_Marks ~ Attendance_Percentage, data = df), lwd = 2); abline(h = 50, lty = 2)
legend("bottomright", legend = c("Pass", "Fail"), col = pcol, pch = 19, bty = "n")
dev.off()
cat("Pearson r (attendance, final):", round(cor(df$Attendance_Percentage, df$Final_Marks), 3), "\n")

sm <- aggregate(Final_Marks ~ Semester, data = df, FUN = mean)                     # trend across semesters
png("figures/b1_line.png", 1200, 700, res = 150)
plot(sm$Semester, sm$Final_Marks, type = "b", pch = 19, lwd = 2, col = "#2f6fb5",
     xlab = "Semester", ylab = "Mean Final_Marks", main = "Mean Final_Marks by semester (cross-sectional)")
dev.off()
print(anova(lm(Final_Marks ~ factor(Semester), data = df)))

num <- c(predictor_cols[c(1, 2, 3, 4, 5)], "Number_of_Submissions", "Final_Marks")
cm <- cor(df[, num]); print(round(cm, 2))                                          # heat map
png("figures/b1_heat.png", 1000, 850, res = 150)
image(1:7, 1:7, t(cm[7:1, ]), col = hcl.colors(20, "RdBu", rev = TRUE), zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "",
      main = "Correlation heat map")
axis(1, 1:7, colnames(cm), las = 2, cex.axis = 0.7); axis(2, 1:7, rev(colnames(cm)), las = 2, cex.axis = 0.7)
for (i in 1:7) for (j in 1:7) text(j, 8 - i, sprintf("%.2f", cm[i, j]), cex = 0.7)
dev.off()
# Equivalent with heatmap(cm, symm = TRUE) draws a clustered version.

png("figures/b1_pie.png", 1300, 600, res = 150); par(mfrow = c(1, 2))              # pie chart (shown with its better alternative)
pie(table(df$Pass_Status), col = pcol[c("Fail", "Pass")], main = "Pie chart: pass share")
barplot(100 * tapply(df$Pass_Status == "Pass", df$Department, mean), col = dcol[levels(df$Department)], ylim = c(0, 100),
        ylab = "Pass rate (%)", main = "Bar chart: pass rate by department")
dev.off(); par(mfrow = c(1, 1))

png("figures/b1_study.png", 1300, 600, res = 150); par(mfrow = c(1, 2))           # study-hour pattern
hist(df$Study_Hours, breaks = 22, col = "#7570b3", border = "white", main = "Study-hour pattern", xlab = "Study_Hours per week")
plot(df$Study_Hours, df$Final_Marks, pch = 19, col = adjustcolor("#7570b3", 0.5), xlab = "Study_Hours", ylab = "Final_Marks",
     main = "Study hours vs marks"); abline(lm(Final_Marks ~ Study_Hours, data = df), lwd = 2)
dev.off(); par(mfrow = c(1, 1))

# 3D: a fitted surface (base persp) is easier to read than a 3D point cloud
fit3 <- lm(Final_Marks ~ Attendance_Percentage + Study_Hours, data = train)
gx <- seq(40, 100, length.out = 25); gy <- seq(1, 34, length.out = 25)
gz <- outer(gx, gy, function(a, s) predict(fit3, data.frame(Attendance_Percentage = a, Study_Hours = s)))
png("figures/b1_3d.png", 1000, 800, res = 150)
persp(gx, gy, gz, theta = 40, phi = 25, expand = 0.6, col = "lightblue", xlab = "Attendance", ylab = "Study_Hours", zlab = "Predicted Final",
      ticktype = "detailed", main = "3D surface: predicted Final_Marks")
dev.off()

# ============================ B1.3  BASE R versus ggplot2 / lattice ============================
png("figures/b1_base_box.png", 900, 700, res = 150)
boxplot(Final_Marks ~ Department, data = df, ylab = "Final_Marks", main = "Base R")
dev.off()
if (has_gg) {
  g <- ggplot(df, aes(Department, Final_Marks, fill = Department)) + geom_boxplot() + scale_fill_manual(values = dcol) +
    geom_hline(yintercept = 50, linetype = "dashed") + labs(title = "ggplot2", y = "Final_Marks") + theme_gray() + theme(legend.position = "none")
  ggsave("figures/b1_gg_box.png", g, width = 6, height = 4.5, dpi = 150)
}
png("figures/b1_lattice_box.png", 900, 700, res = 150)
print(bwplot(Final_Marks ~ Department, data = df, main = "lattice", ylab = "Final_Marks"))
dev.off()

# ============================ B2  ATTENDANCE VERSUS FINAL MARKS ============================
# Predictions written BEFORE the graphs are drawn (see the report): Strategy B clearer; CSE (largest group, 28%) dominates the
# pooled picture; the pooled slope can mislead because the slope differs between departments.
png("figures/b2_A.png", 900, 650, res = 150)                                       # Strategy A
plot(df$Attendance_Percentage, df$Final_Marks, xlab = "Attendance_Percentage", ylab = "Final_Marks", main = "Strategy A: base R")
abline(lm(Final_Marks ~ Attendance_Percentage, data = df), col = "red")
dev.off()
slopes <- sapply(split(df, df$Department), function(d) coef(lm(Final_Marks ~ Attendance_Percentage, data = d))[2])
cat("Slope per department:\n"); print(round(slopes, 3)); cat("Pooled slope:", round(coef(lm(Final_Marks ~ Attendance_Percentage, data = df))[2], 3), "\n")
cat("Department sizes (dominance):\n"); print(table(df$Department))
if (has_gg) {
  gB <- ggplot(df, aes(Attendance_Percentage, Final_Marks, colour = Department)) + geom_point(alpha = 0.55) +
    geom_smooth(method = "lm", se = FALSE) + geom_hline(yintercept = 50, linetype = "dashed") + scale_colour_manual(values = dcol) +
    labs(title = "Strategy B: ggplot2, coloured by Department", x = "Attendance_Percentage", y = "Final_Marks")
  ggsave("figures/b2_B.png", gB, width = 6.5, height = 4.3, dpi = 150)
  ggsave("figures/b2_facet.png", gB + facet_wrap(~ Department, nrow = 1) + theme(legend.position = "none"), width = 10, height = 3, dpi = 150)
} else {
  png("figures/b2_facet.png", 1500, 450, res = 150)                                # lattice alternative
  print(xyplot(Final_Marks ~ Attendance_Percentage | Department, data = df, layout = c(5, 1), type = c("p", "r"))); dev.off()
}
png("figures/b2_scale.png", 1300, 600, res = 150); par(mfrow = c(1, 2))            # modification: axis scale
plot(df$Attendance_Percentage, df$Final_Marks, ylim = c(0, 100), pch = 19, col = adjustcolor("#2f6fb5", 0.45), main = "Full scale 0-100",
     xlab = "Attendance_Percentage", ylab = "Final_Marks"); abline(lm(Final_Marks ~ Attendance_Percentage, data = df))
plot(df$Attendance_Percentage, df$Final_Marks, xlim = c(55, 100), ylim = c(40, 75), pch = 19, col = adjustcolor("#2f6fb5", 0.45),
     main = "Zoomed axes", xlab = "Attendance_Percentage", ylab = "Final_Marks"); abline(lm(Final_Marks ~ Attendance_Percentage, data = df))
dev.off(); par(mfrow = c(1, 1))
if (requireNamespace("plotly", quietly = TRUE) && requireNamespace("htmlwidgets", quietly = TRUE)) {   # interactive version (optional)
  w <- plotly::plot_ly(df, x = ~Attendance_Percentage, y = ~Final_Marks, color = ~Department, text = ~Student_ID,
                       type = "scatter", mode = "markers")
  htmlwidgets::saveWidget(w, "figures/b2_interactive.html", selfcontained = FALSE)
}

# ============================ B3  REGRESSION MODELS ============================
# ---- B3.1 Simple linear regression: Final_Marks ~ Study_Hours
m1 <- lm(Final_Marks ~ Study_Hours, data = train); print(summary(m1))
# ---- Multiple linear regression (the three predictors named in the sheet)
m2 <- lm(Final_Marks ~ Attendance_Percentage + Assignment_Score + Internal_Marks, data = train); print(summary(m2)); print(confint(m2))
cont_metrics <- function(m, label) {
  data.frame(model = label, train_rmse = rmse(train$Final_Marks, fitted(m)), test_rmse = rmse(test$Final_Marks, predict(m, test)),
             test_mae = mae(test$Final_Marks, predict(m, test)), test_R2 = r2_score(test$Final_Marks, predict(m, test)),
             train_R2 = summary(m)$r.squared, adj_R2 = summary(m)$adj.r.squared)
}
m2b <- lm(Final_Marks ~ Attendance_Percentage + Assignment_Score + Internal_Marks + Study_Hours + LMS_Visits, data = train)
m2c <- lm(Final_Marks ~ Attendance_Percentage + Assignment_Score + Internal_Marks + Study_Hours + LMS_Visits + Department, data = train)
cmp <- rbind(cont_metrics(m1, "Simple LR (Study_Hours)"), cont_metrics(m2, "Multiple LR (3 predictors)"),
             cont_metrics(m2b, "Multiple LR (5 predictors)"), cont_metrics(m2c, "Multiple LR (5 + Department)"))
cat("\n=== Continuous Final_Marks: training and test performance ===\n"); print(cmp, row.names = FALSE)
print(anova(m2, m2b)); print(anova(m2b, m2c))                                      # nested-model F tests

# ---- B3.1 Logistic regression: Pass_Status (levels Fail, Pass -> models P(Pass)). Final_Marks is NOT a predictor (it defines the label).
logit <- glm(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = train, family = binomial)
print(summary(logit)); print(round(exp(cbind(OR = coef(logit), confint.default(logit))), 3))   # odds ratios (Wald intervals)
cat("Null deviance", logit$null.deviance, "| residual deviance", logit$deviance, "| AIC", AIC(logit),
    "| McFadden pseudo-R2", round(1 - logit$deviance / logit$null.deviance, 3), "\n")
fail_tr <- as.integer(train$Pass_Status == "Fail"); fail_te <- as.integer(test$Pass_Status == "Fail")
pf_tr <- 1 - predict(logit, train, type = "response"); pf_te <- 1 - predict(logit, test, type = "response")   # P(Fail)
cat("Baseline (always predict Pass) test accuracy:", round(mean(fail_te == 0), 3), "\n")
eval_cls <- function(actual, score, cut) {
  s <- confusion_stats(actual, as.integer(score >= cut)); s$auc <- auc_rank(actual, score); s
}
tab_cls <- function(name, actual, score, cut) { s <- eval_cls(actual, score, cut); data.frame(model = name, cutoff = cut, accuracy = s$accuracy, precision = s$precision, recall = s$recall, f1 = s$f1, auc = s$auc) }

# ---- Decision tree: grow a large tree, choose cp by 10-fold CV on the training Fold column, 1-SE rule
ctrl <- rpart.control(minsplit = 20, minbucket = 7, cp = 0.0005, xval = 0)
tr_full <- rpart(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = train, method = "class", control = ctrl)
cps <- sort(unique(tr_full$cptable[, "CP"]))
cv_err <- sapply(cps, function(cp) sapply(1:10, function(k) {
  a <- train[train$Fold != k, ]; b <- train[train$Fold == k, ]
  m <- rpart(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = a, method = "class",
             control = rpart.control(minsplit = 20, minbucket = 7, cp = cp, xval = 0))
  mean(predict(m, b, type = "class") != b$Pass_Status)
}))
cv_tab <- data.frame(cp = cps, cv_error = colMeans(cv_err), se = apply(cv_err, 2, sd) / sqrt(10)); print(cv_tab)
best <- which.min(cv_tab$cv_error); cp_star <- max(cv_tab$cp[cv_tab$cv_error <= cv_tab$cv_error[best] + cv_tab$se[best]])   # 1-SE rule
tree <- rpart(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = train,
              method = "class", control = rpart.control(minsplit = 20, minbucket = 7, cp = cp_star, xval = 0))
print(tree); print(tree$variable.importance)
png("figures/b3_tree.png", 1200, 700, res = 150); plot(tree, uniform = TRUE, margin = 0.1); text(tree, use.n = TRUE, cex = 0.8); dev.off()
tr_pf_tr <- predict(tree, train, type = "prob")[, "Fail"]; tr_pf_te <- predict(tree, test, type = "prob")[, "Fail"]
full_tree <- rpart(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = train,
                   method = "class", control = rpart.control(minsplit = 2, minbucket = 1, cp = 0, xval = 0))     # deliberately overfitted tree

cls_table <- rbind(tab_cls("Logistic (train)", fail_tr, pf_tr, 0.5), tab_cls("Logistic (test)", fail_te, pf_te, 0.5),
                   tab_cls("Pruned tree (train)", fail_tr, tr_pf_tr, 0.5), tab_cls("Pruned tree (test)", fail_te, tr_pf_te, 0.5),
                   tab_cls("Unpruned tree (train)", fail_tr, predict(full_tree, train, type = "prob")[, "Fail"], 0.5),
                   tab_cls("Unpruned tree (test)", fail_te, predict(full_tree, test, type = "prob")[, "Fail"], 0.5))
cat("\n=== Pass/Fail classification (Fail is the positive class) ===\n"); print(cls_table, row.names = FALSE)
cat("Confusion matrix, logistic, test, cut-off 0.5:\n"); print(table(Actual = test$Pass_Status, Predicted = ifelse(pf_te >= 0.5, "Fail", "Pass")))
a <- auc_rank(fail_te, pf_te); cat("Logistic test AUC", round(a, 3), "+/-", round(auc_se_hm(a, sum(fail_te), sum(1 - fail_te)), 3), "(Hanley-McNeil SE)\n")
a <- auc_rank(fail_te, tr_pf_te); cat("Tree test AUC", round(a, 3), "+/-", round(auc_se_hm(a, sum(fail_te), sum(1 - fail_te)), 3), "\n")

# ---- Poisson regression: Number_of_Submissions (a count)
pois <- glm(Number_of_Submissions ~ LMS_Visits + Attendance_Percentage + Study_Hours, data = train, family = poisson)
print(summary(pois)); print(round(exp(coef(pois)), 3))                             # incidence-rate ratios
cat("Dispersion (Pearson chi2 / df):", round(sum(residuals(pois, "pearson")^2) / pois$df.residual, 3), "(about 1 means Poisson is adequate)\n")
mu_te <- predict(pois, test, type = "response"); y_te <- test$Number_of_Submissions
cat("Poisson: AIC", AIC(pois), "| null deviance", pois$null.deviance, "| residual deviance", pois$deviance,
    "| test deviance", poisson_deviance(y_te, mu_te), "(mean-only model:", poisson_deviance(y_te, rep(mean(train$Number_of_Submissions), nrow(test))), ")\n")
cat("Test MAE", mae(y_te, mu_te), "versus mean-only", mae(y_te, mean(train$Number_of_Submissions)), "\n")
print(anova(pois, test = "Chisq"))

# ---- B3.4 reliability checks for the multiple regression m2
png("figures/b3_diag.png", 1100, 900, res = 150); par(mfrow = c(2, 2)); plot(m2, which = 1:4); dev.off(); par(mfrow = c(1, 1))
cat("VIF:\n"); print(round(vif_manual(train[, c("Attendance_Percentage", "Assignment_Score", "Internal_Marks")]), 2))
cat("Shapiro-Wilk on residuals:\n"); print(shapiro.test(residuals(m2)))
rs <- residuals(m2); ft <- fitted(m2)
cat("Breusch-Pagan (manual): LM =", round(length(rs) * summary(lm(rs^2 ~ Attendance_Percentage + Assignment_Score + Internal_Marks, data = train))$r.squared, 3), "on 3 df\n")
cat("Students with |studentised residual| > 3:", sum(abs(rstudent(m2)) > 3), "| max Cook's D:", round(max(cooks.distance(m2)), 4), "\n")
cat("Mean residual by department (training):\n"); print(round(tapply(rs, train$Department, mean), 2))
cat("Mean residual by department (test):\n"); print(round(tapply(test$Final_Marks - predict(m2, test), test$Department, mean), 2))
print(anova(lm(rs ~ train$Department)))

# ---- A5.2 / B3 extras: a regression tree for Final_Marks, the flawed linear probability model (A2.1), and the slope-by-department test (B2)
set.seed(2025)
rt <- rpart(Final_Marks ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = train, method = "anova",
            control = rpart.control(minsplit = 20, minbucket = 7, cp = 0.001, xval = 10))
cpt <- rt$cptable; b <- which.min(cpt[, "xerror"]); cp_rt <- cpt[which(cpt[, "xerror"] <= cpt[b, "xerror"] + cpt[b, "xstd"])[1], "CP"]
rt_pruned <- prune(rt, cp = cp_rt)
cat("Regression tree: leaves =", sum(rt_pruned$frame$var == "<leaf>"), "| train RMSE", rmse(train$Final_Marks, predict(rt_pruned, train)),
    "| test RMSE", rmse(test$Final_Marks, predict(rt_pruned, test)), "| test R2", r2_score(test$Final_Marks, predict(rt_pruned, test)), "\n")
lpm <- lm(as.integer(Pass_Status == "Pass") ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = train)
p_lpm <- predict(lpm, test); cat("Linear probability model: predictions above 1 on test data:", sum(p_lpm > 1), "of", length(p_lpm), "(max", round(max(p_lpm), 2), ")\n")
print(anova(lm(Final_Marks ~ Attendance_Percentage + Department, data = df), lm(Final_Marks ~ Attendance_Percentage * Department, data = df)))
cat("Study_Hours coefficient: simple LR", round(coef(m1)[["Study_Hours"]], 3), "| 5-predictor MLR", round(coef(m2b)[["Study_Hours"]], 3), "| with Department", round(coef(m2c)[["Study_Hours"]], 3), "\n")

# ============================ B4  FINAL ANALYTICS DECISION ============================
# Cut-off chosen on TRAINING data only: out-of-fold P(Fail) from the 10 folds, maximise F2 (recall counts twice as much as precision);
# among cut-offs whose F2 is within 0.005 of the maximum, take the highest (fewer false alarms).
oof <- numeric(nrow(train))
for (k in 1:10) {
  a <- train[train$Fold != k, ]; b <- train[train$Fold == k, ]
  g <- glm(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks, data = a, family = binomial)
  oof[train$Fold == k] <- 1 - predict(g, b, type = "response")
}
cuts <- seq(0.10, 0.90, by = 0.05)
sweep <- do.call(rbind, lapply(cuts, function(ct) { s <- confusion_stats(fail_tr, as.integer(oof >= ct)); data.frame(cutoff = ct, precision = s$precision, recall = s$recall, f1 = s$f1, f2 = s$f2) }))
print(round(sweep, 3)); cut_star <- max(sweep$cutoff[sweep$f2 >= max(sweep$f2) - 0.005]); cat("Chosen cut-off:", cut_star, "\n")
png("figures/b4_threshold.png", 1000, 650, res = 150)
matplot(sweep$cutoff, sweep[, c("recall", "precision", "f2")], type = "l", lty = 1, lwd = 2, col = c("#d1495b", "#2f6fb5", "#2e7d32"), xlab = "Cut-off on P(Fail)", ylab = "Score")
abline(v = c(0.5, cut_star), lty = c(3, 2)); legend("topright", c("recall", "precision", "F2"), col = c("#d1495b", "#2f6fb5", "#2e7d32"), lwd = 2, bty = "n")
dev.off()
cat("\n=== Logistic regression on the unseen test students ===\n")
print(rbind(tab_cls("cut-off 0.50", fail_te, pf_te, 0.5), tab_cls(paste("cut-off", cut_star), fail_te, pf_te, cut_star)), row.names = FALSE)
cat("Confusion matrix at the chosen cut-off:\n"); print(table(Actual = test$Pass_Status, Predicted = ifelse(pf_te >= cut_star, "Fail", "Pass")))
# subgroup check: recall of Fail by department
dep_recall <- function(score, cut) sapply(split(seq_len(nrow(test)), test$Department), function(i) { s <- confusion_stats(fail_te[i], as.integer(score[i] >= cut)); c(fails = sum(fail_te[i]), recall = s$recall) })
cat("Recall by department (cut-off 0.50):\n"); print(round(dep_recall(pf_te, 0.5), 2)); cat("Recall by department (chosen cut-off):\n"); print(round(dep_recall(pf_te, cut_star), 2))
# the modification: add Department to the logistic model, re-select the cut-off on training data, re-test
logit_d <- glm(Pass_Status ~ Attendance_Percentage + Study_Hours + LMS_Visits + Assignment_Score + Internal_Marks + Department, data = train, family = binomial)
print(anova(logit, logit_d, test = "Chisq")); print(AIC(logit), digits = 6); print(AIC(logit_d), digits = 6)
oof_d <- numeric(nrow(train))
for (k in 1:10) { a <- train[train$Fold != k, ]; b <- train[train$Fold == k, ]
  g <- glm(formula(logit_d), data = a, family = binomial); oof_d[train$Fold == k] <- 1 - predict(g, b, type = "response") }
sw_d <- do.call(rbind, lapply(cuts, function(ct) { s <- confusion_stats(fail_tr, as.integer(oof_d >= ct)); data.frame(cutoff = ct, f2 = s$f2) }))
cut_d <- max(sw_d$cutoff[sw_d$f2 >= max(sw_d$f2) - 0.005]); pf_te_d <- 1 - predict(logit_d, test, type = "response")
print(tab_cls(paste("Logistic + Department, cut-off", cut_d), fail_te, pf_te_d, cut_d), row.names = FALSE)
cat("Recall by department (Logistic + Department):\n"); print(round(dep_recall(pf_te_d, cut_d), 2))
# ranked support list for human review (test students, highest risk first)
risk <- data.frame(test[, c("Student_ID", "Department", "Attendance_Percentage", "Study_Hours", "Assignment_Score", "Internal_Marks")], P_Fail = round(pf_te_d, 3))
risk <- risk[order(-risk$P_Fail), ]; print(head(risk, 10), row.names = FALSE); write.csv(risk, "results/risk_list_test_students.csv", row.names = FALSE)
cat("\nAll tasks finished. Figures are in ./figures and tables in ./results\n")
