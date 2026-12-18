# Library setup
needed <- c("readxl", "dplyr", "tidyr", "ggplot2", "gridExtra", "patchwork",
            "car", "pROC", "corrplot", "scales")
for (pkg in needed) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gridExtra)
library(patchwork)
library(car)
library(pROC)
library(corrplot)
library(scales)

set.seed(42)  # reproducible train/test split & any sampling

fig_dir <- "figures_improved"
if (!dir.exists(fig_dir)) dir.create(fig_dir)

# Consistent, colourblind-friendlier palette (avoid red/green only)
col_low  <- "#4C78A8"  # lower risk
col_high <- "#F58518"  # higher risk/positive class
col_accent <- "#54A24B"
theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0),
      plot.subtitle = element_text(colour = "grey40"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
)

# Load df and check
raw <- as.data.frame(read_excel("Dataset.xlsx"))

cat("Dimensions:", nrow(raw), "x", ncol(raw), "\n")
# Missing values per column
print(colSums(is.na(raw)))
cat("Duplicate rows:", sum(duplicated(raw)), "\n")

# remove duplicates
df <- raw %>% distinct()
cat("Rows after deduplication:", nrow(df), "\n\n")

# Rare / suspicious factor levels
cat("Rare levels that can destabilise logistic regression:\n")
cat("  thall == 0 (typically missing):", sum(df$thall == 0), "\n")
cat("  restecg == 2 (LVH, very few):", sum(df$restecg == 2), "\n")
cat("  caa == 4 (outside usual 0–3):", sum(df$caa == 4), "\n\n")

# Recode rare levels for stabler estimation (document the decision)
df <- df %>%
  mutate(
    thall = ifelse(thall == 0, NA_real_, thall),   # drop invalid thall later
    caa   = ifelse(caa == 4, 3, caa),              # collapse 4 → 3+
    restecg = ifelse(restecg == 2, 0, restecg)     # merge rare LVH into normal
  )

n_before <- nrow(df)
df <- df %>% filter(!is.na(thall))
cat("Dropped rows with invalid thall:", n_before - nrow(df), "\n")
cat("Analysis n =", nrow(df), "\n\n")

# labels
df <- df %>%
  mutate(
    sex = factor(sex, levels = c(0, 1), labels = c("Female", "Male")),
    cp = factor(cp, levels = 0:3,
                labels = c("Typical angina", "Atypical angina",
                           "Non-anginal", "Asymptomatic")),
    fbs = factor(fbs, levels = c(0, 1), labels = c("<=120", ">120")),
    restecg = factor(restecg, levels = c(0, 1),
                     labels = c("Normal", "ST-T abnormality")),
    exng = factor(exng, levels = c(0, 1), labels = c("No", "Yes")),
    slp = factor(slp, levels = 0:2,
                 labels = c("Downsloping", "Flat", "Upsloping")),
    caa = factor(caa, levels = 0:3),
    thall = factor(thall, levels = 1:3,
                   labels = c("Fixed defect", "Normal", "Reversible defect")),
    output = factor(output, levels = c(0, 1),
                    labels = c("Low risk", "High risk"))
  )

continuous_vars <- c("age", "trtbps", "chol", "thalachh", "oldpeak")
categorical_vars <- c("sex", "cp", "fbs", "restecg", "exng", "slp", "caa", "thall")

# Class imbalance checking

tab_y <- table(df$output)
print(tab_y)
print(prop.table(tab_y))
imb_ratio <- max(tab_y) / min(tab_y)
cat(sprintf("Majority/minority ratio: %.3f\n", imb_ratio))
cat(sprintf("Positive (High risk) prevalence: %.1f%%\n\n",
            100 * mean(df$output == "High risk")))

# comprehensive descriptive analysis
desc_cont <- lapply(continuous_vars, function(v) {
  x <- df[[v]]
  data.frame(
    Variable = v,
    N = length(x),
    Mean = mean(x),
    Median = median(x),
    SD = sd(x),
    IQR = IQR(x),
    CV = sd(x) / mean(x),
    Min = min(x),
    Q1 = as.numeric(quantile(x, 0.25)),
    Q3 = as.numeric(quantile(x, 0.75)),
    Max = max(x),
    Skewness = {
      m3 <- mean((x - mean(x))^3)
      m3 / sd(x)^3
    },
    stringsAsFactors = FALSE
  )
}) %>% bind_rows()
print(desc_cont %>% mutate(across(where(is.numeric), ~ round(.x, 3))))

cat("\n DESCRIPTIVE STATISTICS BY OUTCOME \n")
by_out <- df %>%
  group_by(output) %>%
  summarise(
    across(all_of(continuous_vars),
           list(mean = ~ mean(.x), sd = ~ sd(.x)),
           .names = "{.col}_{.fn}"),
    .groups = "drop"
  )
print(as.data.frame(by_out))

cat("\n CATEGORICAL MARGINS & OUTCOME ASSOCIATION \n")
for (v in categorical_vars) {
  cat("\n--", v, "--\n")
  ct <- table(df[[v]], df$output)
  print(ct)
  # Chi-square / Fisher for association with outcome
  if (any(ct < 5)) {
    cat("Fisher exact p =", format.pval(fisher.test(ct, simulate.p.value = TRUE)$p.value, digits = 4), "\n")
  } else {
    cat("Chi-square p =", format.pval(chisq.test(ct)$p.value, digits = 4), "\n")
  }
}


# visualizations
# Histograms + density by outcome for continuous predictors
plot_cont <- function(var, xlab) {
  ggplot(df, aes(x = .data[[var]], fill = output)) +
    geom_density(alpha = 0.45, colour = NA) +
    scale_fill_manual(values = c(col_low, col_high)) +
    labs(title = paste("Distribution of", xlab),
         subtitle = "Density by heart-attack risk class",
         x = xlab, y = "Density", fill = NULL)
}

p_age  <- plot_cont("age", "Age (years)")
p_bp   <- plot_cont("trtbps", "Resting BP (mmHg)")
p_chol <- plot_cont("chol", "Cholesterol (mg/dL)")
p_hr   <- plot_cont("thalachh", "Max heart rate")
p_op   <- plot_cont("oldpeak", "ST depression (oldpeak)")

ggsave(file.path(fig_dir, "01_continuous_by_outcome.png"),
       (p_age | p_bp) / (p_chol | p_hr) / p_op,
       width = 11, height = 10, dpi = 150)

# Boxplots by outcome
box_long <- df %>%
  select(output, all_of(continuous_vars)) %>%
  pivot_longer(-output, names_to = "variable", values_to = "value")

p_box <- ggplot(box_long, aes(x = output, y = value, fill = output)) +
  geom_boxplot(outlier.alpha = 0.5, width = 0.55, show.legend = FALSE) +
  scale_fill_manual(values = c(col_low, col_high)) +
  facet_wrap(~ variable, scales = "free_y", nrow = 1) +
  labs(title = "Continuous predictors by heart-attack risk",
       x = NULL, y = NULL)
ggsave(file.path(fig_dir, "02_boxplots_by_outcome.png"), p_box,
       width = 12, height = 4.5, dpi = 150)

# Stacked/filled bars for categoricals
cat_long <- df %>%
  select(output, all_of(categorical_vars)) %>%
  pivot_longer(-output, names_to = "variable", values_to = "level")

p_cat <- ggplot(cat_long, aes(x = level, fill = output)) +
  geom_bar(position = "fill", width = 0.75) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c(col_low, col_high)) +
  facet_wrap(~ variable, scales = "free_x", nrow = 2) +
  labs(title = "Outcome mix within each categorical level",
       subtitle = "Height = proportion High vs Low risk",
       x = NULL, y = "Proportion", fill = NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8))
ggsave(file.path(fig_dir, "03_categorical_outcome_mix.png"), p_cat,
       width = 12, height = 8, dpi = 150)

# Correlation heatmap (continuous only)
cor_mat <- cor(df[continuous_vars], use = "complete.obs")
png(file.path(fig_dir, "04_correlation_heatmap.png"),
    width = 900, height = 800, res = 140)
corrplot(cor_mat, method = "color", type = "upper",
         addCoef.col = "black", number.cex = 0.9,
         tl.col = "black", tl.srt = 45,
         title = "Pearson correlations (continuous predictors)",
         mar = c(0, 0, 2, 0))
dev.off()

# Target balance bar
p_bal <- ggplot(df, aes(x = output, fill = output)) +
  geom_bar(width = 0.6, show.legend = FALSE) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.4) +
  scale_fill_manual(values = c(col_low, col_high)) +
  labs(title = "Class balance of heart-attack risk",
       x = NULL, y = "Count")
ggsave(file.path(fig_dir, "05_class_balance.png"), p_bal,
       width = 5.5, height = 4.5, dpi = 150)

# standardise cont predictors

# Train / test split
n <- nrow(df)
test_idx <- sample.int(n, size = floor(0.25 * n))
train <- df[-test_idx, ]
test  <- df[ test_idx, ]

cat(" TRAIN / TEST SPLIT (75/25) \n")
cat("Train n =", nrow(train), "| Test n =", nrow(test), "\n")
cat("Train prevalence:", mean(train$output == "High risk"), "\n")
cat("Test  prevalence:", mean(test$output  == "High risk"), "\n\n")

# Scale continuous vars using train statistics only
scale_params <- lapply(continuous_vars, function(v) {
  list(mean = mean(train[[v]]), sd = sd(train[[v]]))
})
names(scale_params) <- continuous_vars

apply_scale <- function(data, params) {
  out <- data
  for (v in names(params)) {
    out[[v]] <- (out[[v]] - params[[v]]$mean) / params[[v]]$sd
  }
  out
}

train_s <- apply_scale(train, scale_params)
test_s  <- apply_scale(test,  scale_params)

# Binary numeric outcome for metrics / ROC (High risk = 1)
y_train <- as.numeric(train_s$output == "High risk")
y_test  <- as.numeric(test_s$output  == "High risk")

# Logistic regression model development

# glm needs 0/1 for some helpers; keep factor for formula (binomial accepts both)
train_m <- train_s
train_m$output_bin <- y_train

full_model <- glm(
  output ~ age + sex + cp + trtbps + chol + fbs + restecg +
    thalachh + exng + oldpeak + slp + caa + thall,
  data = train_s,
  family = binomial(link = "logit")
)

final_model <- step(full_model, direction = "backward", trace = 0)

cat(" Final model (AIC stepwise) \n")
print(formula(final_model))
print(summary(final_model))

# odds ratios with 95% CI
or_tab <- as.data.frame(exp(cbind(
  OR = coef(final_model),
  confint.default(final_model)
)))
or_tab$term <- rownames(or_tab)
or_tab <- or_tab %>%
  filter(term != "(Intercept)") %>%
  rename(OR_low = `2.5 %`, OR_high = `97.5 %`)
cat("\n Odds ratios (per 1 SD for continuous; vs reference for factors): \n")
print(or_tab)

# Forest-style OR plot
p_or <- ggplot(or_tab, aes(x = OR, y = reorder(term, OR))) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = OR_low, xmax = OR_high),
                orientation = "y", width = 0.2, colour = "grey40") +
  geom_point(size = 2.8, colour = col_accent) +
  scale_x_log10() +
  labs(title = "Odds ratios from final logistic model",
       subtitle = "Continuous predictors are standardised (per 1 SD)",
       x = "Odds ratio (log10 scale)", y = NULL)
ggsave(file.path(fig_dir, "06_odds_ratios.png"), p_or,
       width = 8, height = 6, dpi = 150)

# Model validation / diagnostics (on training fit)
cat("\n MODEL DIAGNOSTICS (training fit) \n")

# 8.1 McFadden pseudo-R^2
r2_mcfadden <- 1 - (final_model$deviance / final_model$null.deviance)
cat(sprintf("McFadden pseudo R^2: %.4f\n", r2_mcfadden))

# 8.2 Likelihood-ratio chi-square vs null
lr_stat <- final_model$null.deviance - final_model$deviance
lr_df   <- final_model$df.null - final_model$df.residual
lr_p    <- pchisq(lr_stat, lr_df, lower.tail = FALSE)
cat(sprintf("Likelihood-ratio chi^2: %.2f on %d df, p = %s\n",
            lr_stat, lr_df, format.pval(lr_p, digits = 4)))

# VIF (multicollinearity)
vif_vals <- vif(final_model)
print(vif_vals)

if (is.matrix(vif_vals)) {
  adj <- vif_vals[, "GVIF^(1/(2*Df))"]
  cat("Adjusted GVIF > 2:\n")
  print(adj[adj > 2])
} else {
  cat("VIF > 5:\n")
  print(vif_vals[vif_vals > 5])
}

# =Cook's distance (use 4/n rule — threshold of 1 is almost never hit in GLM)
cooks_d <- cooks.distance(final_model)
cook_cut <- 4 / length(cooks_d)
n_flag_4n <- sum(cooks_d > cook_cut, na.rm = TRUE)
n_flag_1  <- sum(cooks_d > 1, na.rm = TRUE)
cat(sprintf("\nCook's distance > 4/n (%.4f): %d points\n", cook_cut, n_flag_4n))
cat(sprintf("Cook's distance > 1 (classic severe cut): %d points\n", n_flag_1))

cook_df <- data.frame(index = seq_along(cooks_d), cook = as.numeric(cooks_d))
p_cook <- ggplot(cook_df, aes(x = index, y = cook)) +
  geom_col(fill = col_low, width = 1) +
  geom_hline(yintercept = cook_cut, colour = col_high, linetype = "dashed") +
  labs(title = "Cook's distance for final model",
       subtitle = paste("Dashed line = 4/n =", round(cook_cut, 4)),
       x = "Training observation index", y = "Cook's distance")
ggsave(file.path(fig_dir, "07_cooks_distance.png"), p_cook,
       width = 8, height = 4.5, dpi = 150)

if (n_flag_4n > 0) {
  cat("Most influential training rows (top 5 by Cook's D):\n")
  top_id <- order(cooks_d, decreasing = TRUE)[1:min(5, length(cooks_d))]
  print(train[top_id, c("age", "sex", "chol", "thalachh", "oldpeak", "caa", "output")])
}

# Predictions
prob_train <- predict(final_model, type = "response")
prob_test  <- predict(final_model, newdata = test_s, type = "response")

# Confusion matrices & classification metrics
eval_threshold <- function(prob, actual, threshold) {
  # actual: 0/1 numeric; positive class = 1 (High risk)
  pred <- ifelse(prob >= threshold, 1L, 0L)
  # Force 2x2 even if a cell is empty
  cm <- table(
    Actual = factor(actual, levels = c(0, 1), labels = c("Low risk", "High risk")),
    Predicted = factor(pred, levels = c(0, 1), labels = c("Low risk", "High risk"))
  )
  TN <- cm[1, 1]; FP <- cm[1, 2]; FN <- cm[2, 1]; TP <- cm[2, 2]
  accuracy    <- (TP + TN) / sum(cm)
  recall      <- ifelse((TP + FN) == 0, NA, TP / (TP + FN))       # sensitivity
  specificity <- ifelse((TN + FP) == 0, NA, TN / (TN + FP))
  fpr         <- 1 - specificity
  precision   <- ifelse((TP + FP) == 0, NA, TP / (TP + FP))
  f1          <- ifelse(is.na(precision) || is.na(recall) || (precision + recall) == 0,
                        NA, 2 * precision * recall / (precision + recall))
  metrics <- data.frame(
    Threshold = threshold,
    Accuracy = accuracy,
    Recall = recall,
    Specificity = specificity,
    FPR = fpr,
    Precision = precision,
    F1 = f1,
    TP = TP, FP = FP, TN = TN, FN = FN
  )
  list(Matrix = cm, Metrics = metrics)
}

cat("\n TEST-SET CONFUSION MATRICES \n")
for (th in c(0.25, 0.50, 0.75)) {
  cat(sprintf("\n--- Threshold %.2f ---\n", th))
  ev <- eval_threshold(prob_test, y_test, th)
  print(ev$Matrix)
}

cat("\n  TEST-SET INDICATORS AT THRESHOLD 0.50 \n")
m50 <- eval_threshold(prob_test, y_test, 0.50)$Metrics
print(m50 %>% mutate(across(where(is.numeric), ~ round(.x, 4))))

cat("\n (Reference) TRAIN-SET indicators at 0.50 : \n")
print(eval_threshold(prob_train, y_train, 0.50)$Metrics %>%
        mutate(across(where(is.numeric), ~ round(.x, 4))))

# Heatmap-style matrices 
cm_panels <- bind_rows(lapply(c(0.25, 0.50, 0.75), function(th) {
  cm_df <- as.data.frame(eval_threshold(prob_test, y_test, th)$Matrix)
  names(cm_df) <- c("Actual", "Predicted", "Freq")
  cm_df$Threshold <- paste0("Threshold = ", th)
  cm_df
}))
cm_panels$Threshold <- factor(
  cm_panels$Threshold,
  levels = c("Threshold = 0.25", "Threshold = 0.5", "Threshold = 0.75")
)

p_cm <- ggplot(cm_panels, aes(x = Predicted, y = Actual, fill = Freq)) +
  geom_tile(colour = "white", linewidth = 1.2) +
  geom_text(aes(label = Freq), size = 6, fontface = "bold") +
  scale_fill_gradient(low = "#F2F2F2", high = col_high, name = "Count") +
  facet_wrap(~ Threshold, nrow = 1) +
  coord_fixed() +
  labs(title = "Confusion matrices on the test set",
       x = "Predicted", y = "Actual") +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    plot.title = element_text(hjust = 0.5),
    panel.spacing.x = unit(2.2, "cm"),
    legend.position = "bottom"
  )
ggsave(file.path(fig_dir, "08_confusion_matrices.png"), p_cm,
       width = 14, height = 5, dpi = 150)


# ROC & AUC (test set) 
cat("\n ROC / AUC (TEST SET) \n")
roc_test <- roc(y_test, prob_test, quiet = TRUE, levels = c(0, 1), direction = "<")
auc_test <- as.numeric(auc(roc_test))
cat(sprintf("Test AUC: %.4f\n", auc_test))

roc_train <- roc(y_train, prob_train, quiet = TRUE, levels = c(0, 1), direction = "<")
cat(sprintf("Train AUC (optimistic reference): %.4f\n", as.numeric(auc(roc_train))))

png(file.path(fig_dir, "09_roc_curve.png"), width = 900, height = 800, res = 140)
plot(roc_test, col = col_low, lwd = 3, legacy.axes = TRUE,
     main = sprintf("ROC curve — test set (AUC = %.3f)", auc_test),
     xlab = "False Positive Rate (1 - Specificity)",
     ylab = "True Positive Rate (Sensitivity)")
abline(h = seq(0, 1, 0.2), v = seq(0, 1, 0.2), col = "grey90")
# Mark thr operating points
for (th in c(0.25, 0.50, 0.75)) {
  coords_th <- coords(roc_test, x = th, input = "threshold",
                      ret = c("threshold", "sensitivity", "specificity"))
  points(1 - coords_th["specificity"], coords_th["sensitivity"],
         pch = 19, cex = 1.3, col = col_high)
  text(1 - coords_th["specificity"], coords_th["sensitivity"],
       labels = th, pos = 4, cex = 0.8)
}
legend("bottomright",
       legend = c("ROC", "Thresholds 0.25 / 0.50 / 0.75"),
       col = c(col_low, col_high), lwd = c(3, NA), pch = c(NA, 19), bty = "n")
dev.off()

# Best threshold recommendation 
ths <- seq(0.05, 0.95, by = 0.01)
sweep <- bind_rows(lapply(ths, function(th) {
  eval_threshold(prob_test, y_test, th)$Metrics
}))

sweep <- sweep %>%
  mutate(
    Youden_J = Recall + Specificity - 1,
    # Screening utility: heavier weight on recall (missed HA costlier than FP)
    Screening_score = 0.7 * Recall + 0.3 * Specificity
  )

best_youden     <- sweep[which.max(sweep$Youden_J), ]
best_f1         <- sweep[which.max(sweep$F1), ]
best_screening  <- sweep[which.max(sweep$Screening_score), ]
# Screening rule with a specificity floor (avoid calling almost everyone high-risk)
best_screen_constrained <- sweep %>%
  filter(Specificity >= 0.60) %>%
  slice_max(Recall, n = 1, with_ties = FALSE)

cat("\n THRESHOLD SELECTION (TEST SET)\n")
cat("Best by Youden's J (balanced Sens/Spec):\n"); print(best_youden)
cat("\nBest by F1:\n"); print(best_f1)
cat("\nBest by screening score (0.7*Recall + 0.3*Specificity):\n"); print(best_screening)
cat("\nBest recall with Specificity >= 0.60 (constrained screening):\n")
print(best_screen_constrained)

# Primary recommendation for this medical task: constrained screening threshold
recommended <- best_screen_constrained

p_th <- sweep %>%
  select(Threshold, Accuracy, Recall, Specificity, Precision, F1, Youden_J) %>%
  pivot_longer(-Threshold, names_to = "Metric", values_to = "Value") %>%
  ggplot(aes(x = Threshold, y = Value, colour = Metric)) +
  geom_line(linewidth = 0.9) +
  geom_vline(xintercept = 0.5, linetype = "dotted", colour = "grey40") +
  geom_vline(xintercept = recommended$Threshold, linetype = "dashed",
             colour = col_high) +
  geom_vline(xintercept = best_youden$Threshold, linetype = "dotdash",
             colour = col_accent) +
  labs(title = "Classification metrics vs decision threshold",
       subtitle = "Dotted = 0.50; dashed = recommended screening; dotdash = Youden",
       x = "Threshold", y = "Metric value", colour = NULL)
ggsave(file.path(fig_dir, "10_threshold_sweep.png"), p_th,
       width = 9, height = 5.5, dpi = 150)

cat(sprintf("  - Screening threshold %.2f: Recall=%.3f, Spec=%.3f, F1=%.3f, Acc=%.3f\n",
            recommended$Threshold, recommended$Recall, recommended$Specificity,
            recommended$F1, recommended$Accuracy))
cat(sprintf("  - Youden threshold %.2f: Recall=%.3f, Spec=%.3f, F1=%.3f, Acc=%.3f\n",
            best_youden$Threshold, best_youden$Recall, best_youden$Specificity,
            best_youden$F1, best_youden$Accuracy))

# Metrics table  + recommendations
summary_metrics <- bind_rows(
  eval_threshold(prob_test, y_test, 0.25)$Metrics,
  eval_threshold(prob_test, y_test, 0.50)$Metrics,
  eval_threshold(prob_test, y_test, 0.75)$Metrics,
  eval_threshold(prob_test, y_test, recommended$Threshold)$Metrics,
  eval_threshold(prob_test, y_test, best_youden$Threshold)$Metrics
)
summary_metrics$Label <- c("0.25", "0.50", "0.75", "screening", "youden")
cat("\nSummary metrics table (TEST):\n")
print(summary_metrics %>%
        select(Label, Threshold, Accuracy, Recall, Specificity, FPR, Precision, F1) %>%
        mutate(across(where(is.numeric), ~ round(.x, 4))))

# imbalance alternative - weighted GLM)
w_pos <- mean(y_train == 0) / mean(y_train == 1)  # upweight minority
# Since classes are nearly balanced, weights = 1; still show the pattern.
train_s$w <- ifelse(y_train == 1, w_pos, 1)
weighted_model <- glm(
  formula(final_model),
  data = train_s,
  family = binomial(),
  weights = w
)
cat("\n OPTIONAL - class-weighted GLM (same predictors) \n")
cat(sprintf("Weight for High-risk class: %.3f (Low-risk weight = 1)\n", w_pos))
cat("Weighted model AIC:", AIC(weighted_model),
    "| Unweighted AIC:", AIC(final_model), "\n")
cat("Use weights if the brief demands imbalance handling; with ratio ~1.2,\n")
cat("threshold tuning on the unweighted model is the cleaner primary solution.\n")

cat("Figures written to:", normalizePath(fig_dir), "\n")

