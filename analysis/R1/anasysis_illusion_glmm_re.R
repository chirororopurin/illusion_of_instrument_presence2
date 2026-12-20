library(lme4)
library(lmerTest)
library(tidyverse)
library(emmeans)

# ============================================================
# 1. データの読み込み
# ============================================================

df_long <- read.csv(
  "・・・/illusion_long.csv",
  stringsAsFactors = FALSE
)

# ============================================================
# 2. データの前処理
# ============================================================

df_long$ID <- factor(df_long$ID)

df_long$Timing <- factor(
  df_long$Timing,
  levels = c("correct", "incorrect")
)

df_long$Gesture <- factor(
  df_long$Gesture,
  levels = c("drum", "slide")
)

df_long$Sound <- factor(
  df_long$Sound,
  levels = c("environment", "instrumental")
)

# データの確認

stopifnot(
  nrow(df_long) == 568,
  n_distinct(df_long$ID) == 71,
  all(complete.cases(df_long)),
  all(df_long$Illusion %in% c(0, 1)),
  all(table(df_long$ID) == 8),
  all(table(
    df_long$ID,
    df_long$Timing,
    df_long$Gesture,
    df_long$Sound
  ) == 1)
)

cat("\nNumber of participants:\n")
print(n_distinct(df_long$ID))

cat("\nNumber of observations:\n")
print(nrow(df_long))


# ============================================================
# 3. 当初の要因別GLMM
# ============================================================

model_timing <- glmer(
  Illusion ~ Timing + (1 | ID),
  data = df_long,
  family = binomial(link = "logit")
)

model_gesture <- glmer(
  Illusion ~ Gesture + (1 | ID),
  data = df_long,
  family = binomial(link = "logit")
)

model_sound <- glmer(
  Illusion ~ Sound + (1 | ID),
  data = df_long,
  family = binomial(link = "logit")
)


# ============================================================
# 4. 要因別GLMMの結果を抽出
# ============================================================

extract_single_factor <- function(model, term, factor_name) {

  coef_table <- summary(model)$coefficients

  estimate <- coef_table[term, "Estimate"]
  se <- coef_table[term, "Std. Error"]

  data.frame(
    Factor = factor_name,
    Estimate = estimate,
    SE = se,
    Z = coef_table[term, "z value"],
    P_raw = coef_table[term, "Pr(>|z|)"],
    OR = exp(estimate),
    CI_lower = exp(estimate - 1.96 * se),
    CI_upper = exp(estimate + 1.96 * se)
  )
}

single_factor_results <- bind_rows(

  extract_single_factor(
    model_timing,
    "Timingincorrect",
    "Temporal Synchrony"
  ),

  extract_single_factor(
    model_gesture,
    "Gestureslide",
    "Action Type"
  ),

  extract_single_factor(
    model_sound,
    "Soundinstrumental",
    "Sound Type"
  )
)

# 3つの検定に対するHolm補正

single_factor_results$P_Holm <- p.adjust(
  single_factor_results$P_raw,
  method = "holm"
)

cat("\n========================================\n")
cat("Single-Factor GLMM Results\n")
cat("========================================\n")

print(single_factor_results, digits = 6)


# ============================================================
# 5. 3要因GLMM
# ============================================================

model_full <- glmer(
  Illusion ~ Timing * Gesture * Sound + (1 | ID),
  data = df_long,
  family = binomial(link = "logit")
)

cat("\n========================================\n")
cat("Full Factorial GLMM Results\n")
cat("========================================\n")

print(summary(model_full))

cat("\nSingular fit:\n")
print(isSingular(model_full))


# ============================================================
# 6. 推定周辺平均（Estimated Marginal Means）
# ============================================================

emm_timing <- emmeans(
  model_full,
  ~ Timing,
  weights = "equal"
)

emm_gesture <- emmeans(
  model_full,
  ~ Gesture,
  weights = "equal"
)

emm_sound <- emmeans(
  model_full,
  ~ Sound,
  weights = "equal"
)

cat("\n========================================\n")
cat("Estimated Marginal Means\n")
cat("========================================\n")

print(summary(emm_timing, type = "response"))
print(summary(emm_gesture, type = "response"))
print(summary(emm_sound, type = "response"))


# ============================================================
# 7. 推定周辺平均に基づく各要因の比較
# ============================================================

contrast_timing <- contrast(
  emm_timing,
  method = "revpairwise",
  adjust = "none"
)

contrast_gesture <- contrast(
  emm_gesture,
  method = "revpairwise",
  adjust = "none"
)

contrast_sound <- contrast(
  emm_sound,
  method = "revpairwise",
  adjust = "none"
)


# ============================================================
# 8. 比較結果を抽出
# ============================================================

extract_contrast <- function(contrast_obj, factor_name) {

  result <- as.data.frame(
    summary(
      contrast_obj,
      infer = c(TRUE, TRUE),
      adjust = "none"
    )
  )

  data.frame(
    Factor = factor_name,
    Contrast = result$contrast,
    Estimate = result$estimate,
    SE = result$SE,
    Z = result$z.ratio,
    P_raw = result$p.value,
    OR = exp(result$estimate),
    CI_lower = exp(result$estimate - 1.96 * result$SE),
    CI_upper = exp(result$estimate + 1.96 * result$SE)
  )
}

marginal_results <- bind_rows(

  extract_contrast(
    contrast_timing,
    "Temporal Synchrony"
  ),

  extract_contrast(
    contrast_gesture,
    "Action Type"
  ),

  extract_contrast(
    contrast_sound,
    "Sound Type"
  )
)

# 3つの比較に対するHolm補正

marginal_results$P_Holm <- p.adjust(
  marginal_results$P_raw,
  method = "holm"
)

cat("\n========================================\n")
cat("Marginal Contrasts from Full GLMM\n")
cat("========================================\n")

print(marginal_results, digits = 6)


# ============================================================
# 9. 結果の保存
# ============================================================

dir.create(
  "results",
  showWarnings = FALSE
)

write.csv(
  single_factor_results,
  "results/single_factor_glmm_holm.csv",
  row.names = FALSE
)

write.csv(
  marginal_results,
  "results/full_glmm_marginal_contrasts_holm.csv",
  row.names = FALSE
)

capture.output(
  summary(model_full),
  file = "results/full_glmm_summary.txt"
)

cat("\nAnalysis completed.\n")

# ============================================================
# 10. Reviewer 1 - Results - Comment 3
# 交互作用の検定
# ============================================================

cat("\n========================================\n")
cat("Interaction Tests from Full GLMM\n")
cat("========================================\n")

# 他の要因の水準について均等に平均化した検定

joint_results <- as.data.frame(
  joint_tests(
    model_full,
    weights = "equal"
  )
)

print(joint_results)

# 交互作用のみを抽出

interaction_results <- joint_results[
  grepl(":", joint_results[["model term"]]),
]

# 4つの交互作用に対するHolm補正

interaction_results$P_Holm <- p.adjust(
  interaction_results$p.value,
  method = "holm"
)

cat("\nInteraction Tests with Holm Correction:\n")

print(interaction_results, digits = 6)


# ============================================================
# 11. Action Type × Sound Type
# 推定周辺平均
# ============================================================

emm_gesture_sound <- emmeans(
  model_full,
  ~ Gesture * Sound,
  weights = "equal"
)

cat("\n========================================\n")
cat("Estimated Marginal Means:\n")
cat("Action Type x Sound Type\n")
cat("========================================\n")

emm_gesture_sound_results <- as.data.frame(
  summary(
    emm_gesture_sound,
    type = "response"
  )
)

print(emm_gesture_sound_results)


# ============================================================
# 12. 4条件間の事後比較
# ============================================================

posthoc_gesture_sound <- pairs(
  emm_gesture_sound,
  adjust = "none"
)

posthoc_results <- as.data.frame(
  summary(
    posthoc_gesture_sound,
    infer = c(TRUE, TRUE),
    type = "link",
    adjust = "none"
  )
)

# オッズ比と95%信頼区間

posthoc_results$OR <- exp(
  posthoc_results$estimate
)

posthoc_results$CI_lower <- exp(
  posthoc_results$estimate -
    1.96 * posthoc_results$SE
)

posthoc_results$CI_upper <- exp(
  posthoc_results$estimate +
    1.96 * posthoc_results$SE
)

# 6つの比較に対するHolm補正

posthoc_results$P_Holm <- p.adjust(
  posthoc_results$p.value,
  method = "holm"
)

cat("\n========================================\n")
cat("Post-hoc Pairwise Comparisons:\n")
cat("Action Type x Sound Type\n")
cat("========================================\n")

print(posthoc_results, digits = 6)


# ============================================================
# 13. 分析結果の保存
# ============================================================

write.csv(
  joint_results,
  "results/full_glmm_joint_tests.csv",
  row.names = FALSE
)

write.csv(
  interaction_results,
  "results/full_glmm_interaction_tests_holm.csv",
  row.names = FALSE
)

write.csv(
  emm_gesture_sound_results,
  "results/emm_gesture_sound.csv",
  row.names = FALSE
)

write.csv(
  posthoc_results,
  "results/posthoc_gesture_sound_holm.csv",
  row.names = FALSE
)

cat("\nComment 3 analysis completed.\n")

cat("\nExact post-hoc p-values:\n")

print(
  data.frame(
    Contrast = posthoc_results$contrast,
    P_raw = formatC(
      posthoc_results$p.value,
      format = "e",
      digits = 6
    ),
    P_Holm = formatC(
      posthoc_results$P_Holm,
      format = "e",
      digits = 6
    )
  ),
  row.names = FALSE
)
