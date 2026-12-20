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

# ============================================================
# 14. Reviewer 1 - Results - Comment 4
# 記述統計量のためのデータ準備
# ============================================================

options(width = 200)

dir.create("results", showWarnings = FALSE)

df_desc <- df_long %>%
  mutate(

    # ファイル名と論文中の刺激IDの対応
    Stimulus = case_when(
      Video == "output_with_sound_A_1_1" ~ "A-1",
      Video == "output_with_sound_A_1_2" ~ "A-2",
      Video == "output_with_sound_A_1_4" ~ "A-3",
      Video == "output_with_sound_A_1_3" ~ "A-4",

      Video == "output_with_sound_B_1_1" ~ "B-1",
      Video == "output_with_sound_B_1_3" ~ "B-2",
      Video == "output_with_sound_B_1_4" ~ "B-3",
      Video == "output_with_sound_B_1_2" ~ "B-4"
    ),

    Stimulus = factor(
      Stimulus,
      levels = c(
        "A-1", "A-2", "A-3", "A-4",
        "B-1", "B-2", "B-3", "B-4"
      )
    ),

    Action_Type = factor(
      Gesture,
      levels = c("drum", "slide"),
      labels = c("Drumming", "Sliding")
    ),

    Temporal_Synchrony = factor(
      Timing,
      levels = c("correct", "incorrect"),
      labels = c("Synchronous", "Asynchronous")
    ),

    Sound_Type = factor(
      Sound,
      levels = c("environment", "instrumental"),
      labels = c("Environmental", "Instrumental")
    )
  )


# ------------------------------------------------------------
# データの妥当性確認
# ------------------------------------------------------------

stopifnot(
  nrow(df_desc) == 568,
  n_distinct(df_desc$ID) == 71,
  !anyNA(df_desc$Stimulus),
  !anyNA(df_desc$Action_Type),
  !anyNA(df_desc$Temporal_Synchrony),
  !anyNA(df_desc$Sound_Type),
  all(df_desc$Illusion %in% c(0, 1)),
  all(table(df_desc$Stimulus) == 71),
  all(table(df_desc$ID, df_desc$Stimulus) == 1)
)


# ------------------------------------------------------------
# 刺激IDと実験条件の対応関係を確認
# ------------------------------------------------------------

expected_conditions <- data.frame(

  Stimulus = c(
    "A-1", "A-2", "A-3", "A-4",
    "B-1", "B-2", "B-3", "B-4"
  ),

  Action_Type = c(
    rep("Drumming", 4),
    rep("Sliding", 4)
  ),

  Temporal_Synchrony = rep(
    c(
      "Synchronous",
      "Asynchronous",
      "Synchronous",
      "Asynchronous"
    ),
    2
  ),

  Sound_Type = rep(
    c(
      "Instrumental",
      "Instrumental",
      "Environmental",
      "Environmental"
    ),
    2
  )
)

actual_conditions <- df_desc %>%
  distinct(
    Stimulus,
    Action_Type,
    Temporal_Synchrony,
    Sound_Type
  ) %>%
  mutate(across(everything(), as.character)) %>%
  arrange(Stimulus)

stopifnot(
  nrow(actual_conditions) == 8,
  nrow(
    anti_join(
      actual_conditions,
      expected_conditions,
      by = c(
        "Stimulus",
        "Action_Type",
        "Temporal_Synchrony",
        "Sound_Type"
      )
    )
  ) == 0
)

cat("\n========================================\n")
cat("Stimulus Condition Validation\n")
cat("========================================\n")

print(
  as.data.frame(actual_conditions),
  row.names = FALSE
)

cat("\nAll stimulus conditions are correct.\n")


# ============================================================
# 15. 全体の記述統計量
# ============================================================

desc_overall <- df_desc %>%
  summarise(
    Participants = n_distinct(ID),
    N = n(),
    Yes = sum(Illusion == 1),
    No = sum(Illusion == 0),
    Illusion_Rate = mean(Illusion) * 100
  )

cat("\n========================================\n")
cat("Overall Descriptive Statistics\n")
cat("========================================\n")

print(
  as.data.frame(desc_overall),
  row.names = FALSE,
  digits = 5
)


# ============================================================
# 16. 8条件別の記述統計量
# ============================================================

desc_stimuli <- df_desc %>%
  group_by(
    Stimulus,
    Action_Type,
    Temporal_Synchrony,
    Sound_Type
  ) %>%
  summarise(
    N = n(),
    Yes = sum(Illusion == 1),
    No = sum(Illusion == 0),
    Illusion_Rate = mean(Illusion) * 100,
    .groups = "drop"
  ) %>%
  arrange(Stimulus)

stopifnot(
  nrow(desc_stimuli) == 8,
  all(desc_stimuli$N == 71),
  sum(desc_stimuli$N) == 568
)

cat("\n========================================\n")
cat("Descriptive Statistics: Eight Stimuli\n")
cat("========================================\n")

print(
  as.data.frame(desc_stimuli),
  row.names = FALSE,
  digits = 5
)


# ============================================================
# 17. 実験要因別の記述統計量
# ============================================================

summarise_factor <- function(
    data,
    variable,
    factor_name
) {

  data %>%
    group_by(Level = .data[[variable]]) %>%
    summarise(
      N = n(),
      Yes = sum(Illusion == 1),
      No = sum(Illusion == 0),
      Illusion_Rate = mean(Illusion) * 100,
      .groups = "drop"
    ) %>%
    mutate(
      Factor = factor_name,
      Level = as.character(Level)
    ) %>%
    select(
      Factor,
      Level,
      N,
      Yes,
      No,
      Illusion_Rate
    )
}


desc_factors <- bind_rows(

  summarise_factor(
    df_desc,
    "Temporal_Synchrony",
    "Temporal Synchrony"
  ),

  summarise_factor(
    df_desc,
    "Action_Type",
    "Action Type"
  ),

  summarise_factor(
    df_desc,
    "Sound_Type",
    "Sound Type"
  )
)

stopifnot(
  nrow(desc_factors) == 6,
  all(desc_factors$N == 284)
)

cat("\n========================================\n")
cat("Descriptive Statistics: Experimental Factors\n")
cat("========================================\n")

print(
  as.data.frame(desc_factors),
  row.names = FALSE,
  digits = 5
)


# ============================================================
# 18. 実測発生率の差（percentage points）
# ============================================================

get_rate <- function(
    factor_name,
    level_name
) {

  result <- desc_factors %>%
    filter(
      Factor == factor_name,
      Level == level_name
    ) %>%
    pull(Illusion_Rate)

  stopifnot(length(result) == 1)

  result
}


desc_differences <- data.frame(

  Factor = c(
    "Temporal Synchrony",
    "Action Type",
    "Sound Type"
  ),

  Contrast = c(
    "Synchronous - Asynchronous",
    "Sliding - Drumming",
    "Instrumental - Environmental"
  ),

  Difference_pp = c(

    get_rate(
      "Temporal Synchrony",
      "Synchronous"
    ) -
      get_rate(
        "Temporal Synchrony",
        "Asynchronous"
      ),

    get_rate(
      "Action Type",
      "Sliding"
    ) -
      get_rate(
        "Action Type",
        "Drumming"
      ),

    get_rate(
      "Sound Type",
      "Instrumental"
    ) -
      get_rate(
        "Sound Type",
        "Environmental"
      )
  )
)

cat("\n========================================\n")
cat("Observed Differences in Percentage Points\n")
cat("========================================\n")

print(
  desc_differences,
  row.names = FALSE,
  digits = 5
)


# ============================================================
# 19. 動作の種類 × 音の種類別の記述統計量
# ============================================================

desc_gesture_sound <- df_desc %>%
  group_by(
    Action_Type,
    Sound_Type
  ) %>%
  summarise(
    N = n(),
    Yes = sum(Illusion == 1),
    No = sum(Illusion == 0),
    Illusion_Rate = mean(Illusion) * 100,
    .groups = "drop"
  ) %>%
  arrange(
    Sound_Type,
    Action_Type
  )

stopifnot(
  nrow(desc_gesture_sound) == 4,
  all(desc_gesture_sound$N == 142)
)

cat("\n========================================\n")
cat("Descriptive Statistics: Action Type x Sound Type\n")
cat("========================================\n")

print(
  as.data.frame(desc_gesture_sound),
  row.names = FALSE,
  digits = 5
)


# ============================================================
# 20. 8条件別の95%信頼区間（Wilson法）
# ============================================================

wilson_ci <- function(
    yes,
    n,
    level = 0.95
) {

  p <- yes / n

  z <- qnorm(
    1 - (1 - level) / 2
  )

  denominator <- 1 + z^2 / n

  center <- (
    p + z^2 / (2 * n)
  ) / denominator

  half_width <- (
    z * sqrt(
      p * (1 - p) / n +
        z^2 / (4 * n^2)
    )
  ) / denominator

  data.frame(

    CI_lower = pmax(
      0,
      center - half_width
    ) * 100,

    CI_upper = pmin(
      1,
      center + half_width
    ) * 100
  )
}


desc_stimuli <- bind_cols(

  desc_stimuli,

  wilson_ci(
    desc_stimuli$Yes,
    desc_stimuli$N
  )
)

cat("\n========================================\n")
cat("Eight Stimuli with 95% Wilson Confidence Intervals\n")
cat("========================================\n")

print(
  as.data.frame(desc_stimuli),
  row.names = FALSE,
  digits = 5
)


# ============================================================
# 21. グラフ1：8条件の錯覚発生率
# ============================================================

dodge <- position_dodge(width = 0.8)

p_stimuli <- ggplot(

  desc_stimuli,

  aes(
    x = Sound_Type,
    y = Illusion_Rate,
    fill = Temporal_Synchrony
  )

) +

  geom_col(
    position = dodge,
    width = 0.7,
    color = "black",
    linewidth = 0.3
  ) +

  geom_errorbar(
    aes(
      ymin = CI_lower,
      ymax = CI_upper
    ),
    position = dodge,
    width = 0.15,
    linewidth = 0.5
  ) +

  geom_text(
    aes(
      label = sprintf(
        "%.1f%%",
        Illusion_Rate
      ),
      y = CI_upper + 3
    ),
    position = dodge,
    size = 3.5
  ) +

  facet_wrap(
    ~ Action_Type,
    nrow = 1
  ) +

  scale_fill_manual(
    values = c(
      "Synchronous" = "#4477AA",
      "Asynchronous" = "#EEAA55"
    )
  ) +

  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = expansion(
      mult = c(0, 0)
    )
  ) +

  coord_cartesian(
    ylim = c(0, 110),
    clip = "off"
  ) +

  labs(
    x = "Sound Type",
    y = "Observed Illusion Rate (%)",
    fill = "Temporal Synchrony"
  ) +

  theme_classic(
    base_size = 12
  ) +

  theme(
    legend.position = "bottom",

    strip.background = element_blank(),

    strip.text = element_text(
      face = "bold"
    ),

    axis.text = element_text(
      color = "black"
    ),

    plot.margin = margin(
      10, 15, 10, 10
    )
  )


# ============================================================
# 22. グラフ2：動作の種類 × 音の種類
# ============================================================

p_interaction <- ggplot(

  desc_gesture_sound,

  aes(
    x = Sound_Type,
    y = Illusion_Rate,
    color = Action_Type,
    shape = Action_Type,
    linetype = Action_Type,
    group = Action_Type
  )

) +

  geom_line(
    linewidth = 0.9
  ) +

  geom_point(
    size = 3.5
  ) +

  scale_color_manual(
    values = c(
      "Drumming" = "#4477AA",
      "Sliding" = "#CC6677"
    )
  ) +

  scale_shape_manual(
    values = c(
      "Drumming" = 16,
      "Sliding" = 17
    )
  ) +

  scale_linetype_manual(
    values = c(
      "Drumming" = "solid",
      "Sliding" = "dashed"
    )
  ) +

  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = expansion(
      mult = c(0, 0.05)
    )
  ) +

  coord_cartesian(
    ylim = c(0, 100)
  ) +

  labs(
    x = "Sound Type",
    y = "Observed Illusion Rate (%)",
    color = "Action Type",
    shape = "Action Type",
    linetype = "Action Type"
  ) +

  theme_classic(
    base_size = 12
  ) +

  theme(
    legend.position = "bottom",

    axis.text = element_text(
      color = "black"
    )
  )


# ============================================================
# 23. 分析結果の保存
# ============================================================

# ------------------------------------------------------------
# CSVファイルの保存
# ------------------------------------------------------------

write.csv(
  actual_conditions,
  "results/stimulus_condition_validation.csv",
  row.names = FALSE
)

write.csv(
  desc_overall,
  "results/descriptive_overall.csv",
  row.names = FALSE
)

write.csv(
  desc_stimuli,
  "results/descriptive_eight_stimuli.csv",
  row.names = FALSE
)

write.csv(
  desc_factors,
  "results/descriptive_factors.csv",
  row.names = FALSE
)

write.csv(
  desc_differences,
  "results/descriptive_rate_differences.csv",
  row.names = FALSE
)

write.csv(
  desc_gesture_sound,
  "results/descriptive_gesture_sound.csv",
  row.names = FALSE
)


# ------------------------------------------------------------
# グラフ1の保存
# ------------------------------------------------------------

ggsave(
  filename = "results/observed_illusion_rates.pdf",
  plot = p_stimuli,
  width = 8,
  height = 4.5,
  units = "in",
  bg = "white"
)

ggsave(
  filename = "results/observed_illusion_rates.png",
  plot = p_stimuli,
  width = 8,
  height = 4.5,
  units = "in",
  dpi = 300,
  bg = "white"
)


# ------------------------------------------------------------
# グラフ2の保存
# ------------------------------------------------------------

ggsave(
  filename = "results/observed_interaction.pdf",
  plot = p_interaction,
  width = 5,
  height = 4.5,
  units = "in",
  bg = "white"
)

ggsave(
  filename = "results/observed_interaction.png",
  plot = p_interaction,
  width = 5,
  height = 4.5,
  units = "in",
  dpi = 300,
  bg = "white"
)


# ============================================================
# 24. 分析完了
# ============================================================

cat("\n========================================\n")
cat("Comment 4 analysis completed.\n")
cat("========================================\n")

cat("\nGenerated files:\n")

print(
  list.files(
    "results",
    pattern = "^(descriptive_|observed_|stimulus_condition)"
  )
)


# ============================================================
# 23. GLMM Model Diagnostics
# ============================================================

library(DHARMa)

cat("\n========================================\n")
cat("GLMM Model Diagnostics\n")
cat("========================================\n")

# 収束状況
cat("\nConvergence messages:\n")
print(model_full@optinfo$conv$lme4$messages)

# Singular fit
cat("\nSingular fit:\n")
print(isSingular(model_full))

# シミュレーションベースの残差
set.seed(42)

sim_residuals <- simulateResiduals(
  fittedModel = model_full,
  n = 1000
)

# 残差の一様性
cat("\nUniformity Test:\n")
print(testUniformity(sim_residuals))

# 過分散・過小分散
cat("\nDispersion Test:\n")
print(testDispersion(sim_residuals))

# 外れ値
cat("\nOutlier Test:\n")
print(testOutliers(sim_residuals))

# 診断図の保存
dir.create(
  "results",
  showWarnings = FALSE,
  recursive = TRUE
)

pdf(
  "results/glmm_diagnostics.pdf",
  width = 10,
  height = 5
)

plot(sim_residuals)

dev.off()

png(
  "results/glmm_diagnostics.png",
  width = 3000,
  height = 1500,
  res = 300
)

plot(sim_residuals)

dev.off()

cat("\nGLMM diagnostics completed.\n")
  # ============================================================
# 26. Random Slope Model Comparison
# ============================================================

cat("\n========================================\n")
cat("Random Slope Model Comparison\n")
cat("========================================\n")

# ------------------------------------------------------------
# ランダムスロープ用の数値変数
# ------------------------------------------------------------

df_slope <- df_long %>%
  mutate(
    Timing_c = ifelse(Timing == "correct", 0.5, -0.5),
    Gesture_c = ifelse(Gesture == "slide", 0.5, -0.5),
    Sound_c = ifelse(Sound == "instrumental", 0.5, -0.5)
  )

# ------------------------------------------------------------
# モデルの設定
# ------------------------------------------------------------

ctrl <- glmerControl(
  optimizer = "bobyqa",
  optCtrl = list(maxfun = 200000)
)

model_formulas <- list(

  Random_Intercept =
    Illusion ~ Timing * Gesture * Sound +
    (1 | ID),

  Timing_Slope =
    Illusion ~ Timing * Gesture * Sound +
    (1 + Timing_c || ID),

  Gesture_Slope =
    Illusion ~ Timing * Gesture * Sound +
    (1 + Gesture_c || ID),

  Sound_Slope =
    Illusion ~ Timing * Gesture * Sound +
    (1 + Sound_c || ID),

  All_Main_Effect_Slopes =
    Illusion ~ Timing * Gesture * Sound +
    (1 + Timing_c + Gesture_c + Sound_c || ID)
)

# ------------------------------------------------------------
# 各モデルの推定
# ------------------------------------------------------------

models <- lapply(
  model_formulas,
  function(f) {

    tryCatch(

      glmer(
        formula = f,
        data = df_slope,
        family = binomial(link = "logit"),
        control = ctrl
      ),

      error = function(e) {
        message(conditionMessage(e))
        return(NULL)
      }
    )
  }
)

# 推定に成功したモデル
valid_models <- models[
  !vapply(models, is.null, logical(1))
]

# ------------------------------------------------------------
# モデルの比較
# ------------------------------------------------------------

model_comparison <- bind_rows(

  lapply(
    names(valid_models),
    function(model_name) {

      m <- valid_models[[model_name]]

      conv_messages <- m@optinfo$conv$lme4$messages

      opt_code <- m@optinfo$conv$opt

      data.frame(
        Model = model_name,
        N = nobs(m),
        Parameters = attr(logLik(m), "df"),
        AIC = AIC(m),
        BIC = BIC(m),
        LogLik = as.numeric(logLik(m)),
        Singular = isSingular(m),
        Convergence = ifelse(
          is.null(conv_messages) &&
            isTRUE(opt_code == 0),
          "OK",
          "Warning"
        )
      )
    }
  )
)

model_comparison <- model_comparison %>%
  mutate(
    Delta_AIC = AIC - min(AIC)
  ) %>%
  arrange(AIC)

cat("\nModel Comparison:\n")

print(
  as.data.frame(model_comparison),
  row.names = FALSE,
  digits = 6
)

# ------------------------------------------------------------
# ランダム効果の分散
# ------------------------------------------------------------

cat("\nRandom Effect Variances:\n")

for (model_name in names(valid_models)) {

  cat("\n----------------------------------------\n")
  cat(model_name, "\n")
  cat("----------------------------------------\n")

  print(
    VarCorr(valid_models[[model_name]])
  )
}

# ------------------------------------------------------------
# 各モデルの固定効果
# ------------------------------------------------------------

fixed_effect_comparison <- bind_rows(

  lapply(
    names(valid_models),
    function(model_name) {

      m <- valid_models[[model_name]]

      coefs <- as.data.frame(
        coef(summary(m))
      )

      coefs$Term <- rownames(coefs)
      coefs$Model <- model_name

      rownames(coefs) <- NULL

      coefs
    }
  )
)

cat("\nFixed Effect Comparison:\n")

print(
  as.data.frame(fixed_effect_comparison),
  row.names = FALSE,
  digits = 6
)

# ------------------------------------------------------------
# 推定周辺平均に基づく主要3要因の比較
# ------------------------------------------------------------

marginal_comparison <- bind_rows(

  lapply(
    names(valid_models),
    function(model_name) {

      m <- valid_models[[model_name]]

      factor_names <- c(
        "Timing",
        "Gesture",
        "Sound"
      )

      result <- bind_rows(

        lapply(
          factor_names,
          function(factor_name) {

            emm <- emmeans(
              m,
              specs = as.formula(
                paste("~", factor_name)
              ),
              weights = "equal"
            )

            res <- as.data.frame(
              summary(
                contrast(
                  emm,
                  method = "revpairwise",
                  adjust = "none"
                )
              )
            )

            data.frame(
              Model = model_name,
              Factor = factor_name,
              Contrast = res$contrast,
              Estimate = res$estimate,
              SE = res$SE,
              OR = exp(res$estimate),
              P_raw = res$p.value
            )
          }
        )
      )

      result$P_Holm <- p.adjust(
        result$P_raw,
        method = "holm"
      )

      result
    }
  )
)

cat("\nMarginal Effect Comparison:\n")

print(
  as.data.frame(marginal_comparison),
  row.names = FALSE,
  digits = 6
)

# ------------------------------------------------------------
# 交互作用の比較
# ------------------------------------------------------------

interaction_comparison <- bind_rows(

  lapply(
    names(valid_models),
    function(model_name) {

      m <- valid_models[[model_name]]

      jt <- as.data.frame(
        joint_tests(
          m,
          weights = "equal"
        )
      )

      jt <- jt[
        grepl(":", jt[["model term"]]),
        ,
        drop = FALSE
      ]

      jt$Model <- model_name

      jt$P_Holm <- p.adjust(
        jt$p.value,
        method = "holm"
      )

      jt
    }
  )
)

cat("\nInteraction Comparison:\n")

print(
  as.data.frame(interaction_comparison),
  row.names = FALSE,
  digits = 6
)

# ------------------------------------------------------------
# 結果の保存
# ------------------------------------------------------------

write.csv(
  model_comparison,
  "results/random_slope_model_comparison.csv",
  row.names = FALSE
)

write.csv(
  fixed_effect_comparison,
  "results/random_slope_fixed_effects.csv",
  row.names = FALSE
)

write.csv(
  marginal_comparison,
  "results/random_slope_marginal_effects.csv",
  row.names = FALSE
)

write.csv(
  interaction_comparison,
  "results/random_slope_interactions.csv",
  row.names = FALSE
)

cat("\nRandom slope analysis completed.\n")





# ============================================================
# 27. Sound Random Slope Model: Final Validation
# ============================================================

cat("\n========================================\n")
cat("Sound Random Slope Model: Final Validation\n")
cat("========================================\n")

model_sound_slope <- valid_models[["Sound_Slope"]]

stopifnot(
  !is.null(model_sound_slope),
  !isSingular(model_sound_slope),
  is.null(model_sound_slope@optinfo$conv$lme4$messages),
  isTRUE(model_sound_slope@optinfo$conv$opt == 0)
)

# ------------------------------------------------------------
# 1. Model Summary
# ------------------------------------------------------------

cat("\nSound Slope Model Summary:\n")
print(summary(model_sound_slope))

# ------------------------------------------------------------
# 2. DHARMa Diagnostics
# ------------------------------------------------------------

library(DHARMa)

set.seed(42)

sound_residuals <- simulateResiduals(
  fittedModel = model_sound_slope,
  n = 1000,
  seed = 42
)

cat("\nUniformity Test:\n")
print(testUniformity(sound_residuals))

cat("\nDispersion Test:\n")
print(testDispersion(sound_residuals))

cat("\nOutlier Test:\n")
print(testOutliers(sound_residuals))

# 8つの実験条件ごとの残差診断

condition_factor <- interaction(
  df_slope$Gesture,
  df_slope$Timing,
  df_slope$Sound,
  drop = TRUE
)

cat("\nResidual Tests by Experimental Condition:\n")

condition_test <- testCategorical(
  sound_residuals,
  catPred = condition_factor,
  plot = FALSE
)

print(condition_test)

# 診断図の保存

png(
  "results/sound_slope_diagnostics.png",
  width = 1800,
  height = 900,
  res = 150
)

plot(sound_residuals)

dev.off()

pdf(
  "results/sound_slope_diagnostics.pdf",
  width = 12,
  height = 6
)

plot(sound_residuals)

dev.off()

# 条件別診断図

png(
  "results/sound_slope_condition_diagnostics.png",
  width = 1800,
  height = 1000,
  res = 150
)

testCategorical(
  sound_residuals,
  catPred = condition_factor,
  plot = TRUE
)

dev.off()

# ------------------------------------------------------------
# 3. Estimated Marginal Means and Contrasts
# ------------------------------------------------------------

factor_names <- c(
  "Timing",
  "Gesture",
  "Sound"
)

sound_slope_marginal <- bind_rows(

  lapply(
    factor_names,
    function(factor_name) {

      emm <- emmeans(
        model_sound_slope,
        specs = as.formula(
          paste("~", factor_name)
        ),
        weights = "equal"
      )

      cat("\nEstimated Marginal Means:", factor_name, "\n")

      print(
        summary(emm, type = "response")
      )

      res <- as.data.frame(
        summary(
          contrast(
            emm,
            method = "revpairwise",
            adjust = "none"
          ),
          infer = c(TRUE, TRUE),
          type = "link"
        )
      )

      data.frame(
        Factor = factor_name,
        Contrast = res$contrast,
        Estimate = res$estimate,
        SE = res$SE,
        Z = res$z.ratio,
        OR = exp(res$estimate),
        CI_lower = exp(
          res$estimate - 1.96 * res$SE
        ),
        CI_upper = exp(
          res$estimate + 1.96 * res$SE
        ),
        P_raw = res$p.value
      )
    }
  )
)

sound_slope_marginal$P_Holm <- p.adjust(
  sound_slope_marginal$P_raw,
  method = "holm"
)

cat("\nMarginal Contrasts with Holm Correction:\n")

print(
  as.data.frame(sound_slope_marginal),
  row.names = FALSE,
  digits = 6
)

# ------------------------------------------------------------
# 4. Action Type x Sound Type
# ------------------------------------------------------------

emm_sound_slope_interaction <- emmeans(
  model_sound_slope,
  ~ Gesture * Sound,
  weights = "equal"
)

emm_sound_slope_results <- as.data.frame(
  summary(
    emm_sound_slope_interaction,
    type = "response"
  )
)

cat("\nEstimated Marginal Means: Action Type x Sound Type\n")

print(emm_sound_slope_results)

# ------------------------------------------------------------
# 5. Post-hoc Pairwise Comparisons
# ------------------------------------------------------------

sound_slope_posthoc <- as.data.frame(
  summary(
    pairs(
      emm_sound_slope_interaction,
      adjust = "none"
    ),
    infer = c(TRUE, TRUE),
    type = "link"
  )
)

sound_slope_posthoc$OR <- exp(
  sound_slope_posthoc$estimate
)

sound_slope_posthoc$CI_lower <- exp(
  sound_slope_posthoc$estimate -
    1.96 * sound_slope_posthoc$SE
)

sound_slope_posthoc$CI_upper <- exp(
  sound_slope_posthoc$estimate +
    1.96 * sound_slope_posthoc$SE
)

sound_slope_posthoc$P_Holm <- p.adjust(
  sound_slope_posthoc$p.value,
  method = "holm"
)

cat("\nPost-hoc Comparisons with Holm Correction:\n")

print(
  sound_slope_posthoc,
  digits = 6
)

cat("\nExact Post-hoc P-values:\n")

print(
  data.frame(
    Contrast = sound_slope_posthoc$contrast,
    P_raw = formatC(
      sound_slope_posthoc$p.value,
      format = "e",
      digits = 6
    ),
    P_Holm = formatC(
      sound_slope_posthoc$P_Holm,
      format = "e",
      digits = 6
    )
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 6. Save Results
# ------------------------------------------------------------

write.csv(
  sound_slope_marginal,
  "results/sound_slope_marginal_contrasts.csv",
  row.names = FALSE
)

write.csv(
  emm_sound_slope_results,
  "results/sound_slope_emm_gesture_sound.csv",
  row.names = FALSE
)

write.csv(
  sound_slope_posthoc,
  "results/sound_slope_posthoc_holm.csv",
  row.names = FALSE
)

cat("\nSound slope model validation completed.\n")
