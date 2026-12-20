library(lme4)
library(tidyverse)
library(emmeans)
library(DHARMa)

options(width = 200)
options(scipen = 0)

# 固定効果のコーディングを明示
options(
  contrasts = c(
    "contr.treatment",
    "contr.poly"
  )
)

# ============================================================
# 1. 基本設定
# ============================================================

INPUT_FILE <- "illusion_long.csv"
OUTPUT_DIR <- "results_R1"

dir.create(
  OUTPUT_DIR,
  showWarnings = FALSE,
  recursive = TRUE
)

# CSV保存用関数

save_csv <- function(data, filename) {
  write.csv(
    data,
    file.path(OUTPUT_DIR, filename),
    row.names = FALSE
  )
}

# 結果表示用関数

show_results <- function(title, data) {

  cat("\n========================================\n")
  cat(title, "\n")
  cat("========================================\n")

  print(
    as.data.frame(data),
    row.names = FALSE,
    digits = 6
  )
}

# ============================================================
# 2. データの読み込みと前処理
# ============================================================

df_long <- read.csv(
  INPUT_FILE,
  stringsAsFactors = FALSE
)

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

# ------------------------------------------------------------
# データの妥当性確認
# ------------------------------------------------------------

stopifnot(
  nrow(df_long) == 568,
  n_distinct(df_long$ID) == 71,
  all(complete.cases(df_long)),
  all(df_long$Illusion %in% c(0, 1)),
  all(table(df_long$ID) == 8),
  all(
    table(
      df_long$ID,
      df_long$Timing,
      df_long$Gesture,
      df_long$Sound
    ) == 1
  )
)

cat("\n========================================\n")
cat("Data Validation\n")
cat("========================================\n")

cat(
  "Number of participants:",
  n_distinct(df_long$ID), "\n"
)

cat(
  "Number of observations:",
  nrow(df_long), "\n"
)

cat("All data validation checks passed.\n")

# ============================================================
# 3. Reviewer 1 - Comment 2
# 元の単一要因GLMM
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

# ------------------------------------------------------------
# 単一要因GLMMの結果抽出
# ------------------------------------------------------------

extract_single_factor <- function(
    model,
    term,
    factor_name,
    contrast_name
) {

  coef_table <- summary(model)$coefficients

  estimate <- coef_table[term, "Estimate"]
  se <- coef_table[term, "Std. Error"]

  data.frame(
    Factor = factor_name,
    Contrast = contrast_name,
    N = nobs(model),
    Estimate = estimate,
    SE = se,
    Z = coef_table[term, "z value"],
    P_raw = coef_table[term, "Pr(>|z|)"],
    OR = exp(estimate),
    CI_lower = exp(estimate - qnorm(0.975) * se),
    CI_upper = exp(estimate + qnorm(0.975) * se)
  )
}

single_factor_results <- bind_rows(

  extract_single_factor(
    model_timing,
    "Timingincorrect",
    "Temporal Synchrony",
    "Asynchronous - Synchronous"
  ),

  extract_single_factor(
    model_gesture,
    "Gestureslide",
    "Action Type",
    "Sliding - Drumming"
  ),

  extract_single_factor(
    model_sound,
    "Soundinstrumental",
    "Sound Type",
    "Instrumental - Environmental"
  )
)

# 3つの検定に対するHolm補正

single_factor_results$P_Holm <- p.adjust(
  single_factor_results$P_raw,
  method = "holm"
)

show_results(
  "Single-Factor GLMM Results",
  single_factor_results
)

save_csv(
  single_factor_results,
  "single_factor_glmm_holm.csv"
)

# ============================================================
# 4. 元の3要因GLMM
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

# ------------------------------------------------------------
# 固定効果の結果を表として保存
# ------------------------------------------------------------

full_coef <- as.data.frame(
  coef(summary(model_full))
)

full_fixed_effects <- data.frame(
  Term = rownames(full_coef),
  Estimate = full_coef[["Estimate"]],
  SE = full_coef[["Std. Error"]],
  Z = full_coef[["z value"]],
  P_raw = full_coef[["Pr(>|z|)"]]
)

full_fixed_effects <- full_fixed_effects %>%
  mutate(
    OR = exp(Estimate),
    CI_lower = exp(
      Estimate - qnorm(0.975) * SE
    ),
    CI_upper = exp(
      Estimate + qnorm(0.975) * SE
    )
  )

save_csv(
  full_fixed_effects,
  "full_glmm_fixed_effects.csv"
)

capture.output(
  summary(model_full),
  file = file.path(
    OUTPUT_DIR,
    "full_glmm_summary.txt"
  )
)

save_csv(
  as.data.frame(VarCorr(model_full)),
  "full_glmm_random_effects.csv"
)

# ============================================================
# 5. 推定周辺平均（Estimated Marginal Means）
# ============================================================

# 他の要因の水準についてロジット尺度上で均等に平均化
# 確率尺度への逆変換は平均化の後に行う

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

# ------------------------------------------------------------
# 確率尺度の推定周辺平均を抽出
# ------------------------------------------------------------

extract_emm <- function(
    emm_obj,
    variable,
    factor_name,
    level_labels
) {

  result <- as.data.frame(
    summary(
      emm_obj,
      type = "response",
      infer = c(TRUE, FALSE),
      level = 0.95
    )
  )

  data.frame(
    Factor = factor_name,
    Level = unname(
      level_labels[
        as.character(result[[variable]])
      ]
    ),
    Probability = result$prob,
    SE = result$SE,
    CI_lower = result$asymp.LCL,
    CI_upper = result$asymp.UCL
  )
}

emm_results <- bind_rows(

  extract_emm(
    emm_timing,
    "Timing",
    "Temporal Synchrony",
    c(
      correct = "Synchronous",
      incorrect = "Asynchronous"
    )
  ),

  extract_emm(
    emm_gesture,
    "Gesture",
    "Action Type",
    c(
      drum = "Drumming",
      slide = "Sliding"
    )
  ),

  extract_emm(
    emm_sound,
    "Sound",
    "Sound Type",
    c(
      environment = "Environmental",
      instrumental = "Instrumental"
    )
  )
)

show_results(
  "Estimated Marginal Means",
  emm_results
)

save_csv(
  emm_results,
  "full_glmm_estimated_marginal_means.csv"
)

# ============================================================
# 6. 推定周辺平均に基づく3要因の比較
# ============================================================

extract_contrast <- function(
    contrast_obj,
    factor_name,
    contrast_name
) {

  result <- as.data.frame(
    summary(
      contrast_obj,
      infer = c(TRUE, TRUE),
      type = "link",
      adjust = "none",
      level = 0.95
    )
  )

  data.frame(
    Factor = factor_name,
    Contrast = contrast_name,
    Estimate = result$estimate,
    SE = result$SE,
    Z = result$z.ratio,
    P_raw = result$p.value,
    OR = exp(result$estimate),
    CI_lower = exp(result$asymp.LCL),
    CI_upper = exp(result$asymp.UCL)
  )
}

marginal_results <- bind_rows(

  extract_contrast(
    contrast(
      emm_timing,
      method = "revpairwise",
      adjust = "none"
    ),
    "Temporal Synchrony",
    "Asynchronous - Synchronous"
  ),

  extract_contrast(
    contrast(
      emm_gesture,
      method = "revpairwise",
      adjust = "none"
    ),
    "Action Type",
    "Sliding - Drumming"
  ),

  extract_contrast(
    contrast(
      emm_sound,
      method = "revpairwise",
      adjust = "none"
    ),
    "Sound Type",
    "Instrumental - Environmental"
  )
)

# 3つの周辺比較に対するHolm補正

marginal_results$P_Holm <- p.adjust(
  marginal_results$P_raw,
  method = "holm"
)

show_results(
  "Marginal Contrasts from Full GLMM",
  marginal_results
)

save_csv(
  marginal_results,
  "full_glmm_marginal_contrasts_holm.csv"
)

# ============================================================
# 7. Reviewer 1 - Comment 3
# 交互作用の検定
# ============================================================

joint_results <- as.data.frame(
  joint_tests(
    model_full,
    weights = "equal"
  )
)

show_results(
  "Joint Tests from Full GLMM",
  joint_results
)

# 4つの交互作用を抽出

interaction_results <- joint_results[
  grepl(
    ":",
    joint_results[["model term"]]
  ),
  ,
  drop = FALSE
]

stopifnot(
  nrow(interaction_results) == 4
)

# 4つの交互作用に対するHolm補正

interaction_results$P_Holm <- p.adjust(
  interaction_results$p.value,
  method = "holm"
)

show_results(
  "Interaction Tests with Holm Correction",
  interaction_results
)

save_csv(
  joint_results,
  "full_glmm_joint_tests.csv"
)

save_csv(
  interaction_results,
  "full_glmm_interaction_tests_holm.csv"
)

# ============================================================
# 8. Action Type × Sound Type
# 推定周辺平均
# ============================================================

# Temporal Synchronyの2水準について均等に平均化

emm_gesture_sound <- emmeans(
  model_full,
  ~ Gesture * Sound,
  weights = "equal"
)

emm_gesture_sound_results <- as.data.frame(
  summary(
    emm_gesture_sound,
    type = "response",
    infer = c(TRUE, FALSE),
    level = 0.95
  )
)

show_results(
  "Estimated Marginal Means: Action Type x Sound Type",
  emm_gesture_sound_results
)

save_csv(
  emm_gesture_sound_results,
  "emm_gesture_sound.csv"
)

# ============================================================
# 9. 4条件間の事後比較
# ============================================================

posthoc_gesture_sound <- pairs(
  emm_gesture_sound,
  adjust = "none"
)

posthoc_raw <- as.data.frame(
  summary(
    posthoc_gesture_sound,
    infer = c(TRUE, TRUE),
    type = "link",
    adjust = "none",
    level = 0.95
  )
)

posthoc_results <- data.frame(
  Contrast = posthoc_raw$contrast,
  Estimate = posthoc_raw$estimate,
  SE = posthoc_raw$SE,
  Z = posthoc_raw$z.ratio,
  P_raw = posthoc_raw$p.value,
  OR = exp(posthoc_raw$estimate),
  CI_lower = exp(posthoc_raw$asymp.LCL),
  CI_upper = exp(posthoc_raw$asymp.UCL)
)

stopifnot(
  nrow(posthoc_results) == 6
)

# 6通りの事後比較に対するHolm補正

posthoc_results$P_Holm <- p.adjust(
  posthoc_results$P_raw,
  method = "holm"
)

show_results(
  "Post-hoc Pairwise Comparisons with Holm Correction",
  posthoc_results
)

save_csv(
  posthoc_results,
  "posthoc_gesture_sound_holm.csv"
)

# ============================================================
# 10. Reviewer 1 - Comment 4
# 記述統計量のためのデータ準備
# ============================================================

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
      Video == "output_with_sound_B_1_2" ~ "B-4",

      TRUE ~ NA_character_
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

stopifnot(
  nrow(df_desc) == 568,
  n_distinct(df_desc$ID) == 71,
  !anyNA(df_desc$Stimulus),
  all(table(df_desc$Stimulus) == 71),
  all(table(df_desc$ID, df_desc$Stimulus) == 1)
)

# ------------------------------------------------------------
# 刺激IDと実験条件の対応確認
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
  mutate(
    across(everything(), as.character)
  ) %>%
  arrange(Stimulus)

stopifnot(
  nrow(actual_conditions) == 8,
  nrow(
    anti_join(
      actual_conditions,
      expected_conditions,
      by = names(expected_conditions)
    )
  ) == 0
)

show_results(
  "Stimulus Condition Validation",
  actual_conditions
)

save_csv(
  actual_conditions,
  "stimulus_condition_validation.csv"
)

# ============================================================
# 11. 記述統計量
# ============================================================

# 共通の集計関数

summarise_illusion <- function(data) {

  data %>%
    summarise(
      Participants = n_distinct(ID),
      N = n(),
      Yes = sum(Illusion == 1),
      No = sum(Illusion == 0),
      Illusion_Rate = mean(Illusion) * 100,
      .groups = "drop"
    )
}

# ------------------------------------------------------------
# 全体
# ------------------------------------------------------------

desc_overall <- summarise_illusion(df_desc)

show_results(
  "Overall Descriptive Statistics",
  desc_overall
)

# ------------------------------------------------------------
# 8条件別
# ------------------------------------------------------------

desc_stimuli <- df_desc %>%
  group_by(
    Stimulus,
    Action_Type,
    Temporal_Synchrony,
    Sound_Type
  ) %>%
  summarise_illusion() %>%
  arrange(Stimulus)

stopifnot(
  nrow(desc_stimuli) == 8,
  all(desc_stimuli$N == 71)
)

# ------------------------------------------------------------
# 実験要因別
# ------------------------------------------------------------

summarise_factor <- function(
    data,
    variable,
    factor_name
) {

  data %>%
    group_by(
      Level = .data[[variable]]
    ) %>%
    summarise_illusion() %>%
    mutate(
      Factor = factor_name,
      Level = as.character(Level)
    ) %>%
    select(
      Factor,
      Level,
      Participants,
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

show_results(
  "Descriptive Statistics: Experimental Factors",
  desc_factors
)

# ------------------------------------------------------------
# Action Type × Sound Type
# ------------------------------------------------------------

desc_gesture_sound <- df_desc %>%
  group_by(
    Action_Type,
    Sound_Type
  ) %>%
  summarise_illusion() %>%
  arrange(
    Sound_Type,
    Action_Type
  )

stopifnot(
  nrow(desc_gesture_sound) == 4,
  all(desc_gesture_sound$N == 142)
)

show_results(
  "Descriptive Statistics: Action Type x Sound Type",
  desc_gesture_sound
)

# ============================================================
# 12. 実測発生率の差（percentage points）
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

show_results(
  "Observed Differences in Percentage Points",
  desc_differences
)

# ============================================================
# 13. 8条件別の95%信頼区間（Wilson法）
# ============================================================

# 各条件は参加者1名につき1回答
# 複数条件を集約した反復測定データには
# 単純な二項分布のWilson CIを適用しない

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

show_results(
  "Eight Stimuli with 95% Wilson Confidence Intervals",
  desc_stimuli
)

# ------------------------------------------------------------
# 記述統計量の保存
# ------------------------------------------------------------

save_csv(
  desc_overall,
  "descriptive_overall.csv"
)

save_csv(
  desc_stimuli,
  "descriptive_eight_stimuli.csv"
)

save_csv(
  desc_factors,
  "descriptive_factors.csv"
)

save_csv(
  desc_differences,
  "descriptive_rate_differences.csv"
)

save_csv(
  desc_gesture_sound,
  "descriptive_gesture_sound.csv"
)

# ============================================================
# 14. グラフ1：8条件の錯覚発生率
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
# 15. グラフ2：Action Type × Sound Type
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

  geom_text(
    aes(
      label = sprintf(
        "%.1f%%",
        Illusion_Rate
      ),
      vjust = ifelse(
        Action_Type == "Sliding",
        -1.2,
        1.8
      )
    ),
    size = 3.5,
    show.legend = FALSE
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
    ),
    plot.margin = margin(
      10, 15, 10, 10
    )
  )

# ============================================================
# 16. グラフの保存
# ============================================================

save_plot <- function(
    plot,
    filename,
    width,
    height
) {

  ggsave(
    filename = file.path(
      OUTPUT_DIR,
      paste0(filename, ".pdf")
    ),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    bg = "white"
  )

  ggsave(
    filename = file.path(
      OUTPUT_DIR,
      paste0(filename, ".png")
    ),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = 300,
    bg = "white"
  )
}

save_plot(
  p_stimuli,
  "observed_illusion_rates",
  width = 8,
  height = 4.5
)

save_plot(
  p_interaction,
  "observed_interaction",
  width = 5,
  height = 4.5
)

# ============================================================
# 17. GLMMの収束状況・特異適合の確認
# ============================================================

all_models <- list(
  Single_Timing = model_timing,
  Single_Gesture = model_gesture,
  Single_Sound = model_sound,
  Full_Factorial = model_full
)

model_status <- bind_rows(

  lapply(
    names(all_models),
    function(model_name) {

      m <- all_models[[model_name]]

      conv_messages <- m@optinfo$conv$lme4$messages
      opt_code <- m@optinfo$conv$opt

      data.frame(
        Model = model_name,
        Participants = n_distinct(
          model.frame(m)$ID
        ),
        N = nobs(m),
        AIC = AIC(m),
        BIC = BIC(m),
        LogLik = as.numeric(logLik(m)),
        Singular = isSingular(m),
        Converged = (
          is.null(conv_messages) &&
            isTRUE(opt_code == 0)
        ),
        Convergence_Message = if (
          is.null(conv_messages)
        ) {
          "None"
        } else {
          paste(
            conv_messages,
            collapse = "; "
          )
        }
      )
    }
  )
)

show_results(
  "GLMM Convergence and Model Status",
  model_status
)

save_csv(
  model_status,
  "glmm_model_status.csv"
)

if (
  any(!model_status$Converged) ||
    any(model_status$Singular)
) {
  warning(
    "At least one GLMM requires further inspection."
  )
}

# ============================================================
# 18. DHARMaによるGLMMの残差診断
# ============================================================

# 主分析である3要因GLMMを診断する
# DHARMa 0.5.1を想定
# ランダム効果を条件付けたシミュレーション

sim_residuals <- simulateResiduals(
  fittedModel = model_full,
  n = 1000,
  seed = 42,
  simulateREs = "conditional"
)

# ------------------------------------------------------------
# 残差の一様性
# ------------------------------------------------------------

uniformity_test <- testUniformity(
  sim_residuals,
  plot = FALSE
)

# ------------------------------------------------------------
# 過分散・過小分散
# ------------------------------------------------------------

dispersion_test <- testDispersion(
  sim_residuals,
  plot = FALSE
)

# ------------------------------------------------------------
# 外れ値
# ------------------------------------------------------------

outlier_test <- testOutliers(
  sim_residuals,
  plot = FALSE
)

cat("\n========================================\n")
cat("DHARMa Residual Diagnostics\n")
cat("========================================\n")

print(uniformity_test)
print(dispersion_test)
print(outlier_test)

diagnostic_results <- data.frame(
  Test = c(
    "Uniformity",
    "Dispersion",
    "Outliers"
  ),

  Statistic = c(
    unname(uniformity_test$statistic),
    unname(dispersion_test$statistic),
    unname(outlier_test$statistic)
  ),

  P_value = c(
    uniformity_test$p.value,
    dispersion_test$p.value,
    outlier_test$p.value
  )
)

show_results(
  "Residual Diagnostic Test Summary",
  diagnostic_results
)

save_csv(
  diagnostic_results,
  "glmm_diagnostic_tests.csv"
)

# ============================================================
# 19. 8つの実験条件別の残差診断
# ============================================================

condition_factor <- interaction(
  df_long$Gesture,
  df_long$Timing,
  df_long$Sound,
  drop = TRUE
)

condition_test <- testCategorical(
  sim_residuals,
  catPred = condition_factor,
  plot = FALSE
)

cat("\n========================================\n")
cat("Residual Diagnostics by Experimental Condition\n")
cat("========================================\n")

print(condition_test)

condition_diagnostics <- data.frame(
  Condition = levels(condition_factor),

  P_raw = unname(
    condition_test$uniformity$p.value
  ),

  P_Holm = p.adjust(
    condition_test$uniformity$p.value,
    method = "holm"
  )
)

show_results(
  "Condition-specific Uniformity Tests",
  condition_diagnostics
)

save_csv(
  condition_diagnostics,
  "glmm_condition_diagnostic_tests.csv"
)

save_csv(
  as.data.frame(condition_test$homogeneity),
  "glmm_residual_homogeneity_test.csv"
)

# ============================================================
# 20. 診断図の保存
# ============================================================

# ------------------------------------------------------------
# 全体の診断図
# ------------------------------------------------------------

pdf(
  file.path(
    OUTPUT_DIR,
    "glmm_diagnostics.pdf"
  ),
  width = 10,
  height = 5
)

plot(sim_residuals)

dev.off()

png(
  file.path(
    OUTPUT_DIR,
    "glmm_diagnostics.png"
  ),
  width = 3000,
  height = 1500,
  res = 300
)

plot(sim_residuals)

dev.off()

# ------------------------------------------------------------
# 条件別の診断図
# ------------------------------------------------------------

pdf(
  file.path(
    OUTPUT_DIR,
    "glmm_condition_diagnostics.pdf"
  ),
  width = 12,
  height = 6
)

invisible(
  testCategorical(
    sim_residuals,
    catPred = condition_factor,
    plot = TRUE
  )
)

dev.off()

png(
  file.path(
    OUTPUT_DIR,
    "glmm_condition_diagnostics.png"
  ),
  width = 3600,
  height = 1800,
  res = 300
)

invisible(
  testCategorical(
    sim_residuals,
    catPred = condition_factor,
    plot = TRUE
  )
)

dev.off()

# ------------------------------------------------------------
# 診断結果の詳細をテキストで保存
# ------------------------------------------------------------

capture.output(

  cat("Full Factorial GLMM Diagnostics\n\n"),

  print(model_status),

  cat("\nUniformity Test\n"),
  print(uniformity_test),

  cat("\nDispersion Test\n"),
  print(dispersion_test),

  cat("\nOutlier Test\n"),
  print(outlier_test),

  cat("\nCondition-specific Tests\n"),
  print(condition_test),

  file = file.path(
    OUTPUT_DIR,
    "glmm_diagnostics_summary.txt"
  )
)

# ============================================================
# 21. モデル・実行環境の保存
# ============================================================

saveRDS(
  all_models,
  file.path(
    OUTPUT_DIR,
    "rq1_glmm_models.rds"
  )
)

capture.output(
  sessionInfo(),
  file = file.path(
    OUTPUT_DIR,
    "session_info.txt"
  )
)

# ============================================================
# 22. 分析完了
# ============================================================

cat("\n========================================\n")
cat("RQ1 Analysis Completed\n")
cat("========================================\n")

cat("\nPrimary model:\n")
print(formula(model_full))

cat(
  "\nNumber of participants:",
  n_distinct(df_long$ID),
  "\n"
)

cat(
  "Number of observations:",
  nrow(df_long),
  "\n"
)

cat("\nOutput directory:\n")
cat(OUTPUT_DIR, "\n")

cat("\nGenerated files:\n")

print(
  list.files(OUTPUT_DIR)
)
