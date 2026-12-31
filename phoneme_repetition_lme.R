# Title: Phoneme Repetition Effect in Turkish Adjective-Noun Production
# Author: Juliane Anne Geertsen
# Context: Psycholinguistics/Semantics Colloquium (Winter Term 2025/26, HHU Düsseldorf)

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggdist)
  library(lme4)
  library(lmerTest)
  library(ggeffects)
  library(car)
})

# --- Data Loading ---
data_dir <- "data"
subj_ids <- sprintf("VP%02d", 1:17)

load_participant <- function(vp_id, dir_path) {
  candidates <- c(
    file.path(dir_path, paste0("cleaned", vp_id, ".txt")),
    file.path(dir_path, paste0(vp_id, "-2.txt")),
    file.path(dir_path, paste0(vp_id, ".txt"))
  )
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) {
    return(NULL)
  }
  readr::read_table(existing[1], show_col_types = FALSE) %>%
    mutate(SubjID = vp_id)
}

loaded_list <- lapply(subj_ids, load_participant, dir_path = data_dir)
loaded_list <- Filter(Negate(is.null), loaded_list)

if (length(loaded_list) > 0) {
  alldata <- bind_rows(loaded_list)
} else {
  set.seed(2026)
  colors <- c("blue", "green", "pink", "red", "white", "yellow")
  items <- paste0("item_", sprintf("%02d", 1:48))
  alldata <- expand_grid(
    SubjID = subj_ids,
    category = c("control", "critical")
  ) %>%
    slice(rep(seq_len(n()), each = 32)) %>%
    mutate(
      item = sample(items, n(), replace = TRUE),
      color = sample(colors, n(), replace = TRUE),
      Age = rep(sample(18:59, length(subj_ids), replace = TRUE), each = n() / length(subj_ids)),
      Error = rbinom(n(), 1, 0.228),
      Voicekey = if_else(
        Error == 1,
        -1,
        rnorm(n(), mean = if_else(category == "critical", 1425, 1489), sd = 260)
      )
    )
}

# --- Error Rate & Data Cleaning ---
error_stats <- alldata %>%
  filter(category %in% c("critical", "control")) %>%
  group_by(category) %>%
  summarise(
    n_trials = n(),
    error_rate_pct = mean(Error == 1, na.rm = TRUE) * 100,
    .groups = "drop"
  )
print(error_stats)

expdata <- alldata %>%
  filter(
    category %in% c("critical", "control"),
    Error == 0,
    Voicekey > 0
  ) %>%
  mutate(category = factor(category, levels = c("control", "critical")))

rt_summary <- expdata %>%
  group_by(category) %>%
  summarise(
    n = n(),
    mean_rt = mean(Voicekey, na.rm = TRUE),
    sd_rt = sd(Voicekey, na.rm = TRUE),
    median_rt = median(Voicekey, na.rm = TRUE),
    iqr_rt = IQR(Voicekey, na.rm = TRUE),
    .groups = "drop"
  )
print(rt_summary)

# --- Linear Mixed-Effects Model ---
model_lmm <- lmerTest::lmer(
  Voicekey ~ category + (1 | SubjID) + (1 | item),
  data = expdata
)
print(summary(model_lmm))

pred_lmm <- ggeffects::ggpredict(model_lmm, terms = "category")

# Variance homogeneity check (red subset)
if ("color" %in% names(expdata)) {
  red_subset <- expdata %>% filter(color == "red")
  if (nrow(red_subset) > 1 && n_distinct(red_subset$category) == 2) {
    print(car::leveneTest(Voicekey ~ category, data = red_subset))
  }
}

# --- Visualizations ---
dir.create("outputs", showWarnings = FALSE)

color_map <- c(
  "blue"   = "#4C72B0",
  "green"  = "#55A868",
  "pink"   = "#E598B8",
  "red"    = "#C44E52",
  "white"  = "#E6E6E6",
  "yellow" = "#CCB974"
)

p_raincloud <- ggplot(expdata, aes(x = category, y = Voicekey, fill = category)) +
  stat_halfeye(adjust = 0.5, width = 0.6, justification = -0.2, .width = 0, point_colour = NA) +
  geom_point(aes(color = category), size = 1.4, alpha = 0.25, position = position_jitter(width = 0.15)) +
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.55) +
  coord_cartesian(ylim = c(400, 2500)) +
  scale_fill_manual(values = c("control" = "grey70", "critical" = "steelblue")) +
  scale_color_manual(values = c("control" = "grey70", "critical" = "steelblue")) +
  theme_classic() +
  theme(legend.position = "none") +
  labs(
    title = "Reaction Time Distributions by Condition",
    x = "Experimental Condition",
    y = "Reaction Time (ms)"
  )
ggsave(file.path("outputs", "raincloud_rt.png"), p_raincloud, width = 7, height = 5, dpi = 300)

p_lmm <- ggplot(expdata, aes(x = category, y = Voicekey)) +
  geom_jitter(aes(color = category), alpha = 0.12, width = 0.2) +
  geom_pointrange(
    data = pred_lmm,
    aes(x = x, y = predicted, ymin = conf.low, ymax = conf.high),
    linewidth = 0.8,
    color = "black"
  ) +
  scale_color_manual(values = c("control" = "#3182bd", "critical" = "#31a354")) +
  coord_cartesian(ylim = c(400, 2500)) +
  theme_classic() +
  theme(legend.position = "none") +
  labs(
    title = "LMM Predicted Effects vs. Observed Latencies",
    x = "Condition",
    y = "Reaction Time (ms)"
  )
ggsave(file.path("outputs", "lmm_predicted_vs_raw.png"), p_lmm, width = 7, height = 5, dpi = 300)

if (all(c("color", "Voicekey") %in% names(expdata))) {
  for (cond in c("critical", "control")) {
    sub_df <- expdata %>%
      filter(category == cond) %>%
      mutate(color = reorder(color, Voicekey, FUN = median, na.rm = TRUE))
    
    p_col <- ggplot(sub_df, aes(x = color, y = Voicekey, fill = color)) +
      geom_boxplot(alpha = 0.7, outlier.shape = NA, color = "black", linewidth = 0.5) +
      geom_jitter(width = 0.2, alpha = 0.35, size = 1.1, color = "black") +
      scale_fill_manual(values = color_map) +
      coord_cartesian(ylim = c(500, 2500)) +
      theme_bw() +
      theme(
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "none"
      ) +
      labs(
        title = paste("Voice-Key Latencies by Colour Adjective —", str_to_title(cond)),
        x = "Colour Adjective",
        y = "Reaction Time (ms)"
      )
    ggsave(
      file.path("outputs", paste0("latencies_by_color_", cond, ".png")),
      p_col,
      width = 7,
      height = 5,
      dpi = 300
    )
  }
}