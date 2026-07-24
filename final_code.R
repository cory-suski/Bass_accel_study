rm(list = ls())  # start with a clean slate

library(Matrix)
library(lme4)
library(lmerTest)
library(ggplot2)
library(remotes)
library(tidyverse)
library(car)
library(dplyr)
library(cowplot)
library(emmeans)
library(multcomp)   # provides the cld() generic that emmeans hooks into

find("tcrossprod")
detach("package:ConflicitingPackage", unload = TRUE)  # confirm this is a real package name in your environment

setwd("C:/Users/jcmoore/Box/F_202/Bass_Accel_Study/Analyses")
dat.cool <- read.csv(file.choose(),)
dat.warm <- read.csv(file.choose(),)
dat.warm$five_min_bins <- as.factor(dat.warm$five_min_bins)
dat.cool$five_min_bins <- as.factor(dat.cool$five_min_bins)

# ---- Rename Treatment groups per reviewer comments ----
dat.cool$Treatment <- dplyr::recode(dat.cool$Treatment,
                                     "Angling" = "Immediate release",
                                     "Tournament" = "Traditional Weigh-In")
dat.warm$Treatment <- dplyr::recode(dat.warm$Treatment,
                                     "Angling" = "Immediate release",
                                     "Tournament" = "Traditional Weigh-In")

dodge_width <- 0.9  # set this to whatever value you were using before

# =========================
# Cool months
# =========================
modelx <- lmer(ODBA ~ Treatment * five_min_bins + (1|FishID), data = dat.cool)
Anova(modelx)

# Across-treatments within each time bin
emm1 <- emmeans(modelx, pairwise ~ Treatment | five_min_bins, adjust = "tukey")
cld_letters1 <- cld(emm1$emmeans, Letters = letters, sort = FALSE)

# Summaries
dat.cool_summary <- dat.cool %>%
  group_by(five_min_bins, Treatment) %>%
  dplyr::summarize(
    mean_ODBA = mean(ODBA, na.rm = TRUE),
    se_ODBA   = sd(ODBA, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

# Merge in treatment-within-time-bin letters
dat.cool_summary <- merge(
  dat.cool_summary,
  cld_letters1[, c("Treatment", "five_min_bins", ".group")],
  by = c("Treatment", "five_min_bins"),
  all.x = TRUE
)
dat.cool_summary$treat_letter <- dat.cool_summary$.group

# Convert Treatment to a factor with fixed level order (needed for dodge math below)
dat.cool_summary$Treatment <- factor(dat.cool_summary$Treatment,
                                       levels = c("Immediate release", "Electrofishing", "Traditional Weigh-In"))

# ---- sig_bins: within-treatment comparisons back to the 1-5 min baseline ----
emm_time_cool <- emmeans(modelx, ~ five_min_bins | Treatment)
time_contrasts_cool <- contrast(emm_time_cool, method = "trt.vs.ctrl", ref = 1)

sig_bins <- as.data.frame(summary(time_contrasts_cool, infer = TRUE, adjust = "dunnettx")) %>%
  dplyr::filter(p.value < 0.05) %>%
  dplyr::mutate(five_min_bins = sub(" - .*$", "", contrast)) %>%
  dplyr::mutate(five_min_bins = sub("five_min_bins", "", five_min_bins)) %>%
  dplyr::mutate(five_min_bins = factor(five_min_bins, levels = levels(dat.cool_summary$five_min_bins))) %>%
  dplyr::select(Treatment, five_min_bins) %>%
  dplyr::left_join(dat.cool_summary, by = c("Treatment", "five_min_bins")) %>%
  dplyr::mutate(y = mean_ODBA + se_ODBA + 0.02)

# Manually compute dodge-matched x-positions so points align with bars
# even when not every Treatment has a significant point in every bin
treat_levels_cool <- levels(dat.cool_summary$Treatment)
n_treat_cool <- length(treat_levels_cool)
offsets_cool <- seq(-dodge_width/2 + dodge_width/(2*n_treat_cool),
                     dodge_width/2 - dodge_width/(2*n_treat_cool),
                     length.out = n_treat_cool)
names(offsets_cool) <- treat_levels_cool

sig_bins <- sig_bins %>%
  dplyr::mutate(
    x_numeric = as.numeric(five_min_bins) + offsets_cool[as.character(Treatment)]
  )

# =========================
# Warm months
# =========================
model4 <- lmer(ODBA ~ Treatment * five_min_bins + (1|FishID), data = dat.warm)
Anova(model4)

emm <- emmeans(model4, pairwise ~ Treatment | five_min_bins, adjust = "tukey")
cld_letters <- cld(emm$emmeans, Letters = letters, sort = FALSE)

dat.warm_summary <- dat.warm %>%
  group_by(five_min_bins, Treatment) %>%
  dplyr::summarize(
    mean_ODBA = mean(ODBA, na.rm = TRUE),
    se_ODBA   = sd(ODBA, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

dat.warm_summary <- merge(
  dat.warm_summary,
  cld_letters[, c("Treatment", "five_min_bins", ".group")],
  by = c("Treatment", "five_min_bins"),
  all.x = TRUE
)
dat.warm_summary$treat_letter <- dat.warm_summary$.group

# Convert Treatment to a factor with fixed level order (needed for dodge math below)
dat.warm_summary$Treatment <- factor(dat.warm_summary$Treatment,
                                       levels = c("Immediate release", "Electrofishing", "Traditional Weigh-In"))

# ---- sig_bins_warm: within-treatment comparisons back to the 1-5 min baseline ----
emm_time_warm <- emmeans(model4, ~ five_min_bins | Treatment)
time_contrasts_warm <- contrast(emm_time_warm, method = "trt.vs.ctrl", ref = 1)

sig_bins_warm <- as.data.frame(summary(time_contrasts_warm, infer = TRUE, adjust = "dunnettx")) %>%
  dplyr::filter(p.value < 0.05) %>%
  dplyr::mutate(five_min_bins = sub(" - .*$", "", contrast)) %>%
  dplyr::mutate(five_min_bins = sub("five_min_bins", "", five_min_bins)) %>%
  dplyr::mutate(five_min_bins = factor(five_min_bins, levels = levels(dat.warm_summary$five_min_bins))) %>%
  dplyr::select(Treatment, five_min_bins) %>%
  dplyr::left_join(dat.warm_summary, by = c("Treatment", "five_min_bins")) %>%
  dplyr::mutate(y = mean_ODBA + se_ODBA + 0.02)

treat_levels_warm <- levels(dat.warm_summary$Treatment)
n_treat_warm <- length(treat_levels_warm)
offsets_warm <- seq(-dodge_width/2 + dodge_width/(2*n_treat_warm),
                     dodge_width/2 - dodge_width/(2*n_treat_warm),
                     length.out = n_treat_warm)
names(offsets_warm) <- treat_levels_warm

sig_bins_warm <- sig_bins_warm %>%
  dplyr::mutate(
    x_numeric = as.numeric(five_min_bins) + offsets_warm[as.character(Treatment)]
  )

# =========================
# Figure: warm months (TOP panel, "a)")
# Legend stays here, top-left; no x-axis label
# =========================
p_warm <- ggplot(dat.warm_summary, aes(x = five_min_bins, y = mean_ODBA, fill = Treatment)) +
  geom_col(position = position_dodge(width = dodge_width)) +
  geom_errorbar(
    aes(ymin = mean_ODBA - se_ODBA, ymax = mean_ODBA + se_ODBA),
    position = position_dodge(width = dodge_width),
    width = 0.2,
    show.legend = FALSE
  ) +
  geom_point(
    data = sig_bins_warm,
    aes(x = x_numeric, y = y, shape = Treatment, color = Treatment),
    size = 4,
    show.legend = FALSE
  ) +
  # ABC lettering for treatment comparisons just above x-axis (white)
  geom_text(
    aes(y = 0.01, label = treat_letter, group = Treatment),
    position = position_dodge(width = dodge_width),
    vjust = 0,
    size = 5,
    fontface = "bold",
    color = "white",
    show.legend = FALSE
  ) +
  scale_shape_manual(values = c("Immediate release" = 8, "Electrofishing" = 17, "Traditional Weigh-In" = 16),
                      guide = "none") +
  scale_color_manual(values = c("Immediate release" = "#E69F00",
                                "Electrofishing" = "#377EB8",
                                "Traditional Weigh-In" = "#4DAF4A"),
                      guide = "none") +
  scale_fill_manual(values = c("Immediate release" = "#E69F00",
                               "Electrofishing" = "#377EB8",
                               "Traditional Weigh-In" = "#4DAF4A"),
                     labels = c("Immediate release" = "Immediate release",
                                "Electrofishing" = "Electrofishing",
                                "Traditional Weigh-In" = "Traditional weigh-in")) +
  scale_x_discrete(labels = c("1-5","6-10","11-15","16-20","21-25","26-30")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = NULL, fill = "Treatment") +
  theme_classic() +
  theme(
    legend.position = c(0.22, 0.85),
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 18, face = "bold")
  )

# =========================
# Figure: cool months (BOTTOM panel, "b)")
# No legend; x-axis label lives here
# =========================
p_cool <- ggplot(dat.cool_summary, aes(x = five_min_bins, y = mean_ODBA, fill = Treatment)) +
  geom_col(position = position_dodge(width = dodge_width)) +
  geom_errorbar(
    aes(ymin = mean_ODBA - se_ODBA, ymax = mean_ODBA + se_ODBA),
    position = position_dodge(width = dodge_width),
    width = 0.2
  ) +
  geom_point(
    data = sig_bins,
    aes(x = x_numeric, y = y, shape = Treatment, color = Treatment),
    size = 4
  ) +
  # ABC lettering for treatment comparisons just above x-axis (white)
  geom_text(
    aes(y = 0.01, label = treat_letter, group = Treatment),
    position = position_dodge(width = dodge_width),
    vjust = 0,
    size = 5,
    fontface = "bold",
    color = "white"
  ) +
  scale_shape_manual(values = c("Immediate release" = 8, "Electrofishing" = 17, "Traditional Weigh-In" = 16)) +
  scale_color_manual(values = c("Immediate release" = "#E69F00",
                                "Electrofishing" = "#377EB8",
                                "Traditional Weigh-In" = "#4DAF4A")) +
  scale_fill_manual(values = c("Immediate release" = "#E69F00",
                               "Electrofishing" = "#377EB8",
                               "Traditional Weigh-In" = "#4DAF4A")) +
  scale_x_discrete(labels = c("1-5","6-10","11-15","16-20","21-25","26-30")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Time Bin (mins)", y = NULL) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14, face = "bold")
  )

# ---- Increase left margin for both panels ----
p_warm_mod <- p_warm + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 50))
p_cool_mod <- p_cool + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 50))

# ---- Combine plots: warm on top (a), cool on bottom (b) ----
combined <- plot_grid(
  p_warm_mod, p_cool_mod,
  labels = c("a)", "b)"),
  ncol = 1,
  align = "v",
  label_x = 0.05,
  label_y = 1,
  label_fontface = "bold",
  label_size = 18
)

# ---- Add shared y-axis label ----
final_plot <- ggdraw(combined) +
  draw_label(
    "Mean ODBA (m/s\u00b2)",
    x = 0.03,
    y = 0.5,
    angle = 90,
    size = 18,
    fontface = "bold",
    hjust = 0.5
  )

final_plot

# =========================
# Save final figure
# =========================

# ---- TIFF (raster) ----
ggsave("final_plot.tiff", plot = final_plot, width = 10, height = 8, dpi = 600, compression = "lzw")

# ---- PDF (vector) ----
ggsave("final_plot.pdf", plot = final_plot, width = 10, height = 8, device = "pdf")

# ---- EPS (vector) ----
ggsave("final_plot.eps", plot = final_plot, width = 10, height = 8, device = "eps")
