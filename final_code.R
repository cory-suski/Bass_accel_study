library(Matrix)
library(lme4)
library(lmerTest)
library(ggplot2)
library(remotes)
library(tidyverse)
library(car)
library(dplyr)
library(cowplot)

find("tcrossprod")
detach("package:ConflicitingPackage", unload = TRUE)

setwd("C:/Users/jcmoore/Box/F_202/Bass_Accel_Study/Analyses")

dat.cool <- read.csv(file.choose(),)

dat.warm <- read.csv(file.choose(),)

dat.warm$five_min_bins <- as.factor(dat.warm$five_min_bins)

dat.cool$five_min_bins <- as.factor(dat.cool$five_min_bins)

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
  summarize(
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

# =========================
# Warm months
# =========================
model4 <- lmer(ODBA ~ Treatment * five_min_bins + (1|FishID), data = dat.warm)
Anova(model4)

emm <- emmeans(model4, pairwise ~ Treatment | five_min_bins, adjust = "tukey")
cld_letters <- cld(emm$emmeans, Letters = letters, sort = FALSE)

dat.warm_summary <- dat.warm %>%
  group_by(five_min_bins, Treatment) %>%
  summarize(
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

# =========================
# Plot settings
# =========================
dodge_width <- 0.9

# ---- p1: Cool ODBA ----
p1 <- ggplot(dat.cool_summary, aes(x = five_min_bins, y = mean_ODBA, fill = Treatment)) +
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
  scale_shape_manual(values = c("Angling" = 8, "Electrofishing" = 17, "Tournament" = 16)) +
  scale_color_manual(values = c("Angling" = "#E69F00",
                                "Electrofishing" = "#377EB8",
                                "Tournament" = "#4DAF4A")) +
  scale_fill_manual(values = c("Angling" = "#E69F00",
                               "Electrofishing" = "#377EB8",
                               "Tournament" = "#4DAF4A")) +
  scale_x_discrete(labels = c("1-5","6-10","11-15","16-20","21-25","26-30")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = NULL) +
  theme_classic() +
  theme(
    legend.position = c(0.1, 0.85),
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 18, face = "bold")
  )

# ---- p2: Warm ODBA ----
p2 <- ggplot(dat.warm_summary, aes(x = five_min_bins, y = mean_ODBA, fill = Treatment)) +
  geom_col(position = position_dodge(width = dodge_width)) +
  geom_errorbar(
    aes(ymin = mean_ODBA - se_ODBA, ymax = mean_ODBA + se_ODBA),
    position = position_dodge(width = dodge_width),
    width = 0.2
  ) +
  geom_point(
    data = sig_bins_warm,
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
  scale_shape_manual(values = c("Angling" = 8, "Electrofishing" = 17, "Tournament" = 16)) +
  scale_color_manual(values = c("Angling" = "#E69F00",
                                "Electrofishing" = "#377EB8",
                                "Tournament" = "#4DAF4A")) +
  scale_fill_manual(values = c("Angling" = "#E69F00",
                               "Electrofishing" = "#377EB8",
                               "Tournament" = "#4DAF4A")) +
  scale_x_discrete(labels = c("1-5","6-10","11-15","16-20","21-25","26-30")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Time Bin (mins)", y = NULL) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 18, face = "bold"),
    axis.text  = element_text(size = 14, face = "bold")
  )

# ---- Increase left margin for p1 and p2 ----
p1_mod <- p1 + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 50))
p2_mod <- p2 + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 50))

# ---- Combine plots ----
combined <- plot_grid(
  p1_mod, p2_mod,
  labels = c("a)", "b)"),
  ncol = 1,
  align = "v",
  label_x = 0.05,      # move a)/b) closer to y-axis
  label_y = 1,
  label_fontface = "bold",
  label_size = 18
)

# ---- Add shared y-axis label slightly to the right ----
final_plot <- ggdraw(combined) +
  draw_label(
    "Mean ODBA (m/s²)",
    x = 0.03,           # shift right so not cut off
    y = 0.5,
    angle = 90,
    size = 18,
    fontface = "bold",
    hjust = 0.5
  )

final_plot

ggsave("final_plot.tiff", plot = final_plot, width = 10, height = 8, dpi = 600, compression = "lzw")