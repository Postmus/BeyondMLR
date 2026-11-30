library(ggplot2)
library(lme4)
library(jsonlite)
source("slides-common/R/common_fig.R")

assets <- "lectures_2627/week4/assets"
pupils <- read.csv("labs_2627/assignments/week3/downloads/ilea_1987.csv")
pupils$School <- factor(pupils$School)
pupils$eligibility_10pp <- (pupils$PercentFSM - 45) / 10

model_null <- lmer(ExamScore ~ 1 + (1 | School), data = pupils)
model_band <- lmer(ExamScore ~ VRBand + (1 + VRBand | School), data = pupils)
model_band_eligibility <- update(model_band, . ~ . + eligibility_10pp)
model_interaction <- update(model_band_eligibility, . ~ . + VRBand:eligibility_10pp)

# Use the same six schools in the observed-score and fitted-slope figures.
largest <- names(sort(table(pupils$School), decreasing = TRUE))[1:6]
shown <- droplevels(subset(pupils, School %in% largest))
school_lines <- expand.grid(VRBand = -1:1, School = levels(shown$School))
school_lines$score <- predict(model_band, newdata = school_lines)

plot_theme <- theme_minimal(base_size = 18) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = color_grid),
        axis.text = element_text(colour = color_text),
        axis.title = element_text(colour = color_text),
        plot.background = element_rect(fill = "white", colour = NA))
band_axis <- scale_x_continuous(breaks = -1:1, labels = c("Lower", "Middle", "Higher"),
                               expand = expansion(add = .22))

scores <- ggplot(shown, aes(School, ExamScore)) +
  geom_point(position = position_jitter(width = 0.20, height = 0, seed = 3),
             colour = color_primary, alpha = 0.27, size = 1.3) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4.5, colour = "#AF5E21") +
  labs(x = "School", y = "Exam score (points)") + plot_theme
ggsave(file.path(assets, "assignment3_school_scores.png"), scores,
       width = 5.6, height = 3.3, dpi = 160)

slopes <- ggplot(school_lines, aes(VRBand, score, group = School)) +
  geom_line(colour = color_primary, alpha = .72, linewidth = 1) +
  band_axis + labs(x = "Verbal reasoning band", y = "Mean score (points)") + plot_theme
ggsave(file.path(assets, "assignment3_school_slopes.png"), slopes,
       width = 5.6, height = 3.5, dpi = 160)

eligibility <- c(35, 55)
grid <- expand.grid(VRBand = -1:1, PercentFSM = eligibility)
grid$eligibility_10pp <- (grid$PercentFSM - 45) / 10
grid$score <- predict(model_interaction, newdata = grid, re.form = NA)
grid$group <- factor(grid$PercentFSM, labels = paste0(eligibility, "%"))
interaction_plot <- ggplot(grid, aes(VRBand, score, colour = group, linetype = group)) +
  geom_line(linewidth = 1.4) + geom_point(size = 3) +
  scale_colour_manual(values = c(color_primary, "#AF5E21")) +
  band_axis + labs(x = "Verbal reasoning band", y = "Mean score (points)",
                   colour = "Eligibility", linetype = "Eligibility") +
  plot_theme + theme(legend.position = "top", legend.margin = margin(0, 0, 0, 0))
ggsave(file.path(assets, "assignment3_eligibility.png"), interaction_plot,
       width = 5.6, height = 4.0, dpi = 160)

school_variance <- as.numeric(VarCorr(model_null)$School)
band_result <- function(model) {
  list(mean = fixef(model)[["VRBand"]], sd = attr(VarCorr(model)$School, "stddev")[["VRBand"]])
}
interaction_term <- fixef(model_interaction)[["VRBand:eligibility_10pp"]]
write_json(list(pupils = nrow(pupils), schools = nlevels(pupils$School),
                school_sd = sqrt(school_variance),
                icc = school_variance / (school_variance + sigma(model_null)^2),
                band = band_result(model_band), adjusted = band_result(model_band_eligibility),
                eligibility = eligibility,
                band_at_eligibility = fixef(model_interaction)[["VRBand"]] +
                  interaction_term * (eligibility - 45) / 10,
                interaction = interaction_term),
           file.path(assets, "assignment3_results.json"), auto_unbox = TRUE,
           pretty = TRUE, digits = 8)
