library(ggplot2)
library(lmerTest)
library(emmeans)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
week <- dirname(normalizePath(script))
source(file.path(week, "../../slides-common/R/common_fig.R"))
assets <- file.path(week, "assets")
children <- read.csv(file.path(week, "../../labs_2627/assignments/week4/downloads/asian_data.csv"))
children$ChildID <- factor(children$ChildID)
children$Gender <- factor(children$Gender, levels = c("Boy", "Girl"))
children$age_6m <- (children$Age - 12) / 6
ages <- c(2, 8, 12, 28)

plot_theme <- theme_minimal(base_size = 17, base_family = "Liberation Sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = color_grid),
        axis.text = element_text(colour = color_text),
        axis.title = element_text(colour = color_text),
        strip.text = element_text(colour = color_primary, face = "bold"))
age_axis <- scale_x_continuous(breaks = ages)
save_plot <- function(plot, name, width, height) {
  ggsave(file.path(assets, paste0("assignment4_", name, ".png")), plot,
         width = width, height = height, dpi = 180, bg = "white", device = grDevices::png)
}

# Sample complete trajectories for display. Fit the group smooths using every visit.
set.seed(2026)
repeated <- names(which(table(children$ChildID) >= 2))
eligible <- unique(subset(children, ChildID %in% repeated, select = c(ChildID, Gender)))
ids <- unlist(lapply(split(as.character(eligible$ChildID), eligible$Gender), sample, size = 16))
shown <- subset(children, ChildID %in% ids)
observed <- ggplot(children, aes(Age, Weight / 1000)) +
  geom_line(data = shown, aes(group = ChildID), colour = color_secondary, alpha = .58) +
  geom_point(data = shown, colour = color_secondary, size = 1.4) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = color_primary, linewidth = 1.4) +
  facet_wrap(~ Gender, labeller = as_labeller(c(Boy = "Boys", Girl = "Girls"))) +
  age_axis + labs(x = "Age (months)", y = "Weight (kg)") + plot_theme
save_plot(observed, "observed", 7.3, 3.65)

# Use all visits and identical axes for the two exploratory summaries.
weights <- ggplot(children, aes(Age, Weight / 1000)) +
  geom_point(colour = "grey45", alpha = .24, size = 1.15) +
  age_axis + labs(x = "Age (months)", y = "Weight (kg)") + plot_theme
exact_means <- weights +
  stat_summary(fun = mean, geom = "line", colour = color_primary, linewidth = .85)
smoothed_mean <- weights +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
              colour = color_primary, linewidth = .85)
save_plot(exact_means, "exact_age_means", 5.45, 2.55)
save_plot(smoothed_mean, "smoothed_mean", 5.45, 2.55)

model_linear <- lmer(Weight ~ age_6m + (1 | ChildID), data = children)
model_quadratic <- update(model_linear, . ~ . + I(age_6m^2))
model_cubic <- update(model_quadratic, . ~ . + I(age_6m^3))
residuals_by_age <- data.frame(
  Age = rep(children$Age, 3),
  residual = c(resid(model_linear), resid(model_quadratic), resid(model_cubic)) / 1000,
  curve = factor(rep(c("Linear", "Quadratic", "Cubic"), each = nrow(children)),
                 levels = c("Linear", "Quadratic", "Cubic"))
)
residual_plot <- ggplot(residuals_by_age, aes(Age, residual)) +
  geom_point(colour = color_secondary, alpha = .25, size = .85) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = color_muted) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = color_primary, linewidth = 1.15) +
  facet_wrap(~ curve, nrow = 1) + age_axis +
  labs(x = "Age (months)", y = "Conditional residual (kg)") + plot_theme
save_plot(residual_plot, "residuals", 11.6, 3.85)

model_slope <- update(model_cubic, . ~ . - (1 | ChildID) + (1 + age_6m | ChildID))
model_constant_ml <- update(model_slope, . ~ . + Gender, REML = FALSE)
model_interaction_ml <- update(model_constant_ml, . ~ . + Gender:age_6m +
                                 Gender:I(age_6m^2) + Gender:I(age_6m^3))
test <- anova(model_constant_ml, model_interaction_ml)
model_interaction <- update(model_interaction_ml, REML = TRUE)
gender_means <- emmeans(model_interaction, ~ Gender | age_6m,
                        at = list(age_6m = (ages - 12) / 6), lmer.df = "satterthwaite")
gaps <- as.data.frame(confint(pairs(gender_means)))
gaps$Age <- 12 + 6 * gaps$age_6m
gap_plot <- ggplot(gaps, aes(Age, estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = color_muted) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = .8, linewidth = .9,
                colour = color_primary) +
  geom_point(size = 3.4, colour = color_primary) +
  geom_text(aes(x = Age + ifelse(Age == 8, -1, 1), hjust = ifelse(Age == 8, 1, 0),
                label = round(estimate)),
            fontface = "bold", colour = color_primary, size = 5.3) +
  scale_x_continuous(breaks = ages, limits = c(0, 33)) +
  scale_y_continuous(breaks = seq(0, 1000, 200)) +
  labs(x = "Age (months)", y = "Boys minus girls (g)") + plot_theme
save_plot(gap_plot, "gaps", 6.6, 3.6)

jsonlite::write_json(list(
  statistic = test$Chisq[2], df = test$Df[2], p = test$`Pr(>Chisq)`[2],
  gaps = gaps[c("Age", "estimate", "lower.CL", "upper.CL")]
), file.path(assets, "assignment4_results.json"), pretty = TRUE, auto_unbox = TRUE, digits = 8)
