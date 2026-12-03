library(ggplot2)
library(lme4)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
week <- dirname(normalizePath(script))
source(file.path(week, "../../slides-common/R/common_fig.R"))
assets <- file.path(week, "assets")
dir.create(assets, showWarnings = FALSE)

# Thall and Vail (1990). Each row is one patient's count over two weeks.
trial <- MASS::epil
trial$trt <- relevel(trial$trt, ref = "placebo")
trial$period <- factor(trial$period)
trial$subject <- factor(trial$subject)
model_independent <- glm(y ~ trt + lbase + period, data = trial, family = poisson())
model_patient_intercept <- glmer(y ~ trt + lbase + period + (1 | subject),
                                 data = trial, family = poisson())
model_treatment_period <- update(model_patient_intercept, . ~ . + trt:period)
interaction_test <- anova(model_patient_intercept, model_treatment_period)

treatment_result <- function(model) {
  term <- coef(summary(model))["trtprogabide", ]
  estimate <- unname(term["Estimate"])
  se <- unname(term["Std. Error"])
  ci <- exp(estimate + c(-1, 1) * qnorm(.975) * se)
  list(ratio = exp(estimate), se = se, lower = ci[1], upper = ci[2])
}
sd_patient <- attr(VarCorr(model_patient_intercept)$subject, "stddev")[[1]]
fixed <- coef(summary(model_patient_intercept))
fixed_effects <- data.frame(term = rownames(fixed), estimate = fixed[, "Estimate"],
                            se = fixed[, "Std. Error"], p = fixed[, "Pr(>|z|)"], row.names = NULL)
results <- list(patients = nlevels(trial$subject), periods = nlevels(trial$period),
                observations = nrow(trial), sd_patient = sd_patient, fixed_effects = fixed_effects,
                independent = treatment_result(model_independent),
                patient_intercept = treatment_result(model_patient_intercept),
                treatment_period = list(statistic = interaction_test$Chisq[2],
                                        df = interaction_test$Df[2],
                                        p = interaction_test$`Pr(>Chisq)`[2]))
jsonlite::write_json(results, file.path(assets, "epilepsy_results.json"),
                     auto_unbox = TRUE, digits = 8, pretty = TRUE)

plot_theme <- theme_minimal(base_size = 19, base_family = "Liberation Sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = color_grid),
        axis.title = element_text(colour = color_text), axis.text = element_text(colour = color_text))

# Discrete counts are the common theme of the full lecture and its closing study.
counts <- data.frame(events = 0:10, probability = dpois(0:10, 3))
opening <- ggplot(counts, aes(events, probability)) +
  geom_col(width = .65, fill = color_accent_light) +
  scale_x_continuous(breaks = seq(0, 10, by = 2)) +
  scale_y_continuous(breaks = c(0, .1, .2), limits = c(0, .25)) +
  labs(x = "Number of events", y = "Probability") + plot_theme +
  theme(axis.text = element_text(colour = color_white),
        axis.title = element_text(colour = color_white),
        plot.background = element_rect(fill = color_primary, colour = NA),
        panel.grid.major.y = element_line(colour = "#426067"))
ggsave(file.path(assets, "opening.png"), opening, width = 5.6, height = 4.6,
       dpi = 180, bg = color_primary, device = grDevices::png)

# Sample whole trajectories within each arm and compute the means from every patient.
visits <- data.frame(subject = as.character(trial$subject), period = as.integer(trial$period),
                     y = trial$y, treatment = factor(trial$trt, levels = c("placebo", "progabide"),
                                                     labels = c("Placebo", "Progabide")))
means <- aggregate(y ~ treatment + period, data = visits, FUN = mean)
colours <- c(Placebo = "#206975", Progabide = "#BE671E")
patients <- unique(visits[c("subject", "treatment")])
set.seed(2026)
sampled_ids <- unlist(lapply(split(patients$subject, patients$treatment), sample, size = 6),
                      use.names = FALSE)
sampled_visits <- subset(visits, subject %in% sampled_ids)
stopifnot(all(table(sampled_visits$treatment, sampled_visits$period) == 6))
trajectories <- ggplot(sampled_visits, aes(period, y, colour = treatment)) +
  geom_line(aes(group = subject), linewidth = .66, alpha = .62, show.legend = FALSE) +
  geom_line(data = means, aes(group = treatment), colour = "white", linewidth = 2.4) +
  geom_line(data = means, aes(linetype = treatment), linewidth = 1.55) +
  geom_point(data = means, aes(shape = treatment), size = 3.2, stroke = .8) +
  scale_colour_manual(values = colours, name = NULL) +
  scale_linetype_manual(values = c(Placebo = "solid", Progabide = "22"), name = NULL) +
  scale_shape_manual(values = c(Placebo = 1, Progabide = 16), name = NULL) +
  scale_x_continuous(breaks = 1:4, expand = expansion(mult = .035)) +
  scale_y_continuous(transform = "log1p", breaks = c(0, 1, 2, 5, 10, 20, 50, 100),
                     limits = range(visits$y), expand = expansion(mult = c(.025, .04))) +
  labs(x = "Two-week follow-up period", y = "Seizures per two weeks") + plot_theme +
  theme(legend.position = "top", legend.key.width = grid::unit(1.6, "cm"))
ggsave(file.path(assets, "patient_counts.png"), trajectories, width = 11.6, height = 4.65,
       dpi = 180, bg = "white", device = grDevices::png)

# Compare treatment groups at the centered baseline count and a zero patient intercept.
trajectory_grid <- expand.grid(period = levels(trial$period), trt = levels(trial$trt), lbase = 0)
trajectory_grid$mean <- predict(model_treatment_period, newdata = trajectory_grid,
                                type = "response", re.form = NA)
trajectory_grid$treatment <- factor(trajectory_grid$trt, levels = levels(trial$trt),
                                    labels = names(colours))
fitted_trajectories <- ggplot(trajectory_grid, aes(period, mean, group = treatment,
                                                  colour = treatment, linetype = treatment,
                                                  shape = treatment)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3.2, stroke = .8) +
  scale_colour_manual(values = colours, name = NULL) +
  scale_linetype_manual(values = c(Placebo = "solid", Progabide = "22"), name = NULL) +
  scale_shape_manual(values = c(Placebo = 1, Progabide = 16), name = NULL) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .06))) +
  labs(x = "Two-week follow-up period", y = "Mean seizures per two weeks") + plot_theme +
  theme(legend.position = "top", legend.key.width = grid::unit(1.2, "cm"))
ggsave(file.path(assets, "fitted_seizure_trajectories.png"), fitted_trajectories,
       width = 7.8, height = 4, dpi = 180, bg = "white", device = grDevices::png)

# Tight transparent equations for the shared course model-slide layout.
equation <- function(name, label) {
  grob <- grid::textGrob(label, gp = grid::gpar(fontsize = 32, col = color_text))
  scratch <- tempfile(fileext = ".png")
  on.exit(unlink(scratch))
  png(scratch, width = 8, height = 1, units = "in", res = 240)
  width <- grid::convertWidth(grid::grobWidth(grob), "inches", valueOnly = TRUE)
  height <- grid::convertHeight(grid::grobHeight(grob), "inches", valueOnly = TRUE)
  dev.off()
  png(file.path(assets, paste0(name, ".png")), width = width + .20, height = height + .12,
      units = "in", res = 240, bg = "transparent")
  grid::grid.draw(grob)
  invisible(dev.off())
}
equation("log_rate", expression(log(lambda[ij]) == beta[0] + beta[1]*T[i] + beta[2]*B[i] + gamma[j] + b[i]))
equation("rate_product", expression(lambda[ij] == exp(beta[0] + beta[1]*T[i] + beta[2]*B[i] + gamma[j]) %*% exp(b[i])))
equation("count_distribution", expression(Y[ij]*" | "*b[i] %~% plain(Poisson)(lambda[ij])))
equation("patient_distribution", expression(b[i] %~% plain(N)(0, sigma[b]^2)))
