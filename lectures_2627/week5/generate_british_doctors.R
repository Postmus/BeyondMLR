library(ggplot2)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
week <- dirname(normalizePath(script))
source(file.path(week, "../../slides-common/R/common_fig.R"))
assets <- file.path(week, "assets")

doctors <- boot::breslow[c("age", "smoke", "y", "n")]
names(doctors) <- c("age_midpoint", "smoking", "deaths", "person_years")
doctors <- doctors[order(doctors$age_midpoint, doctors$smoking), ]
age_labels <- c("35–44", "45–54", "55–64", "65–74", "75–84")
doctors$age_band <- factor(doctors$age_midpoint, labels = age_labels)
doctors$smoking <- factor(doctors$smoking, levels = c(0, 1),
                          labels = c("Non-smokers", "Smokers"))
doctors$rate_per_1000 <- 1000 * doctors$deaths / doctors$person_years

model_common <- glm(deaths ~ smoking + age_band + offset(log(person_years)),
                    family = poisson(), data = doctors)
summary(model_common)
model_interaction <- update(model_common, . ~ . + smoking:age_band)
summary(model_interaction)
comparison <- anova(model_common, model_interaction, test = "Chisq")

smoking_term <- "smokingSmokers"
common_coefficients <- coef(summary(model_common))
interval_common <- exp(confint.default(model_common)[smoking_term, ])
common_ratio <- unname(exp(coef(model_common)[smoking_term]))
common_fixed <- data.frame(term = rownames(common_coefficients),
                           estimate = common_coefficients[, "Estimate"],
                           se = common_coefficients[, "Std. Error"],
                           p = common_coefficients[, "Pr(>|z|)"],
                           row.names = NULL)

# For each age band, contrast the model rows for smokers and non-smokers.
smokers <- doctors$smoking == "Smokers"
design <- model.matrix(model_interaction)
contrasts_age <- design[smokers, , drop = FALSE] - design[!smokers, , drop = FALSE]
log_ratios <- drop(contrasts_age %*% coef(model_interaction))
ratio_se <- sqrt(diag(contrasts_age %*% vcov(model_interaction) %*% t(contrasts_age)))
critical <- qnorm(.975)
age_ratios <- data.frame(age_band = doctors$age_band[smokers],
                         observed = doctors$rate_per_1000[smokers] / doctors$rate_per_1000[!smokers],
                         ratio = exp(log_ratios),
                         lower = exp(log_ratios - critical * ratio_se),
                         upper = exp(log_ratios + critical * ratio_se))

results <- list(groups = doctors[c("age_band", "smoking", "deaths", "person_years")],
                common = list(ratio = common_ratio, lower = unname(interval_common[1]),
                              upper = unname(interval_common[2]), fixed = common_fixed),
                comparison = list(statistic = comparison$Deviance[2], df = comparison$Df[2],
                                  p = comparison[["Pr(>Chi)"]][2]),
                age_ratios = age_ratios)
jsonlite::write_json(results, file.path(assets, "british_doctors_results.json"),
                     auto_unbox = TRUE, digits = 8, pretty = TRUE)

plot_theme <- theme_minimal(base_size = 19, base_family = "Liberation Sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = color_grid, linewidth = .4),
        axis.text = element_text(colour = color_text), axis.title = element_text(colour = color_text),
        legend.position = "top", legend.title = element_blank(),
        plot.margin = margin(6, 14, 6, 14))
save_figure <- function(name, plot, width = 11.6, height = 4.65) {
  ggsave(file.path(assets, name), plot, width = width, height = height,
         bg = "white", dpi = 170, device = grDevices::png)
}

rates_plot <- ggplot(doctors, aes(age_band, rate_per_1000, group = smoking,
                                   colour = smoking, shape = smoking, linetype = smoking)) +
  geom_line(linewidth = .95) +
  geom_point(size = 3.5) +
  scale_colour_manual(values = c("Non-smokers" = color_primary, "Smokers" = "#B66320")) +
  scale_shape_manual(values = c("Non-smokers" = 16, "Smokers" = 17)) +
  scale_linetype_manual(values = c("Non-smokers" = "solid", "Smokers" = "dashed")) +
  scale_y_log10(breaks = c(.1, .3, 1, 3, 10, 30), limits = c(.09, 32),
                labels = c("0.1", "0.3", "1", "3", "10", "30")) +
  labs(x = "Age band (years)", y = "Deaths per 1,000 person-years") +
  plot_theme
save_figure("british_doctors_rates_by_age.png", rates_plot)

ratios_plot <- ggplot(age_ratios, aes(age_band, observed)) +
  geom_hline(yintercept = 1, colour = color_muted, linewidth = .45) +
  geom_hline(yintercept = common_ratio, colour = "#B66320", linetype = "dashed", linewidth = 1) +
  geom_point(size = 3.1, colour = color_primary) +
  geom_text(aes(label = formatC(observed, digits = 2, format = "f"),
                vjust = ifelse(observed < 1, 1.85, -.85)),
            colour = color_primary, family = "Liberation Sans", size = 4.4) +
  scale_y_continuous(breaks = 0:6, limits = c(0, 6.55)) +
  labs(x = "Age band (years)", y = "Smoking rate ratio") +
  plot_theme +
  theme(axis.text = element_text(size = 13), axis.title = element_text(size = 14),
        plot.margin = margin(6, 8, 6, 6))
save_figure("british_doctors_common_ratio.png", ratios_plot, width = 5.4, height = 3.65)
