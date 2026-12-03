library(ggplot2)

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
week <- dirname(normalizePath(script))
source(file.path(week, "../../slides-common/R/common_fig.R"))
assets <- file.path(week, "assets")
dir.create(assets, showWarnings = FALSE)

# Reproduce the archived Week 5 simulation, with one year of follow-up per patient.
set.seed(123)
n <- 1000
patients <- data.frame(id = seq_len(n), age = round(rnorm(n, 65, 10)),
                       comorbidity = rbinom(n, 1, .4))
lambda <- with(patients, exp(-2.1 + .033 * age + .375 * comorbidity))
patients$admissions <- rpois(n, lambda)
patients$comorbidity <- factor(patients$comorbidity, levels = 0:1, labels = c("No", "Yes"))
patients$age_decades <- (patients$age - 65) / 10

model_age_decades <- glm(admissions ~ age_decades + comorbidity, data = patients, family = poisson())
fixed <- coef(summary(model_age_decades))
patients$fitted <- fitted(model_age_decades)
pearson <- residuals(model_age_decades, type = "pearson")
pearson_sum <- sum(pearson^2)
residual_df <- df.residual(model_age_decades)

at65 <- data.frame(age_decades = 0, comorbidity = levels(patients$comorbidity))
pred <- predict(model_age_decades, newdata = at65, type = "link", se.fit = TRUE)
critical <- qnorm(.975)
predicted_counts <- data.frame(comorbidity = at65$comorbidity, estimate = exp(pred$fit),
                               lower = exp(pred$fit - critical * pred$se.fit),
                               upper = exp(pred$fit + critical * pred$se.fit))

beta <- fixed["comorbidityYes", "Estimate"]
se <- fixed["comorbidityYes", "Std. Error"]
comorbidity_ratio <- list(ratio = exp(beta), lower = exp(beta - critical * se),
                          upper = exp(beta + critical * se))

lambda_common <- mean(patients$admissions)
results <- list(n = n, example = head(patients[c("id", "age", "comorbidity", "admissions")]),
                admissions_summary = list(mean = lambda_common,
                                          variance = var(patients$admissions),
                                          observed_zero = mean(patients$admissions == 0),
                                          fitted_zero = dpois(0, lambda_common)),
                fixed = data.frame(term = rownames(fixed), estimate = fixed[, "Estimate"],
                                   se = fixed[, "Std. Error"], p = fixed[, "Pr(>|z|)"]),
                predicted = predicted_counts, comorbidity_ratio = comorbidity_ratio,
                patient2_mean = patients$fitted[2], patient2_residual = pearson[[2]],
                pearson_sum = pearson_sum, residual_df = residual_df, dispersion = pearson_sum / residual_df)
jsonlite::write_json(results, file.path(assets, "heart_failure_results.json"),
                     auto_unbox = TRUE, digits = 12, pretty = TRUE)

plot_theme <- theme_minimal(base_size = 18, base_family = "Liberation Sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = color_grid, linewidth = .4),
        axis.text = element_text(colour = color_text), axis.title = element_text(colour = color_text),
        strip.text = element_text(face = "bold", colour = color_primary),
        legend.position = "top", legend.title = element_blank(),
        panel.spacing = grid::unit(2, "lines"))
save_figure <- function(name, plot, width = 11.6, height = 4.5) {
  ggsave(file.path(assets, paste0(name, ".png")), plot, width = width, height = height,
         bg = "white", dpi = 170, device = grDevices::png)
}

eda <- ggplot(patients, aes(admissions)) +
  geom_bar(width = .67, fill = color_secondary) +
  scale_x_continuous(breaks = 0:max(patients$admissions)) +
  scale_y_continuous(expand = expansion(mult = c(0, .05))) +
  labs(x = "Admissions in one year", y = "Number of patients") + plot_theme
save_figure("admission_counts", eda, width = 7.8, height = 5.7)

last_count <- max(patients$admissions)
admission_labels <- c(as.character(0:last_count), paste0(last_count + 1, "+"))
observed_proportions <- tabulate(patients$admissions + 1L, nbins = length(admission_labels)) / n
fitted_probabilities <- c(dpois(0:last_count, lambda_common),
                          ppois(last_count, lambda_common, lower.tail = FALSE))
series_labels <- c("Observed", "Fitted Poisson")
poisson_comparison <- data.frame(
  admissions = factor(rep(admission_labels, 2), levels = admission_labels),
  series = factor(rep(series_labels, each = length(admission_labels)), levels = series_labels),
  percent = 100 * c(observed_proportions, fitted_probabilities)
)
poisson_plot <- ggplot(poisson_comparison, aes(admissions, percent, fill = series)) +
  geom_col(position = "dodge", width = .77) +
  scale_fill_manual(values = c(Observed = color_primary, "Fitted Poisson" = "#B66320")) +
  scale_y_continuous(expand = expansion(mult = c(0, .05))) +
  labs(x = "Admissions in one year", y = "Patients (%)") + plot_theme
save_figure("admissions_poisson_fit", poisson_plot)

patients$age_band <- cut(patients$age, breaks = c(-Inf, 54, 64, 74, Inf),
                         labels = c("Under 55", "55–64", "65–74", "75 or older"))
group_names <- c(No = "Without comorbidity", Yes = "With comorbidity")
by_band <- aggregate(cbind(admissions, fitted) ~ age_band + comorbidity, patients, mean)
age_band_eda <- ggplot(by_band, aes(age_band, admissions, group = comorbidity,
                                    colour = comorbidity, linetype = comorbidity,
                                    shape = comorbidity)) +
  geom_line(linewidth = .95) + geom_point(size = 3.2) +
  scale_colour_manual(values = c(No = color_primary, Yes = "#B66320"), labels = group_names) +
  scale_linetype_manual(values = c(No = "solid", Yes = "dashed"), labels = group_names) +
  scale_shape_manual(values = c(No = 16, Yes = 17), labels = group_names) +
  scale_y_continuous(limits = c(0, 3), breaks = 0:3) +
  labs(x = "Age group (years)", y = "Mean annual admissions") + plot_theme
save_figure("admissions_by_age", age_band_eda)

checks <- rbind(transform(by_band, series = "Observed", value = admissions),
                transform(by_band, series = "Fitted", value = fitted))
checks$series <- factor(checks$series, levels = c("Observed", "Fitted"))
model_check <- ggplot(checks, aes(age_band, value, colour = series, linetype = series,
                                  shape = series, group = series)) +
  geom_line(linewidth = .95) + geom_point(size = 3.2) +
  scale_colour_manual(values = c(Observed = color_primary, Fitted = "#B66320")) +
  scale_shape_manual(values = c(Observed = 16, Fitted = 17)) +
  scale_linetype_manual(values = c(Observed = "solid", Fitted = "dashed")) +
  facet_wrap(~ comorbidity, labeller = as_labeller(group_names)) +
  scale_y_continuous(limits = c(0, 3), breaks = 0:3) +
  labs(x = "Age group (years)", y = "Mean annual admissions") + plot_theme
save_figure("admissions_mean_check", model_check)

# Put the whole upper tail in the last bar. With mean 2 and size 2 the
# negative binomial variance is 2 + 2^2 / 2 = 4.
counts <- 0:7
spread <- data.frame(
  admissions = factor(rep(c(as.character(counts), "8+"), 2),
                      levels = c(as.character(counts), "8+")),
  distribution = rep(c("Poisson", "Overdispersed (illustrative)"), each = 9),
  probability = c(dpois(counts, 2), ppois(7, 2, lower.tail = FALSE),
                  dnbinom(counts, size = 2, mu = 2), pnbinom(7, size = 2, mu = 2, lower.tail = FALSE))
)
spread$distribution <- factor(spread$distribution, levels = c("Poisson", "Overdispersed (illustrative)"))
spread_labels <- c("Poisson" = "Poisson\nMean = 2, variance = 2",
                   "Overdispersed (illustrative)" = "Overdispersed (illustrative)\nMean = 2, variance = 4")
spread_plot <- ggplot(spread, aes(admissions, probability, fill = distribution)) +
  geom_col(width = .67, show.legend = FALSE) +
  scale_fill_manual(values = c(color_primary, "#B66320")) +
  facet_wrap(~ distribution, labeller = as_labeller(spread_labels)) +
  labs(x = "Admissions in one year", y = "Probability") + plot_theme
save_figure("admissions_overdispersion", spread_plot)
