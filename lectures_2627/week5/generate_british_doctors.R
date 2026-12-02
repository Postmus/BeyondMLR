script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
assets <- file.path(dirname(normalizePath(script)), "assets")

# In boot::breslow the age band 55–64 is coded by its midpoint, 60.
doctors <- subset(boot::breslow, age == 60,
                  select = c(smoke, y, n))
names(doctors) <- c("smoking", "deaths", "person_years")
doctors$smoking <- factor(doctors$smoking, levels = c(0, 1),
                          labels = c("Non-smokers", "Smokers"))
doctors$rate_per_1000 <- 1000 * doctors$deaths / doctors$person_years

model_offset <- glm(deaths ~ smoking + offset(log(person_years)),
                    family = poisson(), data = doctors)
summary(model_offset)
term <- "smokingSmokers"
interval <- exp(confint.default(model_offset)[term, ])
results <- list(groups = doctors, ratio = unname(exp(coef(model_offset)[term])),
                lower = unname(interval[1]), upper = unname(interval[2]))
jsonlite::write_json(results, file.path(assets, "british_doctors_results.json"),
                     auto_unbox = TRUE, digits = 8, pretty = TRUE)
