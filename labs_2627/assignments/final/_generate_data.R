# Generate the synthetic suturing study data using base R.
# Run with: Rscript labs_2627/assignments/final/_generate_data.R

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
downloads <- file.path(dirname(normalizePath(script_file)), "downloads")
dir.create(downloads, recursive = TRUE, showWarnings = FALSE)

set.seed(262700)

student_count <- 100L
practice_schedule <- sample(rep(c("Intensive", "Spaced"), each = student_count / 2))
initial_mean <- ifelse(practice_schedule == "Intensive", 65, 69)
change_mean <- ifelse(practice_schedule == "Intensive", 21, 9)

# Independent student deviations in day-0 time and change by day 56.
initial_time <- initial_mean + rnorm(student_count, sd = 7)
change_by_week_8 <- change_mean + rnorm(student_count, sd = 4)

assessment_days <- cbind(
  0L,
  sample(10:18, student_count, replace = TRUE),
  sample(23:33, student_count, replace = TRUE),
  sample(48:56, student_count, replace = TRUE)
)
student_id <- rep(seq_len(student_count), each = ncol(assessment_days))
days_since_training <- as.vector(t(assessment_days))

# The time curve equals zero at day 0 and one at day 56.
time_curve <- (1 - exp(-days_since_training / 16)) / (1 - exp(-56 / 16))
completion_time <- initial_time[student_id] +
  change_by_week_8[student_id] * time_curve +
  rnorm(length(student_id), sd = 3)

suturing <- data.frame(
  student_id,
  practice_schedule = practice_schedule[student_id],
  days_since_training,
  completion_time_seconds = round(completion_time, digits = 1)
)
stopifnot(all(is.finite(suturing$completion_time_seconds)),
          all(suturing$completion_time_seconds > 0))

write.csv(suturing, file.path(downloads, "suturing.csv"), row.names = FALSE)
