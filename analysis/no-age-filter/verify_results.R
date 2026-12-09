results <- "analysis/no-age-filter/results"
read_result <- function(path) read.csv(file.path(results, path))
close <- function(actual, expected, tolerance = 1e-8) {
  stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tolerance)))
}

samples <- read_result("study1/sample_characteristics.csv")
stopifnot(
  identical(samples$school_level, c("grade_4", "grade_8")),
  identical(samples$n, c(124L, 126L)),
  sum(samples$age_n) == 239L
)

study1 <- read_result("study1/pooled_pre_post_tests.csv")
study2 <- read_result("study2/pooled_pre_post_tests.csv")
stopifnot(all(study1$n == 250L), all(study2$n == 190L))
for (table in list(
  list(study1, study1$mean_change, study1$t_statistic, study1$p_value),
  list(study2, study2$change, study2$t, study2$p)
)) {
  estimates <- table[[1]]
  change <- table[[2]]
  statistic <- table[[3]]
  close(change, estimates$post_mean - estimates$pre_mean)
  close(table[[4]], 2 * pt(-abs(statistic), df = estimates$df))
  margin <- qt(.975, df = estimates$df) * abs(change / statistic)
  close(estimates$ci_low, change - margin)
  close(estimates$ci_high, change + margin)
}
close(study2$change[study2$outcome == "allocation_immediate"], 7.1159649122807)
joint <- read_result("study2/allocation_global_test.csv")
stopifnot(joint$n == 190L)
close(joint$f_statistic, (joint$n - joint$df1) * joint$hotelling_t_squared /
        (joint$df1 * (joint$n - 1L)))
close(joint$p_value, pf(joint$f_statistic, joint$df1, joint$df2, lower.tail = FALSE))

holm <- read_result("study1-grade-comparison/grade_change_holm.csv")
stopifnot(nrow(holm) == 4L, all(holm$n_grade4 == 124L), all(holm$n_grade8 == 126L))
close(holm$holm_p, p.adjust(holm$p_value, method = "holm"))

purpose <- read_result("study2/choice_purpose_distribution.csv")
stopifnot(sum(purpose$count) == 2660L)
close(purpose$percent, 100 * purpose$count / purpose$denominator)
for (file in c("choice_model_omnibus.csv", "intention_model_omnibus.csv")) {
  model <- read_result(file.path("study2", file))
  close(model$p, pchisq(model$chi_square, model$df, lower.tail = FALSE))
}
cat("Verified 250/190 sample counts and aggregate results.\n")
