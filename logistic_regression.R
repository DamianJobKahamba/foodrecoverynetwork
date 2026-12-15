# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$region <- relevel(d$region, ref = "Northeast")
d$campus <- relevel(d$campus, ref = "Large public")
d$partner <- relevel(d$partner, ref = "Dining hall only")
fit <- glm(active_next_year ~ region + campus + partner + scale(recoveries) + scale(student_leads) + scale(chapter_age), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$active_next_year == 1); n0 <- sum(d$active_next_year == 0)
cat("AUC:", round((sum(r[d$active_next_year == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
