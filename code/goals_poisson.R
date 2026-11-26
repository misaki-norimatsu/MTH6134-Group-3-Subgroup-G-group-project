source("code/load_data.R") #loading in data

ranks <- 1:24
new_away <- data.frame(opponent_rank = ranks, home_away = "Away")
new_home <- data.frame(opponent_rank = ranks, home_away = "Home")

# Poisson GLM ----
#goals scored
pois_full_scored <- glm(goals_scored ~ opponent_rank * home_away,
                        family = poisson, data = matches)
pois_scored <- update(pois_full_scored, . ~ . - opponent_rank:home_away)
anova(pois_scored, pois_full_scored, test = "Chisq") #interaction test
summary(pois_scored)

exp(cbind(RR = coef(pois_scored), confint.default(pois_scored))) #rate ratios + 95% CI
deviance(pois_scored) / df.residual(pois_scored) #dispersion, ~1 is fine

#fitted curves with 95% confidence bands
plot_pois <- function(fit, y, ylab, main) {
  plot(matches$opponent_rank, jitter(y, amount = 0.1),
       xlab = "Opponent rank", ylab = ylab, main = main, pch = 19,
       col = c("black", "red")[as.factor(matches$home_away)])
  for (i in 1:2) {
    nd <- list(new_away, new_home)[[i]]
    p <- predict(fit, newdata = nd, type = "link", se.fit = TRUE)
    matlines(ranks, exp(cbind(p$fit, p$fit - 1.96*p$se.fit, p$fit + 1.96*p$se.fit)),
             lty = c(1,2,2), col = c("black","red")[i])
  }
  legend("topleft", legend = c("Away","Home"), col = c("black","red"), pch = 19)
}
plot_pois(pois_scored, matches$goals_scored, "Goals scored", "Goals scored: Poisson model")

#diagnostics
plot(fitted(pois_scored), rstandard(pois_scored),
     xlab = "Fitted values", ylab = "Standardised deviance residuals",
     main = "Residuals vs fitted: Poisson goals scored")
abline(h = 0, lwd = 2)
plot(pois_scored, 4)
abline(h = 8/(46 - 2*3), lty = 2)

pois_scored_no8 <- update(pois_scored, data = matches[-8, ])
summary(pois_scored_no8)
exp(cbind(RR = coef(pois_scored_no8), confint.default(pois_scored_no8)))

#goals conceded
pois_full_conceded <- glm(goals_conceded ~ opponent_rank * home_away,
                          family = poisson, data = matches)
pois_conceded <- update(pois_full_conceded, . ~ . - opponent_rank:home_away)
anova(pois_conceded, pois_full_conceded, test = "Chisq")
summary(pois_conceded)
exp(cbind(RR = coef(pois_conceded), confint.default(pois_conceded)))
deviance(pois_conceded) / df.residual(pois_conceded)

plot_pois(pois_conceded, matches$goals_conceded, "Goals conceded", "Goals conceded: Poisson model")
plot(fitted(pois_conceded), rstandard(pois_conceded),
     xlab = "Fitted values", ylab = "Standardised deviance residuals",
     main = "Residuals vs fitted: Poisson goals conceded")
abline(h = 0, lwd = 2)
plot(pois_conceded, 4)
abline(h = 8/(46 - 2*3), lty = 2)