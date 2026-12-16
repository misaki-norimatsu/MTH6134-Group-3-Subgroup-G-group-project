# Poisson models: how are home advantage and opponent rank associated with
# the goals Ashford United score and concede?

source("code/load_data.R") # loads the matches data

#EDA ----
prop.table(xtabs(goals_scored~home_away, data=matches)) #proportions
prop.table(xtabs(goals_conceded~home_away, data=matches)) #proportions
summary(matches) #averages

ranks <- 1:24
new_away <- data.frame(opponent_rank = ranks, home_away = "Away")
new_home <- data.frame(opponent_rank = ranks, home_away = "Home")

# Plot of fitted curves with 95% confidence bands
plot_pois <- function(fit, y, ylab, main) {
  plot(matches$opponent_rank, jitter(y, amount = 0.1),
       xlab = "Opponent rank", ylab = ylab, main = main, pch = 19,
       col = c("black", "red")[as.factor(matches$home_away)])
  for (i in 1:2) {
    nd <- list(new_away, new_home)[[i]]
    p <- predict(fit, newdata = nd, type = "link", se.fit = TRUE)
    matlines(ranks, exp(cbind(p$fit, p$fit - 1.96*p$se.fit, p$fit + 1.96*p$se.fit)),
             lty = c(1, 2, 2), col = c("black", "red")[i])
  }
  legend("topleft", legend = c("Away", "Home"), col = c("black", "red"), pch = 19)
}

# Goals scored ----

# Model selection: likelihood ratio tests
pois_full_scored <- glm(goals_scored ~ opponent_rank * home_away,
                        family = poisson, data = matches)
pois_scored <- update(pois_full_scored, . ~ . - opponent_rank:home_away)
anova(pois_scored, pois_full_scored, test = "Chisq") # interaction p = 0.548, dropped
drop1(pois_scored, test = "Chisq")                   # rank p = 0.004, home p = 0.009, both kept
summary(pois_scored)

# Rate ratios with 95% profile likelihood confidence intervals
exp(cbind(RR = coef(pois_scored), confint(pois_scored)))

# Expected goals against the top and bottom teams, away then home
predict(pois_scored, newdata = new_away[c(1, 24), ], type = "response") # 0.43, 1.50
predict(pois_scored, newdata = new_home[c(1, 24), ], type = "response") # 0.86, 3.00

# Goodness of fit and dispersion
pchisq(deviance(pois_scored), df.residual(pois_scored), lower.tail = FALSE) # p = 0.22
deviance(pois_scored) / df.residual(pois_scored)                            # 1.16

plot_pois(pois_scored, matches$goals_scored, "Goals scored", "Goals scored: Poisson model")

# Diagnostic figure for the report
res_scored <- rstandard(pois_scored, type = "deviance")
par(mfrow = c(1, 2))
plot(fitted(pois_scored), res_scored, pch = 19,
     xlab = "Fitted values", ylab = "Standardised deviance residuals", main =  "Residuals vs Fitted")
abline(h = 0, lty = 2)

qqnorm(res_scored, pch = 19, main="Q-Q Residuals")
qqline(res_scored, col = "red")
par(mfrow = c(1, 1))

# Influence: Cook's distance
plot(pois_scored, 4)
abline(h = 8/(46 - 2*3), lty = 2) # threshold = 0.2
cooks.distance(pois_scored)[8]    # match 8 (8-0 home win vs bottom team) = 0.64

# Refit without match 8
pois_scored_no8 <- update(pois_scored, data = matches[-8, ])
summary(pois_scored_no8)
drop1(pois_scored_no8, test = "Chisq") # rank p = 0.10, home p = 0.06
exp(cbind(RR = coef(pois_scored_no8), confint(pois_scored_no8)))

# Goals conceded ----

# Model selection: likelihood ratio tests
pois_full_conceded <- glm(goals_conceded ~ opponent_rank * home_away,
                          family = poisson, data = matches)
pois_conceded <- update(pois_full_conceded, . ~ . - opponent_rank:home_away)
anova(pois_conceded, pois_full_conceded, test = "Chisq") # interaction p = 0.716, dropped
drop1(pois_conceded, test = "Chisq")                     # rank p = 0.027, home p = 0.0496
summary(pois_conceded)

# Rate ratios with 95% profile likelihood confidence intervals
exp(cbind(RR = coef(pois_conceded), confint(pois_conceded)))

# Goodness of fit and dispersion
pchisq(deviance(pois_conceded), df.residual(pois_conceded), lower.tail = FALSE) # p = 0.87
deviance(pois_conceded) / df.residual(pois_conceded)                            # 0.76

plot_pois(pois_conceded, matches$goals_conceded, "Goals conceded", "Goals conceded: Poisson model")

# Diagnostic plots
res_conceded <- rstandard(pois_conceded, type = "deviance")
par(mfrow = c(1, 2))
plot(fitted(pois_conceded), res_conceded, pch = 19,
     xlab = "Fitted values", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)
qqnorm(res_conceded, pch = 19, main = "")
qqline(res_conceded, col = "red")
par(mfrow = c(1, 1))
plot(pois_conceded, 4)
abline(h = 8/(46 - 2*3), lty = 2) # no match is above the 0.2 threshold

# Notes on the results ----

# p-values are from likelihood ratio tests, intervals are 95% profile likelihood

# Goals scored
# log(E[goals scored]) = -0.899 + 0.054 x opponent rank + 0.693 x Home
# Opponent rank: rate ratio 1.056 (95% CI 1.017 to 1.098), p = 0.004
#   each place lower an opponent sits is associated with about 5.6% more expected goals
# Home: rate ratio 2.00 (95% CI 1.18 to 3.49), p = 0.009
#   expected goals at home are double those away against the same opponent
# Residual deviance 49.78 on 43 df (p = 0.22), dispersion 1.16, no evidence of a poor fit

# Goals conceded
# log(E[goals conceded]) = 0.673 - 0.052 x opponent rank - 0.654 x Home
# Opponent rank: rate ratio 0.949 (95% CI 0.905 to 0.994), p = 0.027
#   each place lower an opponent sits is associated with about 5% fewer expected goals conceded
# Home: rate ratio 0.52 (95% CI 0.26 to 0.999), p = 0.0496
#   about half as many goals conceded at home, but this is borderline evidence
# Residual deviance 32.80 on 43 df (p = 0.87), dispersion 0.76 (slightly underdispersed)
#   so the confidence intervals may be slightly wider than necessary

# Goals scored without match 8
# Opponent rank: rate ratio 1.034 (95% CI 0.993 to 1.078), p = 0.10
# Home: rate ratio 1.71 (95% CI 0.98 to 3.03), p = 0.06
# Both associations keep the same direction, but neither is significant at 5% without this match
# Match 8 is kept because it is a genuine result, but goals scored findings need some caution

# Overall
# Ashford score more at home and against lower-ranked teams, and concede fewer
# against lower-ranked teams. The evidence is moderate: the goals scored results partly
# rely on one 8-0 win, and there are only 46 matches.