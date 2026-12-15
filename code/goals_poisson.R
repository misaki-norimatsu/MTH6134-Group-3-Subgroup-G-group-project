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

# Poisson model: interaction ----
# Interaction between opponent rank and home/away not significant for goals scored
# (deviance drop 0.36 on 1 df, p=0.548) or goals conceded (0.13 on 1 df, p=0.716), so dropped in both

# Goals scored ----
# log(E[goals scored]) = -0.899 + 0.054 x opponent rank + 0.693 x Home
# Opponent rank: rate ratio 1.056 (95% CI 1.017 to 1.097), p=0.005
#   each place lower an opponent sits multiplies expected goals by about 1.06 (a 5.6% increase)
# Home: rate ratio 2.00 (95% CI 1.17 to 3.42), p=0.011
#   Ashford's expected goals at home are double those away against the same opponent
#   (coefficient 0.693 = ln 2, as home mean 1.74 is exactly double away mean 0.87)
# Expected goals away: about 0.43 vs top team, 1.50 vs bottom team; at home these double to 0.86 and 3.00
# Residual deviance 49.79 on 43 df, dispersion approx 1.16, so the Poisson assumption is reasonable

# Goals conceded ----
# log(E[goals conceded]) = 0.673 - 0.052 x opponent rank - 0.654 x Home
# Opponent rank: rate ratio 0.949 (95% CI 0.906 to 0.995), p=0.029
#   each place lower an opponent sits reduces expected goals conceded by about 5%
# Home: rate ratio 0.52 (95% CI 0.27 to 1.02), p=0.056
#   Ashford concede about half as many goals at home, but the CI just includes 1, so only borderline evidence
#   (in the linear model this was significant, p=0.016)
# Residual deviance 32.80 on 43 df, dispersion approx 0.76 (<1, underdispersed)
#   so standard errors are slightly conservative, p-values if anything too large

# Unlike the linear model, fitted values and confidence bands can't go below 0

# Poisson model without match 8 (8-0 home win vs bottom team) ----
# Match 8 also influential in the Poisson model (Cook's distance [X], above 0.2 threshold)
# Without match 8:
# Opponent rank: rate ratio 1.034 (95% CI 0.993 to 1.077), p=0.105, no longer significant
#   effect drops from 5.6% to 3.4% more expected goals per place lower the opponent sits
# Home: rate ratio 1.71 (95% CI 0.97 to 2.98), p=0.061, no longer significant at 5%
#   still about 70% more expected goals at home, but the CI now just includes 1
# Residual deviance 42.39 on 42 df, dispersion approx 1.01, Poisson fit good
# Both effects stay in the same direction, but neither is significant at 5% without this one match
# Differs from the linear model, where home advantage stayed significant (p=0.037) without match 8

# Overall ----
# Poisson GLM more appropriate than linear model for goal counts (no negative predictions, dispersion okay)
# Ashford score more at home and against lower-ranked teams, and concede fewer against lower-ranked teams
# Evidence is moderate: goals scored effects partly rely on a single 8-0 win, and with only 46 matches there is limited power to detect these effects

# Extra checks for the Poisson models ----

# 1. Does each model fit well? (p above 0.05 = no sign of a bad fit)
pchisq(deviance(pois_scored), df.residual(pois_scored), lower.tail = FALSE)     # 0.22
pchisq(deviance(pois_conceded), df.residual(pois_conceded), lower.tail = FALSE) # 0.87

# 2. Do we need both opponent rank and home advantage? (p below 0.05 = keep)
drop1(pois_scored, test = "Chisq")    # rank p = 0.004, home p = 0.009
drop1(pois_conceded, test = "Chisq")  # rank p = 0.027, home p = 0.0496 (borderline)

# 3. Rate ratios with 95% confidence intervals (use these in the report)
exp(cbind(RR = coef(pois_scored), confint(pois_scored)))
exp(cbind(RR = coef(pois_conceded), confint(pois_conceded)))

# 4. How much does the 8-0 win (match 8) affect the results?
cooks.distance(pois_scored)[8]            # 0.64, well above the 0.2 threshold
drop1(pois_scored_no8, test = "Chisq")    # without it: rank p = 0.10, home p = 0.06

# 5. Diagnostic figure for the report (goals scored)
res_scored <- rstandard(pois_scored)
par(mfrow = c(1, 2))
plot(fitted(pois_scored), res_scored, pch = 19,
     xlab = "Fitted values", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)
qqnorm(res_scored, pch = 19, main = "")
qqline(res_scored, col = "red")
par(mfrow = c(1, 1))
