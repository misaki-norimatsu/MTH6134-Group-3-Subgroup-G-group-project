#Example 2: Player playing time
#Response variable: minutes_played
#Explanatory variables considered: age, position, training_load
#Final explanatory variables: position, training_load
#Outcome type: Numerical
#Potential model: Linear regression

#Load the data
source("code/load_data.R")

#Prepare categorical variables
players$team <- factor(players$team)
players$position <- factor(players$position)

#Linear model EDA

#Summary statistics
summary(players[, c("minutes_played", "age", "training_load")])

#Distribution of playing time
hist(players$minutes_played,
     main = "Distribution of Minutes Played",
     xlab = "Minutes Played")

#Playing time by position
boxplot(minutes_played ~ position,
        data = players,
        main = "Minutes Played by Position",
        xlab = "Position",
        ylab = "Minutes Played")

#Playing time by training load
plot(players$training_load, players$minutes_played,
     main = "Minutes Played vs Training Load",
     xlab = "Training Load",
     ylab = "Minutes Played")

#Playing time by age
plot(players$age, players$minutes_played,
     main = "Minutes Played vs Age",
     xlab = "Age",
     ylab = "Minutes Played")

#Full model for example 2
model_minutes_full <- lm(
  minutes_played ~ age + position + training_load,
  data = players
)

#Reduced model without age
model_minutes_reduced <- lm(
  minutes_played ~ position + training_load,
  data = players
)

#ANOVA model comparison
#Compare the full model with the reduced model to test whether age improves the model
anova(model_minutes_reduced, model_minutes_full)

#Interaction model
model_minutes_interaction <- lm(
  minutes_played ~ (age + position + training_load)^2,
  data = players
)

#Compare the full additive model with the interaction model
anova(model_minutes_full, model_minutes_interaction)

#Analysis of interaction model:
#The ANOVA comparison between the full additive model and the interaction model gave an F-statistic of 0.8246 and a p-value of 0.567.
#Since the p-value is greater than 0.05, the interaction terms are not statistically significant overall.
#This suggests that there is insufficient evidence that the relationship between playing time and one explanatory variable depends on another explanatory variable.
#Therefore, adding interaction terms does not significantly improve the model, and the simpler additive model is preferred.
#The additive model was retained, with age subsequently removed because it did not significantly improve the model (p = 0.806).

#Select the reduced model as the final model because age does not significantly improve the model
model_minutes <- model_minutes_reduced

#The results of the final model
summary(model_minutes)

#Calculate 95% confidence intervals for the model coefficients
confint(model_minutes, level = 0.95)

#Analysis of example 2:
#The model examines how position and training load are associated with players' minutes played.
#The ANOVA comparison gave a p-value of 0.806, which is greater than 0.05.
#This suggests that including age does not significantly improve the model after accounting for position and training load.
#Therefore, the reduced model containing position and training_load was selected as the final model.
#The coefficients in the model summary show the estimated differences in playing time associated with each explanatory variable, holding the other variable constant.

#Residuals and diagnostics for example 2:
#Four diagnostic plots
par(mfrow = c(2, 2))
par(mar = c(4, 4, 2, 1))
plot(model_minutes, which = 1)
plot(model_minutes, which = 2)
plot(model_minutes, which = 4)
plot(model_minutes, which = 5)
par(mfrow = c(1, 1))

#Calculate residuals
predicted_minutes <- fitted(model_minutes)
raw_residuals_minutes <- residuals(model_minutes)
head(data.frame(
  observed = players$minutes_played,
  predicted = predicted_minutes,
  residual = raw_residuals_minutes
))

#Largest absolute studentised residuals
head(sort(abs(rstudent(model_minutes)), decreasing = TRUE), 5)

#Cook's distances
cook_minutes <- cooks.distance(model_minutes)
head(sort(cook_minutes, decreasing = TRUE), 5)

#Rough screening threshold
4 / nrow(players)

#Analysis from residuals and diagnostics:
#The residuals versus fitted plot shows no strong systematic pattern, suggesting that the linearity assumption is reasonably satisfied.
#The Normal Q-Q plot shows that most points follow the reference line, suggesting that the residuals are approximately normally distributed, although there are some deviations at the tails.
#The residuals show no obvious funnel-shaped pattern, suggesting that the constant variance assumption is reasonably satisfied.
#Cook's distance identifies some potentially influential observations, particularly observations 531, 43 and 297.
#These observations exceed the rough 4/n screening threshold, but this does not mean they should automatically be removed.
#The largest absolute studentised residual is approximately 2.88, suggesting that there are no extremely large residuals based on the common threshold of 3.
#Overall, the diagnostic plots suggest that the final model provides a reasonably acceptable fit, although some observations have potential influence.

#Identify the five observations with the largest Cook's distances
players[order(cook_minutes, decreasing = TRUE)[1:5], ]

#Identify the five observations with the largest absolute studentised residuals
players[order(abs(rstudent(model_minutes)), decreasing = TRUE)[1:5], ]
