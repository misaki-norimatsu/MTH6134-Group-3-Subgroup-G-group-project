#Consider a binary outcome in the data and fit a model for it.

library(arm)
library(MASS)

source("code/load_data.R")

#The variable injured is binomial, with 1 injured and 0 not injured, so a binomial glm is appropriate.

#Eda
mean(league$injured) #proportion of overall injured
xtabs(injured~prev_injuries, data=league)/ xtabs(~ prev_injuries, data=league) #proportions of injured by previous injuries, as other groups are continuous.
summary(league) #Overall injury rate  620 players across 24 teams, and mean averages of other variables.

glm_null<- glm(injured~1, data= league, family="binomial") #Start null model, no predictors
summary(glm_null)


glm<-glm(injured ~ age + minutes_played + bmi + training_load + prev_injuries, data = league, family = "binomial")
summary(glm)
anova(glm, test = "Chisq") #Residual deviance lower than null model so predictors improve fit over null.

#Age, and previous injuries have very low p values so is strongly significant predictor of injuries and signifcantly reduce the deviance. Training load is also a significant predictor. As these are positive coefficients estimates, this suggests that as age, training load, and previous injuries increase, the probability of injuries increase. 
#Minutes played, and BMI have p values greater than 5% so are not significant predictors of injury and do nore reduce the deviance.
#The residual deviance is decreased than the null deviance with all 5 variables.

exp(summary(glm)$coef[2,1]) #1 is the estimate column 2 is age row.
#The odds for having injuries for players that are older increase by 11.1%. Each extra year of age multiplies odds of injury by 1.11, with same other variables.
exp(summary(glm)$coef[5,1])
#The odds for having injuries for players that have a higher training load increase by 35.4%. Each extra traing load multiplies odds of injury by 1.354, with same other variables.
exp(summary(glm)$coef[6,1])
#The odds for having injuries for players that have previous injuries increase by 67.1%. Each extra previous injury multiplies odds of injury by 1.671, with same other variables.

confint(glm)
#Minutes played and bmi include 0 in the Confidence Interval which means it could be 0 and have no significant effect on probability of injury.

par(mfrow=c(1,2))
plot(fitted(glm), resid(glm, type="deviance"),
     xlab="Fitted", ylab="Deviance Residual", main="Linear fit")
plot(fitted(glm), resid(glm, type="pearson"),
     xlab="Fitted", ylab="Pearson Residual", main="Linear fit")
par(mfrow=c(1,1))

#The residual vs fitted plot have two curved lines of points which is expected for a binary response variable. The symmetric residuals are two smooth curves. The pearson and deviance residual plots look similar, however pearson have more curvature. Could test interaction, transformation or polynomial terms.

binnedplot(x = fitted(glm),
           y = resid(glm),
           xlab = "Fitted probability")

#Most points are within the bands, suggesting an acceptable fit, however they are not very centered around the zero line, and 6 points are outside which may indicate some lack of fit, with the model not capturing the relationship between injuries and other explanatory variables. 

glm_1<- glm(injured~age +minutes_played+training_load+prev_injuries, data=league, family="binomial")
anova(glm_1, glm, test="Chisq") #p=0.514>0.05 so drop bmi

glm_1.1<- glm(injured~age +training_load+prev_injuries, data=league, family="binomial")
anova(glm_1.1, glm_1, test="Chisq") #p=0.5853>0.05 so drop minutes_played

glm_2<-glm(injured ~ age * minutes_played, data = league, family = "binomial")
summary(glm_2)

#All the terms in this model are not significant. The difference between ages and minutes played is not significant. This suggests age, minutes played and their interaction are not good predictors of injuries by themselves.


glm_3<-glm(injured ~ age * training_load, data = league, family = "binomial")
summary(glm_3)

#All the terms in this model are significant. The difference between ages and training load is significant as their interaction is significant, may be necessary to include interaction in model.

glm_full_interaction<-glm(injured ~ age + minutes_played + bmi + training_load + prev_injuries +  age * training_load, data = league, family = "binomial")
summary(glm_full_interaction)

#The effect of age on log odds of injuries is -2.560e-01, when training load is not considered. With the interaction term (1.100e-01) this change in log odds of injuries per unit increase in training load. Age increases by 0.11 for each extra training load. The effect if age depending on training load is p=0.000359 so is strongly statistically significant.

anova(glm, glm_full_interaction, test= "Chisq")
#The p values is 0.0002387 so adding the interaction did significantly improve the fit.


r1<-residuals(glm)
r2<-residuals(glm_full_interaction)
common_ylim <- range(c(r1, r2))

par(mfrow=c(1,2))
plot(fitted(glm_full_interaction), resid(glm_full_interaction, type="deviance"),
     xlab="Fitted", ylab="Deviance Residual", ylim= common_ylim, main="Linear fit")
plot(fitted(glm_full_interaction), resid(glm_full_interaction, type="pearson"),
     xlab="Fitted", ylab="Pearson Residual", ylim= c(-1,5), main="Linear fit")
par(mfrow=c(1,1))
#The model with interaction has wider range of probabilities up to 0.8, and has a changed density of points.

binnedplot(x = fitted(glm_full_interaction),
           y = resid(glm_full_interaction),
           xlab = "Fitted probability")
#More of the points are within the bands, suggesting an acceptable fit, however they are not very centered around the zero line with most underneath, and 6 points are outside which may indicate some lack of fit, with the model not capturing the relationship between injuries and other explanatory variables. 

glm_4<-glm(injured ~ age * prev_injuries, data = league, family = "binomial")
summary(glm_4)

#The interaction is not significant.

glm_5<-glm(injured ~ age * bmi, data = league, family = "binomial")
summary(glm_5)

#The interaction is slightly significant, however it is less significant then training_load so have focused on training_load. BMI was removed so this was not included.

glm_6<-glm(injured ~ training_load * prev_injuries, data = league, family = "binomial")
summary(glm_6)

#The interaction is not significant.

#When analysing the significant variables, the interaction that is most significant is between age and training load.

glm_7<- glm(injured ~ age* training_load +prev_injuries, data =league, family="binomial")
summary(glm_7) #All terms are signigcant
anova(glm_1.1, glm_7, test="Chisq") #Adding interaction reduces deviance significantly.

binnedplot(x = fitted(glm_7),
           y = residuals(glm_7,type="response"),
           xlab = "Fitted probability",
)
#Goodness of fit test with binned plot because binomial. Most points fall within bands with 3 outside. Around 0 with no curve, so no clear evidence of lack of fit.

qqnorm(rstandard(glm_7, type= "deviance"));qqline(rstandard(glm_7, type= "deviance"))
#Plot is 2 seperate lines not follwing qqline. Deviance residuals for binomial data make qqplot not useful for checking fit so binned residual is used.
r<-rstandard(glm_7, type ="deviance")
par(mfrow=c(1,2))
plot(fitted(glm_7),r,xlab="Fitted Values",ylab="Standard deviance residuals")
abline(h=0,lty=2)
qqnorm(r);qqline (r)
par (mfrow=c(1,1))

glm_8<- glm(injured~age*training_load + prev_injuries + age*bmi, data=league, family= "binomial")
summary(glm_8)
anova (glm_7, glm_8, test= "Chisq")
#There is no evidence  that the interaction term age and bmi improves fit, so glm_7 remains the final model and this interaction is not included.

#odds ratios
confint(glm_7)
exp(cbind(OR=coef(glm_7), confint.default(glm_7))) # The intervals for the models coefiicents all exclude 1 so are significant.Interaction and previous injury multiples odds of injury.
#Odds ratio for age at mean training load is 1.10 with 95% CI [1.04,1.17]. The interval does not include 1 so older players have higher odds of injury at average training load, which is as expected.


#Final model: logit(p)= B0+B1*age+b2*training_load+b3*age:training_load +b4*prev_injuries (dropped minutes_played and bmi because not significant by aic)

##Overall, the binomial model has a good fit, even with interaction added, although the residual deviance decrease, it does not explain all of the variance or relationship between the variables. All variables are significant, AIC is lowest and binned plot has most points within bands, however the points outside show fit is not perfect.

