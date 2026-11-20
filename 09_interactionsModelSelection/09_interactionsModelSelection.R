# Interactions, Predicted Values & Model Selection --------------------------------------------

##### ------- learnings today ------- #####
# - Interactions, lm(y ~ x + z + x:z): when the effect of x depends on z (non-parallel lines)
# - Predicted values with predict(): turning coefficients into concrete scenarios (with a CI)
# - Visualising a model with and without an interaction using predicted values
# - Model selection: adjusted R-squared, AIC/BIC, and the F-test for nested models
# - Presenting several model specifications in one table (stargazer, with AIC/BIC)


##### ------- setup ------- #####

library(tidyverse)
library(stargazer) # regression tables

set.seed(123) # reproducibility

# How to use this script:
# - before class: read through the toolbox, run it line by line, and note what's unclear
# - in class: we stop at the "# >> guess first" lines -- write down your guess BEFORE running the code!
# - as before, the ggplot code is there to illustrate the concepts, you don't need to learn all of it

# same ESS data as the last weeks (Switzerland, round 9)
ESS9_CH <- read.csv("ESSData/ESS9_CH.csv")

ess <- ESS9_CH %>%
  select(stflife, hinctnta, health, agea, gndr) %>%
  rename(lifeSat = stflife,   # life satisfaction, 0 - 10
         income  = hinctnta,  # household income decile, 1 - 10
         age = agea,
         gender = gndr) %>%   # 1 = male, 2 = female
  filter(lifeSat <= 10, income <= 10, health <= 5, age < 999, gender <= 2) %>%
  mutate(goodHealth = 6 - health,              # 1 = very bad ... 5 = very good
         female = ifelse(gender == 2, 1, 0)) %>% # dummy: 1 = female, 0 = male (more next week)
  filter(goodHealth >= 2)                      # only 4 people with very bad health (1): we drop them


##### ------- toolbox ------- #####

# the new functions of today, on the ToothGrowth data (built into R):
# 60 guinea pigs got vitamin C at 3 doses (0.5, 1 or 2 mg/day), either as orange juice (OJ) or
# as a pure vitamin C supplement (VC); len = length of their teeth-growing cells
# look first: does the dose have the same effect with both delivery methods?
ggplot(ToothGrowth, aes(x = dose, y = len, colour = supp)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()

m_tooth <- lm(len ~ dose + supp + dose:supp, data = ToothGrowth) # dose:supp = the interaction term
summary(m_tooth)
# dose:suppVC is significant: the dose effect is ~4 units STEEPER with the supplement than with orange juice

# predicted value for a new guinea pig: a data frame with one column per predictor, one row per animal
new_pig <- data.frame(dose = 1.5, supp = "VC")
predict(m_tooth, newdata = new_pig)
predict(m_tooth, newdata = new_pig, interval = "confidence") # with a 95% CI

# is the interaction worth it? compare with the same model WITHOUT the interaction
m_tooth_add <- lm(len ~ dose + supp, data = ToothGrowth)
AIC(m_tooth_add, m_tooth)   # model quality, with a penalty per coefficient: smaller is better (part 4)
anova(m_tooth_add, m_tooth) # F-test: does the interaction improve the model?
stargazer(m_tooth_add, m_tooth, type = "text") # both models side by side (part 5)


##### ------- part 1: what is an interaction? income, health and life satisfaction ------- #####

# Policy question: does money make people happier? and is it the same whatever their health?
# look first: one line per health level
# (as in week 8, geom_smooth with a colour fits a separate line per group: here this is exactly what we want)
ggplot(ess, aes(x = income, y = lifeSat, colour = factor(goodHealth))) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.2) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_x_continuous(breaks = 1:10) +
  labs(colour = "good health") +
  theme_minimal()
# ?> are the lines parallel? for which health level is the line steepest?

# without interaction: ONE income slope for everybody, whatever their health (parallel lines)
m_add <- lm(lifeSat ~ income + goodHealth + age + female, data = ess)
summary(m_add)

# with interaction: we add the term income:goodHealth (income x goodHealth) to the same model
m_int <- lm(lifeSat ~ income + goodHealth + income:goodHealth + age + female, data = ess)
# (shortcut you will see online: income * goodHealth means exactly income + goodHealth + income:goodHealth)
summary(m_int)
# >> guess first: is the income:goodHealth coefficient positive or negative? what does its sign mean?
# how to read it:
# - income:            effect of one income decile when goodHealth = 0 (doesn't mean when we control for health! don't interpret alone!)
# - income:goodHealth: how the income effect changes for each step of better health
#   negative = income matters LESS for healthier people (and MORE for people in bad health)
# - its p-value tests H0: "the income effect is the same at every health level" (parallel lines)
b_int <- coef(m_int)
b_int["income"] + b_int["income:goodHealth"] * 2 # effect of one income decile in bad health (2)
b_int["income"] + b_int["income:goodHealth"] * 5 # effect of one income decile in very good health (5)
# ?> compare with the single income slope of m_add: is it closer to the bad- or the good-health slope? why?
#    (hint: table(ess$goodHealth))

# is the interaction worth it? the p-value of income:goodHealth tests it
# (part 4: more tools to compare models, like AIC)


##### ------- part 2: predicted values, the model WITHOUT interaction ------- #####

# coefficients are hard to communicate: "what do we predict for a given person?" is often clearer
# two women aged 45: one poor with average health, one rich with very good health
two_people <- data.frame(income = c(2, 9),
                         goodHealth = c(3, 5),
                         age = c(45, 45),
                         female = c(1, 1))

# >> guess first: what life satisfaction do you predict for each of them?
predict(m_add, newdata = two_people)

# the same by hand for the first person: a + b1*x1 + b2*x2 + ...
b <- coef(m_add)
b["(Intercept)"] + b["income"] * 2 + b["goodHealth"] * 3 + b["age"] * 45 + b["female"] * 1

# with a 95% CI for the AVERAGE life satisfaction of people like them
predict(m_add, newdata = two_people, interval = "confidence")

# --- a prediction plot: lifeSat across income, for bad vs very good health ---
# we vary income (1-10) and health (2 or 5), and keep the other variables at a *meaningful* value:
# a typical age (the mean), and one gender (here: women)
# expand_grid() makes one row for every combination (10 incomes x 2 health levels = 20 rows)
scenarios <- expand_grid(income = 1:10,
                         goodHealth = c(2, 5),
                         age = mean(ess$age),
                         female = 1)

pred_add <- predict(m_add, newdata = scenarios, interval = "confidence")
scenarios_add <- bind_cols(scenarios, as_tibble(pred_add)) # adds the columns fit, lwr, upr

ggplot(scenarios_add, aes(x = income, y = fit, colour = factor(goodHealth), fill = factor(goodHealth))) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = 1:10) +
  labs(y = "predicted life satisfaction (0-10)", colour = "good health", fill = "good health",
       subtitle = "model WITHOUT interaction (women, mean age)") +
  theme_minimal()
# ?> which matters more for life satisfaction here: going from the 1st to the 10th income decile,
#    or going from bad (2) to very good (5) health?
# >> the two lines are PARALLEL: this model FORCES income to have the same effect whatever your health


##### ------- part 3: predicted values, the SAME model WITH the interaction ------- #####

# with interactions, the coefficients are hard to read: predicted values are the best way to show them
# we re-use the SAME scenarios as in part 2, only the model changes
pred_int <- predict(m_int, newdata = scenarios, interval = "confidence")
scenarios_int <- bind_cols(scenarios, as_tibble(pred_int))

ggplot(scenarios_int, aes(x = income, y = fit, colour = factor(goodHealth), fill = factor(goodHealth))) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = 1:10) +
  labs(y = "predicted life satisfaction (0-10)", colour = "good health", fill = "good health",
       subtitle = "model WITH income x health interaction (women, mean age)") +
  theme_minimal()
# >> the lines are no longer parallel: the gap between bad and very good health shrinks as income rises
# ?> compare with the plot of part 2: for whom does the prediction change most?

# the two people from part 2, with the new model
predict(m_int, newdata = two_people, interval = "confidence")

# ?> try lifeSat ~ income + female + income:female + goodHealth + age: does the effect of income differ between men and women?
#    draw the predicted values for female = 0 and female = 1 to check

# --- a CONTINUOUS moderator: does the income effect depend on age? ---
m_age <- lm(lifeSat ~ income + age + income:age + goodHealth + female, data = ess)
summary(m_age)

# age has too many values for one line each: we pick 3 typical ones, low / mid / high
ages <- quantile(ess$age, c(0.05, 0.5, 0.95)) # 5% are younger than the 1st, 50% than the 2nd, 95% than the 3rd
ages

scenarios_age <- expand_grid(income = 1:10, age = ages, goodHealth = mean(ess$goodHealth), female = 1)
scenarios_age <- bind_cols(scenarios_age, as_tibble(predict(m_age, newdata = scenarios_age, interval = "confidence")))
scenarios_age$ageGroup <- factor(scenarios_age$age, labels = c("low (5%)", "mid (50%)", "high (95%)"))

ggplot(scenarios_age, aes(x = income, y = fit, colour = ageGroup, fill = ageGroup)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = 1:10) +
  labs(y = "predicted life satisfaction (0-10)", colour = "age", fill = "age",
       subtitle = "model WITH income x age interaction (women, mean health)") +
  theme_minimal()
# ?> does income matter more for the young or for the old?


##### ------- part 4: model selection: which model is "better"? ------- #####

# we now have 3 models, all fitted on the SAME data (same N!):
# m_add (no interaction), m_int (income x health), m_age (income x age)
# we also add a variable that is pure noise (it has nothing to do with life satisfaction)
ess$noise <- rnorm(nrow(ess))
m_noise <- lm(lifeSat ~ income + goodHealth + income:goodHealth + age + female + noise, data = ess)

# --- (a) R-squared vs adjusted R-squared (reminder from week 8) ---
# >> guess first: does R-squared go up when we add the noise? and adjusted R-squared?
summary(m_int)$r.squared
summary(m_noise)$r.squared
summary(m_int)$adj.r.squared
summary(m_noise)$adj.r.squared

# --- (b) AIC and BIC ---
# both measure how well the model fits, with a penalty for each extra predictor: SMALLER is better
# BIC penalises extra predictors more than AIC (it prefers simpler models)
AIC(m_add, m_int, m_age, m_noise)
BIC(m_add, m_int, m_age, m_noise)
# ?> which model does AIC choose? and BIC? do they agree?
# careful: AIC/BIC can only compare models fitted on the same data (same N, same y)

# --- (c) F-test for nested models ---
# "nested" = the bigger model contains all the predictors of the smaller one
# H0: the extra predictors add nothing (all their coefficients are 0)
anova(m_add, m_int)   # does the income x health interaction improve the model?
anova(m_int, m_noise) # does the noise improve the model?
# ?> compare the p-value of anova(m_add, m_int) with the p-value of income:goodHealth in summary(m_int)
#    (only 1 extra coefficient: the two tests give the same answer)

# >> model selection is a tool, not a rule: keep the variables your research question needs
#    (e.g. important controls), even if they don't "improve" AIC


##### ------- part 5: presenting the specifications in one table ------- #####

stargazer(m_add, m_int, m_age,
          type = "text",
          keep.stat = c("n", "adj.rsq", "aic", "bic"),
          dep.var.labels = "Life satisfaction (0-10)")
# ?> follow the age and female coefficients across the 3 columns: are they stable?
#    (stable coefficients across specifications = more confidence in your result: a "robustness check")
# ?> the income coefficient changes a lot between columns: why? (hint: part 1, income alone means "when goodHealth = 0")

# same table with 95% confidence intervals instead of standard errors
stargazer(m_add, m_int, m_age,
          type = "text",
          ci = TRUE, ci.level = 0.95,
          keep.stat = c("n", "adj.rsq", "aic", "bic"),
          dep.var.labels = "Life satisfaction (0-10)")
# (to save the table for a report: type = "latex" or "html" and out = "file", as in week 8)


##### ------- exercice (your turn) ------- #####

# Use a dataset and variables from your project. Fill in the blanks below (replace the ___ ):

# 1. An interaction: does the effect of your main variable depend on another variable (e.g. a group)?
ggplot(my_data, aes(x = ___, y = ___, colour = factor(___))) +   # look first!
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = FALSE)

my_model <- lm(___ ~ ___ + ___ + ___:___ + ___, data = my_data)
summary(my_model)

# 2. Show it with predicted values: vary your 2 interacting variables, fix the others at meaningful values
my_scenarios <- expand_grid(___ = ___,
                            ___ = c(___, ___),
                            ___ = mean(my_data$___))
my_scenarios <- bind_cols(my_scenarios, as_tibble(predict(my_model, newdata = my_scenarios, interval = "confidence")))

ggplot(my_scenarios, aes(x = ___, y = fit, colour = factor(___))) +
  geom_line()

# 3. Is the interaction worth it? Compare with the same model without it
my_model_add <- lm(___ ~ ___ + ___ + ___, data = my_data)
AIC(my_model_add, my_model)
stargazer(my_model_add, my_model, type = "text", keep.stat = c("n", "adj.rsq", "aic", "bic"))
# Which model would you report, and why? How would you write the result in one sentence for a policy report?
