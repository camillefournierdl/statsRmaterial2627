# Dummies, Categorical Predictors & Model Selection --------------------------------------------

##### ------- learnings today ------- #####
# - Dummy variables (0/1): what their coefficient means (a difference between two group means)
# - Categorical predictors with more than 2 groups: dummies, the reference category, relevel()
# - Does a categorical variable matter overall? anova(), and which groups differ? Tukey pairwise tests
# - Model selection: adjusted R-squared, AIC/BIC, and the F-test for nested models
# - Presenting several model specifications in one table (stargazer, with AIC/BIC)

##### ------- setup ------- #####

library(tidyverse)
library(stargazer) # regression tables
library(emmeans)   # group means from a model + Tukey tests (install.packages("emmeans") if needed)

set.seed(123) # reproducibility

# How to use this script:
# - before class: read through the toolbox, run it line by line, and note what's unclear
# - in class: we stop at the "# >> guess first" lines -- write down your guess BEFORE running the code!
# - as before, the ggplot code is there to illustrate the concepts, you don't need to learn all of it

# same ESS data as last week (Switzerland, round 9), with 2 extra variables: gender and education level
ESS9_CH <- read.csv("ESSData/ESS9_CH.csv")

ess <- ESS9_CH %>%
  select(stflife, hinctnta, health, agea, gndr, eisced) %>%
  rename(lifeSat = stflife,   # life satisfaction, 0 (extremely dissatisfied) - 10 (extremely satisfied)
         income  = hinctnta,  # household income decile, 1 - 10
         age = agea,
         gender = gndr,       # 1 = male, 2 = female
         eduLevel = eisced)   # education level, 1 (less than lower secondary) - 7 (MA level or higher)

# as last week: we filter ONCE on all the variables we will use (missing = 7/8/9, 55, 77/88/99, 999)
ess <- ess %>%
  filter(lifeSat <= 10, income <= 10, health <= 5, age < 999, gender <= 2, eduLevel <= 7) %>%
  mutate(goodHealth = 6 - health) # reversed: 1 = very bad ... 5 = very good


##### ------- toolbox ------- #####

# the new functions of today, on the iris data
class(iris$Species) # a factor: a categorical variable with 3 levels

# look first: petal width in each species
ggplot(iris, aes(x = Species, y = Petal.Width)) +
  geom_boxplot() +
  theme_minimal()

m_species <- lm(Petal.Width ~ Species, data = iris) # lm() creates the dummy variables for you
summary(m_species) # "setosa" is the reference category: it doesn't get a coefficient

iris$Species_refVirg <- relevel(iris$Species, ref = "virginica") # change the reference category
lm(Petal.Width ~ Species_refVirg, data = iris)                     # now the differences are to virginica
anova(m_species)   # one F-test: does Species matter at all?
emm_species <- emmeans(m_species, ~ Species) # the mean of each group, according to the model
pairs(emm_species, adjust = "tukey")          # which groups differ from each other?
AIC(m_species)     # a measure of model quality: smaller is better (part 5)


##### ------- part 1: a dummy variable ------- #####

# a dummy is a variable that is 0 or 1: here 1 = female, 0 = male
ess <- ess %>% mutate(female = ifelse(gender == 2, 1, 0))
table(ess$gender, ess$female) # always check your recoding!

# look first: life satisfaction of men and women
ggplot(ess, aes(x = factor(female), y = lifeSat)) +
  geom_boxplot() +
  labs(x = "female (0 = male, 1 = female)") +
  theme_minimal()

# >> guess first: the slope of a 0/1 variable is the difference between which two numbers?
m_female <- lm(lifeSat ~ female, data = ess)
summary(m_female)

ess %>%
  group_by(female) %>%
  summarise(mean_lifeSat = mean(lifeSat))
# >> intercept = mean of men (female = 0), slope = mean of women - mean of men
#    (you could do the same comparison as a two-sample t-test, week 6!)

##### ------- part 2: a categorical variable with more than 2 groups ------- #####

table(ess$eduLevel)
# eduLevel is coded 1-7, but the steps are not "equal": we group it into 3 meaningful categories
ess <- ess %>%
  mutate(edu3 = case_when(eduLevel %in% c(1, 2)    ~ "lower secondary",
                          eduLevel %in% c(3, 4)    ~ "upper secondary",
                          eduLevel %in% c(5, 6, 7) ~ "tertiary"))

# factor() tells R the order of the categories (the first one will be the reference)
ess <- ess %>%
  mutate(edu3 = factor(edu3, levels = c("lower secondary", "upper secondary", "tertiary")))

table(ess$eduLevel, ess$edu3) # check the recoding

# look first: life satisfaction by education group
ggplot(ess, aes(x = edu3, y = lifeSat)) +
  geom_boxplot() +
  stat_summary(fun = mean, colour = "red") + # red dot = mean of the group
  theme_minimal()

m_edu_only <- lm(lifeSat ~ edu3, data = ess)
summary(m_edu_only)

m_edu <- lm(lifeSat ~ income + goodHealth + age + female + edu3, data = ess)
summary(m_edu)
# lm() made 2 dummies (upper secondary, tertiary). The first level, "lower secondary", is the reference:
# - edu3tertiary: difference in lifeSat between tertiary and lower secondary educated people,
#   holding income, health, age and gender constant
# ?> why is there no coefficient for "lower secondary"? (hint: what would a 3rd dummy add?)
# ?> compare the female coefficient here with the one in part 1: does it change? why? (think of last week)

# changing the reference category
ess <- ess %>% mutate(edu3_refTert = relevel(edu3, ref = "tertiary"))
m_edu_refTert <- lm(lifeSat ~ income + goodHealth + age + female + edu3_refTert, data = ess)

# >> guess first: which coefficients will change? which will stay the same?
summary(m_edu)
summary(m_edu_refTert)
# >> only the education coefficients change (they are differences to another group); the model is the same

# ?> why not simply put eduLevel (1-7) in the model as a number? what would we assume about each step?


##### ------- part 3: does education matter overall? which groups differ? ------- #####

# summary() tests each dummy against the reference group only.
# anova() gives ONE test per variable: H0 = "all education groups have the same lifeSat (given the other predictors)"
anova(m_edu)
# >> look at the edu3 row: Df = 2 (2 dummies), and its p-value

# but which groups differ? we compare all pairs of groups, with a Tukey correction
# (many tests = more chances of a false positive, the Tukey correction accounts for that)
emm_edu <- emmeans(m_edu, ~ edu3) # mean lifeSat of each group, at average values of the other predictors
emm_edu
pairs(emm_edu, adjust = "tukey")

# a plot of the model's group means with their 95% CI
emm_edu_df <- as.data.frame(emm_edu)

ggplot(emm_edu_df, aes(x = edu3, y = emmean)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.1) +
  labs(x = "education", y = "adjusted mean life satisfaction") +
  theme_minimal()
# ?> which pairs are significantly different? does it match what you see on the plot?


##### ------- part 4: a category with no order: comparing surveys ------- #####

# education has an order. Some categories don't: countries, survey years, parties...
# we stack 4 ESS surveys (2 countries, 2 rounds each), keeping the same variables in each
ess9_ch  <- read.csv("ESSData/ESS9_CH.csv")    %>% select(stflife, hinctnta, health) %>% mutate(survey = "CH round 9")
ess10_ch <- read.csv("ESSData/ESS10_CHData.csv") %>% select(stflife, hinctnta, health) %>% mutate(survey = "CH round 10")
ess8_de  <- read.csv("ESSData/ESS8_DE.csv")    %>% select(stflife, hinctnta, health) %>% mutate(survey = "DE round 8")
ess9_de  <- read.csv("ESSData/ESS9_DE.csv")    %>% select(stflife, hinctnta, health) %>% mutate(survey = "DE round 9")

surveys <- bind_rows(ess9_ch, ess10_ch, ess8_de, ess9_de) # puts the datasets on top of each other

surveys <- surveys %>%
  rename(lifeSat = stflife, income = hinctnta) %>%
  filter(lifeSat <= 10, income <= 10, health <= 5) %>%
  mutate(goodHealth = 6 - health)

table(surveys$survey)

# look first: life satisfaction in each survey
ggplot(surveys, aes(x = survey, y = lifeSat)) +
  geom_boxplot() +
  stat_summary(fun = mean, colour = "red") +
  theme_minimal()

# >> guess first: which survey will be the reference category? (hint: R sorts text alphabetically)
m_survey <- lm(lifeSat ~ income + goodHealth + survey, data = surveys)
summary(m_survey)
anova(m_survey)

emm_survey <- emmeans(m_survey, ~ survey)
pairs(emm_survey, adjust = "tukey")
# ?> is life satisfaction different between the two countries? between the two rounds within a country?


##### ------- part 5: model selection: which model is "better"? ------- #####

# back to the Swiss data. We build models step by step, all on the SAME data (same N!)
m_base     <- lm(lifeSat ~ income + goodHealth, data = ess)
m_controls <- lm(lifeSat ~ income + goodHealth + age + female, data = ess)
m_full     <- lm(lifeSat ~ income + goodHealth + age + female + edu3, data = ess) # = m_edu

# we also add a variable that is pure noise (it has nothing to do with life satisfaction)
ess$noise <- rnorm(nrow(ess))
m_noise <- lm(lifeSat ~ income + goodHealth + age + female + edu3 + noise, data = ess)

# --- (a) R-squared vs adjusted R-squared (reminder from last week) ---
# >> guess first: does R-squared go up when we add the noise? and adjusted R-squared?
summary(m_full)$r.squared
summary(m_noise)$r.squared
summary(m_full)$adj.r.squared
summary(m_noise)$adj.r.squared

# --- (b) AIC and BIC ---
# both measure how well the model fits, with a penalty for each extra predictor: SMALLER is better
# BIC penalises extra predictors more than AIC (it prefers simpler models)
AIC(m_base, m_controls, m_full, m_noise)
BIC(m_base, m_controls, m_full, m_noise)
# ?> which model does AIC choose? and BIC? do they agree?
# careful: AIC/BIC can only compare models fitted on the same data (same N, same y)

# --- (c) F-test for nested models ---
# "nested" = the bigger model contains all the predictors of the smaller one
# H0: the extra predictors add nothing (all their coefficients are 0)
anova(m_controls, m_full) # do the 2 education dummies improve the model?
anova(m_full, m_noise)    # does the noise improve the model?
# ?> compare the p-value of anova(m_controls, m_full) with the edu3 row of anova(m_edu) in part 3

# >> model selection is a tool, not a rule: keep the variables your research question needs
#    (e.g. important controls), even if they don't "improve" AIC


##### ------- part 6: presenting the specifications in one table ------- #####

stargazer(m_base, m_controls, m_full,
          type = "text",
          keep.stat = c("n", "adj.rsq", "aic", "bic"),
          dep.var.labels = "Life satisfaction (0-10)")
# ?> follow the income and goodHealth coefficients across the 3 columns: are they stable?
#    (stable coefficients across specifications = more confidence in your result: a "robustness check")

# same table with 95% confidence intervals instead of standard errors
stargazer(m_base, m_controls, m_full,
          type = "text",
          ci = TRUE, ci.level = 0.95,
          keep.stat = c("n", "adj.rsq", "aic", "bic"),
          dep.var.labels = "Life satisfaction (0-10)")
# (to save the table for a report: type = "latex" or "html" and out = "file", as last week)


##### ------- exercice (your turn) ------- #####

# Use a dataset and variables from your project. Fill in the blanks below (replace the ___ ):
# 1. Use a variable with a dummy (0/1, e.g. gender) or a find a factor with a few meaningful categories
#    (check your recoding with table()!)

# 2. Look first: a boxplot of your outcome by your new category

# 3. Fit 3 specifications (from simple to more controls), on the same data
spec1 <- lm(___ ~ ___, data = my_data)
spec2 <- lm(___ ~ ___ + ___, data = my_data)
spec3 <- lm(___ ~ ___ + ___ + my_category, data = my_data)

# 4. Does your category matter overall? Which groups differ?
anova(___)
pairs(emmeans(___, ~ my_category), adjust = "tukey")

# 5. Compare the specifications: AIC/BIC and a stargazer table
AIC(___, ___, ___)
stargazer(___, ___, ___, type = "text", keep.stat = c("n", "adj.rsq", "aic", "bic"))
# Which model would you report, and why? Are your main coefficients stable across specifications?
