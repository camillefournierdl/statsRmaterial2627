# Dummies & Categorical Variables -------------------------------------------------------------

##### ------- learnings today ------- #####
# - Dummy variables (0/1): what their coefficient means (a difference between two group means)
# - Categorical predictors with more than 2 groups: dummies, the reference category, relevel()
# - Standardizing predictors before modeling: comparing effects measured in different units
# - Does a categorical variable matter overall? anova(), and which groups differ? Tukey pairwise tests
# - Chi-squared tests: does a distribution match what we expect? are two categorical variables related?
# - Kendall's tau: a correlation for ordinal variables (survey scales)

##### ------- setup ------- #####

library(tidyverse)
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

# chi-squared test: are two categorical variables related? (on a table of counts)
# Titanic (built into R): did the passenger class change the chances of surviving the sinking?
# Titanic counts people by class, sex, age and survival: margin.table() keeps only class (1) and survival (4)
titanic_table <- margin.table(Titanic, c(1, 4))
titanic_table
chisq.test(titanic_table)

# Kendall's tau: correlation between two ordinal variables
# infert (built into R): 248 women from a medical study, education (3 groups) and number of children (1-6)
# as.numeric() turns the ordered groups "0-5yrs" < "6-11yrs" < "12+ yrs" into 1, 2, 3
cor.test(as.numeric(infert$education), infert$parity, method = "kendall", exact = FALSE) # exact = FALSE: many ties (equal values)


##### ------- part 1: a dummy variable ------- #####

# a dummy is a variable that is 0 or 1: here 1 = female, 0 = male (we used it last week, now we look closely)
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
# ?> compare the female coefficient here with the one in part 1: does it change? why? (think of week 8)

# changing the reference category
ess <- ess %>% mutate(edu3_refTert = relevel(edu3, ref = "tertiary"))
m_edu_refTert <- lm(lifeSat ~ income + goodHealth + age + female + edu3_refTert, data = ess)

# >> guess first: which coefficients will change? which will stay the same?
summary(m_edu)
summary(m_edu_refTert)
# >> only the education coefficients change (they are differences to another group); the model is the same

# ?> why not simply put eduLevel (1-7) in the model as a number? what would we assume about each step?


##### ------- part 3: standardizing before modeling: which predictor matters most? ------- #####

# in m_edu, income is in deciles (1-10), goodHealth in steps (1-5), age in years (15-90+):
# "+1 unit" means something very different for each, so we can't compare their coefficients directly
# >> guess first: from summary(m_edu), which of income, goodHealth and age has the strongest effect?

# standardizing = (x - mean) / sd: the new variable has mean 0 and sd 1, and "+1" now means "+1 standard deviation"
ess <- ess %>%
  mutate(income_z     = (income - mean(income)) / sd(income),
         goodHealth_z = (goodHealth - mean(goodHealth)) / sd(goodHealth),
         age_z        = as.numeric(scale(age)))  # scale() does the same in one step (as.numeric() keeps it a simple vector)

# check: the means are (almost) 0 and the sds are 1
ess %>% summarise(mean(income_z), sd(income_z), mean(age_z), sd(age_z))

# look first: before standardizing, the 3 predictors live on very different scales; after, on the same one
# (long format for ggplot: one row per person, variable and version)
ess_long <- ess %>%
  select(income, goodHealth, age, income_z, goodHealth_z, age_z) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  mutate(version  = ifelse(str_detect(variable, "_z"), "standardized", "original"),
         variable = str_remove(variable, "_z"))

ggplot(ess_long, aes(x = variable, y = value)) +
  geom_boxplot() +
  facet_wrap(~ version, scales = "free_y") +
  theme_minimal()

# we keep the dummies (female, edu3) as they are: "0 -> 1" (e.g. male -> female) is already easy to read
m_edu_z <- lm(lifeSat ~ income_z + goodHealth_z + age_z + female + edu3, data = ess)
summary(m_edu_z)
# >> income_z: change in lifeSat when income goes up by one standard deviation, holding the rest constant
#    now we can compare income_z, goodHealth_z and age_z: the biggest (in absolute value) has the strongest effect
# ?> was your guess right?

# >> guess first: what changes between m_edu and m_edu_z: the coefficients? the t-values and p-values? the R²?
summary(m_edu)$r.squared
summary(m_edu_z)$r.squared
coef(m_edu)["income"] * sd(ess$income) # the standardized coefficient is just the old one times the sd of x
coef(m_edu_z)["income_z"]
# >> same model, same fit and same p-values: only the unit of the predictors (and so the intercept) changes
# ?> what does the intercept of m_edu_z mean now? (hint: what is a person with income_z = 0, age_z = 0, ...?)

# a plot of the standardized coefficients with their 95% CI
coefs_z <- data.frame(predictor = c("income", "goodHealth", "age"),
                      estimate  = coef(m_edu_z)[c("income_z", "goodHealth_z", "age_z")],
                      lower     = confint(m_edu_z)[c("income_z", "goodHealth_z", "age_z"), 1],
                      upper     = confint(m_edu_z)[c("income_z", "goodHealth_z", "age_z"), 2])

ggplot(coefs_z, aes(x = predictor, y = estimate)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.1) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(y = "change in lifeSat for +1 sd of the predictor") +
  theme_minimal()
# ?> careful: "strongest" depends on how spread out the variable is in THIS sample (its sd).
#    Would a 1-sd change in income mean the same thing in Switzerland and in a poorer country?


##### ------- part 4: does education matter overall? which groups differ? ------- #####

# summary() tests each dummy against the reference group only.
# anova() gives ONE test per variable: H0 = "all education groups have the same lifeSat (given the other predictors)"
anova(m_edu)
# >> look at the edu3 row: Df = 2 (2 dummies), and its p-value
# the same test as last week's F-test for nested models: does adding the 2 education dummies help?
m_noEdu <- lm(lifeSat ~ income + goodHealth + age + female, data = ess)
anova(m_noEdu, m_edu) # ?> compare its p-value with the edu3 row above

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


##### ------- part 5: a category with no order: comparing surveys ------- #####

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


##### ------- part 6: chi-squared test: does a distribution match what we expect? ------- #####

# number of students showing up in class on each weekday. H0: all days are equally popular (20% each)
observedCounts <- c(23, 16, 14, 19, 28)
uniformProbabilities <- c(0.20, 0.20, 0.20, 0.20, 0.20)
expectedCounts <- uniformProbabilities * sum(observedCounts) # what we would see on average under H0

# look first: observed vs expected counts (in long format for ggplot: one row per day and type)
days <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday")
attendance <- data.frame(day = factor(rep(days, 2), levels = days),
                         count = c(observedCounts, expectedCounts),
                         type = rep(c("observed", "expected"), each = 5))

ggplot(attendance, aes(x = day, y = count, fill = type)) +
  geom_col(position = "dodge") +
  theme_minimal()

# >> guess first: are these differences big enough to reject H0?
chisq.test(x = observedCounts, p = uniformProbabilities)
# the statistic adds up (observed - expected)^2 / expected over all days: big gaps -> big X-squared -> small p


##### ------- part 7: chi-squared test: are two categorical variables related? ------- #####

# did men and women vote at the same rate in the last Swiss national election?
vote_data <- ESS9_CH %>%
  select(gndr, vote) %>%
  filter(gndr <= 2, vote <= 2) %>%   # vote: 1 = yes, 2 = no (3 = not eligible, 7/8/9 = missing)
  mutate(gender = ifelse(gndr == 1, "male", "female"),
         voted  = ifelse(vote == 1, "yes", "no"))

# look first: share of voters among men and women
ggplot(vote_data, aes(x = gender, fill = voted)) +
  geom_bar(position = "fill") +
  labs(y = "share") +
  theme_minimal()

vote_table <- table(vote_data$gender, vote_data$voted)
vote_table
# H0: voting is independent of gender (the same share of voters in both groups)
# >> guess first: will the test be significant?
vote_test <- chisq.test(vote_table)
vote_test
vote_test$expected  # counts we would expect if H0 were true
vote_test$residuals # (observed - expected) / sqrt(expected): which cells are far from H0, and in which direction?
# ?> who votes more, men or women? is the difference large in percentage points? (prop.table(vote_table, 1))


##### ------- part 8: Kendall's tau: correlation for ordinal variables ------- #####

# "Does the political system allow people like you to have a say?" (psppipla, 1 = not at all ... 5 = a great deal)
# "How interested are you in politics?" (polintr, 1 = very ... 4 = not at all -> we reverse it)
pol_data <- ESS9_CH %>%
  select(psppipla, polintr) %>%
  filter(psppipla <= 5, polintr <= 4) %>%
  mutate(interest = 5 - polintr)     # now 1 = not at all ... 4 = very interested

# look first: with only a few answer categories, a scatterplot is useless (all points overlap):
# geom_count() draws bigger points where there are more people
ggplot(pol_data, aes(x = interest, y = psppipla)) +
  geom_count() +
  theme_minimal()

# >> guess first: positive or negative association?
cor.test(pol_data$interest, pol_data$psppipla, method = "kendall", exact = FALSE)
# Kendall's tau only uses the ORDER of the answers (is person A higher than person B on both?),
# not the distances between them: no need to assume that the step from 1 to 2 equals the step from 4 to 5
cor.test(pol_data$interest, pol_data$psppipla, method = "pearson") # compare with Pearson's r


##### ------- exercice (your turn) ------- #####

# Use a dataset and variables from your project. Fill in the blanks below (replace the ___ ):
# 1. Use a variable with a dummy (0/1, e.g. gender) or a find a factor with a few meaningful categories
#    (check your recoding with table()!)

# 2. Look first: a boxplot of your outcome by your new category

# 3. Fit a model with your category and a few controls
my_model <- lm(___ ~ ___ + ___ + my_category, data = my_data)
summary(my_model)

# 4. Does your category matter overall? Which groups differ?
anova(my_model)
pairs(emmeans(my_model, ~ my_category), adjust = "tukey")

# 5. A chi-squared test between two categorical variables of your project (bar chart first!)
ggplot(my_data, aes(x = ___, fill = ___)) +
  geom_bar(position = "fill")
chisq.test(table(my_data$___, my_data$___))
