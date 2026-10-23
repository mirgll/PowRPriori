#### Test define_design
## Pure Within Subject
design.within <- define_design(sample_size = list(subject = 20), within = list(time = c("Pre","Post"), task = c("easy", "medium", "hard")))

## Pure Between Subject
design.between <- define_design(sample_size = list(school = 20), between = list(type = c("haupt", "real", "gymn")))

## Between and Within Subject
design.mixed <- define_design(sample_size = list(subject = 20), between = list(group = c("Treatment", "Placebo", "Control")),
                              within = list(time = c("Pre","Post"), task = c("easy", "medium", "hard")))

## Numerical Factors
design.numerical <- define_design(sample_size = list(subject = 20), between = list(group = c("Treatment", "Placebo", "Control")),
                                  within = list(time = 1:3))

## Continuous predictor
design.continuous <- define_design(sample_size = list(subject = 20), between = list(group = c("Treatment", "Placebo", "Control"),
                                                             iq = list(mean = 100, sd = 15)),
                                              within = list(time = c("pre", "post")))
tmp <- PowRPriori:::.create_design_matrix(design.continuous, outcome ~ group*time + iq + (1|subject))

## Nested Designs Full Test
design.nested <- define_design(sample_size = list(class = 5, pupil = 20), between = list(
                                                    class = list(group = c("intervention", "control")),
                                                    pupil = list(iq = list(mean = 100, sd = 15))),
                               within = list(pupil = list(rep_meas = c("pre", "post"), item = factor(1:15))))
nested.formula <- resp ~ group*rep_meas + iq + (1 | class/pupil) + (1 | item)

get_fixed_effects_structure(nested.formula, design.nested)

nested.fixed_effects <- list(
  `(Intercept)` = 30,
  groupcontrol = 4,
  `rep_measpost` = 4,
  iq = 8,
  `groupcontrol:rep_measpost` = 18
)

get_random_effects_structure(nested.formula,design.nested)

nested.random_effects <- list(
  item = list(
    `(Intercept)` = 3
  ),
  class = list(
    `(Intercept)` = 3
  ),
  `pupil:class` = list(
    `(Intercept)` = 3
  ),
  sd_resid = 10
)

tmp.outcome <- PowRPriori:::.simulate_outcome(tmp, nested.formula,nested.fixed_effects, sds_random = nested.random_effects)

tmp.model <- lmerTest::lmer(nested.formula, data = tmp.outcome)
summary(tmp.model)

design.nested <- define_design(sample_size = list(class = 5, pupil = 20), between = list(
  class = list(group = c("intervention", "control")),
  pupil = list(iq = list(mean = 100, sd = 15))),
  within = list(pupil = list(rep_meas = c("pre", "post"), item = factor(1:15))))
nested.formula <- resp ~ group*rep_meas + iq + (1 | class/pupil) + (1 | item)

nested.power_results <- power_sim(formula = nested.formula,
                           design = design.nested,
                           test_parameter = c("groupcontrol:rep_measpost"),
                           fixed_effects = nested.fixed_effects,
                           random_effects = nested.random_effects,
                           power_crit = 0.85,
                           along = "class",
                           center = TRUE,
                           n_increment = 5,
                           n_sims = 500,
                           parallel_plan = "sequential",
                           max_simulation_steps = 10,
                           n_issue_stop_prop = 0.99
)

## One Sample Design
design.onesample <- define_design(sample_size = list(subject = 30))
tmp <- PowRPriori:::.create_design_matrix(design.onesample)


#### Test get_effects and get_random_effects_structure
## Overall design
test.design.get_fx <- define_design(sample_size = list(subject = 30), between = list(group = c("Control", "Placebo", "Treatment"), group2 = c("Control", "Treament")),
                                    within = list(time = c("Pre","Post"), task = c("easy", "medium", "hard"), task2 = 1:3))
## Single random intercept
test.formula = y ~ group * time + (1 | subject)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

## Single random slope (factorial), random intercept
test.formula = y ~ group * time + (task | subject)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

## Single random slope (continuous), random intercept
test.formula = y ~ group2 * time + (task2 | subject)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

## Two random slopes, random intercept
test.formula = y ~ group2 * time + (time + task | subject)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

## Nested random intercept
test.formula = y ~ group2 * time + (1 | subject/task)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)


## Crossed random intercepts
test.formula = y ~ group2 * time + (1 | subject) + (1 | task)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

## No fixed Intercept
test.formula = y ~ -1 + group2 * time + (1 | subject) + (1 | task)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

## Uncorrelated random effects
test.formula = y ~ 1 + group2 * task2 + (task2 || subject)

get_fixed_effects_structure(formula = test.formula, design = test.design.get_fx)
get_random_effects_structure(formula = test.formula, design = test.design.get_fx)

#### Test effects_from_means
cat("--- Starting tests for fixed_effects_from_average_outcome ---\n\n")

# --- Standard Cases ("Happy Path") ---

cat("--- Test Case 1: Standard 2x2 design (interaction) ---\n")
test_formula_1 <- y ~ group * time
means_df_1 <- tidyr::expand_grid(
  group = c("Control", "Treatment"),
  time = c("pre", "post")
)
means_df_1$mean <- c(10, 12, 10, 15) # Control (10->12), Treatment (10->15)
tmp<-fixed_effects_from_average_outcome(formula = test_formula_1, outcome = means_df_1)
print(fixed_effects_from_average_outcome(formula = test_formula_1, outcome = means_df_1))
cat("\n--------------------------------------------------\n")


cat("--- Test Case 2: Additive model ---\n")
test_formula_2 <- y ~ group + time
# We use the same `means` dataframe
print(fixed_effects_from_average_outcome(formula = test_formula_2, outcome = means_df_1, center = FALSE))
cat("\n--------------------------------------------------\n")


# --- Complex Designs and Formulas ---

cat("--- Test Case 3: Complex 2x2x2 design ---\n")
test_formula_3 <- y ~ group * time * gender
means_df_3 <- tidyr::expand_grid(
  group = c("Control", "Treatment"),
  time = c("pre", "post"),
  gender = c("m", "w")
)
means_df_3$mean <- c(10, 12, 10, 15, 11, 13, 11, 16) # Example means
print(fixed_effects_from_average_outcome(formula = test_formula_3, outcome = means_df_3))
cat("\n--------------------------------------------------\n")


cat("--- Test Case 4: Model without intercept (-1) ---\n")
test_formula_4 <- y ~ -1 + group * time
print(fixed_effects_from_average_outcome(formula = test_formula_4, outcome = means_df_1))
cat("\n--------------------------------------------------\n")


# --- Test for Flexibility ---

cat("--- Test Case 5: Flexible name for the outcome column ---\n")
means_df_5 <- means_df_1
names(means_df_5)[names(means_df_5) == "mean"] <- "expected_score"
print(fixed_effects_from_average_outcome(formula = test_formula_1, outcome = means_df_5))
cat("\n--------------------------------------------------\n")


# --- Test for Error Handling (Expected Errors) ---

cat("--- Test Case 6: Incomplete `means` dataframe (expects error) ---\n")
means_df_6 <- means_df_1[-1, ] # Remove one row
try(fixed_effects_from_average_outcome(formula = test_formula_1, outcome = means_df_6))
cat("\n--------------------------------------------------\n")


cat("--- Test Case 7: Missing predictor column (expects error) ---\n")
means_df_7 <- means_df_1
means_df_7$time <- NULL # Remove the `time` column
try(fixed_effects_from_average_outcome(formula = test_formula_1, outcome = means_df_7))
cat("\n--------------------------------------------------\n")


cat("--- Test Case 8: Ambiguous `means` dataframe (expects error) ---\n")
test_formula_8 <- y ~ group
means_df_8 <- data.frame(
  group = c("Control", "Treatment"),
  mean = c(10, 12),
  stderror = c(1.5, 1.8) # Additional, ambiguous column
)
try(fixed_effects_from_average_outcome(formula = test_formula_8, outcome = means_df_8))
cat("\n--------------------------------------------------\n")


# Test Case 9: Binomial (logistic) model
test_formula_9 <- y ~ group * time
means_df_9 <- tidyr::expand_grid(
  group = c("Control", "Treatment"),
  time = c("pre", "post")
)
means_df_9$prob <- c(0.5, 0.6, 0.5, 0.8) # Expected probabilities
fixed_effects_from_average_outcome(formula = test_formula_9, outcome = means_df_9, family = "binomial")
cat("\n--------------------------------------------------\n")


# Test Case 10: Poisson model
test_formula_10 <- y ~ group * time
means_df_10 <- tidyr::expand_grid(
  group = c("Control", "Treatment"),
  time = c("pre", "post")
)
means_df_10$rate <- c(5, 6, 5, 8) # Expected counts/rates
fixed_effects_from_average_outcome(formula = test_formula_10, outcome = means_df_10, family = "poisson")


#### Workflow for power_sim() Function
## Test with random effects parameter
test.design.get_fx <- define_design(sample_size = list(subject = 20), between = list(group = c("Control", "Placebo", "Treatment"), group2 = c("Control", "Treatment")),
                                    within = list(time = c("Pre","Post"), task = c("easy", "medium", "hard"), task2 = 1:3))
test.formula <- y ~ group2 * time + (time | subject)

get_fixed_effects_structure(test.formula, test.design.get_fx)

fixed_effects <- list(
  `(Intercept)` = 10,
  group2Treatment = 0,
  timePost = 3,
  `group2Treatment:timePost` = 4.4
)

get_random_effects_structure(test.formula, test.design.get_fx)

random_effects <- list(
  subject = list(
    timePost = 2,
    `(Intercept)` = 5,
    cor_Intercept__timePost = 0.2
  ),
  sd_resid = 4
)

power_results <- power_sim(formula = test.formula,
                           design = test.design.get_fx,
                           test_parameter = c("timePost", "group2Treatment:timePost"),
                           fixed_effects = fixed_effects,
                           random_effects = random_effects,
                           center = TRUE,
                           power_crit = 0.8,
                           n_increment = 5,
                           n_sims = 200,
                           parallel_plan = "sequential",
                           max_simulation_steps = 4,
                           adjust_p_value = "BH"
                           )

PowRPriori::plot_sim_model(power_results)
PowRPriori::plot_sim_model(power_results, type = "data", facet_var = "group2")

summary(power_results)

## test with ICC parameter
test.design.get_fx <- define_design(sample_size = list(subject = 20), between = list(group = c("Control", "Placebo", "Treatment"), group2 = c("Control", "Treatment")),
                                    within = list(time = c("Pre","Post"), task = c("easy", "medium", "hard"), task2 = 1:3))
test.formula <- y ~ group2 * time + (1 | subject)

fixed_effects <- list(
  `(Intercept)` = 10,
  group2Treatment = 4,
  timePost = 0,
  `group2Treatment:timePost` = 6
)

iccs <- list(`subject` = 0.2)
overall_var <- 30

power_results <- power_sim(formula = test.formula,
                           design = test.design.get_fx,
                           test_parameter = c("group2Treatment", "group2Treatment:timePost"),
                           fixed_effects = fixed_effects,
                           icc_specs = iccs,
                           overall_variance = overall_var,
                           center = TRUE,
                           power_crit = 0.8,
                           n_start = 15,
                           n_increment = 5,
                           n_sims = 200,
                           parallel_plan = "sequential"
)

plot_sim_model(power_results, type = "power_curve")
plot_sim_model(power_results, type = "data", x_var = "time", facet_var = "group2")
summary(power_results)

## Test for nested design
nested_design <- define_design(
  sample_size = list(class = 10, pupil = 20),
  between = list(
    class = list(intervention = c("yes", "no"))
  ),
  within = list(pupil = list(measurement = c("pre", "post")))
)

nested_formula <- outcome ~ intervention*measurement + (1 | class/pupil)

get_fixed_effects_structure(nested_formula, nested_design)

fixed_nested_effects <- list(
  `(Intercept)` = 10,
  interventionno = 2,
  measurementpost = 3,
  `interventionno:measurementpost` = 4
)

get_random_effects_structure(nested_formula, nested_design)

random_nested_effects <- list(
  `pupil:class` = list(
    `(Intercept)` = 2
  ),
  class = list(
    `(Intercept)` = 2
  ),
  sd_resid = 4
)

power_results <- power_sim(formula = nested_formula,
                           design = nested_design,
                           test_parameter = NULL,
                           fixed_effects = fixed_nested_effects,
                           random_effects = random_nested_effects,
                           center = T,
                           along = "class",
                           power_crit = 0.8,
                           n_increment = 5,
                           n_sims = 200,
                           parallel_plan = "sequential"
)

plot_sim_model(power_results, type = "data")
plot_sim_model(power_results, type = "power_curve")

## Workflow for linear model (no random effects)
# --- 1. Design Definition ---
# A simple between-subject design with two groups
lm_design <- define_design(
  sample_size = list(subject = 30),
  between = list(group = c("Control", "Treatment"))
)

# --- 2. Formula & Effect Specification ---
lm_formula <- score ~ group
# We expect the control group to have a mean score of 10 and the treatment group a mean of 10.5
lm_means <- data.frame(
  group = c("Control", "Treatment"),
  mean_score = c(10, 11)
)
# Automatically calculate the required regression coefficients
lm_fixed_effects <- fixed_effects_from_average_outcome(
  formula = lm_formula,
  outcome = lm_means,
  center = F
)
# For a simple lm, we only need to specify the residual standard deviation
lm_random_effects <- list(sd_resid = 2.0)
# --- 3. Power Simulation ---
lm_results <- power_sim(
  formula = lm_formula,
  design = lm_design,
  fixed_effects = lm_fixed_effects,
  random_effects = lm_random_effects,
  test_parameter = "groupTreatment",
  family = "gaussian", # Specify the model family
  n_increment = 10,
  power_crit = 0.80,
  n_sims = 500, # A higher number of sims for more stable estimates
  parallel_plan = "sequential"
  )
# --- 4. Summarize and Plot Results ---
summary(lm_results)
plot_sim_model(lm_results, type = "power_curve")
plot_sim_model(lm_results, type = "data")

## Workflow for generalized linear model (no random effects)
# --- 1. Design Definition ---
# A 2x2 between-within design
glm_design <- define_design(
  id = "subject",
  between = list(condition = c("A", "B")),
  within = list(time = c("pre", "post"))
)

# --- 2. Formula & Effect Specification ---
glm_formula <- solved ~ condition * time

# We expect probabilities of success
glm_probs <- tidyr::expand_grid(
  condition = c("A", "B"),
  time = c("pre", "post")
)
# Specify expected success probabilities for each of the 4 cells
glm_probs$probability <- c(0.5, 0.45, 0.5, 0.9)

# Automatically calculate coefficients on the log-odds scale
glm_fixed_effects <- fixed_effects_from_average_outcome(
  formula = glm_formula,
  outcome = glm_probs,
  family = "binomial"
)

# --- 3. Power Simulation ---
glm_results <- power_sim(
  formula = glm_formula,
  design = glm_design,
  fixed_effects = glm_fixed_effects,
  test_parameter = "conditionB:timepost",
  family = "binomial",
  n_start = 40,
  n_increment = 10,
  power_crit = 0.80,
  n_sims = 500,
  parallel_plan = "sequential"
)

# --- 4. Summarize and Plot Results ---
summary(glm_results)
plot_sim_model(glm_results, type = "power_curve")
plot_sim_model(glm_results, type = "data")

## Workflow GLMM (Poisson)
# --- 1. Design Definition ---
# A longitudinal design with 4 measurement points
glmer_design <- define_design(
  sample_size = list(subject = 30),
  within = list(week = c(1:4), rep_measure = c("t1", "t2"))
)
#c(-1.5, -0.5, 0.5, 1.5)
# --- 2. Formula & Effect Specification ---
glmer_formula <- symptoms ~ week*rep_measure + (week | subject)

# We expect a certain number of symptoms (counts) per week
glmer_counts <- tidyr::expand_grid(week = 1:4, rep_measure = c("t1", "t2"))
glmer_counts$symptoms <- c(5.0, 4.5, 4.8, 4.3, 4.5, 4.1, 4.2, 3.4)


# Automatically calculate coefficients on the log scale
glmer_fixed_effects <- fixed_effects_from_average_outcome(
  formula = glmer_formula,
  outcome = glmer_counts,
  family = "poisson"
)

get_random_effects_structure(glmer_formula, glmer_design, family = "poisson")

# Specify the random effects (only a random intercept in this case)
glmer_random_effects <- list(
  subject = list(
    `(Intercept)` = 0.5,
    week = 2,
    cor_Intercept__week = 0.2
  )
)

# --- 3. Power Simulation ---
glmer_results <- power_sim(
  formula = glmer_formula,
  design = glmer_design,
  fixed_effects = glmer_fixed_effects,
  random_effects = glmer_random_effects,
  test_parameter = "week",
  family = "poisson",
  n_start = 300,
  n_increment = 5,
  power_crit = 0.80,
  n_sims = 200,
  parallel_plan = "sequential" # Explicitly set to sequential
)

# --- 4. Summarize and Plot Results ---
summary(glmer_results)
plot_sim_model(glmer_results, type = "power_curve")
plot_sim_model(glmer_results, type = "data") # "data" calls our intelligent spaghetti/jitter plot

## Workflow GLMM (Binomial)
# --- 1. Design Definition ---
# A longitudinal design with 4 measurement points
glmer_design <- define_design(
  sample_size = list(subject = 30),
  between = list(condition = c("A", "B")),
  within = list(time = c("pre", "post"))
)

# --- 2. Formula & Effect Specification ---
glmer_formula <- symptoms ~ condition*time + (1 | subject)

# We expect probabilities of success
glm_probs <- tidyr::expand_grid(
  condition = c("A", "B"),
  time = c("pre", "post")
)
# Specify expected success probabilities for each of the 4 cells
glm_probs$probability <- c(0.5, 0.45, 0.5, 0.75)

# Automatically calculate coefficients on the log scale
glmer_fixed_effects <- fixed_effects_from_average_outcome(
  formula = glmer_formula,
  outcome = glm_probs,
  family = "binomial"
)

# Specify the random effects (only a random intercept in this case)
glmer_random_effects <- list(
  subject = list(`(Intercept)` = 1.5)
)

# --- 3. Power Simulation ---
glmer_results <- power_sim(
  formula = glmer_formula,
  design = glmer_design,
  fixed_effects = glmer_fixed_effects,
  random_effects = glmer_random_effects,
  test_parameter = "conditionB:timepost",
  family = "binomial",
  n_start = 300,
  n_increment = 5,
  power_crit = 0.80,
  n_sims = 200,
  parallel_plan = "sequential"
)

# --- 4. Summarize and Plot Results ---
summary(glmer_results)
plot_sim_model(glmer_results, type = "power_curve")
plot_sim_model(glmer_results, type = "data") # "data" calls our intelligent spaghetti/jitter plot

# Testing visualization with lme4-style formula

plot_design <- define_design(id = "subject", between = list(group = c("A", "B")))
plot_formula <- y ~ group + (1|subject)

get_fixed_effects_structure(plot_formula, plot_design)

formula_lm <- y ~ group
fe <- list(Intercept = 1, groupB = 0.5)
re_lmm <- list(subject = list(Intercept = 2), sd_resid = 1)
re_lm <- list(sd_resid = 1)


plot_sim_model()

# Test for 3-way interaction EMA model
formula.DERS.CTQ <- ders ~ measurement*eg_slope*ctq + (1|subject)

eg.design.DERS.CTQ <- define_design(
  sample_size = list(subject = 40),
  within = list(
    measurement = c(0, 0.5, 1)
  ),
  between = list(
    eg_slope = list(mean = 0, sd = 1),
    ctq = list(mean = 0, sd = 1)
  )
)

eg.DERS.CTQ.fixed_effects <- list(
  `(Intercept)` = 0,
  measurement = -0.15,
  `eg_slope` = -0.2,
  ctq = 0.25,
  `measurement:eg_slope` = -0.2,
  `measurement:ctq` = 0.15,
  `eg_slope:ctq` = 0.05,
  `measurement:eg_slope:ctq` = 0.15
)

eg.DERS.CTQ.random_effects <- list(
  subject = list(
    `(Intercept)` = 0.8
  ),
  sd_resid = 0.6
)

eg.DERS.pwr <- power_sim(formula = formula.DERS.CTQ,
                         design = eg.design.DERS.CTQ,
                         test_parameter = "measurement:eg_slope:ctq",
                         fixed_effects = eg.DERS.CTQ.fixed_effects,
                         random_effects = eg.DERS.CTQ.random_effects,
                         center = T,
                         power_crit = 0.8,
                         alpha = .05,
                         n_increment = 10,
                         n_start = 40,
                         n_sims = 1000,
                         parallel_plan = "sequential"
)
