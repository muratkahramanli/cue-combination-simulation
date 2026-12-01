# =============================================================================
#  VISUAL-PROPRIOCEPTIVE CUE COMBINATION - A PARAMETER-RECOVERY SIMULATION
# =============================================================================
#
#  HOW TO USE THIS SCRIPT
#  ----------------------
#  Run it one block at a time (select the lines, then press Ctrl + Enter in
#  RStudio). Read the comments before each block. Look at the output before
#  you move on to the next block.
#
#
#  WHAT DOES THIS SCRIPT DO?
#  -------------------------
#  Data collection for the main study is ongoing. Before analyzing real
#  data, we create SIMULATED participants with the computer.
#
#  Because WE decide how these simulated participants behave, we already know the
#  "true answer". Then we run our analysis on the simulated data and ask:
#
#      "Does our analysis find the true answer that we secretly built in?"
#
#  If yes, we can trust the same analysis when the real data arrives.
#
#
#  THE EXPERIMENT IN ONE PARAGRAPH
#  -------------------------------
#  A participant walks a certain distance in virtual reality (VR).
#  They can sense how far they walked from two sources (called "cues"):
#
#    1) VISUAL cue        : how fast the virtual world moves past their eyes.
#    2) PROPRIOCEPTIVE cue: the feeling from their own legs and steps.
#
#  Normally both cues agree. But in VR we can change the "gain":
#
#    gain = 1.0 -> the eyes and the body report the SAME distance
#    gain = 1.2 -> the world moves 20% faster, so the eyes say
#                  "you walked FURTHER" than the body says
#    gain = 0.8 -> the world moves 20% slower, so the eyes say
#                  "you walked LESS" than the body says
#
#  Afterwards, the participant walks the distance again from memory
#  (this is called "reproduction"). How far they walk is our measurement.
#
#
#  THE MAIN QUESTION: HOW DOES THE BRAIN COMBINE THE TWO CUES?
#  -----------------------------------------------------------
#  A popular idea: the brain takes a WEIGHTED AVERAGE of the two cues.
#
#    perceived distance = w * (visual distance) + (1 - w) * (body distance)
#
#  "w" is the VISUAL WEIGHT. It is a number between 0 and 1.
#    w = 1   -> the person trusts only their eyes
#    w = 0   -> the person trusts only their body
#    w = 0.5 -> the person trusts both equally
#
#  The "MLE model" (Maximum Likelihood Estimation) adds one more idea:
#  the brain gives MORE weight to the cue that is MORE RELIABLE
#  (= less noisy). We build this idea into our simulated participants.
#
#
#  THE PLAN OF THIS SCRIPT
#  -----------------------
#    Step 0: Load packages
#    Step 1: Describe the experiment (how many people, distances, gains)
#    Step 2: Create simulated participants (each with their own true w)
#    Step 3: Create the trials and simulate the answers
#    Step 4: Look at the data with a plot
#    Step 5: Estimate w for each participant (simple arithmetic)
#    Step 6: Estimate the average w with a mixed model (lmer)
#    Step 7: (Optional) The same model in a Bayesian way (brms)
#
# =============================================================================


# -----------------------------------------------------------------------------
# STEP 0: Load packages
# -----------------------------------------------------------------------------
# A "package" is a toolbox that adds new functions to R.
# You only need to INSTALL a package once. Remove the "#" in front of the
# next line, run it once, then put the "#" back:
#
# install.packages(c("tidyverse", "lme4"))
#
# You need to LOAD the packages (library) every time you open R.

library(tidyverse)   # tools for working with tables + plots (ggplot2)
library(lme4)        # mixed models, with the function lmer()

# Computers make "random" numbers with a recipe. set.seed() fixes the
# starting point of that recipe. This way you get the SAME simulated data every
# time you run the script, so your results are reproducible.
# (Change 2026 to any other number to get a different simulated data set.)
set.seed(2026)


# -----------------------------------------------------------------------------
# STEP 1: Describe the experiment
# -----------------------------------------------------------------------------
# These are the settings of the experiment. You can change them later to
# see what happens (see the ideas at the very end of the script).

n_participants <- 20                 # number of people
distances      <- c(3, 4.5, 6)       # distances people physically walk (meters)
gains          <- c(0.8, 1.0, 1.2)   # visual gains
n_repeats      <- 6                  # how many times each distance-gain pair is repeated

# Trials per person = 3 distances x 3 gains x 6 repeats = 54 trials
n_trials_per_person <- length(distances) * length(gains) * n_repeats
n_trials_per_person


# -----------------------------------------------------------------------------
# STEP 2: Create the simulated participants
# -----------------------------------------------------------------------------
# Every real person is a bit "noisy": if you ask them the same thing twice,
# they give slightly different answers. We give each simulated participant a noise
# level for each cue.
#
# We write noise as a PROPORTION of the distance:
#   noise_visual = 0.15 -> the visual guess is usually within about +/- 15%
#                          of the true distance
#   noise_body   = 0.20 -> the body guess is usually within about +/- 20%
#
# Smaller noise = more reliable cue.
#
# People are different, so each person gets a random noise level between
# 0.10 and 0.25. runif() draws random numbers from a "uniform" range, where
# every value in the range is equally likely.

participants <- tibble(
  id           = factor(1:n_participants),   # participant number (1, 2, 3, ...)
  noise_visual = runif(n_participants, min = 0.10, max = 0.25),
  noise_body   = runif(n_participants, min = 0.10, max = 0.25)
)

# Now we compute each person's TRUE visual weight, using the MLE idea.
#
#   reliability = 1 / noise^2     (less noise -> higher reliability)
#
#   w = reliability_visual / (reliability_visual + reliability_body)
#
# Example: if both cues are equally reliable, w = 0.5.
#          if the visual cue is much more reliable, w gets close to 1.
#
# This is the "secret true answer" that our analysis should find later.

participants <- participants |>
  mutate(
    reliability_visual = 1 / noise_visual^2,
    reliability_body   = 1 / noise_body^2,
    w_true = reliability_visual / (reliability_visual + reliability_body)
  )

# Look at the table. Each row is one simulated participant.
print(participants)

# A histogram shows how the true weights are spread across people.
hist(participants$w_true,
     main = "True visual weights of the simulated participants",
     xlab = "w (visual weight)")


# -----------------------------------------------------------------------------
# STEP 3: Create the trials and simulate the answers
# -----------------------------------------------------------------------------
# expand_grid() creates EVERY combination of the things we give it.
# Result: one row per trial
#   (every person x every distance x every gain x every repeat).

trials <- expand_grid(
  id       = participants$id,
  distance = distances,
  gain     = gains,
  repeat_nr = 1:n_repeats
)

# Each trial needs to know the noise levels and true w of its person.
# left_join() copies those columns from "participants" into "trials",
# matching the rows by "id".
trials <- trials |>
  left_join(participants, by = "id")

# Now we simulate what happens in the brain on each trial, step by step.
#
# rnorm(n, mean, sd) draws random numbers from a normal (bell-shaped)
# distribution. n() means "one number for every row".
#
# Note: the noise grows with the distance (sd = noise * distance).
# Guessing 6 m is harder than guessing 3 m. This is known as Weber's law.

trials <- trials |>
  mutate(
    # (a) What each cue "really" says
    body_distance   = distance,          # the body feels the real distance
    visual_distance = gain * distance,   # the eyes see distance x gain

    # (b) Each cue gives a noisy guess
    guess_visual = rnorm(n(), mean = visual_distance, sd = noise_visual * visual_distance),
    guess_body   = rnorm(n(), mean = body_distance,   sd = noise_body   * body_distance),

    # (c) The brain combines the two guesses with a weighted average
    perceived = w_true * guess_visual + (1 - w_true) * guess_body,

    # (d) The person walks the perceived distance, but walking is not
    #     perfect either, so we add a small extra error (5%)
    response = perceived + rnorm(n(), mean = 0, sd = 0.05 * perceived)
  )

# Look at the first rows. "response" is the number we would measure
# in the real experiment. Everything else is hidden inside the head.
head(trials)


# -----------------------------------------------------------------------------
# STEP 4: Look at the data with a plot
# -----------------------------------------------------------------------------
# ALWAYS plot your data before running a model.
#
# What we expect:
#   - gain 1.2 -> people walk a bit FURTHER
#   - gain 0.8 -> people walk a bit LESS
#   - the bigger the gap between the lines, the bigger the visual weight

# First, compute the mean response for each distance-gain pair
mean_responses <- trials |>
  group_by(distance, gain) |>
  summarise(mean_response = mean(response), .groups = "drop")

mean_responses

ggplot(mean_responses, aes(x = distance, y = mean_response, colour = factor(gain))) +
  geom_abline(linetype = "dashed", colour = "grey60") +  # perfect accuracy (response = distance)
  geom_point(size = 3) +
  geom_line() +
  labs(
    x      = "Distance physically walked (m)",
    y      = "Mean reproduced distance (m)",
    colour = "Gain",
    title  = "Do people walk further when the gain is higher?"
  ) +
  theme_minimal()


# -----------------------------------------------------------------------------
# STEP 5: Estimate w for each participant (simple arithmetic, no model)
# -----------------------------------------------------------------------------
# The idea: compare trials with gain 1.2 and trials with gain 0.8.
#
#   If w = 1 (eyes only): the response follows the visual distance fully.
#                         The response difference = the visual difference.
#   If w = 0 (body only): the gain does not matter at all.
#                         The response difference = 0.
#   If w is in between  : the response difference = w x the visual difference.
#
# So we can turn this around:
#
#                 mean response (gain 1.2) - mean response (gain 0.8)
#   w estimate = -----------------------------------------------------
#                  mean visual distance (gain 1.2) - (gain 0.8)
#
# We do this separately for each person (group_by(id)).
# Inside summarise(), response[gain == 1.2] means
# "only the responses from trials where the gain was 1.2".

w_estimates <- trials |>
  group_by(id) |>
  summarise(
    response_diff = mean(response[gain == 1.2])        - mean(response[gain == 0.8]),
    visual_diff   = mean(visual_distance[gain == 1.2]) - mean(visual_distance[gain == 0.8]),
    w_estimate    = response_diff / visual_diff
  )

# Put the true w and the estimated w side by side
comparison <- participants |>
  select(id, w_true) |>
  left_join(w_estimates |> select(id, w_estimate), by = "id")

print(comparison)

# How good is the estimate? A correlation close to 1 means very good.
cor(comparison$w_true, comparison$w_estimate)

# In the plot, the points should lie close to the dashed diagonal line.
# On the line: estimate = true value (a perfect estimate).
ggplot(comparison, aes(x = w_true, y = w_estimate)) +
  geom_abline(linetype = "dashed") +
  geom_point(size = 3, colour = "steelblue") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    x     = "True w (what we built in)",
    y     = "Estimated w (what we found in the data)",
    title = "Does our method find the true answer?"
  ) +
  theme_minimal()

# NOTE: Each person has only 36 trials with gain 0.8 or 1.2, so each
# single estimate is a bit noisy. That is normal. The mixed model in
# Step 6 uses all the data at once and is more stable.


# -----------------------------------------------------------------------------
# STEP 6: A mixed model (lmer) - all participants in one model
# -----------------------------------------------------------------------------
# In Step 5 we looked at each person separately. A mixed model analyses
# everybody together and tells us:
#   - "What is the w of an average participant?"
#   - "Is this effect clearly different from zero?"
#
# First we make one new variable, the CONFLICT between the two cues:
#
#   conflict = visual distance - body distance
#     gain 1.0 -> conflict = 0       (no conflict)
#     gain 1.2 -> conflict > 0       (eyes say further)
#     gain 0.8 -> conflict < 0       (eyes say less)

trials <- trials |>
  mutate(conflict = visual_distance - body_distance)

# Why this helps (a little algebra, you can skip it):
#
#   perceived = w * visual + (1 - w) * body
#             = body + w * (visual - body)
#             = body + w * conflict
#
# So in a regression  response ~ body_distance + conflict
#   - the slope of body_distance should be about 1
#   - the slope of conflict should be about w   <-- this is what we want!
#
# The model formula, piece by piece:
#
#   response ~ body_distance + conflict
#       "predict the response from the walked distance and the conflict"
#       These are the FIXED effects = the average participant.
#
#   + (1 + conflict | id)
#       "each participant (id) may have their own starting point (1) and
#        their own sensitivity to the conflict (conflict)".
#       These are the RANDOM effects = how people differ from the average.

model_lmer <- lmer(response ~ body_distance + conflict + (1 + conflict | id),
                   data = trials)

# HOW TO READ summary():
#   Look at the table "Fixed effects".
#   - "Estimate" for conflict      = the average visual weight (roughly w)
#   - "Estimate" for body_distance = should be close to 1
#   - "t value": as a rule of thumb, |t| > 2 means the effect is clearly
#     different from zero.
#   You will probably see the message "boundary (singular) fit". Don't
#   panic: it means people barely differ in one of the random effects.
#   Here that is true by design: our simulated participants have no personal
#   "starting point", so the (Intercept) variance under "Random effects"
#   is 0. With real data this message may disappear.
summary(model_lmer)

# A slightly more precise estimate of w divides the two slopes.
# (If the body_distance slope is exactly 1, this equals the conflict slope.)
slopes     <- fixef(model_lmer)        # fixef() = the fixed effects
w_average  <- slopes["conflict"] / slopes["body_distance"]

cat("Average w found by the model:", round(w_average, 3), "\n")
cat("True average w:              ", round(mean(participants$w_true), 3), "\n")

# A 95% confidence interval for the effects ("Wald" is the fast method).
# If the interval for "conflict" does not include 0, there is a clear
# visual influence on walking.
# (The first rows, .sig01 ... .sigma, show NA. That is normal for the Wald
#  method: just look at the last three rows.)
confint(model_lmer, method = "Wald")


# -----------------------------------------------------------------------------
# STEP 7 (OPTIONAL): The same model, Bayesian version (brms)
# -----------------------------------------------------------------------------
# You can skip this step. Steps 1-6 are the core of the analysis.
#
# What is the difference?
#   - lmer gives ONE best number for w (and a confidence interval).
#   - brms gives a whole DISTRIBUTION of believable values for w.
#     Example: "w is between 0.45 and 0.62 with 95% probability."
#
# The formula is EXACTLY the same as in Step 6. Only the function changes:
# brm() instead of lmer().
#
# To run this step:
#   1. Install brms once:  install.packages("brms")
#   2. Change FALSE to TRUE in the next line.
# The first run can take a few minutes, because the model is compiled.

run_bayesian <- FALSE

if (run_bayesian) {

  library(brms)

  model_brms <- brm(
    response ~ body_distance + conflict + (1 + conflict | id),
    data   = trials,
    chains = 4,          # 4 independent "searches"; they should agree
    cores  = 4,          # run the 4 searches at the same time
    seed   = 2026,
    file   = "viper_brms_simple"   # saves the result; next time it loads instead of refitting
  )

  # HOW TO READ: look at "Rhat". It should be 1.00 (at most 1.01).
  # That means the 4 searches agree with each other.
  print(summary(model_brms))

  # The "posterior" = thousands of believable values for each slope.
  draws       <- as_draws_df(model_brms)
  w_posterior <- draws$b_conflict / draws$b_body_distance

  # Mean and 95% credible interval of w
  print(mean(w_posterior))
  print(quantile(w_posterior, c(0.025, 0.975)))

  hist(w_posterior, breaks = 40,
       main = "Posterior distribution of the average w",
       xlab = "w (visual weight)")
  abline(v = mean(participants$w_true), col = "red", lwd = 2)  # red line = true value
}


# =============================================================================
#  SUMMARY
# =============================================================================
#  Our method works if:
#    - in Step 5, the points lie close to the diagonal line, and
#    - in Steps 6 (and 7), the average w is close to the true average w.
#
#  THINGS TO TRY (change a setting in Step 1, then run everything again):
#    * Make n_participants or n_repeats smaller.
#        -> How much worse do the estimates get?
#    * Set gains <- c(0.9, 1.0, 1.1).
#        -> With a smaller conflict, is w harder to find?
#    * Change the noise ranges in Step 2 (e.g. make visual noise smaller).
#        -> Does everybody trust their eyes more now?
#
#  These "what if" tests are the biggest benefit of a simulation: they help
#  you design the real experiment BEFORE you collect any data.
#
#  ONE IMPORTANT NOTE FOR THE REAL EXPERIMENT:
#  With real data, we do NOT know w_true. To test the MLE idea properly,
#  you would also need to measure each person's noise for each cue on its
#  own (e.g. vision-only and body-only trials). Then you can compare the
#  w predicted from those noise levels with the w estimated in Step 5.
# =============================================================================
