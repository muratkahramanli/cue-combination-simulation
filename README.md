# Simulation of Visual–Proprioceptive Cue Combination

A simple, heavily commented R simulation for a VR distance-walking experiment.

Participants walk a distance in virtual reality while the visual **gain** (0.8, 1.0, 1.2)
makes the eyes and the body disagree about how far they walked. Afterwards they walk the
distance again from memory. The question is how the brain combines the two cues:

```
perceived distance = w * (visual distance) + (1 - w) * (body distance)
```

where `w` is the **visual weight** (0 = trust the body only, 1 = trust the eyes only).

This is a **parameter-recovery simulation**: the script creates **simulated participants**
with a known, built-in `w` (following the MLE / reliability-weighting idea), and then
checks whether the analysis can recover it. Data collection for the main study is
ongoing; the simulation is used to test the analysis pipeline before real data are
analyzed. Distances, gains and noise levels are illustrative.

## What the script does

| Step | What happens |
|------|--------------|
| 0 | Load packages |
| 1 | Describe the experiment (participants, distances, gains, repeats) |
| 2 | Create simulated participants, each with a true visual weight `w` |
| 3 | Create the trials and simulate the responses |
| 4 | Plot the data |
| 5 | Estimate `w` per participant with simple arithmetic |
| 6 | Estimate the average `w` with a mixed model (`lme4::lmer`) |
| 7 | *(Optional)* Same model, Bayesian version (`brms`) |

## How to run

1. Open `viper-simulation.Rproj` in RStudio.
2. Install the packages once:
   ```r
   install.packages(c("tidyverse", "lme4"))
   # optional, only for Step 7:
   install.packages("brms")
   ```
3. Open `viper_simulation.R` and run it block by block (Ctrl + Enter), reading the
   comments as you go.

Step 7 is switched off by default. Set `run_bayesian <- TRUE` to run it.

## Things to try

- Fewer participants or repeats: how much worse do the estimates get?
- Smaller gains, e.g. `c(0.9, 1.0, 1.1)`: is `w` harder to find?
- Different noise ranges: does everybody trust their eyes more?
