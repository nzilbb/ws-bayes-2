library(tidyverse)
library(here)
library(brms)
library(tidybayes)
library(modelbased)

# Download necessary files from osf of Marshall et al.
# Check out the project here: https://osf.io/3vjxm

# Increase timeout to allow large file downloads
options(timeout = max(600, getOption("timeout")))

# create 'osf' directory
dir.create(here('osf'))

## Original script
download.file(
  "https://osf.io/wahmn/download",
  here('osf', 'original_script.R')
)

## Model (1.1GB!)
download.file(
  "https://osf.io/hzr6k/download",
  here('osf', 'f1_mod.rds')
)

## Data (Glasgow)
download.file(
  "https://osf.io/znvxs/download",
  here('osf', 'GCPmonoT.csv')
)

## Data (Kings)
download.file(
  "https://osf.io/3ts6cdownload",
  here('osf', 'KCP_trim1.csv')
)

# Read in model
f1_mod <- read_rds(here('osf', 'f1_mod.rds'))

# Exercise: Lets draw from the posterior distribution with the tidybayes function
# `gather_draws()`

# Here's a 'kit' distribution
vowel_post <- f1_mod |> 
  gather_draws(b_vowelKIT) 

# What does the data look like?
View(vowel_post)

# What if I get two variables?
vowel_post <- f1_mod |> 
  gather_draws(c(b_vowelKIT, b_vowelDRESS))

# Exercise: plot the distributions for KIT and DRESS in one plot.

# 'gather_draws()` gives you a 'long' format. If you want a wide format (i.e. a
# column for each variable you are drawing from), try 'spread_draws()`. This can
# be good for doing calculations with the draws. Here's a case: the factors are
# sum coded. To get the distribution for FLEECE, we need to subtract the KIT,
# DRESS< and TRAP values.

vowel_post <- f1_mod |> 
  spread_draws(c(b_vowelKIT, b_vowelDRESS, b_vowelTRAP)) |> 
  mutate(
    b_vowelFLEECE = - (b_vowelKIT + b_vowelDRESS + b_vowelTRAP)
  )

# Now we can go long:
vowel_post <- vowel_post |> 
  pivot_longer(
    cols = b_vowelKIT:b_vowelFLEECE,
    names_to = ".variable",
    values_to = ".value"
  )

vowel_post |> 
  ggplot(
    aes(
      y = .variable,
      x = .value
    )
  ) +
  stat_halfeye(.width = c(0.5, 0.7, 0.95))


# Let's try the point interval summary functions which come via tidybayes

## The functions need the data to be grouped by variable. This is automatically
# true if you use gather_draws() etc, but not if you do extract calculations
# like we've just done to get the FLEECE values.
vowel_post <- vowel_post |> 
  group_by(.variable) 

# The following function gives the median and a quantile interval.
vowel_post|> 
  median_qi()

## Exercise: change the width of the interval to another value.

## Exercise: try the `mean_qi()`` function insteadl.

## Exercise: try a function whose name ends in `_hdi()` (see the point
# interval summary slides if you need a hint.

## Exercise: have a look at an interaction.
f1_means <- estimate_means(
  f1_mod, by = c("vowel", "director"), ## You might want to change these to include, eg. 'genre'?
  backend = "emmeans",
  ci = 0.9 # You might want to try a different ci width.
)

## Exercise: plot the interaction. The following plot code works for the 
# vowel:director interaction, but will need to be changed if you're looking
# at a different interaction.

f1_means |> 
  mutate(
    region = if_else(
      str_detect(director, "BO|DW|PL|SC"), "Cambridge", "Glasgow"
    )
  ) |> 
  ggplot(
    aes(
      x = vowel,
      y = Mean,
      ymin = CI_low,
      ymax = CI_high,
      colour = director,
      shape = region
    )
  ) +
  geom_errorbar(position=position_dodge(width=0.6)) +
  geom_point(position=position_dodge(width=0.6)) +
  scale_y_reverse() +
  labs(
    x = NULL,
    y = "F1",
    colour = "Director",
    shape = "Region"
  )

## Exercise: draw from the posterior predictive distribution

# One way, which is a bit computationally expensive, is just to use this 
# function from modelbaseedL
mod_preds <- estimate_prediction(f1_mod, data="grid", iterations=100)

# Exercise: find an interesting prediction to plot.

## Exercise: Explore the data files and look at the data wrangling in the
## original script (which should now be in osf/original_script.R).

## Try a different model formula (perhaps one without all the random effects
## complexity.
