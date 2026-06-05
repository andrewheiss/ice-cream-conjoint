# Make conjoint surveys using the cbcTools package

# Install packages
# install.packages("remotes")
# install.packages("tidyverse")
# remotes::install_github("jhelvy/cbcTools")

# Load libraries
library(here)
library(cbcTools)
library(tidyverse)

# Define profiles with attributes and levels
profiles <- cbc_profiles(
  flavor = c("Chocolate", "Vanilla", "Strawberry"),
  container = c("Bowl", "Cone"),
  toppings = c("None", "Nuts", "Sprinkles"),
  price = c(3, 4, 5)
)
profiles

priors <- cbc_priors(
  profiles = profiles,
  flavor = c(0.5, 0.3),  # Vanilla (+0.5) and Strawberry (+0.3) vs. Chocolate (ref)
  container = 0.2,  # Cone (+0.2) vs. Bowl (ref)
  toppings = c(0.3, 0.4),  # Nuts (+0.3) and Sprinkles (+0.4) vs. None (ref)
  price = -0.3  # Negative because people prefer lower prices - as price goes up. preference goes down
)

# Make a basic survey using the full factorial of all profiles
design <- cbc_design(
  profiles = profiles,
  priors = priors,
  method = "stochastic", # D-optimal method
  n_alts = 3, # 3 alternatives per question
  n_q = 5, # 5 questions per respondent
  n_resp = 300 # 300 respondents
)

head(design) # preview

# Save design
write_csv(design, here("data", "choice_questions.csv"))
