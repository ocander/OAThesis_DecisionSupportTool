# Functions for use in the DST shiny app

# FUZZY MEMBERSHIP FUNCTIONS ---------------------------------------------------
#  n-shaped (Trapezoidal Membership Function) https://www.mathworks.com/help/fuzzy/trapezoidalmf.html
# For a triangle, make midlow==midhigh
trapmf <- function(x, low, midlow, midhigh, high) {
  pmax(pmin(
    (x - low) / (midlow - low), 1,
    (high - x) / (high - midhigh)),
    0)
}

# u-shaped (Inverted trapezoidal Membership Function)
inv_trapmf <- function(x, low, midlow, midhigh, high) {
  # calculate the normal trapezoid membership
  trap_val <- pmax(pmin(
    (x - low) / (midlow - low), 1,
    (high - x) / (high - midhigh)),
    0)
  pmin(pmax(1 - trap_val, 0), 1) # invert it: 1 - trap_val, but restrict to [0,1]
}

# S shaped
risemf <- function(x, low, high) {
  pmax(
    pmin(0 + (1 - 0) * (x - low) / (high - low), 1),
    0)
}

# Z shaped
fallmf <- function(x, low, high) {
  pmax(
    pmin(1 - (1 - 0) * (x - low) / (high - low), 1),
    0)
}