# One participant with the given scores in each phase
make_case <- function(a, b, participant = "1") {
  data.frame(Participant = participant,
             Timepoint = seq_along(c(a, b)),
             Score = c(a, b),
             Condition = rep(c("A", "B"), c(length(a), length(b))))
}

# Few resamples, to keep tests fast
quick_analysis <- function(data, ...) {
  sced_analysis(data, n_boots = 200, ...)
}
