# MCMC output in the form ilike's load_mcmc_output gives: columns
# ExternalIndex, Time, Iteration, Chain, ParameterName, Dimension, Value.
mcmc_like_output = function(chains = 2, iterations = 100)
{
  set.seed(1)
  grid = expand.grid(Dimension = 1:2, Iteration = 1:iterations, Chain = 1:chains)
  grid = rbind(cbind(grid, ParameterName = "theta"),
               cbind(expand.grid(Dimension = 1, Iteration = 1:iterations, Chain = 1:chains), ParameterName = "mu"))
  data.frame(ExternalIndex = 1, Time = 0, Iteration = grid$Iteration, Chain = grid$Chain,
             ParameterName = grid$ParameterName, Dimension = grid$Dimension,
             Value = stats::rnorm(nrow(grid), mean = grid$Dimension + grid$Chain))
}

test_that("summarise_mcmc pools the chains and reports the number of draws", {
  output = mcmc_like_output()
  summary = summarise_mcmc(output)
  expect_equal(nrow(summary), 3)
  expect_equal(names(summary), c("ParameterName", "Dimension", "Mean", "SD", "Q2.5", "Q50", "Q97.5", "Draws"))
  for (i in seq_len(nrow(summary)))
  {
    x = output$Value[output$ParameterName == summary$ParameterName[i] & output$Dimension == summary$Dimension[i]]
    expect_equal(summary$Mean[i], mean(x))
    expect_equal(summary$SD[i], sqrt(mean((x - mean(x))^2)))
    expect_equal(c(summary$Q2.5[i], summary$Q50[i], summary$Q97.5[i]), unname(stats::quantile(x, c(0.025, 0.5, 0.975), type = 1)))
    expect_equal(summary$Draws[i], 200)
  }
})

test_that("summarise_mcmc chooses parameters and quantiles", {
  summary = summarise_mcmc(mcmc_like_output(), parameters = "mu", probs = c(0.1, 0.9))
  expect_equal(summary$ParameterName, "mu")
  expect_true(all(c("Q10", "Q90") %in% names(summary)))
})

test_that("summarise_mcmc refuses output that is not from MCMC", {
  expect_error(summarise_mcmc(), "required argument")
  expect_error(summarise_mcmc(ggsmc::mixture_25_particles), "Chain")
  expect_error(summarise_mcmc(mcmc_like_output(), parameters = "nope"), "not found in output")
})
