#' Summaries of each parameter from MCMC output.
#'
#' For each parameter and each of its dimensions (and each external target, if
#' present), the mean, standard deviation and quantiles of all the stored
#' draws, with the chains pooled, and the number of draws. The draws are equally
#' weighted: the summaries are those of ggsmc::summarise_output with every
#' draw given the same weight.
#'
#' The standard deviation is that of the draws, with no correction for bias.
#' The quantile for probability p is quantile(type=1) of the draws. Draws is
#' the number of draws summarised, not an effective sample size: successive
#' draws of a Markov chain are correlated, so they carry less information than
#' as many independent draws would.
#'
#' @param output Output from an MCMC algorithm in tidy format, as given by ilike::load_mcmc_output (columns Chain, Iteration, ParameterName, Dimension and Value).
#' @param parameters (optional) The parameters to summarise. (default is all parameters)
#' @param probs (optional) The probabilities of the quantiles to report. (default is c(0.025,0.5,0.975))
#' @return A data frame with one row per parameter and dimension (and external target, if present): the columns ExternalTarget (if present), ParameterName and Dimension, then Mean, SD, a column per quantile (named Q2.5, Q50, Q97.5, ...) and Draws.
#' @export
summarise_mcmc = function(output,
                          parameters=NULL,
                          probs=c(0.025,0.5,0.975))
{
  if (missing(output))
  {
    stop("summarise_mcmc: required argument(s) not supplied: output.", call.=FALSE)
  }

  if (!("Chain" %in% names(output)))
  {
    stop('Require MCMC output, with a column "Chain", as input to this function (for the output of other algorithms, see ggsmc::summarise_output).')
  }

  # Pool every stored draw of every chain: with no Target or LogWeight column,
  # summarise_output gives one summary per parameter and dimension, with
  # every row equally weighted.
  output = as.data.frame(output)
  output = output[,setdiff(names(output),c("Target","LogWeight")),drop=FALSE]
  summary = ggsmc::summarise_output(output,parameters=parameters,probs=probs,use_weights=FALSE)

  # With equal weights, the effective sample size of the weights is the
  # number of draws (1/sum_i (1/n)^2 = n); it is reported as such, because for
  # MCMC "ESS" means something else (the autocorrelation-adjusted ESS).
  summary$Draws = round(summary$ESS)
  summary$ESS = NULL
  return(summary)
}
