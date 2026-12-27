# ggilike

Summarising and plotting the output of the [ilike](https://github.com/richardgeveritt/ilike) package. It builds on [ggsmc](https://github.com/richardgeveritt/ggsmc), which covers the output of importance sampling, sequential Monte Carlo and ensemble-based methods; ggilike adds what ggsmc does not, starting with MCMC output.

```r
output = ilike::load_mcmc_output("my_results")
ggilike::summarise_mcmc(output)
```
