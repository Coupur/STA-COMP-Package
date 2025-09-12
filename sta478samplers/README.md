# sta478samplers

Four tidy functions for STA 478 assignments:

- `inv_cdf_sampler(inv_cdf, n)`
- `accept_reject_sampler(pdf, domain, n, M = NULL, pad = 0.05, batch = 1000)`
- `metropolis_1d(target_pdf, proposal, start, n_steps)`
- `gelman_diagnostics(chains, burn_in = 0)`

## Install (devtools)

```r
install.packages("devtools")
devtools::install_local("sta478samplers.zip", upgrade = "never")
library(sta478samplers)
```

Or from the unzipped folder:

```r
devtools::install("sta478samplers")
```

See function help pages for examples.
