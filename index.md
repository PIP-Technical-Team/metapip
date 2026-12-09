# The PIP R ecosystem

Poverty and Inequality Platform

Set up the PIP packages with **metapip**, then find the tools for
preparing surveys, estimating indicators and serving results.

[Install metapip](#installation)[Browse packages](#packages)

![](hex/metapip.svg)![](hex/pipdata.svg)![](hex/pipaux.svg)![](hex/pipload.svg)![](hex/pipapi.svg)![](hex/wbpip.svg)![](hex/pipster.svg)![](hex/pipfaker.svg)![](hex/pipfun.svg)![](hex/pipsystem.svg)

## Packages

### Data pipeline

![](hex/pipaux.svg)

### [pipaux](https://pip-technical-team.github.io/pipaux/)

Manage auxiliary data by release.

![](hex/pipdata.svg)

### [pipdata](https://pip-technical-team.github.io/pipdata/)

Prepare survey data for PIP.

![](hex/pipload.svg)

### [pipload](https://pip-technical-team.github.io/pipload/)

Find and load PIP data in R.

![](hex/pipfun.svg)

### [pipfun](https://pip-technical-team.github.io/pipfun/)

Use the shared PIP workflow tools.

### Estimation

![](hex/wbpip.svg)

### [wbpip](https://pip-technical-team.github.io/wbpip/)

Poverty and inequality methods in R.

![](hex/pipster.svg)

### [pipster](https://pip-technical-team.github.io/pipster/)

Estimate indicators from grouped data.

### Serving and testing

![](hex/pipapi.svg)

### [pipapi](https://pip-technical-team.github.io/pipapi/)

Work with the computations behind the PIP API.

![](hex/pipfaker.svg)

### [pipfaker](https://pip-technical-team.github.io/pipfaker/)

Generate synthetic PIP test data.

### Project coordination

![](hex/pipsystem.svg)

### [pipsystem](https://pip-technical-team.github.io/pipsystem/)

Understand and coordinate the PIP pipeline.

## Installation

Install the manager from GitHub, then initialize the core packages.

``` r

remotes::install_github("PIP-Technical-Team/metapip")
library(metapip)
init_metapip()
```

Use
[`pip_snapshot()`](https://pip-technical-team.github.io/metapip/reference/pip_snapshot.md)
to write the installed commit SHAs to `PIP_LOCK.csv`. With that lockfile
in the project,
[`init_metapip()`](https://pip-technical-team.github.io/metapip/reference/init_metapip.md)
installs the recorded versions.

[Getting
started](https://pip-technical-team.github.io/metapip/articles/getting-started.md)
· [Lockfile
workflow](https://pip-technical-team.github.io/metapip/articles/lockfile-workflow.md)
· [Function
reference](https://pip-technical-team.github.io/metapip/reference/index.md)
