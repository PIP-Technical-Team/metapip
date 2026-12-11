# The PIP R ecosystem

Poverty and Inequality Platform

Set up the PIP packages with **metapip**, then find the tools for
preparing surveys, estimating indicators and serving results.

[Install metapip](#installation) [Browse packages](#packages)

![](hex/metapip.svg)![](hex/pipdata.svg)![](hex/pipaux.svg)![](hex/pipload.svg)![](hex/pipapi.svg)![](hex/wbpip.svg)![](hex/pipster.svg)![](hex/pipfaker.svg)![](hex/pipfun.svg)![](hex/pipsystem.svg)

Use the package directory to choose a tool for your task. Use metapip to
set up the R environment and record the versions your project uses. A
team lockfile lets colleagues install the same commits.

## Packages

- ![](hex/pipaux.svg)
  Data pipeline

  ### [pipaux](https://pip-technical-team.github.io/pipaux/)

  Manage auxiliary data by release.
- ![](hex/pipdata.svg)
  Data pipeline

  ### [pipdata](https://pip-technical-team.github.io/pipdata/)

  Prepare survey data for PIP.
- ![](hex/pipload.svg)
  Data pipeline

  ### [pipload](https://pip-technical-team.github.io/pipload/)

  Find and load PIP data in R.
- ![](hex/pipfun.svg)
  Data pipeline

  ### [pipfun](https://pip-technical-team.github.io/pipfun/)

  Use the shared PIP workflow tools.
- ![](hex/wbpip.svg)
  Estimation

  ### [wbpip](https://pip-technical-team.github.io/wbpip/)

  Poverty and inequality methods in R.
- ![](hex/pipster.svg)
  Estimation

  ### [pipster](https://pip-technical-team.github.io/pipster/)

  Estimate indicators from grouped data.
- ![](hex/pipapi.svg)
  Serving

  ### [pipapi](https://pip-technical-team.github.io/pipapi/)

  Work with the computations behind the PIP API.
- ![](hex/pipfaker.svg)
  Testing

  ### [pipfaker](https://pip-technical-team.github.io/pipfaker/)

  **In progress.** Synthetic fixtures for isolated testing.
- ![](hex/pipsystem.svg)
  Project coordination

  ### [pipsystem](https://pip-technical-team.github.io/pipsystem/)

  Understand and coordinate the PIP pipeline.

## Installation

Install the manager from GitHub. For a fresh setup, read the getting
started guide for GitHub credentials and dependency setup.

``` r

if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("PIP-Technical-Team/metapip@master")
library(metapip)
init_metapip(exclude = "pipfaker")
```

The setup skips pipfaker while its integration is in progress. By
default, metapip reads the package’s bundled `PIP_LOCK.csv` and installs
its recorded commits. Use the lockfile guide to see how the team
maintains those pins.

[Getting
started](https://pip-technical-team.github.io/metapip/articles/getting-started.md)
· [Lockfile
workflow](https://pip-technical-team.github.io/metapip/articles/lockfile-workflow.md)
· [Function
reference](https://pip-technical-team.github.io/metapip/reference/index.md)

## Where it fits

metapip manages the R environment across the ecosystem. The packages
below own the data, estimation and serving stages.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)

## Documentation updates

GitHub Actions rebuilds each package’s site after pushes to its
publishing branch. This hub checks what has been published on a six-hour
schedule. Package guides and references remain on their package sites.

| Site | Docs built (UTC) |
|----|----|
| [metapip](https://pip-technical-team.github.io/metapip/) | 2026-12-11 23:45 |
| [pipaux](https://pip-technical-team.github.io/pipaux/) | 2026-12-09 20:50 |
| [pipdata](https://pip-technical-team.github.io/pipdata/) | 2026-12-09 20:51 |
| [pipload](https://pip-technical-team.github.io/pipload/) | 2026-12-09 20:50 |
| [wbpip](https://pip-technical-team.github.io/wbpip/) | 2026-12-09 20:49 |
| [pipster](https://pip-technical-team.github.io/pipster/) | 2026-12-09 20:50 |
| [pipapi](https://pip-technical-team.github.io/pipapi/) | 2026-12-09 20:50 |
| [pipfun](https://pip-technical-team.github.io/pipfun/) | 2026-12-09 20:50 |
| [pipsystem](https://pip-technical-team.github.io/pipsystem/) | 2026-12-09 15:26 |
| [pipfaker (in progress)](https://pip-technical-team.github.io/pipfaker/) | 2026-12-09 20:51 |
