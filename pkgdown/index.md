<div class="pip-hero pip-hub"><div><p class="pip-kicker">Poverty and Inequality Platform</p><h1>The PIP R ecosystem</h1><p class="pip-intro">Set up the PIP packages with <strong>metapip</strong>, then find the tools for preparing surveys, estimating indicators and serving results.</p><div class="pip-actions"><a href="#installation">Install metapip</a><a href="#packages">Browse packages</a></div></div><div class="pip-orbit" aria-hidden="true"><img src="hex/metapip.svg" style="--x:50%;--y:50%;--w:36%" alt=""><img src="hex/pipdata.svg" style="--x:50%;--y:8%;--w:15%" alt=""><img src="hex/pipaux.svg" style="--x:76%;--y:18%;--w:14%" alt=""><img src="hex/pipload.svg" style="--x:91%;--y:43%;--w:14%" alt=""><img src="hex/pipapi.svg" style="--x:86%;--y:72%;--w:14%" alt=""><img src="hex/wbpip.svg" style="--x:66%;--y:90%;--w:15%" alt=""><img src="hex/pipster.svg" style="--x:33%;--y:90%;--w:14%" alt=""><img src="hex/pipfaker.svg" style="--x:13%;--y:72%;--w:14%" alt=""><img src="hex/pipfun.svg" style="--x:9%;--y:43%;--w:14%" alt=""><img src="hex/pipsystem.svg" style="--x:25%;--y:18%;--w:14%" alt=""></div></div>

## Packages

### Data pipeline

<div class="pip-directory">
<div class="pip-card" style="--card-color:#096054"><img src="hex/pipaux.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></h3><p>Manage auxiliary data by release.</p></div>
<div class="pip-card" style="--card-color:#365831"><img src="hex/pipdata.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></h3><p>Prepare survey data for PIP.</p></div>
<div class="pip-card" style="--card-color:#24577A"><img src="hex/pipload.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipload/">pipload</a></h3><p>Find and load PIP data in R.</p></div>
<div class="pip-card" style="--card-color:#503C73"><img src="hex/pipfun.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></h3><p>Use the shared PIP workflow tools.</p></div>
</div>

### Estimation

<div class="pip-directory">
<div class="pip-card" style="--card-color:#19385B"><img src="hex/wbpip.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></h3><p>Poverty and inequality methods in R.</p></div>
<div class="pip-card" style="--card-color:#674273"><img src="hex/pipster.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipster/">pipster</a></h3><p>Estimate indicators from grouped data.</p></div>
</div>

### Serving and testing

<div class="pip-directory">
<div class="pip-card" style="--card-color:#075675"><img src="hex/pipapi.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></h3><p>Work with the computations behind the PIP API.</p></div>
<div class="pip-card" style="--card-color:#7A3B48"><img src="hex/pipfaker.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker</a></h3><p>Generate synthetic PIP test data.</p></div>
</div>

### Project coordination

<div class="pip-directory">
<div class="pip-card" style="--card-color:#2C4568"><img src="hex/pipsystem.svg" alt="" width="47"><h3><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></h3><p>Understand and coordinate the PIP pipeline.</p></div>
</div>

## Installation

Install the manager from GitHub, then initialize the core packages.

```r
remotes::install_github("PIP-Technical-Team/metapip")
library(metapip)
init_metapip()
```

Use `pip_snapshot()` to write the installed commit SHAs to `PIP_LOCK.csv`. With that lockfile in the project, `init_metapip()` installs the recorded versions.

[Getting started](articles/getting-started.html) · [Lockfile workflow](articles/lockfile-workflow.html) · [Function reference](reference/index.html)
