<div class="pip-hero pip-hub">
<div>
<p class="pip-kicker">Poverty and Inequality Platform</p>
<h1>The PIP R ecosystem</h1>
<p class="pip-intro">Set up the PIP packages with <strong>metapip</strong>, then find the tools for preparing surveys, estimating indicators and serving results.</p>
<div class="pip-actions">
<a href="#installation">Install metapip</a>
<a href="#packages">Browse packages</a>
</div>
</div>
<div class="pip-orbit" aria-hidden="true">
<img src="hex/metapip.svg" style="--x: 50%; --y: 50%; --w: 33%" alt="">
<img src="hex/pipdata.svg" style="--x: 50%; --y: 12%; --w: 14%" alt="">
<img src="hex/pipaux.svg" style="--x: 74.43%; --y: 20.89%; --w: 14%" alt="">
<img src="hex/pipload.svg" style="--x: 87.42%; --y: 43.4%; --w: 14%" alt="">
<img src="hex/pipapi.svg" style="--x: 82.91%; --y: 69%; --w: 14%" alt="">
<img src="hex/wbpip.svg" style="--x: 63%; --y: 85.71%; --w: 14%" alt="">
<img src="hex/pipster.svg" style="--x: 37%; --y: 85.71%; --w: 14%" alt="">
<img src="hex/pipfaker.svg" style="--x: 17.09%; --y: 69%; --w: 14%" alt="">
<img src="hex/pipfun.svg" style="--x: 12.58%; --y: 43.4%; --w: 14%" alt="">
<img src="hex/pipsystem.svg" style="--x: 25.57%; --y: 20.89%; --w: 14%" alt="">
</div>
</div>

Use the package directory to choose a tool for your task. Use metapip to set up the R environment and record the versions your project uses. A team lockfile lets colleagues install the same commits.

## Packages

<ul class="pip-directory" role="list">
<li class="pip-card" id="data-pipeline" style="--card-color:#096054"><img src="hex/pipaux.svg" alt="" width="42"><div><p class="pip-card-category">Data pipeline</p><h3><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></h3><p>Manage auxiliary data by release.</p></div></li>
<li class="pip-card" style="--card-color:#365831"><img src="hex/pipdata.svg" alt="" width="42"><div><p class="pip-card-category">Data pipeline</p><h3><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></h3><p>Prepare survey data for PIP.</p></div></li>
<li class="pip-card" style="--card-color:#24577A"><img src="hex/pipload.svg" alt="" width="42"><div><p class="pip-card-category">Data pipeline</p><h3><a href="https://pip-technical-team.github.io/pipload/">pipload</a></h3><p>Find and load PIP data in R.</p></div></li>
<li class="pip-card" style="--card-color:#503C73"><img src="hex/pipfun.svg" alt="" width="42"><div><p class="pip-card-category">Data pipeline</p><h3><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></h3><p>Use the shared PIP workflow tools.</p></div></li>
<li class="pip-card" id="estimation" style="--card-color:#19385B"><img src="hex/wbpip.svg" alt="" width="42"><div><p class="pip-card-category">Estimation</p><h3><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></h3><p>Poverty and inequality methods in R.</p></div></li>
<li class="pip-card" style="--card-color:#674273"><img src="hex/pipster.svg" alt="" width="42"><div><p class="pip-card-category">Estimation</p><h3><a href="https://pip-technical-team.github.io/pipster/">pipster</a></h3><p>Estimate indicators from grouped data.</p></div></li>
<li class="pip-card" id="serving-and-testing" style="--card-color:#075675"><img src="hex/pipapi.svg" alt="" width="42"><div><p class="pip-card-category">Serving</p><h3><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></h3><p>Work with the computations behind the PIP API.</p></div></li>
<li class="pip-card" style="--card-color:#7A3B48"><img src="hex/pipfaker.svg" alt="" width="42"><div><p class="pip-card-category">Testing</p><h3><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker</a></h3><p><strong>In progress.</strong> Synthetic fixtures for isolated testing.</p></div></li>
<li class="pip-card" id="project-coordination" style="--card-color:#2C4568"><img src="hex/pipsystem.svg" alt="" width="42"><div><p class="pip-card-category">Project coordination</p><h3><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></h3><p>Understand and coordinate the PIP pipeline.</p></div></li>
</ul>

## Installation

Install the manager from GitHub. For a fresh setup, read the getting started guide for GitHub credentials and dependency setup.

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("PIP-Technical-Team/metapip@master")
library(metapip)
init_metapip(exclude = "pipfaker")
```

The setup skips pipfaker while its integration is in progress. By default, metapip reads the package’s bundled `PIP_LOCK.csv` and installs its recorded commits. Use the lockfile guide to see how the team maintains those pins.

[Getting started](articles/getting-started.html) · [Lockfile workflow](articles/lockfile-workflow.html) · [Function reference](reference/index.html)

## Where it fits

metapip manages the R environment across the ecosystem. The packages below own the data, estimation and serving stages.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/" aria-current="page">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>

## Documentation updates

GitHub Actions rebuilds each package’s site after pushes to its publishing branch. This hub checks what has been published on a six-hour schedule. Package guides and references remain on their package sites.

<!-- PIP_DOCS_CATALOG -->
