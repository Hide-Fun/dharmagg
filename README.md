# dharmagg

[日本語](README.ja.md)

dharmagg is an R package that draws DHARMa's standard model diagnostic plots with ggplot2.
It uses an existing residual object from `DHARMa::simulateResiduals()` and displays a uniform Q–Q plot on the left and residuals against fitted values on the right.
DHARMa provides the residuals and diagnostic tests.

## Plot examples

Each row shows the same simulated residuals in **light mode (left)** and **dark mode (right)**.

| Residual panel | Light and dark |
| --- | --- |
| Scatterplot (`mtcars`) | ![Residual scatterplots in light and dark modes](docs/figures/scatter-light-dark.png) |
| Boxplots (`iris`) | ![Residual boxplots in light and dark modes](docs/figures/boxplot-light-dark.png) |
| Density plot (10,001 simulated observations) | ![Residual density plots in light and dark modes](docs/figures/density-light-dark.png) |

## Installation

Install directly from GitHub with remotes.

```r
remotes::install_github("Hide-Fun/dharmagg")
```

If remotes is missing, install it with `install.packages("remotes")`.
While the repository is private, set `GITHUB_PAT` to a GitHub token with read access to the repository before running the command.

## Usage

```r
library(dharmagg)

model <- lm(mpg ~ wt, data = mtcars)
simulation <- DHARMa::simulateResiduals(model)

gg_dharma(simulation)
gg_dharma(simulation, mode = "dark")
```

`gg_dharma()` returns the two panels as a patchwork object.
Light mode is the default.

| Function | Plot |
| --- | --- |
| `gg_dharma_qq()` | Uniform Q–Q plot with tests for uniformity, dispersion, and outliers |
| `gg_dharma_residuals()` | Residuals against fitted values as a scatterplot, boxplots, or a density plot for large samples |

Both functions for individual panels return a `ggplot` object and accept `mode = "dark"`.
Boxplots show the original category labels when they can be matched unambiguously to groups of fitted values.
Text is rendered with marquee, using Arial when available and the system sans-serif font otherwise.

## License

[GPL version 3 or later](LICENSE).
