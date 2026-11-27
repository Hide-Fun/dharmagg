library(dharmagg)

# Switching to boxplots preserves category names from the fitted model.
grouped <- DHARMa::simulateResiduals(lm(Sepal.Length ~ Species, data = iris))
device <- grDevices::dev.cur()
boxes <- gg_dharma_residuals(grouped)
stopifnot(
  identical(as.character(boxes$data$group), levels(iris$Species)),
  identical(grDevices::dev.cur(), device)
)

# The bootstrap outlier test is independent of the colour scheme and does
# not change the caller's random state.
integer <- DHARMa::simulateResiduals(glm(
  vs ~ wt,
  data = mtcars,
  family = binomial()
))
set.seed(78)
seed <- .Random.seed
light <- gg_dharma_qq(integer)
dark <- gg_dharma_qq(integer, mode = "dark")
stopifnot(
  identical(light$layers[[3L]]$data$label, dark$layers[[3L]]$data$label),
  identical(.Random.seed, seed)
)
