# cluster_flexclust.R
# ::rtemis::
# 2025- EDG rtemis.org

# %% cluster_.KMeansConfig ----
#' K-means Clustering
#'
#' @keywords internal
#' @noRd
method(cluster_, KMeansConfig) <- function(
  config,
  x,
  execution_config = NULL,
  verbosity = 1L
) {
  # Dependencies ----
  check_dependencies("flexclust")

  # Data ----
  check_unsupervised_data(x = x, allow_missing = FALSE, verbosity = verbosity)

  # Cluster ----
  msg("Clustering with", config@algorithm, "...", verbosity = verbosity)
  kcca_fit(x, config, method = "kmeans")
} # /rtemis::cluster_.KMeansConfig


# %% cluster_.HardCLConfig ----
#' Hard Competitive Learning Clustering
#'
#' @keywords internal
#' @noRd
method(cluster_, HardCLConfig) <- function(
  config,
  x,
  execution_config = NULL,
  verbosity = 1L
) {
  # Checks ----
  check_is_S7(config, HardCLConfig)

  # Dependencies ----
  check_dependencies("flexclust")

  # Data ----
  check_unsupervised_data(x = x, allow_missing = FALSE, verbosity = verbosity)

  # Cluster ----
  if (verbosity > 0L) {
    msg("Clustering with", config@algorithm, "...")
  }
  kcca_fit(x, config, method = "hardcl")
} # /rtemis::cluster_.HardCLConfig


# %% cluster_.NeuralGasConfig ----
#' Neural Gas Clustering
#'
#' @keywords internal
#' @noRd
method(cluster_, NeuralGasConfig) <- function(
  config,
  x,
  execution_config = NULL,
  verbosity = 1L
) {
  # Dependencies ----
  check_dependencies("flexclust")

  # Data ----
  check_unsupervised_data(x = x, allow_missing = FALSE, verbosity = verbosity)

  # Cluster ----
  if (verbosity > 0L) {
    msg("Clustering with", config@algorithm, "...")
  }
  kcca_fit(x, config, method = "neuralgas")
} # /rtemis::cluster_.NeuralGasConfig


# %% kcca_fit ----
#' Fit a flexclust centroid model from `nstart` random starts
#'
#' Each start draws its initial centers from the session RNG stream, so the
#' first start is the fit a single start gives. The fit with the smallest sum
#' of distances from each case to its cluster center, under `dist`, is kept;
#' the first such fit wins a tie.
#'
#' @param x tabular data: Cases to cluster.
#' @param config `KMeansConfig`, `HardCLConfig`, or `NeuralGasConfig` object.
#' @param method Character \{"kmeans", "hardcl", "neuralgas"\}: Method passed
#'   to `flexclust::cclust()`.
#'
#' @return `kcca` object.
#'
#' @author EDG
#' @keywords internal
#' @noRd
kcca_fit <- function(x, config, method) {
  fits <- lapply(seq_len(config[["nstart"]]), function(i) {
    flexclust::cclust(
      x = x,
      k = config[["k"]],
      dist = config[["dist"]],
      method = method
    )
  })
  distsum <- vapply(
    fits,
    function(fit) as.numeric(flexclust::info(fit, "distsum")),
    numeric(1L)
  )
  clust <- fits[[which.min(distsum)]]
  check_inherits(clust, "kcca")
  clust
} # /rtemis::kcca_fit


# %% clustpredict_{KMeans,HardCL,NeuralGas} ----
#' clustpredict methods for KMeans, HardCL, NeuralGas
#'
#' @author EDG
#' @keywords internal
#' @noRd
clustpredict_KMeans <- clustpredict_HardCL <- clustpredict_NeuralGas <- function(
  clust
) {
  check_inherits(clust, "kcca")
  as.integer(flexclust::clusters(clust))
} # /rtemis::clustpredict_{KMeans,HardCL,NeuralGas}


# %% assign_kcca ----
#' Assign new cases to the clusters of a flexclust fit
#'
#' `flexclust::clusters()` assigns each new case to its closest centroid under
#' the distance the fit used, which is the assignment rule of KMeans, HardCL,
#' and NeuralGas.
#'
#' @param config `ClusteringConfig` of the fit.
#' @param clust `kcca` object.
#' @param newdata data.frame: New cases, holding the fitted features.
#'
#' @return Integer vector: One cluster label per case.
#'
#' @author EDG
#' @keywords internal
#' @noRd
assign_kcca <- function(config, clust, newdata) {
  check_inherits(clust, "kcca")
  as.integer(flexclust::clusters(clust, newdata = as.matrix(newdata)))
} # /rtemis::assign_kcca

# %% assign_clusters_.{KMeans,HardCL,NeuralGas}Config ----
method(assign_clusters_, KMeansConfig) <- assign_kcca
method(assign_clusters_, HardCLConfig) <- assign_kcca
method(assign_clusters_, NeuralGasConfig) <- assign_kcca
