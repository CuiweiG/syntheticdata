#' @title syntheticdata: Synthetic Clinical Data with Utility and
#'   Disclosure Diagnostics
#'
#' @description
#' Generates synthetic versions of clinical datasets by Gaussian copula
#' simulation, bootstrap with noise injection, and Laplace noise
#' perturbation, and assesses how well they reproduce the real data. The
#' privacy and disclosure measures, such as the nearest-neighbor distance
#' ratio and the share of real records whose key combination is unique in
#' both the real and the synthetic data, are heuristic diagnostics of how
#' much synthetic records resemble real ones, not privacy guarantees.
#'
#' @importFrom stats cor ecdf median quantile rnorm runif sd var
#'   binomial glm lm predict pnorm qnorm ks.test
#' @keywords internal
"_PACKAGE"
