# Package level import declarations.
#
# These base packages are called without a namespace prefix in several places,
# which R CMD check reports as undefined global functions. Declaring them here
# keeps NAMESPACE authoritative about where they come from.

#' @importFrom caret createFolds
#' @importFrom dplyr bind_rows
#' @importFrom microbenchmark microbenchmark
#' @importFrom progress progress_bar
#' @importFrom R6 R6Class
#' @importFrom randomForest importance randomForest
#' @importFrom rmarkdown render
#' @importFrom stats dist na.omit setNames
#' @importFrom utils head packageVersion
NULL
