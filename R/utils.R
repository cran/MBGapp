#' Build a legend-label vector from a set of breakpoints
#'
#' Turns a numeric vector of breakpoints into "a - b" interval labels, with
#' optional open-ended first ("< b") and last (">= a") categories.
#'
#' @param x Numeric vector of breakpoints.
#' @param greater Logical; make the last category open-ended (\u2265).
#' @param smaller Logical; make the first category open-ended (<).
#' @return Character vector of interval labels.
#' @noRd
create_labels <- function(x, greater = FALSE, smaller = FALSE) {
  n <- length(x)
  x <- gsub(" ", "", format(x))
  labs <- paste(x[1:(n - 1)], x[2:(n)], sep = " - ")
  if (greater) {
    labs[length(labs)] <- paste("\u2265", x[n - 1])
  }
  if (smaller) {
    labs[1] <- paste("<", x[2])
  }
  labs
}

#' Build a model formula from a response and a set of covariates
#'
#' @param y Character scalar; the response variable name.
#' @param covars Character vector of covariate/term strings.
#' @return A \code{\link[stats]{formula}} object.
#' @noRd
create_formula <- function(y, covars) {
  stats::formula(paste(y, paste(covars, collapse = "+"), sep = "~"))
}

#' Build a formula, substituting non-linear terms in place of covariates
#'
#' Any covariate whose name appears (as a whole word) inside \code{nl_terms}
#' is replaced by the corresponding non-linear term. The whole \code{nl_terms}
#' string is inserted for each matched covariate.
#'
#' @param y Character scalar; the response variable name.
#' @param covars Character vector of covariate names.
#' @param nl_terms Character vector of non-linear term strings, or \code{NULL}.
#' @return A \code{\link[stats]{formula}} object.
#' @noRd
return_formula <- function(y, covars, nl_terms) {
  fml <- create_formula(y = y, covars = covars)
  if (!is.null(nl_terms)) {
    id_rm <- sapply(covars,
                    function(x) any(grepl(paste0("\\b", x, "\\b"), nl_terms)))
    covars[id_rm] <- nl_terms
    fml <- create_formula(y = y, covars = covars)
  }
  fml
}

#' Build a formula, splitting non-linear terms across matched covariates
#'
#' Like \code{return_formula} but \code{nl_terms} is first split on \code{"+"}
#' and the resulting pieces are assigned to the matched covariates in order.
#'
#' @param y Character scalar; the response variable name.
#' @param covars Character vector of covariate names.
#' @param nl_terms Character vector of non-linear term strings, or \code{NULL}.
#' @return A \code{\link[stats]{formula}} object.
#' @noRd
return_formula2 <- function(y, covars, nl_terms) {
  fml <- create_formula(y = y, covars = covars)
  if (!is.null(nl_terms)) {
    id_rm <- sapply(covars,
                    function(x) any(grepl(paste0("\\b", x, "\\b"), nl_terms)))
    covars[id_rm] <- strsplit(nl_terms, "\\+")[[1]]
    fml <- create_formula(y = y, covars = covars)
  }
  fml
}

#' Build single-covariate formulas for a set of terms
#'
#' For each requested variable, extracts its term from \code{the_formula} and
#' returns a simple \code{y ~ x} formula with the covariate renamed to
#' \code{x}. Used when plotting the marginal effect of individual covariates.
#'
#' @param the_formula A model \code{\link[stats]{formula}}.
#' @param var_name Character vector of variable names to extract.
#' @return A named list of \code{\link[stats]{formula}} objects.
#' @noRd
drop_formula_term <- function(the_formula, var_name) {
  f <- list()
  for (i in 1:length(var_name)) {
    var_position <- grep(paste0("\\b", var_name[i], "\\b"),
                         attr(stats::terms(the_formula), "term.labels"))
    f0 <- stats::update(the_formula,
                        stats::drop.terms(stats::terms(the_formula),
                                          -var_position, keep.response = TRUE))
    ff <- gsub(pattern = paste0("\\b", all.vars(f0[[3]]), "\\b"),
               replacement = "x",
               x = attr(stats::terms(f0), "term.labels")[1])
    f[[var_name[i]]] <- create_formula("y", ff)
  }
  f
}
