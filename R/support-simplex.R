#' @title Simplex support
#' @description
#' Support for vector-valued parameters on the unit simplex: vectors of length `length` whose
#' elements lie in \eqn{[0, 1]} and sum to 1 (for example, mixture weights or category probabilities).
#'
#' @param length integer; Number of elements of the simplex (at least 2).
#'
#' @details
#' The unconstrained representation of a simplex of length \eqn{N} is a real vector of length \eqn{N-1}.
#' The transform follows Stan's isometric log-ratio simplex transform
#' (<https://mc-stan.org/docs/reference-manual/transforms.html>):
#'
#' \deqn{x = \mathrm{softmax}(V y), \qquad y = V^\top \left(\log x - \overline{\log x}\right),}
#'
#' where \eqn{V} is an \eqn{N \times (N-1)} matrix whose columns form an orthonormal basis of the
#' sum-to-zero subspace of \eqn{R^N} (normalized Helmert contrasts). The basis is computed once at
#' construction and stored in the `basis` property; `length` is read-only and derived from it.
#'
#' [inside()] returns a single logical value: `TRUE` if `x` has the right length, all elements are within
#' \eqn{[0, 1]}, and the elements sum to 1 (up to numerical tolerance).
#'
#' @returns An object of class `Simplex`, inheriting from [Support()].
#' @seealso [Support()], [constrain()], [unconstrain()]
#' @examples
#' s <- Simplex(3)
#' x <- c(0.2, 0.3, 0.5)
#' inside(s, x)
#' y <- unconstrain(s, x) # length 2
#' constrain(s, y)        # back to x
#' constrain(s, c(0, 0))  # uniform simplex
#' @export
Simplex <- S7::new_class(
  name = "Simplex",
  parent = Support,
  properties = list(
    # Computed once at construction; `length` is derived from it so the two cannot diverge.
    basis = S7::class_numeric,
    length = S7::new_property(
      class = S7::class_integer,
      getter = function(self) nrow(self@basis)
    )
  ),
  constructor = function(length) {
    if (!rlang::is_scalar_integerish(length) || length < 2) {
      cli::cli_abort("{.arg length} must be a single integer >= 2.")
    }
    S7::new_object(Support(min=0, max=1), basis=sum_to_zero_basis(as.integer(length)))
  },
  validator = function(self) {
    B <- self@basis
    if (!is.matrix(B) || nrow(B) < 2 || ncol(B) != nrow(B) - 1) return("@basis must be an N x (N-1) matrix with N >= 2")
  }
)

#' Orthonormal basis of the sum-to-zero subspace
#'
#' Normalized (and sign-flipped) Helmert contrasts, matching the basis used by Stan's
#' `sum_to_zero_constrain`.
#'
#' @param N integer; Dimension of the ambient space (at least 2).
#' @returns An `N x (N-1)` matrix with orthonormal columns that each sum to zero.
#' @noRd
sum_to_zero_basis <- function(N) {
  H <- -stats::contr.helmert(N)
  H <- sweep(H, 2, sqrt(colSums(H^2)), "/")
  dimnames(H) <- NULL
  H
}

S7::method(inside, Simplex) <- function(object, x) {
  length(x) == object@length &&
    all(object@min <= x) && all(x <= object@max) &&
    isTRUE(all.equal(sum(x), 1))
}

S7::method(unconstrain, list(Simplex, S7::class_numeric)) <- function(object, x) {
  lx <- log(x)
  drop(crossprod(object@basis, lx - mean(lx)))
}

S7::method(constrain, list(Simplex, S7::class_numeric)) <- function(object, x) {
  z <- drop(object@basis %*% x)
  e <- exp(z - max(z))
  e / sum(e)
}

S7::method(derivative, list(Simplex, S7::class_numeric)) <- function(object, x) {
  rlang::warn(
    message = "derivative not yet implemented for simplex parameters", 
    .frequency = "once", .frequency_id = "derivative_simplex_not_implemented")
}