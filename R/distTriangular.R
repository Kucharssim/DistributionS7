#' @title Triangular distribution
#' @description Create a triangular distribution object.
#'
#' @param a minimum parameter.
#' @param b maximum parameter.
#' @param c mode parameter.
#' @family distributions
#' @export
Triangular <- S7::new_class(
  "Triangular",
  parent = DistributionContinuous,
  properties = list(
    a = Parameter,
    b = Parameter,
    c = Parameter,
    epsilon = S7::class_numeric
  ),
  constructor = function(a, b, c) {
    S7::new_object(
      S7::S7_object(),
      name = "Triangular",
      support = Real(min=expression(a), max=expression(b)),
      a = Parameter("a", "minimum", "a", a, Real()),
      b = Parameter("b", "maximum", "b", b, Real()),
      c = Parameter("c", "mode",    "c", c, Real()),
      epsilon = 1e-2
    )
  },
  validator = function(self) {
    if (self@a@value >= self@b@value) return("`a` (minimum) must be smaller than `b` (maximum).")
    if (self@c@value < self@a@value || self@c@value > self@b@value) return("`c` (mode) must be between `a` and `b`.")
  }
)

S7::method(pdf_fn, Triangular) <- function(distribution) function(x, a, b, c, log = FALSE) {
  lpdf <- rep(-Inf, length(x))

  in_range <- x >= a & x <= b
  left  <- in_range & (x <= c)
  right <- in_range & (x >  c)

  lpdf[left]  <- log(2) + log(x[left] - a) - log(b - a) - log(c - a)
  lpdf[right] <- log(2) + log(b - x[right]) - log(b - a) - log(b - c)

  if (log) lpdf else exp(lpdf)
}

S7::method(cdf_fn, Triangular) <- function(distribution) function(q, a, b, c, lower.tail = TRUE, log.p = FALSE) {
  # log of the lower (lcdf) and upper (lccdf) tail probabilities; the tail that has a closed form in the respective
  # region is computed directly, the other as its complement
  lcdf  <- rep(NA_real_, length(q))
  lccdf <- rep(NA_real_, length(q))

  below <- q <= a
  above <- q >= b
  left  <- q > a & q <= c
  right <- q > c & q < b

  lcdf[below] <- -Inf
  lccdf[below] <- 0
  lcdf[above] <- 0
  lccdf[above] <- -Inf

  lcdf[left]   <- 2*log(q[left]-a) - log(b-a) - log(c-a)
  lccdf[left]  <- log1p(-exp(lcdf[left]))
  lccdf[right] <- 2*log(b-q[right]) - log(b-a) - log(b-c)
  lcdf[right]  <- log1p(-exp(lccdf[right]))

  out <- if (lower.tail) lcdf else lccdf
  if (log.p) out else exp(out)
}

S7::method(qf_fn, Triangular)  <- function(distribution) function(p, a, b, c, lower.tail = TRUE, log.p = FALSE) {
  if (log.p) p <- exp(p)
  if (!lower.tail) p <- 1 - p

  q <- rep(NA_real_, length(p))

  q[p <= 0] <- a
  q[p >= 1] <- b

  Fc <- (c - a) / (b - a)

  left  <- p > 0 & p <= Fc
  right <- p > Fc & p < 1

  q[left]  <- a + sqrt(p[left] * (b - a) * (c - a))
  q[right] <- b - sqrt((1 - p[right]) * (b - a) * (b - c))

  q
}

S7::method(rng_fn, Triangular) <- function(distribution) function(n, a, b, c) {
  p <- runif(n, 0, 1)
  q <- qf(distribution, p=p)

  return(q)
}

S7::method(rargs, Triangular) <- function(distribution) {
  parameter_values(distribution, which="all")
}

S7::method(expectation, Triangular) <- function(distribution, ...) with(parameter_values(distribution, which="all"), (a + b + c) / 3)

S7::method(variance, Triangular)  <- function(distribution, ...) {
  with(
    parameter_values(distribution, which="all"),
    (a^2 + b^2 + c^2 - a*b - a*c - b*c)/18
  )
}

S7::method(parameter_start, Triangular) <- function(distribution, data) {
  # the parameters are modified as copies and set at once, as the distribution is valid only if a <= c <= b
  a <- distribution@a
  b <- distribution@b
  c <- distribution@c

  if (!a@fixed) {
    m <- min(data)
    a@value <- m - distribution@epsilon
    a@support@max <- m
  } else {
    m <- a@value
  }

  if (!b@fixed) {
    M <- max(data)
    b@value <- M + distribution@epsilon
    b@support@min <- M
  } else {
    M <- b@value
  }

  if (!c@fixed) {
    c@value <- 3*mean(data) - m - M
    c@support@min <- m
    c@support@max <- M
  }

  S7::props(distribution) <- list(a = a, b = b, c = c)
  return(distribution)
}
