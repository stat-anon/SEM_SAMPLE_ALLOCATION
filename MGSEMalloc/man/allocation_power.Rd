\name{allocation_power}
\alias{allocation_power}
\title{Evaluate analytical power for a specified sample allocation}
\description{Compute the normal-theory likelihood-ratio test power for nested
multigroup structural equation models at specified integer group sizes.}
\usage{
allocation_power(model_pop_list, model_ana_list, n, alpha = .05,
                 engine = c("lavaan", "semPower", "SSpower"),
                 rel_tol = 1e-4,
                 iter_max = 2000, h1_tol = 1e-7, root = NULL)
}
\arguments{
  \item{model_pop_list}{List of group-specific population specifications.
    Each element is a list with a lavaan population model in \code{model},
    or a named covariance matrix \code{cov} and corresponding mean vector
    \code{mean}.}
  \item{model_ana_list}{Length-two list of nested lavaan analysis model
    syntax strings: the restricted H0 model, then the less restricted H1 model.}
  \item{n}{Vector of integer group sample sizes, each at least two.}
  \item{alpha}{Significance level.}
  \item{engine}{Analytical power engine. The default is lavaan; semPower
    and SSpower require the optional semPower and semTools packages,
    respectively.}
  \item{rel_tol}{Relative convergence tolerance for the SEM fits.}
  \item{iter_max}{Maximum number of fitting iterations.}
  \item{h1_tol}{Tolerance for the population discrepancy of H1.}
  \item{root}{Reserved for compatibility with the source-script interface;
    leave as \code{NULL} when using the installed package.}
}
\details{The tested H1 is assumed to fit the specified population. SSpower
returns power directly and its NCP field is missing. The engines are not
automatically substituted when one fails. The tested semPower interface
may reject one-observed-variable models and exact-null discrepancies.
Inspect the status and message before interpreting results.}
\value{A list including \code{status}, \code{message}, \code{n},
\code{power}, \code{ncp}, \code{df}, \code{engine}, \code{alpha}, the
alternative-model population discrepancy (\code{F_H1}, when available),
and engine-specific diagnostics. Power is missing when a fit cannot be used.}
\seealso{\code{\link{plan_allocation}}}
\examples{
S <- diag(2)
dimnames(S) <- list(c("x1", "x2"), c("x1", "x2"))
pop <- list(list(cov = S, mean = c(x1 = 0, x2 = 0)),
            list(cov = S, mean = c(x1 = .6, x2 = 0)))
covs <- "x1~~c(v1,v2)*x1; x2~~c(w1,w2)*x2; x1~~0*x2"
h0 <- paste("x1~c(m,m)*1; x2~c(a,b)*1", covs, sep = "\n")
h1 <- paste("x1~c(m1,m2)*1; x2~c(a,b)*1", covs, sep = "\n")
allocation_power(pop, list(h0, h1), c(28, 28))
}
