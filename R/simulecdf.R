#' Simulate the distribution of the test statistic for the robust independence test of Kolmogorov-Smirnov's type
#'
#' For two independent continuous uniform variables on \eqn{[0,1]} compute the maximal distance
#' between the joint empirical cumulative distribution function and the product of the marginal
#' empirical cumulative distribution functions using Monte-Carlo simulations.
#' @param n the size of the sample.
#' @param N the number of replications in the Monte-Carlo simulation.
#' @details Let \eqn{(x_1,y_1), ..., (x_n,y_n)}{(x1,y1), ..., (xn,yn)} be a bivariate sample of \code{n} independent continuous uniform variables.
#' Its corresponding bivariate e.c.d.f. (empirical cumulative distribution function)
#' Fn is defined as:
#' \deqn{
#' F_n(t_1,t_2) =
#' \frac{1}{n}\sum_{i=1}^n
#' \mathbf{1}\{X_i \leq t_1,Y_i \leq t_2\}
#' }{
#' Fn(t1,t2) = (1/n) sum_i=1^n I(Xi <= t1, Yi <= t2)
#' }
#'
#' Let Fn(t1) and Fn(t2) be the marginals e.c.d.f. Based on N Monte_Carlo simulations,
#' the function computes the e.c.d.f. of \deqn{\sqrt{n}\sup_{t_1,t_2}|F_n(t_1,t_2)-F_n(t_1)\cdot F_n(t_2)|}{n^(1/2) sup_{t1,t2} |Fn(t1,t2)-Fn(t1)*Fn(t2)|.}
#'
#' @return Returns the e.c.d.f. based on the N Monte_Carlo simulations. The returned object
#' is a stepfun object obtained from the function \code{ecdf}.
#' @seealso \code{\link{indeptest}}, \code{\link{stat_indeptest}}, \code{\link{ecdf2D}}.
#' @export

simulecdf<-function(n,N){
  max_val<-rep(NA, length=N)
  for(i in 1:N)
  {
    x<-runif(n)
    y<-runif(n)
    max_val[i]<-stat_indeptest(x,y)
  }
  result<-stats::ecdf(max_val)
  return(result)
}

