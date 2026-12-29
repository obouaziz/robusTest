#' Simulate the distribution of the test statistic for the two-sample Wilcoxon test under the null assumption of equal distributions
#'
#' For two independent continuous uniform variables on \eqn{[0,1]} compute the two-sample Wilcoxon test statistic using Monte-Carlo simulations.
#' @param n1 the size of the first sample.
#' @param n2 the size of the second sample.
#' @param N the number of replications in the Monte-Carlo simulation.
#' @details Under the null assumption of equal distribution, the Wilcoxon test statistic of any two distributions can be expressed as the Wilcoxon test statistic of two uniform samples. More precisely, let \eqn{x_1, ..., x_{n_1}}{x1, ..., xn1}, \eqn{y_1, ..., y_{n_2}}{y1, ...,yn2} be two independent samples of \code{n1}, \code{n2} independent continuous uniform variables.
#' Its corresponding Wilcoxon test statistic is defined as:
#' \deqn{T_{n_1,n_2}=
#' \sum_{i=1}^{n_1}\sum_{j=1}^{n_2}
#' \mathbf{1}\{x_i \leq y_j \}
#' }{
#' T_n1,n2= sum_i=1^n xi<=yj
#' }
#'
#' Based on N Monte_Carlo simulations,
#' the function computes the e.c.d.f. of \eqn{T_{n_1,n_2}}{T_n1,n2}.
#'
#' @return Returns the e.c.d.f. based on the N Monte_Carlo simulations. The returned object
#' is a stepfun object obtained from the function \code{ecdf}.
#' @seealso \code{\link{wilcoxtest}}.
#' @export

simulecdf_wilcox<-function(n1,n2, N=500000){
  T1 <- numeric(N)
  for(i in 1:N)
  {
    x1<-runif(n1)
    x2<-runif(n2)
    R <- outer(x1, x2, `<`)  #instead of the double loop
    H <- rowMeans(R) #faster than apply()
    G <- colMeans(R) #faster than apply()
    V <- var(H)/n1 + var(G)/n2
    T1[i] <- (mean(H)-0.5)/sqrt(V)
  }
  T1
}

