eta <- runif(2000, -.5, .5)
variance <- runif(2000, .1, .2)
log_link <- poisson()
logit_link <- binomial()
measure("Marginal log means, 2000 rows, 40 nodes requested", function() {
  integrator <- marginal_integrator("quadrature", 40L, 5000L)
  marginal_integrate(eta, variance, log_link, integrator)
})
measure("Marginal logit means, 100 rows, 40 nodes requested", function() {
  integrator <- marginal_integrator("quadrature", 40L, 5000L)
  marginal_integrate(eta[1:100], variance[1:100], logit_link, integrator)
})
