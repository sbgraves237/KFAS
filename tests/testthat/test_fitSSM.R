test_that("fitSSM(... update_args",{
  NileModel <- SSModel(Nile ~ SSMtrend(1, Q=list(matrix(NA))), H=matrix(NA))
  update_model <- function(pars, model) {
    model["H"] <- pars[1]
    model["Q"] <- pars[2]
    model
  }
  # works: 
  NileFit <- fitSSM(inits = rep(var(Nile)/5, 2), model = NileModel,
                updatefn = update_model)
#   
  update_model2 <- function(pars, model, logHQ=TRUE) {
    if(logHQ){ 
      model["H"] <- exp(pars[1])
      model["Q"] <- exp(pars[2]) 
    } else {
      model["H"] <- pars[1]
      model["Q"] <- pars[2]
    }
    model
  }
  NileFit2f <- fitSSM(inits = rep(var(Nile)/5, 2), model = NileModel,
                  updatefn = update_model2, update_args=list(logHQ=FALSE))
  expect_true(all.equal(NileFit2f, NileFit))
  NileFit2t <- fitSSM(inits = rep(log(var(Nile)/5), 2), 
                  model = NileModel, updatefn = update_model2, 
                  update_args=list(logHQ=TRUE))
  relerr <- function(x, y){2*abs((x-y))/(abs(x)+abs(y))}
  expect_lt(relerr(NileFit2f$optim.out$value, NileFit2t$optim.out$value), 
            sqrt(.Machine$double.eps) )
})
