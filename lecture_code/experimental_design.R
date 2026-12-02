
# this is our sample
n <- 40
pre_bp <- sort( runif( n, 130, 150 ) )

# we have the opportunity to assign treatments

# do it poorly first
tmt <- rep(c(0, 1), each = n/2 )

# what happens

# model parameters
b0 <- 25
b1 <- -5
b2 <- 0.8
sigma <- 4

# function for simulating the experiment
simulate_experiment <- function( pre_bp, tmt, b0, b1, b2, sigma ){
    post_bp <- b0 + b1*tmt + b2*pre_bp + sigma*rnorm(n)
    return(post_bp)
}

cols <- c("black","magenta")
post_bp <- simulate_experiment( pre_bp, tmt, b0, b1, b2, sigma )
plot( pre_bp, post_bp, col = cols[tmt+1], pch = 16, cex = 2 )

# do the t-test. We conclude placebo is better!
t.test( post_bp[ tmt == 1 ], post_bp[ tmt == 0 ] )


# let's randomize instead
tmt <- sample( rep(c(0, 1), each = n/2 ) )

post_bp <- simulate_experiment( pre_bp, tmt, b0, b1, b2, sigma )
plot( pre_bp, post_bp, col = cols[tmt+1], pch = 16, cex = 2 )

# do the t-test
t.test( post_bp[ tmt == 1 ], post_bp[ tmt == 0 ] )


# even better. let's account for pre_bp
tmt <- sample( rep(c(0, 1), each = n/2 ) )
post_bp <- simulate_experiment( pre_bp, tmt, b0, b1, b2, sigma )
summary( lm( post_bp ~ tmt + pre_bp ) )

# even works if we choose the treatment poorly (though not as well)
tmt <- rep(c(0, 1), each = n/2 )
post_bp <- simulate_experiment( pre_bp, tmt, b0, b1, b2, sigma )
summary( lm( post_bp ~ tmt + pre_bp ) )

# can you do better than completely random?
tmt <- rep(NA,n)
for(j in 1:(n/2)){
    tmt[ (2*j-1):(2*j) ] <- sample( c(0,1) )
}
tmt
post_bp <- simulate_experiment( pre_bp, tmt, b0, b1, b2, sigma )
summary( lm( post_bp ~ tmt + pre_bp ) )


# how do we study this? Look at the information matrix (X^T X)^{-1}
tmt_se <- function( tmt, pre_bp ){
    X <- model.matrix( ~ tmt + pre_bp )
    XtXinv <- solve( t(X) %*% X )
    return( sqrt( XtXinv["tmt","tmt"] ) )
}

# bad design (se1)
tmt <- rep( c(0,1), each = n/2 )
se1 <- tmt_se( tmt, pre_bp )

# completely random
nsim <- 1e4
se2 <- rep(NA, nsim )
for(k in 1:nsim){
    tmt <- sample( rep(c(0,1), each = n/2 ) )
    se2[k] <- tmt_se( tmt, pre_bp )
}

# better design
se3 <- rep(NA, nsim )
for(k in 1:nsim){
    tmt <- rep(NA,n)
    for(j in 1:(n/2)){
        tmt[ (2*j-1):(2*j) ] <- sample( c(0,1) )
    }
    se3[k] <- tmt_se( tmt, pre_bp )
}

mean( se2 )
mean( se3 )
