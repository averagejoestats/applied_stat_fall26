
get_M <- function( X, S ){
    Sinv <- solve(S)
    return( solve( t(X) %*% Sinv %*% X, t(X) %*% Sinv ) )
}

get_V <- function(X, S){
    Sinv <- solve(S)
    return( solve( t(X) %*% Sinv %*% X ) )
}

# 
# drug trial:
#

# unrelated individuals
n <- 4
tmt <- c(0,1,0,1)
intercept <- rep(1,4)
X <- matrix( c(intercept,tmt), n, 2 )
sigma <- 2
S <- sigma^2*diag(n)

M <- get_M( X, S )
M

V <- get_V( X, S )
V

sqrt( V[2,2] )

# by the way, same as this:
solve( t(X) %*% X, t(X) )
sigma^2*solve( t(X) %*% X )


## first pair are siblings
tmt <- c(0,1,0,1)
intercept <- rep(1,4)
X <- matrix( c(intercept,tmt), n, 2 )
sigma <- 2
S <- sigma^2*diag(n)
S[ matrix( c(1,2,2,1), 2, 2 ) ] <- sigma*sigma*0.5
S

# code above is same as this:
S[1,2] <- sigma*sigma*0.5
S[2,1] <- sigma*sigma*0.5

S[ c(2,5) ]

M <- get_M( X, S )
M

V <- get_V( X, S )
V

sqrt( V[2,2] )


## both are siblings
tmt <- c(0,1,0,1)
intercept <- rep(1,4)
X <- matrix( c(intercept,tmt), n, 2 )
sigma <- 2
S <- sigma^2*diag(n)
S[ matrix( c(1,2,3,4,2,1,4,3), 4, 2 ) ] <- sigma*sigma*0.5
S

M <- get_M( X, S )
M

V <- get_V( X, S )
V

sqrt( V[2,2] )

# what if you do the treatment assignment poorly?
tmt <- c(0,0,1,1)
intercept <- rep(1,4)
X <- matrix( c(intercept,tmt), n, 2 )
sigma <- 2
S <- sigma^2*diag(n)
S[ matrix( c(1,2,3,4,2,1,4,3), 4, 2 ) ] <- sigma*sigma*0.5
S

M <- get_M( X, S )
M

V <- get_V( X, S )
V

sqrt( V[2,2] )


# agricultural trial
n1 <- 20
n2 <- 10

locs <- expand.grid( 1:n1, 1:n2 )

tmt <- as.numeric( locs[,1] > n1/2 )
intercept <- rep(1, n1*n2 )
X <- cbind( intercept, tmt )

cols <- c("black","magenta")
plot( locs[,1], locs[,2], pch = 16, col = cols[tmt+1] )

sigma <- 2
distmat <- fields::rdist( locs )
range <- 3.0
S <- sigma^2*exp( -distmat/range )

distmat[1:5,1:5]
S[1:5,1:5]

M <- get_M( X, S )

m2 <- matrix( M[2,], n1, n2 )

fields::image.plot(m2 )

V <- get_V( X, S )
V
